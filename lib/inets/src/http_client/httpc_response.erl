%%
%% %CopyrightBegin%
%%
%% SPDX-License-Identifier: Apache-2.0
%%
%% Copyright Ericsson AB 2004-2026. All Rights Reserved.
%%
%% Licensed under the Apache License, Version 2.0 (the "License");
%% you may not use this file except in compliance with the License.
%% You may obtain a copy of the License at
%%
%%     http://www.apache.org/licenses/LICENSE-2.0
%%
%% Unless required by applicable law or agreed to in writing, software
%% distributed under the License is distributed on an "AS IS" BASIS,
%% WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
%% See the License for the specific language governing permissions and
%% limitations under the License.
%%
%% %CopyrightEnd%
%%

-module(httpc_response).
-moduledoc false.

-compile([{nowarn_possibly_unsafe_function, {erlang, list_to_atom, 1}}]).

-include_lib("inets/src/http_lib/http_internal.hrl").
-include("httpc_internal.hrl").

%% API
%% Avoid warning for local function error/2 clashing with autoimported BIF.
-compile({no_auto_import,[error/2]}).
-export([parse/1, result/2, send/2, error/2, is_server_closing/1, 
	 stream_start/3]).

%% Callback API - used for example if the header/body is received a
%% little at a time on a socket. 
-export([parse_version/1, parse_status_code/1, parse_reason_phrase/1,
	 parse_headers/1, whole_body/1, whole_body/2]).

%%%=========================================================================
%%%  API
%%%=========================================================================

parse([Bin, MaxHeaderSize, Relaxed]) ->
    parse_version(Bin, [], MaxHeaderSize, [], Relaxed).

whole_body([Bin, Body, Length])  ->
    whole_body(<<Body/binary, Bin/binary>>, Length).

%% Functions that may be returned during the decoding process
%% if the input data is incomplete. 
parse_version([Bin, Version, MaxHeaderSize, Result, Relaxed]) ->
    parse_version(Bin, Version, MaxHeaderSize, Result, Relaxed).

parse_status_code([Bin, Code, MaxHeaderSize, Result, Relaxed]) ->
    parse_status_code(Bin, Code, MaxHeaderSize, Result, Relaxed).

parse_reason_phrase([Bin, Rest, Phrase, MaxHeaderSize, Result, Relaxed]) ->
    parse_reason_phrase(<<Rest/binary, Bin/binary>>, Phrase, 
			MaxHeaderSize, Result, Relaxed).

parse_headers([Bin, Rest,Header, Headers, MaxHeaderSize, CurrentSize, Result, Relaxed]) ->
    parse_headers(<<Rest/binary, Bin/binary>>, Header, Headers, 
		  MaxHeaderSize, CurrentSize, Result, Relaxed).
    
whole_body(Body, Length) when is_binary(Body)->
    case byte_size(Body) of
	N when (N < Length) andalso (N > 0)  ->
	    {?MODULE, whole_body, [Body, Length]};
	%% OBS!  The Server may close the connection to indicate that the
	%% whole body is now sent instead of sending a length
	%% indicator.In this case the length indicator will be
	%% -1.
	N when (N >= Length) andalso (Length >= 0) -> 
	    %% Potential trailing garbage will be thrown away in
	    %% format_response/1 Some servers may send a 100-continue
	    %% response without the client requesting it through an
	    %% expect header in this case the trailing bytes may be
	    %% part of the real response message.
	    {ok, Body};
	_ -> %% Length == -1
	    {?MODULE, whole_body, [Body, Length]} 
    end.

%%-------------------------------------------------------------------------
%% result(Response, Request) ->
%%   Response - {StatusLine, Headers, Body}
%%   Request - #request{}
%%                                   
%% Description: Checks the status code ...
%%-------------------------------------------------------------------------
result(Response = {{_, Code,_}, _, _}, 
       Request = #request{stream = Stream}) 
  when ((Code =:= 200) orelse (Code =:= 206)) andalso (Stream =/= none) ->
    stream_end(Response, Request);

%% Ignore the body of response with status code 204 or 304
result({{_, Code, _} = StatusLine, Headers, _Body}, Request)
  when Code =:= 204 orelse Code =:= 304 ->
    transparent({StatusLine, Headers, <<>>}, Request);

result(Response = {{_, Code, _}, _, _}, Request)
  when (100 =< Code andalso Code =< 199) ->
    status_continue(Response, Request);

%% In redirect loop
result(Response = {{_, Code, _}, _, _}, Request =
       #request{redircount = Redirects,
		settings = #http_options{autoredirect = true}}) 
  when ((Code div 100) =:= 3) andalso (Redirects > ?HTTP_MAX_REDIRECTS) ->
    transparent(Response, Request);

%% multiple choices 
result(Response = {{_, 300, _}, _, _}, 
       Request = #request{settings = 
			  #http_options{autoredirect = 
					true}}) ->
    redirect(Response, Request);

result(Response = {{_, Code, _}, _, _}, 
       Request = #request{settings =
              #http_options{autoredirect = true},
              method = post}) when (Code =:= 301) orelse
                           (Code =:= 302) orelse
                           (Code =:= 303) ->
    redirect(Response, Request#request{method = get});
result(Response = {{_, Code, _}, _, _}, 
        Request = #request{settings =
            #http_options{autoredirect = true},
                method = post}) when (Code =:= 307) orelse
                    (Code =:= 308) ->
    redirect(Response, Request);
result(Response = {{_, Code, _}, _, _}, 
        Request = #request{settings = 
			#http_options{autoredirect = true},
                method = Method}) when (Code =:= 301) orelse
                    (Code =:= 302) orelse
                    (Code =:= 303) orelse
                    (Code =:= 307) orelse
                    (Code =:= 308) ->
    case lists:member(Method, [get, head, options, trace]) of
    true ->
        redirect(Response, Request);
    false ->
        transparent(Response, Request)
    end;

result(Response = {{_,503,_}, _, _}, Request) ->
    status_service_unavailable(Response, Request);
result(Response = {{_,Code,_}, _, _}, Request) when (Code div 100) =:= 5 ->
    status_server_error_50x(Response, Request);

result(Response, Request) -> 
    transparent(Response, Request).

send(Receiver, Msg) when is_pid(Receiver); is_reference(Receiver) ->
    Receiver ! {http, Msg};
send(Receiver, Msg) when is_function(Receiver) ->
    (catch Receiver(Msg));
send({Module, Function, Args}, Msg) ->
    (catch apply(Module, Function, [Msg | Args])).


%%%========================================================================
%%% Internal functions
%%%========================================================================
parse_version(<<>>, Version, MaxHeaderSize, Result, Relaxed) ->
    check_status_line_size(Version, MaxHeaderSize),
    {?MODULE, parse_version, [Version, MaxHeaderSize,Result, Relaxed]};
parse_version(<<?SP, Rest/binary>>, Version, 
	      MaxHeaderSize, Result, Relaxed) ->
    case lists:reverse(Version) of
	"HTTP/" ++ _ = Newversion ->
	    parse_status_code(Rest, [], MaxHeaderSize,
			      [Newversion | Result], Relaxed);
	NewVersion ->
	    throw({error, {invalid_version, NewVersion}})
    end;	  

parse_version(<<Octet, Rest/binary>>, Version, 
	      MaxHeaderSize, Result, Relaxed) ->
    parse_version(Rest, [Octet | Version], MaxHeaderSize,Result, Relaxed).

parse_status_code(<<>>, StatusCodeStr, MaxHeaderSize, Result, Relaxed) -> 
    check_status_line_size(StatusCodeStr, MaxHeaderSize),
    {?MODULE, parse_status_code, 
     [StatusCodeStr, MaxHeaderSize, Result, Relaxed]};

%% Some Apache servers has been known to leave out the reason phrase,
%% in relaxed mode we will allow this.
parse_status_code(<<?CR>> = Data, StatusCodeStr, 
		  MaxHeaderSize, Result, true) ->
    {?MODULE, parse_status_code, 
     [Data, StatusCodeStr, MaxHeaderSize, Result, true]};
parse_status_code(<<?LF>>, StatusCodeStr, 
		  MaxHeaderSize, Result, true) ->
    %% If ?CR is is missing RFC2616 section-19.3 
    parse_status_code(<<?CR, ?LF>>, StatusCodeStr, 
		      MaxHeaderSize, Result, true);

parse_status_code(<<?CR, ?LF, Rest/binary>>, StatusCodeStr, 
		  MaxHeaderSize, Result, true) ->
    parse_headers(Rest, [], [], MaxHeaderSize, 0,
 		  [" ", list_to_integer(lists:reverse(
                                          string:trim(StatusCodeStr)))
		   | Result], true); 

parse_status_code(<<?SP, Rest/binary>>, StatusCodeStr, 
		  MaxHeaderSize, Result, Relaxed) ->
    parse_reason_phrase(Rest, [], MaxHeaderSize, 
			[list_to_integer(lists:reverse(StatusCodeStr)) | 
			 Result], Relaxed);

parse_status_code(<<Octet, Rest/binary>>, StatusCodeStr, 
		  MaxHeaderSize,Result, Relaxed) ->
    parse_status_code(Rest, [Octet | StatusCodeStr], MaxHeaderSize, Result,
		      Relaxed).

parse_reason_phrase(<<>>, Phrase, MaxHeaderSize, Result, Relaxed) ->
    check_status_line_size(Phrase, MaxHeaderSize),
    {?MODULE, parse_reason_phrase, 
     [<<>>, Phrase, MaxHeaderSize, Result, Relaxed]};

parse_reason_phrase(<<?CR, ?LF, ?LF, Body/binary>>, Phrase, 
  		    MaxHeaderSize, Result, Relaxed) ->
    %% If ?CR is is missing RFC2616 section-19.3 
    parse_reason_phrase(<<?CR, ?LF, ?CR, ?LF, Body/binary>>, Phrase, 
			MaxHeaderSize, Result, Relaxed); 

parse_reason_phrase(<<?CR, ?LF, ?CR, ?LF, Body/binary>>, Phrase, 
  		    _, Result, _) ->
    ResponseHeaderRcord = 
   	http_response:headers([], #http_response_h{}),
     {ok, list_to_tuple(
	    lists:reverse([Body, ResponseHeaderRcord | 
			   [lists:reverse(Phrase) | Result]]))};

parse_reason_phrase(<<?CR, ?LF, ?CR>> = Data, Phrase, MaxHeaderSize, Result,
		    Relaxed) ->
    {?MODULE, parse_reason_phrase, [Data, Phrase, MaxHeaderSize, Result],
     Relaxed};

parse_reason_phrase(<<?CR, ?LF>> = Data, Phrase, MaxHeaderSize, Result, 
		    Relaxed) ->
    {?MODULE, parse_reason_phrase, [Data, Phrase, MaxHeaderSize, Result,
				    Relaxed]};
parse_reason_phrase(<<?LF, Rest/binary>>, Phrase, 
 		    MaxHeaderSize, Result, Relaxed) ->
    %% If ?CR is is missing RFC2616 section-19.3 
    parse_reason_phrase(<<?CR, ?LF, Rest/binary>>, Phrase, 
			MaxHeaderSize, Result, Relaxed);
parse_reason_phrase(<<?CR, ?LF, Rest/binary>>, Phrase, 
 		    MaxHeaderSize, Result, Relaxed) ->
    parse_headers(Rest, [], [], MaxHeaderSize, 0,
 		  [lists:reverse(Phrase) | Result], Relaxed); 
parse_reason_phrase(<<?LF>>, Phrase, MaxHeaderSize, Result, Relaxed) ->
    %% If ?CR is is missing RFC2616 section-19.3 
    parse_reason_phrase(<<?CR, ?LF>>, Phrase, MaxHeaderSize, Result, 
			Relaxed);
parse_reason_phrase(<<?CR>> = Data, Phrase, MaxHeaderSize, Result, Relaxed) ->
    {?MODULE, parse_reason_phrase, 
     [Data, Phrase, MaxHeaderSize, Result, Relaxed]};
parse_reason_phrase(<<Octet, Rest/binary>>, Phrase, MaxHeaderSize, Result, 
		    Relaxed) ->
    parse_reason_phrase(Rest, [Octet | Phrase], MaxHeaderSize, 
			Result, Relaxed).

%% The status line counts against max_header_size like the headers after
%% it. It is checked when the data so far is used up, so at most one more
%% packet is kept before the limit is enforced.
check_status_line_size(Acc, MaxHeaderSize) when is_integer(MaxHeaderSize) ->
    case length(Acc) > MaxHeaderSize of
        true ->
            throw({error, {header_too_long, {max, MaxHeaderSize}}});
        false ->
            ok
    end;
check_status_line_size(_Acc, _MaxHeaderSize) ->
    ok.

parse_headers(<<>>, Header, Headers, MaxHeaderSize, CurrentSize, Result, Relaxed) ->
    {?MODULE, parse_headers, [<<>>, Header, Headers, MaxHeaderSize, CurrentSize, Result,
			      Relaxed]};

parse_headers(<<?CR,?LF,?LF,Body/binary>>, Header, Headers,
              MaxHeaderSize, CurrentSize, Result, Relaxed) ->
    %% If ?CR is is missing RFC2616 section-19.3
    parse_headers(<<?CR,?LF,?CR,?LF,Body/binary>>, Header, Headers,
                  MaxHeaderSize, CurrentSize, Result, Relaxed);

parse_headers(<<?LF,?LF,Body/binary>>, Header, Headers,
              MaxHeaderSize, CurrentSize, Result, Relaxed) ->
    %% If ?CR is is missing RFC2616 section-19.3
    parse_headers(<<?CR,?LF,?CR,?LF,Body/binary>>, Header, Headers,
                  MaxHeaderSize, CurrentSize, Result, Relaxed);

parse_headers(<<?CR,?LF,?CR,?LF,Body/binary>>, Header, Headers,
	      _MaxHeaderSize, _CurrentSize, Result, Relaxed) ->
    HTTPHeaders = [lists:reverse(Header) | Headers],
    ResponseHeaderRcord =
        http_response:headers(HTTPHeaders, #http_response_h{}),

    %% RFC7230, Section 3.3.3
    %% If a message is received with both a Transfer-Encoding and a
    %% Content-Length header field, the Transfer-Encoding overrides the
    %% Content-Length. Such a message might indicate an attempt to
    %% perform request smuggling (Section 9.5) or response splitting
    %% (Section 9.4) and ought to be handled as an error. A sender MUST
    %% remove the received Content-Length field prior to forwarding such
    %% a message downstream.
    case ResponseHeaderRcord#http_response_h.'transfer-encoding' of
        undefined ->
            {ok, list_to_tuple(
                   lists:reverse([Body, ResponseHeaderRcord | Result]))};
        Value ->
            TransferEncoding = string:lowercase(Value),
            ContentLength = ResponseHeaderRcord#http_response_h.'content-length',
            if
                %% Respond without error but remove Content-Length field in relaxed mode
                (Relaxed =:= true)
                andalso (TransferEncoding =:= "chunked")
                andalso (ContentLength =/= "-1") ->
                    ResponseHeaderRcordFixed =
                        ResponseHeaderRcord#http_response_h{'content-length' = "-1"},
                    {ok, list_to_tuple(
                           lists:reverse([Body, ResponseHeaderRcordFixed | Result]))};
                %% Respond with error in default (not relaxed) mode
                (Relaxed =:= false)
                andalso (TransferEncoding =:= "chunked")
                andalso (ContentLength =/= "-1") ->
                    throw({error, {headers_conflict, {'content-length',
                                                      'transfer-encoding'}}});
                true  ->
                    {ok, list_to_tuple(
                           lists:reverse([Body, ResponseHeaderRcord | Result]))}
            end
    end;
parse_headers(<<?CR,?LF,?CR>> = Data, Header, Headers,
              MaxHeaderSize, CurrentSize, Result, Relaxed) ->
    {?MODULE, parse_headers, [Data, Header, Headers,
                              MaxHeaderSize, CurrentSize, Result, Relaxed]};
parse_headers(<<?CR,?LF>> = Data, Header, Headers,
              MaxHeaderSize, CurrentSize, Result, Relaxed) ->
    {?MODULE, parse_headers, [Data, Header, Headers, MaxHeaderSize, CurrentSize,
                              Result, Relaxed]};
parse_headers(<<?CR,?LF, Octet, Rest/binary>>, Header, Headers,
              MaxHeaderSize, CurrentSize, Result, Relaxed) ->
    parse_headers(Rest, [Octet],
                  [lists:reverse(Header) | Headers], MaxHeaderSize, CurrentSize + 3,
                  Result, Relaxed);
parse_headers(<<?CR>> = Data, Header, Headers,
              MaxHeaderSize, CurrentSize, Result, Relaxed) ->
    {?MODULE, parse_headers, [Data, Header, Headers, MaxHeaderSize, CurrentSize,
                              Result, Relaxed]};

parse_headers(<<?LF>>, Header, Headers,
              MaxHeaderSize, CurrentSize, Result, Relaxed) ->
    %% If ?CR is is missing RFC2616 section-19.3
    parse_headers(<<?CR, ?LF>>, Header, Headers,
                  MaxHeaderSize, CurrentSize, Result, Relaxed);

parse_headers(<<Octet, Rest/binary>>, Header, Headers,
              MaxHeaderSize, CurrentSize, Result, Relaxed)
  when (is_integer(MaxHeaderSize) andalso CurrentSize < MaxHeaderSize);
       MaxHeaderSize =:= nolimit ->
    parse_headers(Rest, [Octet | Header], Headers, MaxHeaderSize,
                  CurrentSize + 1, Result, Relaxed);
parse_headers(<<_Octet, _Rest/binary>>, _UnfinalizedHeader, _Headers,
              MaxHeaderSize, _CurrentSize, _Result, _Relaxed) ->
    throw({error, {header_too_long, {max, MaxHeaderSize}}}).

get_ms_from_retry_after(undefined = _RetryAfterValue) ->
    undefined;
%% Parse as seconds
get_ms_from_retry_after([C | _] = RetryAfterValue) when C >= $0
                                                  andalso C =< $9 ->
    list_to_integer(RetryAfterValue) * 1000; %% return milliseconds
get_ms_from_retry_after(RetryAfterValue) ->
    case httpd_util:convert_request_date(RetryAfterValue) of
        {{Year, Month, Day}, {H,M,S}} ->
                RetryAfterSeconds = calendar:datetime_to_gregorian_seconds({{Year, Month, Day}, {H, M, S}}),
                TimeNow = calendar:datetime_to_gregorian_seconds(calendar:universal_time()),
                calc_time_difference(RetryAfterSeconds, TimeNow); %% return milliseconds
        _ -> undefined
    end.

calc_time_difference(T1, T2) when T1 >= T2 ->
    (T1 - T2) * 1000;
calc_time_difference(_, _) ->
    undefined.

%% RFC2616, Section 10.1.1
%% Note:
%% - Only act on the 100 status if the request included the
%%   "Expect:100-continue" header, otherwise just ignore this response.
status_continue(_, #request{headers = 
			    #http_request_h{expect = "100-continue"}}) ->  
    continue;

status_continue({_,_, Data}, _) ->
    %% The data in the body in this case is actually part of the real
    %% response.
    {ignore, Data}.

status_service_unavailable(Response = {_, _, _},
                           Request = #request{retried = true}) ->
    status_server_error_50x(Response, Request);
status_service_unavailable(Response = {_, Headers, _},
                           Request = #request{settings =
                                                  #http_options{autoretry = MaxSecondsBeforeRetry}}) ->
    RetryAfter = get_ms_from_retry_after(Headers#http_response_h.'retry-after'),
    case RetryAfter of
        Undefined when
              Undefined =:= undefined orelse
              MaxSecondsBeforeRetry =:= 0 ->
            status_server_error_50x(Response, Request);
        Time when MaxSecondsBeforeRetry =:= infinity
                  orelse (is_integer(MaxSecondsBeforeRetry)
                          andalso Time =< MaxSecondsBeforeRetry) ->
            {_, Data} = format_response(Response),
            {retry, {Time, Request}, Data};
        _ ->
            status_server_error_50x(Response, Request)
    end.

status_server_error_50x(Response, Request) ->
    {Msg, _} =  format_response(Response),
    {stop, {Request#request.id, Msg}}.


redirect(Response = {_, Headers, _}, Request) ->
    {_, Data} =  format_response(Response),
    case Headers#http_response_h.location of
        undefined ->
            transparent(Response, Request);
        RedirUrl ->
            Brackets = Request#request.ipv6_host_with_brackets,
            case uri_string:parse(RedirUrl) of
                {error, Reason, _} ->
                    {ok, error(Request, Reason), Data};
                %% Automatic redirection
                URI ->
                    {Host, Port0} = Request#request.address,
                    Port = maybe_to_integer(Port0),
                    Path = Request#request.path,
                    Scheme = atom_to_list(Request#request.scheme),
                    Query = Request#request.pquery,
                    URIMap = resolve_uri(Scheme, Host, Port, Path, Query, URI),
                    TScheme = list_to_atom(maps:get(scheme, URIMap)),
                    THost = http_util:maybe_add_brackets(maps:get(host, URIMap), Brackets),
                    TPort = maps:get(port, URIMap),
                    TPath = maps:get(path, URIMap),
                    TQuery = add_question_mark(maps:get(query, URIMap, "")),
                    NewURI = uri_string:normalize(
                               uri_string:recompose(URIMap)),
                    HostPort = http_request:normalize_host(TScheme, THost, TPort),
                    NewHeaders0 =
                        (Request#request.headers)#http_request_h{host = HostPort},
                    %% RFC 9110 §15.4: strip Authorization, Proxy-Authorization,
                    %% Cookie, Origin, and Referer on cross-origin redirects
                    %% (different host or port).
                    CrossOrigin = Request#request.address =/= {THost, TPort},
                    NewHeaders =
                        case CrossOrigin of
                            false ->
                                NewHeaders0;
                            true ->
                                CrossOriginOther = ["cookie", "origin"],
                                OtherStripped = lists:filter(
                                    fun({K, _}) ->
                                        not lists:member(string:lowercase(K), CrossOriginOther)
                                    end,
                                    NewHeaders0#http_request_h.other),
                                NewHeaders0#http_request_h{
                                    authorization = undefined,
                                    'proxy-authorization' = undefined,
                                    referer = undefined,
                                    other = OtherStripped}
                        end,
                    %% The 'userinfo' field (URL "user:pass@host" credentials)
                    %% is re-derived into an Authorization header on every
                    %% send by httpc_request:handle_user_info/2, independent
                    %% of the 'headers' record above. Without clearing it
                    %% here, a cross-origin redirect would strip the
                    %% Authorization header above only to have it
                    %% immediately reconstructed from the stale userinfo
                    %% when the redirected request is sent (missed codepath
                    %% from GHSA-m75x-4vwg-ggjh / CVE-2026-48856).
                    NewUserInfo =
                        case CrossOrigin of
                            false -> Request#request.userinfo;
                            true  -> ""
                        end,
                    NewRequest =
                        Request#request{redircount =
                                            Request#request.redircount+1,
                                        scheme = TScheme,
                                        headers = NewHeaders,
                                        userinfo = NewUserInfo,
                                        address = {THost,TPort},
                                        path = TPath,
                                        pquery = TQuery,
                                        abs_uri = NewURI},
                    {redirect, NewRequest, Data}
            end
    end.

add_question_mark(<<>>) ->
    <<>>;
add_question_mark([]) ->
    [];
add_question_mark(Comp) when is_binary(Comp) ->
    <<$?, Comp/binary>>;
add_question_mark(Comp) when is_list(Comp) ->
    [$?|Comp].

%% RFC3986 - 5.2.2.  Transform References
resolve_uri(Scheme, Host, Port, Path, Query, URI) ->
    resolve_uri(Scheme, Host, Port, Path, Query, URI, #{}).
%%
resolve_uri(Scheme, Host, Port, Path, Query, URI, Map0) ->
    case maps:get(scheme, URI, undefined) of
        undefined ->
            Port0 = get_port(Scheme, URI),
            Map = Map0#{scheme => Scheme,
                        port => Port0},
            resolve_authority(Host, Port, Path, Query, URI, Map);
        URIScheme ->
            Port0 = get_port(URIScheme, URI),
            maybe_add_query(
              Map0#{scheme => URIScheme,
                    host => maps:get(host, URI),
                    port => Port0,
                    path => maps:get(path, URI)},
              URI)
    end.


get_port(Scheme, URI) ->
    case maps:get(port, URI, undefined) of
        undefined ->
            get_default_port(Scheme);
        Port ->
            Port
    end.


get_default_port("http") ->
    80;
get_default_port("https") ->
    443.


resolve_authority(Host, Port, Path, Query, RelURI, Map) ->
    case maps:is_key(host, RelURI) of
        true ->
            maybe_add_query(
              Map#{host => maps:get(host, RelURI),
                   path => maps:get(path, RelURI)},
              RelURI);
        false ->
            Map1 = Map#{host => Host,
                        port => Port},
            resolve_path(Path, Query, RelURI, Map1)
    end.


maybe_add_query(Map, RelURI) ->
     case maps:is_key(query, RelURI) of
         true ->
             Map#{query => maps:get(query, RelURI)};
         false ->
             Map
         end.


resolve_path(Path, Query, RelURI, Map) ->
    case maps:is_key(path, RelURI) of
        true ->
            Path1 = calculate_path(Path,  maps:get(path, RelURI)),
            maybe_add_query(
              Map#{path => Path1},
              RelURI);
        false ->
            Map1 = Map#{path => Path},
            resolve_query(Query, RelURI, Map1)
    end.


calculate_path(BaseP, RelP) ->
    case starts_with_slash(RelP) of
        true ->
            RelP;
        false ->
            merge_paths(BaseP, RelP)
    end.


starts_with_slash([$/|_]) ->
    true;
starts_with_slash(<<$/,_/binary>>) ->
    true;
starts_with_slash(_) ->
    false.


%% RFC3986 - 5.2.3.  Merge Paths
merge_paths("", RelP) ->
    [$/|RelP];
merge_paths(BaseP, RelP) when is_list(BaseP) ->
    do_merge_paths(lists:reverse(BaseP), RelP);
merge_paths(BaseP, RelP) when is_binary(BaseP) ->
    B = binary_to_list(BaseP),
    R = binary_to_list(RelP),
    Res = merge_paths(B, R),
    list_to_binary(Res).


do_merge_paths([$/|_] = L, RelP) ->
    lists:reverse(L) ++ RelP;
do_merge_paths([_|T], RelP) ->
    do_merge_paths(T, RelP).


resolve_query(Query, RelURI, Map) ->
    case maps:is_key(query, RelURI) of
        true ->
            Map#{query => maps:get(query, RelURI)};
        false ->
            Map#{query => Query}
    end.


maybe_to_integer(Port) when is_list(Port) ->
    {Port1, _} = string:to_integer(Port),
    Port1;
maybe_to_integer(Port) when is_integer(Port) ->
    Port.


error(#request{id = Id}, Reason) ->
    {Id, {error, Reason}}.

transparent(Response, Request) ->    
    {Msg, Data} =  format_response(Response),
    {ok, {Request#request.id, Msg}, Data}.

stream_start(Headers, Request, ignore) ->
    {Request#request.id, stream_start, http_response:header_list(Headers)};

stream_start(Headers, Request, Pid) ->
    {Request#request.id, stream_start, 
     http_response:header_list(Headers), Pid}.

stream_end(Response, Request = #request{stream = Self}) 
  when (Self =:= self) orelse (Self =:= {self, once}) -> 
    {{_, Headers, _}, Data} =  format_response(Response),
    {ok, {Request#request.id, stream_end, Headers}, Data};

stream_end(Response, Request) ->
    {_, Data} =  format_response(Response),
    {ok, {Request#request.id, saved_to_file}, Data}.

is_server_closing(Headers) when is_record(Headers, http_response_h) ->
    case Headers#http_response_h.connection of
	"close" ->
	    true;
	_ ->
	    false
    end.

format_response({StatusLine, Headers, Body = <<>>}) ->
    {{StatusLine, http_response:header_list(Headers), Body}, <<>>};

format_response({StatusLine, Headers, Body}) when is_binary(Body) ->
    Length = list_to_integer(Headers#http_response_h.'content-length'),
    {NewBody, Data} = 
	case Length of
	    -1 -> % When no length indicator is provided
		{Body, <<>>};
	    Length when (Length =< byte_size(Body)) ->
		<<BodyThisReq:Length/binary, Next/binary>> = Body,
		{BodyThisReq, Next};
	    _ -> %% Connection prematurely ended. 
		{Body, <<>>}
	end,
    {{StatusLine, http_response:header_list(Headers), NewBody}, Data}.
