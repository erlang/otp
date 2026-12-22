%%
%% %CopyrightBegin%
%%
%% SPDX-License-Identifier: Apache-2.0
%%
%% Copyright 2026 Diego Schurch <dg.schurch@gmail.com>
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

%%
%% A cb_info callback module for DTLS listeners that share a UDP socket
%% owned by someone else, as an application that routes datagrams itself
%% would do. The test opens the socket and starts a router that reads it
%% and forwards each client's datagrams to one listener. open/2 returns
%% the socket given in the {shared_socket, Socket} listen option. Every
%% call ssl makes is counted, so tests can check what went through here.
%%
-module(dtls_test_shared_udp).

%% Test API
-export([start/0, wait_armed/1, start_routing/2, stop/1, calls/2, bad_calls/0]).

%% cb_info callbacks
-export([open/2, send/4, setopts/2, getopts/2, getstat/2,
         controlling_process/2, close/1, port/1, sockname/1, peername/1]).

-define(TABLE, ?MODULE).

%%--------------------------------------------------------------------
%% Test API
%%--------------------------------------------------------------------

%% Opens a passive UDP socket on a free port and starts the router
%% process that will read it, and returns both. The router waits for
%% start_routing/2:
%%   start() => {ok, #Port<0.12>, <0.200.0>}
start() ->
    ensure_table(),
    ets:match_delete(?TABLE, {{bad_handle, '_', '_'}, '_'}),
    {ok, Socket} = gen_udp:open(0, [binary, {active, false}]),
    Router = spawn(fun() -> router_init(Socket) end),
    ok = gen_udp:controlling_process(Socket, Router),
    {ok, Socket, Router}.

%% Waits until a listener on the socket has asked for active mode, either
%% through setopts/2 here or by changing the socket itself:
%%   wait_armed(#Port<0.12>) => ok | timeout
wait_armed(Socket) ->
    wait_armed(Socket, 100).

%% Waits until listeners on the socket are ready for datagrams, then lets
%% the router forward them:
%%   start_routing(#Port<0.12>, <0.200.0>) => ok
start_routing(Socket, Router) ->
    ok = wait_armed(Socket),
    Router ! go,
    ok.

%% Stops the router, which closes the socket:
%%   stop(<0.200.0>) => ok
stop(Router) ->
    Ref = erlang:monitor(process, Router),
    Router ! stop,
    receive {'DOWN', Ref, process, Router, _} -> ok end.

%% Returns how many times ssl called a callback on the socket:
%%   calls(Socket, send) => 7
calls(Socket, Function) ->
    case ets:lookup(?TABLE, {Socket, Function}) of
        [{_, Count}] -> Count;
        [] -> 0
    end.

%% Lists the callbacks ssl called with a handle that is not a socket,
%% since start/0, oldest first:
%%   bad_calls() => [{close, {{{127,0,0,1}, 50123}, #Port<0.12>}}]
bad_calls() ->
    Bad = ets:select(?TABLE, [{{{bad_handle, '$1', '$2'}, '$3'}, [], [{{'$2', '$1', '$3'}}]}]),
    [{Function, Handle} || {_, Function, Handle} <- lists:sort(Bad)].

%%--------------------------------------------------------------------
%% cb_info callbacks
%%--------------------------------------------------------------------

%% Opens nothing: returns the shared socket from the listen options.
%%   open(0, [{shared_socket, #Port<0.12>}, {active, false}]) => {ok, #Port<0.12>}
open(_Port, Options) ->
    Socket = proplists:get_value(shared_socket, Options),
    count(Socket, open),
    {ok, Socket}.

%% Sends a datagram on the shared socket:
%%   send(#Port<0.12>, {127,0,0,1}, 50123, <<22,254,253>>) => ok
send(Socket, IP, Port, Data) ->
    count(Socket, send),
    gen_udp:send(Socket, IP, Port, Data).

%% The router owns the socket's options, so ssl's changes are only counted:
%%   setopts(#Port<0.12>, [{active, 100}]) => ok
setopts(Socket, _Options) ->
    count(Socket, setopts),
    ok.

%% Reads options from the shared socket:
%%   getopts(#Port<0.12>, [mode]) => {ok, [{mode, binary}]}
getopts(Socket, Options) ->
    count(Socket, getopts),
    inet:getopts(Socket, Options).

%% Reads statistics from the shared socket:
%%   getstat(#Port<0.12>, [recv_cnt]) => {ok, [{recv_cnt, 9}]}
getstat(Socket, Options) ->
    count(Socket, getstat),
    inet:getstat(Socket, Options).

%% Records which process should get the datagrams of the next new client;
%% the router keeps the socket itself:
%%   controlling_process(#Port<0.12>, <0.150.0>) => ok
controlling_process(Socket, Pid) ->
    count(Socket, controlling_process),
    ets:insert(?TABLE, {{Socket, listener, erlang:unique_integer([monotonic])}, Pid}),
    ok.

%% The socket is shared, so it is never closed here:
%%   close(#Port<0.12>) => ok
close(Socket) ->
    count(Socket, close),
    ok.

%% Returns the shared socket's port:
%%   port(#Port<0.12>) => {ok, 50123}
port(Socket) ->
    count(Socket, port),
    inet:port(Socket).

%% Returns the shared socket's address:
%%   sockname(#Port<0.12>) => {ok, {{0,0,0,0}, 50123}}
sockname(Socket) ->
    count(Socket, sockname),
    inet:sockname(Socket).

%% A shared UDP socket has no peer:
%%   peername(#Port<0.12>) => {error, enotconn}
peername(Socket) ->
    count(Socket, peername),
    inet:peername(Socket).

%%--------------------------------------------------------------------
%% Internal functions
%%--------------------------------------------------------------------

%% Checks every 20 ms, up to Tries times, whether a listener asked for
%% active mode:
%%   wait_armed(#Port<0.12>, 100) => ok
wait_armed(_Socket, 0) ->
    timeout;
wait_armed(Socket, Tries) ->
    case {calls(Socket, setopts), inet:getopts(Socket, [active])} of
        {0, {ok, [{active, false}]}} ->
            timer:sleep(20),
            wait_armed(Socket, Tries - 1);
        _ ->
            ok
    end.

%% Waits for start_routing/2, then routes datagrams:
%%   router_init(#Port<0.12>) => (loops until stop)
router_init(Socket) ->
    receive
        go -> router(Socket, #{});
        stop -> gen_udp:close(Socket)
    end.

%% Reads the socket and forwards each datagram, as ssl's own demultiplexer
%% would, to the listener the client was given; a new client gets the
%% oldest listener without one. The socket is read with recv/3 while it is
%% passive; if ssl switched it to active mode, datagrams arrive as messages
%% instead and are forwarded the same way:
%%   router(#Port<0.12>, #{{{127,0,0,1}, 50123} => <0.150.0>}) => (loops)
router(Socket, Clients) ->
    case inet:getopts(Socket, [active]) of
        {ok, [{active, false}]} ->
            receive
                stop -> gen_udp:close(Socket)
            after 0 ->
                    case gen_udp:recv(Socket, 0, 20) of
                        {ok, {IP, Port, Data}} ->
                            router(Socket, route(Socket, IP, Port, Data, Clients));
                        {error, _} ->
                            router(Socket, Clients)
                    end
            end;
        _ ->
            receive
                stop ->
                    gen_udp:close(Socket);
                {udp, Socket, IP, Port, Data} ->
                    router(Socket, route(Socket, IP, Port, Data, Clients));
                {udp_passive, Socket} ->
                    ok = inet:setopts(Socket, [{active, 100}]),
                    router(Socket, Clients)
            after 20 ->
                    router(Socket, Clients)
            end
    end.

%% Forwards one datagram and returns the updated client map:
%%   route(S, {127,0,0,1}, 50123, <<22>>, #{}) => #{{{127,0,0,1}, 50123} => <0.150.0>}
route(Socket, IP, Port, Data, Clients) ->
    Client = {IP, Port},
    case maps:find(Client, Clients) of
        {ok, Listener} ->
            Listener ! {udp, Socket, IP, Port, Data},
            Clients;
        error ->
            case free_listeners(Socket, maps:values(Clients)) of
                [Listener | _] ->
                    Listener ! {udp, Socket, IP, Port, Data},
                    Clients#{Client => Listener};
                [] ->
                    %% No listener yet: drop it, the client resends
                    Clients
            end
    end.

%% Lists the listeners handed the socket that have no client yet, oldest first:
%%   free_listeners(S, [<0.150.0>]) => [<0.160.0>]
free_listeners(Socket, Taken) ->
    Listeners = ets:select(?TABLE, [{{{Socket, listener, '$1'}, '$2'}, [], [{{'$1', '$2'}}]}]),
    [Pid || {_, Pid} <- lists:sort(Listeners), not lists:member(Pid, Taken)].

%% Adds one to a callback's count for the socket, or records the call
%% as a bad one if the handle is not a socket:
%%   count(#Port<0.12>, send) => 8
%%   count({{{127,0,0,1}, 50123}, #Port<0.12>}, close) => true
count(Socket, Function) when is_port(Socket) ->
    ets:update_counter(?TABLE, {Socket, Function}, 1, {{Socket, Function}, 0});
count(Handle, Function) ->
    ets:insert(?TABLE, {{bad_handle, Function, erlang:unique_integer([monotonic])}, Handle}).

%% Creates the public table that keeps the counts, owned by a process
%% that outlives the test case, unless it exists already:
%%   ensure_table() => ok
ensure_table() ->
    case ets:whereis(?TABLE) of
        undefined ->
            Self = self(),
            spawn(fun() ->
                          try ets:new(?TABLE, [named_table, public, set]) of
                              _ -> Self ! {?MODULE, ready}, receive never -> ok end
                          catch error:badarg ->
                                  Self ! {?MODULE, ready}
                          end
                  end),
            receive {?MODULE, ready} -> ok end;
        _ ->
            ok
    end.
