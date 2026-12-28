%%
%% %CopyrightBegin%
%%
%% SPDX-License-Identifier: Apache-2.0
%%
%% Copyright Ericsson AB 2019-2026. All Rights Reserved.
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
-module(dtls_api_SUITE).

%% Callback functions
-export([all/0,
         groups/0,
         init_per_suite/1,
         end_per_suite/1,
         init_per_group/2,
         end_per_group/2,
         init_per_testcase/2,
         end_per_testcase/2]).

%% Testcases
-export([
         replay_window/0,
         replay_window/1,
         dtls_listen_owner_dies/0,
         dtls_listen_owner_dies/1,
         dtls_listen_close/0,
         dtls_listen_close/1,
         dtls_listen_reopen/0,
         dtls_listen_reopen/1,
         dtls_listen_both_family/0,
         dtls_listen_both_family/1,
         dtls_listen_two_sockets_1/0,
         dtls_listen_two_sockets_1/1,
         dtls_listen_two_sockets_2/0,
         dtls_listen_two_sockets_2/1,
         dtls_listen_two_sockets_3/0,
         dtls_listen_two_sockets_3/1,
         dtls_listen_two_sockets_4/0,
         dtls_listen_two_sockets_4/1,
         dtls_listen_two_sockets_5/0,
         dtls_listen_two_sockets_5/1,
         dtls_listen_two_sockets_6/0,
         dtls_listen_two_sockets_6/1,
         client_restarts/0,
         client_restarts/1,
         client_restarts_multiple_acceptors/1,
         sockname/0,
         sockname/1,
         lost_hello_verify_request/0,
         lost_hello_verify_request/1,
         server_cb_info_connection/0,
         server_cb_info_connection/1,
         server_cb_info_active/0,
         server_cb_info_active/1,
         server_cb_info_shared_socket/0,
         server_cb_info_shared_socket/1
        ]).

-include("ssl_test_lib.hrl").
-include_lib("ssl/src/ssl_internal.hrl").
-include_lib("ssl/src/ssl_api.hrl").

%%--------------------------------------------------------------------
%% Common Test interface functions -----------------------------------
%%--------------------------------------------------------------------
all() ->
    [
     replay_window,
     {group, 'dtlsv1.2'},
     {group, 'dtlsv1'}
    ].

groups() ->
    [
     {'dtlsv1.2', [],  api_tests()},
     {'dtlsv1', [],  api_tests()}
    ].

api_tests() ->
    [
     dtls_listen_owner_dies,
     dtls_listen_close,
     dtls_listen_reopen,
     dtls_listen_both_family,
     dtls_listen_two_sockets_1,
     dtls_listen_two_sockets_2,
     dtls_listen_two_sockets_3,
     dtls_listen_two_sockets_4,
     dtls_listen_two_sockets_5,
     dtls_listen_two_sockets_6,
     client_restarts,
     client_restarts_multiple_acceptors,
     sockname,
     lost_hello_verify_request,
     server_cb_info_connection,
     server_cb_info_active,
     server_cb_info_shared_socket
    ].

init_per_suite(Config0) ->
    catch application:stop(crypto),
    try application:start(crypto) of
	ok ->
	    ssl_test_lib:clean_start(),
	    ssl_test_lib:make_rsa_cert(Config0)
    catch _:_ ->
	    {skip, "Crypto did not start"}
    end.

end_per_suite(_Config) ->
    ssl:stop(),
    application:unload(ssl),
    application:stop(crypto).


init_per_group(GroupName, Config) ->
    ssl_test_lib:init_per_group(GroupName, Config).

end_per_group(GroupName, Config) ->
    ssl_test_lib:end_per_group(GroupName, Config).

init_per_testcase(Testcase, Config)
  when Testcase =:= dtls_listen_two_sockets_1 orelse
       Testcase =:= dtls_listen_two_sockets_5 orelse
       Testcase =:= dtls_listen_two_sockets_6 ->
    case ssl:listen(0, [{protocol, dtls}, {ip, {127,0,0,2}}]) of
        {ok, S} ->
            test_listen_on_all_interfaces(S, Config),
            ssl:close(S),
            ssl_test_lib:ct_log_supported_protocol_versions(Config),
            ct:timetrap({seconds, 10}),
            maybe_skip_tc_on_windows(Testcase, Config);
        {error, _} ->
            {skip, "127.0.0.x address not available"}
    end;
init_per_testcase(_TestCase, Config) ->
    ssl_test_lib:ct_log_supported_protocol_versions(Config),
    ct:timetrap({seconds, 10}),
    Config.

end_per_testcase(_TestCase, Config) ->     
    Config.

%%--------------------------------------------------------------------
%% Test Cases --------------------------------------------------------
%%--------------------------------------------------------------------

dtls_listen_owner_dies() ->
    [{doc, "Test that you can start new DTLS 'listener' if old owner dies"}].

dtls_listen_owner_dies(Config) when is_list(Config) ->    
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {_, ServerNode, Hostname} = ssl_test_lib:run_where(Config),

    Port = ssl_test_lib:inet_port(ServerNode),
    {Pid, Ref} = spawn_monitor(fun() -> {ok, _} =
                                            ssl:listen(Port, [{protocol, dtls} | ServerOpts]),
                                        [_] = listener_and_ports(),
                                        {error, _} = ssl:listen(Port, [{protocol, dtls} | ServerOpts])
                               end),
    receive
        {'DOWN', Ref, _, Pid, _} ->
            ok
    end,
    [] = listener_and_ports(),   %% Verify that ports are cleaned up after listener owner dies
    {ok, LSocket} = ssl:listen(Port, [{protocol, dtls} | ServerOpts]),
    [_] = listener_and_ports(),
    spawn(fun() ->
                  {ok, ASocket} = ssl:transport_accept(LSocket),
                  {ok, Socket} = ssl:handshake(ASocket),
                  receive
                      {ssl, Socket, "from client"} ->
                          ssl:send(Socket, "from server"),
                          ssl:close(Socket)
                  after 2000 ->
                          ct:log("GOT WRONG MSG ~p~n", [flush()]),
                          ct:log("Expected ~p~n", [ {ssl, Socket, "from client"}]),
                          ct:fail(wrong_msg)
                  end
          end),
    {ok, Client} = ssl:connect(Hostname, Port, ClientOpts),

    ssl:send(Client, "from client"),
    receive
        {ssl, Client, "from server"} ->
            ssl:close(Client)
    after 5000 ->
            ct:log("GOT WRONG MSG ~p~n", [flush()]),
            ct:fail(wrong_msg)
    end.

dtls_listen_close() ->
    [{doc, "Test that you close a DTLS 'listener' socket"}].

dtls_listen_close(Config) when is_list(Config) ->
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {_, ServerNode, _Hostname} = ssl_test_lib:run_where(Config),

    Port = ssl_test_lib:inet_port(ServerNode),
    {ok, ListenSocket} = ssl:listen(Port, [{protocol, dtls} | ServerOpts]),
    [_] = listener_and_ports(),
    ok = ssl:close(ListenSocket),
    [] = listener_and_ports(),
    {ok, ListenSocket2} = ssl:listen(Port, [{protocol, dtls} | ServerOpts]),
    [_] = listener_and_ports(),
    ok = ssl:close(ListenSocket2, 500),
    [] = listener_and_ports(),
    ok.

dtls_listen_reopen() ->
    [{doc, "Test that you close a DTLS 'listner' socket and open a new one for the same port"}].

dtls_listen_reopen(Config) when is_list(Config) -> 
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_verify_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {_, ServerNode, Hostname} = ssl_test_lib:run_where(Config),

    Port = ssl_test_lib:inet_port(ServerNode),
    {ok, LSocket0} = ssl:listen(Port, [{protocol, dtls} | ServerOpts]),
     spawn(fun() ->
                  {ok, ASocket} = ssl:transport_accept(LSocket0),
                   {ok, Socket} = ssl:handshake(ASocket),
                   receive
                       {ssl, Socket, "from client"} ->
                           ssl:send(Socket, "from server 1"),
                           ssl:close(Socket)
                   end
           end),
    {ok, Client1} = ssl:connect(Hostname, Port, ClientOpts),
    ok = ssl:close(LSocket0),
    {ok, LSocket1} = ssl:listen(Port, [{protocol, dtls} | ServerOpts]),
    spawn(fun() ->
                  {ok, ASocket} = ssl:transport_accept(LSocket1),
                  {ok, Socket} = ssl:handshake(ASocket),
                  receive
                      {ssl, Socket, "from client"} ->
                          ssl:send(Socket, "from server 2"),
                          ssl:close(Socket)
                   end
          end),
    {ok, Client2} = ssl:connect(Hostname, Port, [{protocol, dtls} | ClientOpts]),
    ssl:send(Client2, "from client"),
    ssl:send(Client1, "from client"),
    receive
        {ssl, Client1, "from server 1"} ->
            ssl:close(Client1)
    end,
    receive
        {ssl, Client2, "from server 2"} ->
            ssl:close(Client2)
    end.

dtls_listen_both_family() ->
    [].
%%    [{require, ipv6_hosts}].
dtls_listen_both_family(Config) ->
    {ok, Hostname0} = inet:gethostname(),

    TestIPV6 = case ct:get_config(ipv6_hosts) of
                  Hosts when is_list(Hosts) ->
                      lists:member(list_to_atom(Hostname0), Hosts);
                  undefined ->
                      ct:log("Local tests (ipv6 probably works)", []),
                      true
              end,
    case TestIPV6 of
        true ->
            {_, ServerNode, _Hostname} = ssl_test_lib:run_where(Config),
            Port = ssl_test_lib:inet_port(ServerNode),
            {ok, ListenSocket} = ssl:listen(Port, [{protocol, dtls}]),
            [_] = listener_and_ports(),

            {ok, ListenSocketIpV6} = ssl:listen(Port, [{protocol, dtls}, inet6, {ipv6_v6only,true}]),
            [_,_] = listener_and_ports(),

            ok = ssl:close(ListenSocket),
            ok = ssl:close(ListenSocketIpV6);
        false ->
            {skip, "Host does not support IPv6"}
    end.

dtls_listen_two_sockets_1() ->
    [{doc, "Test with two DTLS dockets: 127.0.0.2:Port, 127.0.0.3:Port"}].
dtls_listen_two_sockets_1(_Config) when is_list(_Config) ->
    {ok, S1} = ssl:listen(0, [{protocol, dtls}, {ip, {127,0,0,2}}]),
    {ok, {_, Port}} = ssl:sockname(S1),
    {ok, S2} = ssl:listen(Port, [{protocol, dtls}, {ip, {127,0,0,3}}]),
    ssl:close(S1),
    ssl:close(S2),
    ok.

dtls_listen_two_sockets_2() ->
    [{doc, "Test with two DTLS dockets: <all_interfaces>:Port, <all_interfaces>:Port"}].
dtls_listen_two_sockets_2(_Config) when is_list(_Config) ->
    {ok, S1} = ssl:listen(0, [{protocol, dtls}]),
    {ok, {_, Port}} = ssl:sockname(S1),
    {error, already_listening} =
        ssl:listen(Port, [{protocol, dtls}]),
    ssl:close(S1),
    ok.

dtls_listen_two_sockets_3() ->
    [{doc, "Test with two DTLS dockets: <all_interfaces>:Port, <all_interfaces>:Port"}].
dtls_listen_two_sockets_3(_Config) when is_list(_Config) ->
    {ok, S1} = ssl:listen(0, [{protocol, dtls}]),
    {ok, {_, Port}} = ssl:sockname(S1),
    {error, already_listening} =
        ssl:listen(Port, [{protocol, dtls}]),
    ssl:close(S1),
    {ok, S2} = ssl:listen(Port, [{protocol, dtls}]),
    ssl:close(S2),
    ok.

dtls_listen_two_sockets_4() ->
  [{doc, "Test with two DTLS dockets: process1 - <all_interfaces>:Port, process2 - <all_interfaces>:Port"}].
dtls_listen_two_sockets_4(_Config) when is_list(_Config) ->
    Test = self(),
    Pid = spawn(fun() ->
                  {ok, S1} = ssl:listen(0, [{protocol, dtls}]),
                  {ok, {_, Port0}} = ssl:sockname(S1),
                  Test ! {self(), Port0}
                end),
    Port =
        receive
            {Pid, Port1} ->
                Port1
        end,
    {ok, S2} =
        ssl:listen(Port, [{protocol, dtls}]),
    ssl:close(S2),
    ok.

dtls_listen_two_sockets_5() ->
    [{doc, "Test with two DTLS dockets: <all_interfaces>:Port, 127.0.0.3:Port"}].
dtls_listen_two_sockets_5(_Config) when is_list(_Config) ->
    {ok, S1} = ssl:listen(0, [{protocol, dtls}]),
    {ok, {_, Port}} = ssl:sockname(S1),
    {error, already_listening} =
        ssl:listen(Port, [{protocol, dtls}, {ip, {127,0,0,3}}]),
    ssl:close(S1),
    {ok, S2} =
        ssl:listen(Port, [{protocol, dtls}, {ip, {127,0,0,3}}]),
    {error, already_listening} =
        ssl:listen(Port, [{protocol, dtls}]),
    ssl:close(S2),
    ok.

dtls_listen_two_sockets_6() ->
    [{doc, "Test with two DTLS dockets: 127.0.0.3:Port, 0.0.0.0:Port"}].
dtls_listen_two_sockets_6(_Config) when is_list(_Config) ->
    {ok, S1} = ssl:listen(0, [{protocol, dtls}, {ip, {127,0,0,3}}]),
    {ok, {_, Port}} = ssl:sockname(S1),
    {error, already_listening} =
        ssl:listen(Port, [{protocol, dtls}, {ip, {0,0,0,0}}]),
    ssl:close(S1),
    ok.

listener_and_ports() ->
    timer:sleep(200), %% Allow some time to start och delete dead children
    Pids = [Pid || {_, Pid, _, _} <- supervisor:which_children(dtls_listener_sup)],
    PidPorts = [{element(2, erlang:port_info(P, connected)), P}
                || P <- erlang:ports(), {name, "udp_inet"} == erlang:port_info(P, name)],
    PidWithoutPort = [Pid || Pid <- Pids, not lists:keymember(Pid, 1, PidPorts)],
    PidPorts ++ PidWithoutPort.

replay_window() ->
    [{doc, "Whitebox test of replay window"}].
replay_window(_Config) ->
    W0 = dtls_record:init_replay_window(),
    Size = 58,
    true = replay_window(0, 0, Size-1, [], W0),
    ok.

replay_window(N, Top, Sz, Used, W0) when N < 99000 ->
    Bottom = max(0, Top - Sz),
    Seq = max(0, Bottom + rand:uniform(Top-Bottom+10)-5),
    IsReplay = (Seq < Bottom) orelse lists:member(Seq, Used),
    case dtls_record:is_replay(Seq,W0) of
        true when IsReplay ->
            replay_window(N+1, Top, Sz, Used, W0);
        false when (not IsReplay) ->
            #{replay_window:=W1} = dtls_record:update_replay_window(Seq, #{replay_window=>W0}),
            NewTop = if Seq > Top -> Seq;
                        true -> Top
                     end,
            NewBottom = max(0, (NewTop - Sz)),
            NewUsed = lists:dropwhile(fun(S) -> S < NewBottom end,
                                      lists:sort([Seq|Used])),
            replay_window(N+1, NewTop, Sz, NewUsed, W1);
        Replay ->
            io:format("Try: ~p Top: ~w Sz: ~p Used:~p State: ~w~n", [N, Top, Sz, length(Used), W0]),
            io:format("Seq: ~w Replay: ~p (~p)~n ~w~n ~w~n",
                      [Seq, Replay, IsReplay, Used, bits_to_list(W0)]),
            {fail, Replay, Seq, W0}
    end;
replay_window(N, Top, Sz, Used, W0) ->
    io:format("Try: ~p Top: ~w Sz: ~p Used:~p State: ~w~n", [N, Top, Sz, length(Used), W0]),
    io:format("Match ~w ~n", [bits_to_list(W0) =:= Used]),
    bits_to_list(W0) =:= Used.

bits_to_list(#{mask := Bits, bottom:= Bottom}) ->
    bits_to_list(Bits, Bottom, []).

bits_to_list(0, _, Is) ->
    lists:reverse(Is);
bits_to_list(Bits, I, Acc) ->
    case Bits band 1 of
        1 -> bits_to_list(Bits bsr 1, I+1, [I|Acc]);
        0 -> bits_to_list(Bits bsr 1, I+1, Acc)
    end.

client_restarts() ->
    [{doc, "Test re-connection "}].

client_restarts(Config) ->
    ClientOpts0 = ssl_test_lib:ssl_options(client_rsa_verify_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_verify_opts, Config),
    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),

    ClientOpts = [{verify, verify_none},{reuse_sessions, save} | ClientOpts0],
    Server =
	ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
				   {from, self()},
                                   {mfa, {ssl_test_lib, no_result, []}},
				   {options, [{verify, verify_none}|ServerOpts]}]),
    Port = ssl_test_lib:inet_port(Server),
    Client0 = ssl_test_lib:start_client([{node, ClientNode},
                                         {port, Port}, {host, Hostname},
                                         {mfa, {ssl_test_lib, no_result, []}},
                                         {from, self()},
                                         {options, ClientOpts}]),

    Msg1 = "from client 0",
    Msg2 = "from server to client 0",
    ssl_test_lib:send(Client0, Msg1),
    ssl_test_lib:send(Server, Msg2),

    Server ! {active_receive, Msg1},
    Client0 ! {active_receive, Msg2},

    Msgs = lists:sort([{Server, Msg1}, {Client0, Msg2}]),
    Msgs = lists:sort(flush()),

    ReConnect =  %% Whitebox re-connect test
        fun(#sslsocket{connection_cb = dtls_gen_connection,
                       connection_handler = Pid} = Socket, ssl) ->
                ?CT_LOG("Client Socket: ~p ~n", [Socket]),
                {ok, IntSocket} = gen_statem:call(Pid, {downgrade, self()}),
                {{Address,CPort},UDPSocket}=IntSocket,
                ?CT_LOG("Info: ~p~n", [inet:info(UDPSocket)]),

                {ok, #config{transport_info = CbInfo,
                             ssl = SslOpts0}} =
                    ssl_config:handle_options(ClientOpts, client, Address),
                SslOpts = {SslOpts0, [], undefined},

                ct:sleep(250),
                ?CT_LOG("Client second connect: ~p ~p~n", [Socket, CbInfo]),
                {ok, NewSocket} = dtls_gen_connection:start_fsm(client, Address, CPort, IntSocket,
                                                                SslOpts, self(), CbInfo, infinity),
                {replace, NewSocket}
        end,

    Client0 ! {apply, self(), ReConnect},
    receive
        {apply_res, {replace, Res}} ->
            ?CT_LOG("Apply res: ~p~n", [Res]),
            ok;
        ErrMsg ->
            ?CT_LOG("Unhandled: ~p~n", [ErrMsg]),
            ct:fail({wrong_msg, ErrMsg})
    end,

    ssl_test_lib:send(Client0, Msg1 = "from client 0"),
    ssl_test_lib:send(Server, Msg2 = "from server to client 0"),

    Server ! {active_receive, Msg1},
    Client0 ! {active_receive, Msg2},

    Msgs = lists:sort(flush()),

    ssl_test_lib:close(Server),
    ssl_test_lib:close(Client0),
    ok.


flush() ->
    receive Msg -> [Msg|flush()]
    after 500 -> []
    end.

client_restarts_multiple_acceptors(Config) ->
    %% Can also be tested with openssl by connecting a client and hit
    %% Ctrl+C to kill openssl process, so that the connection is not
    %% closed.
    %% Then do a new openssl connect with the same client port.

    ClientOpts0 = ssl_test_lib:ssl_options(client_rsa_verify_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_verify_opts, Config),
    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),

    ClientOpts = [{verify, verify_none},{reuse_sessions, save} | ClientOpts0],
    Server =
	ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
				   {from, self()},
                                   {mfa, {ssl_test_lib, no_result, []}},
                                   {accepters, 2},
				   {options, [{verify, verify_none}|ServerOpts]}]),
    Port = ssl_test_lib:inet_port(Server),
    Client0 = ssl_test_lib:start_client([{node, ClientNode},
                                         {port, Port}, {host, Hostname},
                                         {mfa, {ssl_test_lib, no_result, []}},
                                         {from, self()},
                                         {options, ClientOpts}]),

    Server2 = receive {accepter, 2, Server2Pid} -> Server2Pid
              after 5000 -> ct:fail(msg_timeout)
              end,

    Msg1 = "from client 0",
    Msg2 = "from server to client 0",
    ssl_test_lib:send(Client0, Msg1),
    ssl_test_lib:send(Server, Msg2),

    Server ! {active_receive, Msg1},
    Client0 ! {active_receive, Msg2},

    Msgs = lists:sort([{Server, Msg1}, {Client0, Msg2}]),
    Msgs = lists:sort(flush()),

    ReConnect =  %% Whitebox re-connect test
        fun(#sslsocket{connection_cb = dtls_gen_connection,
                       connection_handler = Pid} = Socket, ssl) ->
                ?CT_LOG("Client Socket: ~p ~n", [Socket]),
                {ok, IntSocket} = gen_statem:call(Pid, {downgrade, self()}),
                {{Address,CPort},UDPSocket}=IntSocket,
                ?CT_LOG("Info: ~p~n", [inet:info(UDPSocket)]),
                {ok, #config{transport_info = CbInfo,
                             ssl = SslOpts0}} =
                    ssl_config:handle_options(ClientOpts, client, Address),
                SslOpts = {SslOpts0, [], undefined},
                ct:sleep(250),
                ?CT_LOG("Client second connect: ~p ~p~n", [Socket, CbInfo]),
                {ok, NewSocket} = dtls_gen_connection:start_fsm(client, Address, CPort, IntSocket,
                                                                SslOpts, self(), CbInfo, infinity),
                {replace, NewSocket}
        end,
 
    Client0 ! {apply, self(), ReConnect},
    receive
        {apply_res, {replace, Res}} ->
            ?CT_LOG("Apply res: ~p~n", [Res]),
            ok;
        ErrMsg ->
            ?CT_LOG("Unhandled: ~p~n", [ErrMsg]),
            ct:fail({wrong_msg, ErrMsg})
    end,

    Msg3 = "from client 2",
    Msg4 = "from server 2 to client 2",
    ok = ssl_test_lib:send(Client0, Msg3),
    ok = ssl_test_lib:send(Server2, Msg4),
    {error, closed} = ssl_test_lib:send(Server,  "Should be closed"),

    Msgs2 = lists:sort([{Server2, Msg3}, {Client0, Msg4}]),

    Server2 ! {active_receive, Msg3},
    Client0 ! {active_receive, Msg4},

    Msgs2 = lists:sort(flush()),

    ssl_test_lib:close(Server),
    ssl_test_lib:close(Server2),
    ssl_test_lib:close(Client0),
    ok.

sockname() ->
    [{doc,"Test API function sockname/1"}].
sockname(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    Server = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
					{from, self()},
			   {mfa, {ssl, sockname, []}},
			   {options, ServerOpts}]),
    Port = ssl_test_lib:inet_port(Server),
    Client = ssl_test_lib:start_client([{node, ClientNode}, {port, Port},
					{host, Hostname},
                                        {from, self()},
                                        {mfa, {ssl, sockname, []}},
                                        {options, [{port, 0} | ClientOpts]}]),

    ClientPort = ssl_test_lib:inet_port(Client),

    NoBind = {0,0,0,0}, %% Normal UDP socket will not have an IP-address bound to it

    ServerMsg = {ok, {NoBind, Port}},
    ClientMsg = {ok, {NoBind, ClientPort}},

    ?CT_LOG("Client ~p  Server ~p ~n", [Client, Server]),

    ssl_test_lib:check_result(Server, ServerMsg, Client, ClientMsg),

    ssl_test_lib:close(Server),
    ssl_test_lib:close(Client).

lost_hello_verify_request() ->
    [{doc,"The server starts no retransmission timer after HelloVerifyRequest "
      "(RFC 6347 4.2.1). If it is lost, the server must resend it when the client "
      "retransmits its first ClientHello, or the handshake hangs."}].
lost_hello_verify_request(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {ok, Listen} = ssl:listen(0, [{protocol, dtls} | ServerOpts]),
    {ok, {_, ServerPort}} = ssl:sockname(Listen),
    Self = self(),
    spawn_link(fun() ->
                       {ok, ASocket} = ssl:transport_accept(Listen, 8000),
                       Self ! {server, ssl:handshake(ASocket, 8000)}
               end),
    %% UDP proxy that drops the first datagram from the server,
    %% that is the HelloVerifyRequest.
    {ok, ProxySocket} = gen_udp:open(0, [binary, {active, true}, {ip, loopback}]),
    {ok, ProxyPort} = inet:port(ProxySocket),
    Proxy = spawn_link(fun() -> udp_proxy(ProxySocket, ServerPort, undefined, 1) end),
    ok = gen_udp:controlling_process(ProxySocket, Proxy),
    %% The client retransmits its ClientHello after about one second
    {ok, Client} = ssl:connect({127,0,0,1}, ProxyPort,
                               [{verify, verify_none} | ClientOpts], 8000),
    receive
        {server, {ok, Server}} ->
            ssl:close(Server)
    after 8000 ->
            ct:fail(server_handshake_hangs)
    end,
    ssl:close(Client),
    unlink(Proxy),
    exit(Proxy, kill),
    ssl:close(Listen).


server_cb_info_connection() ->
    [{doc, "A server connection uses the listener's cb_info: its datagrams go "
      "out through the callback module, peername and sockname work, and "
      "closing it leaves the listener's socket open"}].

server_cb_info_connection(Config) when is_list(Config) ->
    {ok, Shared, Router} = dtls_test_shared_udp:start(),
    {ok, Port} = inet:port(Shared),
    {ok, Listen} = ssl:listen(0, shared_listen_opts(Shared, Config)),
    Server = shared_echo_server(Listen),
    ok = dtls_test_shared_udp:start_routing(Shared, Router),
    Client = shared_echo_client(Port, Config),
    {ok, {_, ClientPort}} = ssl:sockname(Client),
    receive
        {Server, echoed, PeerName, SockName} ->
            {ok, {_, ClientPort}} = PeerName,
            {ok, {_, Port}} = SockName
    after 5000 ->
            ct:fail(no_echo)
    end,
    case dtls_test_shared_udp:calls(Shared, send) of
        0 -> ct:fail("Server datagrams did not go through the cb_info module");
        _ -> ok
    end,
    shared_close_server(Server),
    0 = dtls_test_shared_udp:calls(Shared, close),
    ssl:close(Client),
    ssl:close(Listen),
    [] = dtls_test_shared_udp:bad_calls(),
    dtls_test_shared_udp:stop(Router).

server_cb_info_active() ->
    [{doc, "A listener sets the active mode of its socket through the cb_info "
      "module, so a socket read by someone else stays passive"}].

server_cb_info_active(Config) when is_list(Config) ->
    {ok, Shared, Router} = dtls_test_shared_udp:start(),
    {ok, Port} = inet:port(Shared),
    {ok, Listen} = ssl:listen(0, shared_listen_opts(Shared, Config)),
    Server = shared_echo_server(Listen),
    ok = dtls_test_shared_udp:wait_armed(Shared),
    case inet:getopts(Shared, [active]) of
        {ok, [{active, false}]} -> ok;
        {ok, Active} -> ct:fail({"Listener changed the socket's active mode", Active})
    end,
    case dtls_test_shared_udp:calls(Shared, setopts) of
        0 -> ct:fail("Active mode did not go through the cb_info module");
        _ -> ok
    end,
    ok = dtls_test_shared_udp:start_routing(Shared, Router),
    Client = shared_echo_client(Port, Config),
    {ok, [{active, false}]} = inet:getopts(Shared, [active]),
    shared_close_server(Server),
    ssl:close(Client),
    ssl:close(Listen),
    [] = dtls_test_shared_udp:bad_calls(),
    dtls_test_shared_udp:stop(Router).

server_cb_info_shared_socket() ->
    [{doc, "Several listeners with a cb_info module and port 0 share one "
      "socket: each serves the client routed to it"}].

server_cb_info_shared_socket(Config) when is_list(Config) ->
    {ok, Shared, Router} = dtls_test_shared_udp:start(),
    {ok, Port} = inet:port(Shared),
    {ok, Listen1} = ssl:listen(0, shared_listen_opts(Shared, Config)),
    {ok, Listen2} = ssl:listen(0, shared_listen_opts(Shared, Config)),
    Server1 = shared_echo_server(Listen1),
    Server2 = shared_echo_server(Listen2),
    ok = dtls_test_shared_udp:start_routing(Shared, Router),
    Client1 = shared_echo_client(Port, Config),
    Client2 = shared_echo_client(Port, Config),
    {ok, {_, ClientPort1}} = ssl:sockname(Client1),
    {ok, {_, ClientPort2}} = ssl:sockname(Client2),
    receive {Server1, echoed, {ok, {_, ClientPort1}}, _} -> ok
    after 5000 -> ct:fail(no_echo_from_server1)
    end,
    receive {Server2, echoed, {ok, {_, ClientPort2}}, _} -> ok
    after 5000 -> ct:fail(no_echo_from_server2)
    end,
    shared_close_server(Server1),
    shared_close_server(Server2),
    ssl:close(Client1),
    ssl:close(Client2),
    ssl:close(Listen1),
    ssl:close(Listen2),
    [] = dtls_test_shared_udp:bad_calls(),
    dtls_test_shared_udp:stop(Router).


%%--------------------------------------------------------------------
%% Internal functions ------------------------------------------------
%%--------------------------------------------------------------------

%% Listen options for a listener on a socket shared through
%% dtls_test_shared_udp:
%%   shared_listen_opts(#Port<0.12>, Config) => [{protocol, dtls}, {cb_info, ...} | ...]
shared_listen_opts(Shared, Config) ->
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    [{protocol, dtls},
     {cb_info, {dtls_test_shared_udp, udp, udp_closed, udp_error, udp_passive}},
     {shared_socket, Shared} | ServerOpts].

%% Starts a process that accepts one connection on Listen, echoes the
%% first message, reads a socket option and a statistic, reports the
%% connection's peername and sockname, and closes the connection when
%% told to:
%%   shared_echo_server(Listen) => <0.180.0>
shared_echo_server(Listen) ->
    Parent = self(),
    spawn_link(
      fun() ->
              {ok, Accepted} = ssl:transport_accept(Listen),
              {ok, Socket} = ssl:handshake(Accepted),
              receive
                  {ssl, Socket, Data} ->
                      ok = ssl:send(Socket, Data),
                      {ok, [{recbuf, _}]} = ssl:getopts(Socket, [recbuf]),
                      {ok, [{recv_cnt, _}]} = ssl:getstat(Socket, [recv_cnt]),
                      Parent ! {self(), echoed, ssl:peername(Socket), ssl:sockname(Socket)}
              end,
              receive
                  close ->
                      ok = ssl:close(Socket),
                      Parent ! {self(), closed}
              end
      end).

%% Tells a shared_echo_server process to close its connection, and waits:
%%   shared_close_server(<0.180.0>) => ok
shared_close_server(Server) ->
    Server ! close,
    receive {Server, closed} -> ok
    after 5000 -> ct:fail(server_close_hangs)
    end.

%% Connects a normal DTLS client to Port and checks that a message is
%% echoed back:
%%   shared_echo_client(50123, Config) => #sslsocket{}
shared_echo_client(Port, Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    {_, _, Hostname} = ssl_test_lib:run_where(Config),
    {ok, Client} = ssl:connect(Hostname, Port, ClientOpts),
    ok = ssl:send(Client, "from client"),
    receive
        {ssl, Client, "from client"} -> Client
    after 5000 ->
            ct:fail(no_echo_to_client)
    end.

udp_proxy(Socket, ServerPort, Client, Drop) ->
    receive
        {udp, Socket, _, ServerPort, _Data} when Drop > 0 ->
            udp_proxy(Socket, ServerPort, Client, Drop - 1);
        {udp, Socket, _, ServerPort, Data} ->
            {IP, Port} = Client,
            ok = gen_udp:send(Socket, IP, Port, Data),
            udp_proxy(Socket, ServerPort, Client, Drop);
        {udp, Socket, IP, Port, Data} ->
            ok = gen_udp:send(Socket, {127,0,0,1}, ServerPort, Data),
            udp_proxy(Socket, ServerPort, {IP, Port}, Drop)
    end.

%% Helper function for init_per_testcase.
test_listen_on_all_interfaces(S0, Config) ->
    {ok, {_, Port}} = ssl:sockname(S0),
    case ssl:listen(Port, [{protocol, dtls}, {ip, {0,0,0,0}}]) of
        {ok, S1} ->
            ssl:close(S0),
            ssl:close(S1),
            {skip, "Testcase is not supported on this OS."};
        {error, _} ->
            Config
    end.

maybe_skip_tc_on_windows(Testcase, Config)
  when Testcase =:= dtls_listen_two_sockets_5 orelse
       Testcase =:= dtls_listen_two_sockets_6 ->
    case os:type() of
        {win32, _} ->
            {skip, "Testcase not supported in Windows"};
        _ ->
            Config
    end;
maybe_skip_tc_on_windows(_, Config) ->
    Config.
