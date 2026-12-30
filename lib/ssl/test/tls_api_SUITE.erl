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
-module(tls_api_SUITE).

-include("ssl_test_lib.hrl").
-include_lib("common_test/include/ct.hrl").
-include_lib("public_key/include/public_key.hrl").
-include_lib("ssl/src/ssl_record.hrl").
-include_lib("ssl/src/ssl_internal.hrl").
-include_lib("ssl/src/ssl_api.hrl").
-include_lib("ssl/src/ssl_connection.hrl").
-include_lib("ssl/src/ssl_alert.hrl").
-include_lib("ssl/src/ssl_cipher.hrl").
-include_lib("ssl/src/tls_handshake_1_3.hrl").

%% Common test
-export([all/0,
         groups/0,
         init_per_suite/1,
         init_per_group/2,
         init_per_testcase/2,
         end_per_testcase/2,
         end_per_suite/1,
         end_per_group/2
        ]).

%% Test cases
-export([tls_upgrade/0,
         tls_upgrade/1,
         tls_upgrade_local/0,
         tls_upgrade_local/1,
         tls_upgrade_new_opts/0,
         tls_upgrade_new_opts/1,
         tls_upgrade_new_opts_with_sni_fun/0,
         tls_upgrade_new_opts_with_sni_fun/1,
         tls_upgrade_with_timeout/0,
         tls_upgrade_with_timeout/1,
         tls_upgrade_with_client_timeout/0,
         tls_upgrade_with_client_timeout/1,
         tls_downgrade/0,
         tls_downgrade/1,
         tls_shutdown/0,
         tls_shutdown/1,
         tls_shutdown_write/0,
         tls_shutdown_write/1,
         tls_shutdown_both/0,
         tls_shutdown_both/1,
         tls_shutdown_error/0,
         tls_shutdown_error/1,
         tls_sup_shutdown/0,
         tls_sup_shutdown/1,
         tls_client_closes_socket/0,
         tls_client_closes_socket/1,
         tls_closed_in_active_once/0,
         tls_closed_in_active_once/1,
         tls_closed_in_passive_recv/0,
         tls_closed_in_passive_recv/1,
         tls_closed_in_passive_active_once/0,
         tls_closed_in_passive_active_once/1,
         tls_closed_in_passive_send/0,
         tls_closed_in_passive_send/1,
         recv_after_peer_close_notify/0,
         recv_after_peer_close_notify/1,
         recv_length_after_peer_close_notify/0,
         recv_length_after_peer_close_notify/1,
         tls_password_incorrect/0,
         tls_password_incorrect/1,
         tls_password_correct/0,
         tls_password_correct/1,
         tls_password_badarg/0,
         tls_password_badarg/1,
         tls_reset_in_active_once/0,
         tls_reset_in_active_once/1,
         tls_monitor_listener/0,
         tls_monitor_listener/1,
         tls_tcp_msg/0,
         tls_tcp_msg/1,
         tls_tcp_msg_big/0,
         tls_tcp_msg_big/1,
         tls_dont_crash_on_handshake_garbage/0,
         tls_dont_crash_on_handshake_garbage/1,
         tls_tcp_error_propagation_in_active_mode/0,
         tls_tcp_error_propagation_in_active_mode/1,
         tls_reject_warning_alert_in_initial_hs/0,
         tls_reject_warning_alert_in_initial_hs/1,
         tls_reject_fake_warning_alert_in_initial_hs/0,
         tls_reject_fake_warning_alert_in_initial_hs/1,
         tls_app_data_in_initial_hs_state/0,
         tls_app_data_in_initial_hs_state/1,
         tls_13_reject_change_cipher_spec_as_first_msg/0,
         tls_13_reject_change_cipher_spec_as_first_msg/1,
         tls_13_middlebox_reject_change_cipher_spec_as_first_msg/0,
         tls_13_middlebox_reject_change_cipher_spec_as_first_msg/1,
         peername/0,
         peername/1,
         sockname/0,
         sockname/1,
         tls_server_handshake_timeout/0,
         tls_server_handshake_timeout/1,
         transport_close/0,
         transport_close/1,
         transport_close_in_inital_hello/0,
         transport_close_in_inital_hello/1,
         emulated_options/0,
         emulated_options/1,
         accept_pool/0,
         accept_pool/1,
         reuseaddr/0,
         reuseaddr/1,
         signature_algs/0,
         signature_algs/1,
         tls_reject_unoffered_cipher_suite/0,
         tls_reject_unoffered_cipher_suite/1,
         tls_reject_unoffered_signature_algorithm/0,
         tls_reject_unoffered_signature_algorithm/1,
         tls_reject_unoffered_alpn/0,
         tls_reject_unoffered_alpn/1,
         tls13_reject_missing_key_share/0,
         tls13_reject_missing_key_share/1,
         tls13_reject_unoffered_key_share_group/0,
         tls13_reject_unoffered_key_share_group/1,
         tls_reject_non_null_compression/0,
         tls_reject_non_null_compression/1,
         tls_reject_unsolicited_alpn/0,
         tls_reject_unsolicited_alpn/1,
         tls13_reject_unsolicited_psk/0,
         tls13_reject_unsolicited_psk/1,
         tls13_reject_unsolicited_alpn/0,
         tls13_reject_unsolicited_alpn/1,
         tls13_reject_unadvertised_alpn/0,
         tls13_reject_unadvertised_alpn/1,
         tls_reject_non_null_compression/0,
         tls_reject_non_null_compression/1,
         tls_reject_unauthenticated_ecdhe_rsa/0,
         tls_reject_unauthenticated_ecdhe_rsa/1
        ]).

%% Apply export
-export([upgrade_result/1,
         upgrade_result_new_opts/1,
         tls_downgrade_result/2,
         peer_close_notify_server/2,
         tls_shutdown_result/2,
         tls_shutdown_write_result/2,
         tls_shutdown_both_result/2,
         tls_socket_options_result/5,
         receive_msg/1
        ]).

-define(SLEEP, 500).
-define(CORRECT_PASSWORD, "hello test").

%% Rogue-server tests: an anonymous suite a default client never offers, and an
%% ordinary suite pinned so the ALPN test can echo an *offered* suite.
-define(ROGUE_ANON_SUITE, ?TLS_DH_anon_WITH_AES_128_CBC_SHA).
%% TLS 1.3 constants for the unsolicited-pre_shared_key rogue-server test.
%% Only genuinely-new TLS-1.3 extension/group constants with no equivalent in
%% the included headers are declared here; handshake/content-type constants
%% reuse the header macros (?ENCRYPTED_EXTENSIONS, ?FINISHED, ?HANDSHAKE,
%% ?APPLICATION_DATA).
-define(TLS13_KEY_SHARE_EXT, 51).
-define(TLS13_PRE_SHARED_KEY_EXT, 41).
-define(TLS13_SUPPORTED_VERSIONS_EXT, 43).
-define(TLS13_GROUP_X25519, 16#001d).
-define(TLS13_GROUP_SECP256R1, 16#0017).
-define(TLS13_GROUP_X448, 16#001e).
-define(ALPN_TEST_SUITE_BIN, <<16#C0, 16#2F>>). %% TLS_ECDHE_RSA_WITH_AES_128_GCM_SHA256
-define(ALPN_TEST_SUITE_MAP, #{key_exchange => ecdhe_rsa, cipher => aes_128_gcm,
                               mac => aead, prf => sha256}).
-define(INCORRECT_PASSWORD, "hello").
-define(BADARG_PASSWORD, hello).

%%--------------------------------------------------------------------
%% Common Test interface functions -----------------------------------
%%--------------------------------------------------------------------

all() ->
    [
     {group, 'tlsv1.3'},
     {group, 'tlsv1.2'},
     {group, 'tlsv1.1'},
     {group, 'tlsv1'},
     {group, transport_socket},
     {group, rogue_server_tests},
     {group, rogue_server_tests_1_3}
    ].

groups() ->
    [
     {'tlsv1.3', [], [{group, api_tests},
                      tls_13_reject_change_cipher_spec_as_first_msg,
                      tls_13_middlebox_reject_change_cipher_spec_as_first_msg
                     ] ++ seq_test()},
     {'tlsv1.2', [], [{group, api_tests}] ++ seq_test()},
     {'tlsv1.1', [], [{group, api_tests}] ++ seq_test()},
     {'tlsv1', [],  [{group, api_tests}] ++ seq_test()},
     {transport_socket, [], [{group, api_tests}] ++ seq_test()},
     {api_tests, [parallel], api_tests()},
     {rogue_server_tests, [parallel], rogue_server_tests()},
     {rogue_server_tests_1_3, [parallel], rogue_server_tests_1_3()}
    ].

api_tests() ->
    [
     tls_upgrade,
     tls_upgrade_local,
     tls_upgrade_new_opts,
     tls_upgrade_new_opts_with_sni_fun,
     tls_upgrade_with_timeout,
     tls_upgrade_with_client_timeout,
     tls_downgrade,
     tls_shutdown,
     tls_shutdown_write,
     tls_shutdown_both,
     tls_shutdown_error,
     tls_sup_shutdown,
     tls_password_correct,
     tls_password_incorrect,
     tls_password_badarg,
     tls_client_closes_socket,
     tls_closed_in_active_once,
     tls_closed_in_passive_recv,
     tls_closed_in_passive_active_once,
     tls_closed_in_passive_send,
     recv_after_peer_close_notify,
     recv_length_after_peer_close_notify,
     tls_reset_in_active_once,
     tls_tcp_msg,
     tls_tcp_msg_big,
     tls_dont_crash_on_handshake_garbage,
     tls_tcp_error_propagation_in_active_mode,
     tls_reject_warning_alert_in_initial_hs,
     tls_reject_fake_warning_alert_in_initial_hs,
     tls_app_data_in_initial_hs_state,
     peername,
     sockname,
     tls_server_handshake_timeout,
     transport_close,
     emulated_options,
     accept_pool,
     reuseaddr,
     signature_algs
    ].

seq_test() ->
    [transport_close_in_inital_hello,tls_monitor_listener].

rogue_server_tests() ->
    [tls_reject_unoffered_cipher_suite,
     tls_reject_unoffered_signature_algorithm,
     tls_reject_unoffered_alpn,
     tls_reject_non_null_compression,
     tls_reject_unauthenticated_ecdhe_rsa].

%% Rogue server tests that need TLS-1.3, the group is set up and skipped
%% in the same way as the 'tlsv1.3' group, see init_per_group/2.
rogue_server_tests_1_3() ->
    [tls13_reject_unsolicited_psk,
     tls13_reject_missing_key_share,
     tls13_reject_unoffered_key_share_group,
     tls13_reject_unsolicited_alpn,
     tls13_reject_unadvertised_alpn].

init_per_suite(Config0) ->
    catch application:stop(crypto),
    try application:start(crypto) of
	ok ->
	    ssl_test_lib:clean_start(),
	    Config1 = ssl_test_lib:make_rsa_cert_with_protected_keyfile(Config0,
                                                                        ?CORRECT_PASSWORD),
            ssl_test_lib:make_ecdsa_cert(Config1)
    catch _:_ ->
	    {skip, "Crypto did not start"}
    end.

end_per_suite(_Config) ->
    ssl:stop(),
    application:unload(ssl),
    application:stop(crypto).

init_per_group(rogue_server_tests_1_3, Config) ->
    %% Same crypto support check and set up as for the 'tlsv1.3' group
    ssl_test_lib:init_per_group('tlsv1.3', Config);
init_per_group(GroupName, Config) ->
    ssl_test_lib:init_per_group(GroupName, Config).

end_per_group(rogue_server_tests_1_3, Config) ->
    ssl_test_lib:end_per_group('tlsv1.3', Config);
end_per_group(GroupName, Config) ->
  ssl_test_lib:end_per_group(GroupName, Config).

init_per_testcase(Testcase, Config) when Testcase == tls_server_handshake_timeout;
                                         Testcase == tls_upgrade_with_timeout ->
    ct:timetrap({seconds, 10}),
    Config;
init_per_testcase(_, Config) ->
    ct:timetrap({seconds, 5}),
    Config.
end_per_testcase(_TestCase, Config) ->
    Config.

%%--------------------------------------------------------------------
%% Test Cases --------------------------------------------------------
%%--------------------------------------------------------------------
tls_upgrade() ->
    [{doc,"Test that you can upgrade an tcp connection to an ssl connection"}].

tls_upgrade(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    TcpOpts = [binary, {reuseaddr, true}],

    Server = ssl_test_lib:start_upgrade_server([{node, ServerNode}, {port, 0},
						{from, self()},
						{mfa, {?MODULE,
						       upgrade_result, []}},
                                                {transport, proplists:get_value(transport, Config)},
                                                {tcp_options,[{active, false} | TcpOpts]},
						{ssl_options, [{verify, verify_peer} | ServerOpts]}]),
    Port = ssl_test_lib:inet_port(Server),
    Client = ssl_test_lib:start_upgrade_client([{node, ClientNode},
						{port, Port},
                                                {host, Hostname},
                                                {from, self()},
                                                {mfa, {?MODULE, upgrade_result, []}},
                                                {transport, proplists:get_value(transport, Config)},
                                                {tcp_options, [binary]},
                                                {ssl_options,  [{verify, verify_peer},
                                                                {server_name_indication, Hostname} | ClientOpts]}]),

    ?CT_LOG("Client ~p  Server ~p ~n", [Client, Server]),

    ssl_test_lib:check_result(Server, ok, Client, ok),

    ssl_test_lib:close(Server),
    ssl_test_lib:close(Client).

%%--------------------------------------------------------------------
tls_upgrade_local() ->
    [{doc,"Test that you can upgrade a Unix domain socket connection to an ssl connection"}].

tls_upgrade_local(Config) when is_list(Config) ->
    case os:type() of
        {unix, _} ->
            %% Not in priv_dir, as the length of a socket path is limited
            File = "/tmp/" ++ ?MODULE_STRING ++ "_" ++ os:getpid() ++ "_" ++
                integer_to_list(erlang:unique_integer([positive])),
            try
                tls_upgrade_local(proplists:get_value(transport, Config),
                                  list_to_binary(File), Config)
            after
                _ = file:delete(File)
            end;
        _ ->
            {skip, "Unix domain sockets not supported"}
    end.

tls_upgrade_local(Transport, Path, Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_verify_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    Hostname = net_adm:localhost(),
    %% ssl should default cb_info to the correct callbacks
    ClientTlsOpts = [{active, false}, {mode, binary}, {server_name_indication, Hostname}
                    | proplists:delete(cb_info, ClientOpts)],
    ServerTlsOpts = [{active, false}, {mode, binary}
                    | proplists:delete(cb_info, ServerOpts)],

    Listen = local_listen(Transport, Path),
    Self = self(),
    {Server, Monitor} =
        spawn_monitor(
          fun() ->
                  {ok, TlsSocket} = ssl:handshake(local_accept(Transport, Listen),
                                                  ServerTlsOpts),
                  {ok, {local, Path}} = ssl:sockname(TlsSocket),
                  {ok, {local, _}} = ssl:peername(TlsSocket),
                  {ok, <<"ping">>} = ssl:recv(TlsSocket, 4),
                  ok = ssl:send(TlsSocket, <<"pong">>),
                  {error, closed} = ssl:recv(TlsSocket, 0),
                  Self ! {self(), ok}
          end),

    {ok, TlsSocket} = ssl:connect(local_connect(Transport, Path), ClientTlsOpts),
    {ok, {local, Path}} = ssl:peername(TlsSocket),
    {ok, {local, _}} = ssl:sockname(TlsSocket),
    ok = ssl:send(TlsSocket, <<"ping">>),
    {ok, <<"pong">>} = ssl:recv(TlsSocket, 4),
    ok = ssl:close(TlsSocket),

    receive
        {Server, ok} ->
            erlang:demonitor(Monitor, [flush]),
            ok;
        {'DOWN', Monitor, process, Server, Reason} ->
            ct:fail({server, Reason})
    end.

%%--------------------------------------------------------------------
tls_upgrade_new_opts() ->
    [{doc,"Test that you can upgrade an tcp connection to an ssl connection and give new socket opts"}].

tls_upgrade_new_opts(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    TcpOpts = [binary, {reuseaddr, true}],

    Server = ssl_test_lib:start_upgrade_server([{node, ServerNode}, {port, 0},
						{from, self()},
						{mfa, {?MODULE,upgrade_result_new_opts, []}},
						{tcp_options,[{active, false} | TcpOpts]},
                                                {transport, proplists:get_value(transport, Config)},
						{ssl_options, [{verify, verify_peer},
                                                               {mode, list} | ServerOpts]}]),
    Port = ssl_test_lib:inet_port(Server),
    Client = ssl_test_lib:start_upgrade_client([{node, ClientNode},
						{port, Port},
                                                {host, Hostname},
                                                {from, self()},
                                                {mfa, {?MODULE, upgrade_result_new_opts, []}},
                                                {tcp_options, [binary]},
                                                {transport, proplists:get_value(transport, Config)},
                                                {ssl_options,  [{verify, verify_peer},
                                                                {mode, list},
                                                                {server_name_indication, Hostname} | ClientOpts]}]),

    ?CT_LOG("Client ~p  Server ~p ~n", [Client, Server]),

    ssl_test_lib:check_result(Server, ok, Client, ok),

    ssl_test_lib:close(Server),
    ssl_test_lib:close(Client).

%%--------------------------------------------------------------------
tls_upgrade_new_opts_with_sni_fun() ->
    [{doc,"Test that you can upgrade an tcp connection to an ssl connection with new versions option provided by sni_fun"}].

tls_upgrade_new_opts_with_sni_fun(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_verify_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    ServerEcdsaOpts = ssl_test_lib:ssl_options(server_ecdsa_opts, Config),
    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    TcpOpts = [binary, {reuseaddr, true}],
    Version = ssl_test_lib:protocol_version(Config),
    NewVersions = new_versions(Version),
    Ciphers = ssl:filter_cipher_suites(ssl:cipher_suites(all, Version),
                                       [{key_exchange, fun(srp_rsa) -> false;
                                                          (srp_dss) -> false;
                                                          (_) -> true
                                                       end}]),

    NewOpts = [{versions, NewVersions},
               {ciphers, Ciphers},
               {verify, verify_peer}],

    Server = ssl_test_lib:start_upgrade_server(
               [{node, ServerNode}, {port, 0},
                {from, self()},
                {mfa, {?MODULE, upgrade_result, []}},
                {tcp_options,[{active, false} | TcpOpts]},
                {transport, proplists:get_value(transport, Config)},
                {ssl_options, [{versions, [Version |NewVersions]},
                               {sni_fun, fun(_SNI) -> ServerOpts ++ NewOpts end}
                              | proplists:delete(versions, ServerEcdsaOpts)]}]),
    Port = ssl_test_lib:inet_port(Server),
    Client = ssl_test_lib:start_upgrade_client(
               [{node, ClientNode},
                {port, Port},
                {host, Hostname},
                {from, self()},
                {mfa, {?MODULE, upgrade_result, []}},
                {tcp_options, [binary]},
                {transport, proplists:get_value(transport, Config)},
                {ssl_options,  [{versions,  [Version |NewVersions]},
                                {ciphers, Ciphers},
                                {server_name_indication, Hostname} |
                                proplists:delete(versions, ClientOpts)]}]),

    ?CT_LOG("Client ~p  Server ~p ~n", [Client, Server]),

    ssl_test_lib:check_result(Server, ok, Client, ok),

    ssl_test_lib:close(Server),
    ssl_test_lib:close(Client).



%%--------------------------------------------------------------------
tls_upgrade_with_timeout() ->
    [{doc,"Test handshake/3"}].

tls_upgrade_with_timeout(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    TcpOpts = [binary, {reuseaddr, true}],

    Server = ssl_test_lib:start_upgrade_server([{node, ServerNode}, {port, 0},
						{from, self()},
						{timeout, 5000},
						{mfa, {?MODULE, upgrade_result, []}},
						{tcp_options, [{active, false} | TcpOpts]},
                                                {transport, proplists:get_value(transport, Config)},
						{ssl_options, [{verify, verify_peer} | ServerOpts]}]),
    Port = ssl_test_lib:inet_port(Server),
    Client = ssl_test_lib:start_upgrade_client([{node, ClientNode},
						{port, Port},
						{host, Hostname},
						{from, self()},
						{mfa, {?MODULE, upgrade_result, []}},
						{tcp_options, TcpOpts},
                                                {transport, proplists:get_value(transport, Config)},
						{ssl_options, [{verify, verify_peer},
                                                               {server_name_indication, Hostname}
                                                              | ClientOpts]}]),

    ?CT_LOG("Client ~p  Server ~p ~n", [Client, Server]),

    ssl_test_lib:check_result(Server, ok, Client, ok),

    ssl_test_lib:close(Server),
    ssl_test_lib:close(Client).

tls_upgrade_with_client_timeout() ->
    [{doc,"Test upgrade with connect/3 and a timeout value"}].

tls_upgrade_with_client_timeout(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    TcpOpts = [binary, {reuseaddr, true}],

    Server = ssl_test_lib:start_upgrade_server(
               [{node, ServerNode}, {port, 0},
                {from, self()},
                {mfa, {?MODULE, upgrade_result, []}},
                {tcp_options, [{active, false} | TcpOpts]},
                {transport, proplists:get_value(transport, Config)},
                {ssl_options, [{verify, verify_peer} | ServerOpts]}]),
    Port = ssl_test_lib:inet_port(Server),
    Client = ssl_test_lib:start_upgrade_client_error(
               [{node, ClientNode},
                {port, Port},
                {host, Hostname},
                {from, self()},
                {timeout, 0},
                {mfa, {?MODULE, upgrade_result, []}},
                {tcp_options, [binary]},
                {transport, proplists:get_value(transport, Config)},
                {ssl_options,  [{verify, verify_peer},
                                {server_name_indication, Hostname} | ClientOpts]}]),

    ?CT_LOG("Client ~p  Server ~p", [Client, Server]),
    ok = ssl_test_lib:check_result(Client, {error, timeout}),
    ssl_test_lib:close(Server).

%%--------------------------------------------------------------------
tls_downgrade() ->
      [{doc,"Test that you can downgarde an ssl connection to an tcp connection"}].
tls_downgrade(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),

    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),

    Server = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
					{from, self()},
					{mfa, {?MODULE, tls_downgrade_result, [self()]}},
					{options, [{active, false}, {verify, verify_peer} | ServerOpts]}]),
    Port = ssl_test_lib:inet_port(Server),
    Client = ssl_test_lib:start_client([{node, ClientNode}, {port, Port},
					{host, Hostname},
					{from, self()},
					{mfa, {?MODULE, tls_downgrade_result, [self()]}},
					{options, [{active, false}, {verify, verify_peer} | ClientOpts]}]),

    ssl_test_lib:check_result(Server, ready, Client, ready),

    Server ! go,
    Client ! go,

    ssl_test_lib:check_result(Server, ok, Client, ok),
    ssl_test_lib:close(Server),
    ssl_test_lib:close(Client).


%%--------------------------------------------------------------------
tls_shutdown() ->
    [{doc,"Test API function ssl:shutdown/2"}].
tls_shutdown(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    Server = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
					{from, self()},
                                        {mfa, {?MODULE, tls_shutdown_result, [server]}},
                                        {options, [{exit_on_close, false},
                                                   {active, false} | ServerOpts]}]),
    Port = ssl_test_lib:inet_port(Server),
    Client = ssl_test_lib:start_client([{node, ClientNode}, {port, Port},
					{host, Hostname},
					{from, self()},
					{mfa,
					 {?MODULE, tls_shutdown_result, [client]}},
					{options,
					 [{exit_on_close, false},
					  {active, false} | ClientOpts]}]),

    ssl_test_lib:check_result(Server, ok, Client, ok),

    ssl_test_lib:close(Server),
    ssl_test_lib:close(Client).

%%--------------------------------------------------------------------
tls_shutdown_write() ->
    [{doc,"Test API function ssl:shutdown/2 with option write."}].
tls_shutdown_write(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    Server = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
					{from, self()},
			   {mfa, {?MODULE, tls_shutdown_write_result, [server]}},
			   {options, [{active, false} | ServerOpts]}]),
    Port = ssl_test_lib:inet_port(Server),
    Client = ssl_test_lib:start_client([{node, ClientNode}, {port, Port},
					{host, Hostname},
			   {from, self()},
			   {mfa, {?MODULE, tls_shutdown_write_result, [client]}},
			   {options, [{active, false} | ClientOpts]}]),

    ssl_test_lib:check_result(Server, ok, Client, {error, closed}).

%%--------------------------------------------------------------------
tls_shutdown_both() ->
    [{doc,"Test API function ssl:shutdown/2 with option both."}].
tls_shutdown_both(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    Server = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
					{from, self()},
			   {mfa, {?MODULE, tls_shutdown_both_result, [server]}},
			   {options, [{active, false} | ServerOpts]}]),
    Port  = ssl_test_lib:inet_port(Server),
    Client = ssl_test_lib:start_client([{node, ClientNode}, {port, Port},
					{host, Hostname},
			   {from, self()},
			   {mfa, {?MODULE, tls_shutdown_both_result, [client]}},
			   {options, [{active, false} | ClientOpts]}]),

    ssl_test_lib:check_result(Server, ok, Client, {error, closed}).

%%--------------------------------------------------------------------
tls_shutdown_error() ->
    [{doc,"Test ssl:shutdown/2 error handling"}].
tls_shutdown_error(Config) when is_list(Config) ->
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    Port = ssl_test_lib:inet_port(node()),
    {ok, Listen} = ssl:listen(Port, ServerOpts),
    {error, enotconn} = ssl:shutdown(Listen, read_write),
    ok = ssl:close(Listen),
    {error, _} = ssl:shutdown(Listen, read_write).

%%--------------------------------------------------------------------
tls_client_closes_socket() ->
    [{doc,"Test what happens when client closes socket before handshake is completed"}].

tls_client_closes_socket(Config) when is_list(Config) ->
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    TcpOpts = [binary, {reuseaddr, true}],

    Server = ssl_test_lib:start_upgrade_server_error(
               [{node, ServerNode}, {port, 0},
                {from, self()},
                {tcp_options, TcpOpts},
                {transport, proplists:get_value(transport, Config)},
                {ssl_options, ServerOpts}]),
    Port = ssl_test_lib:inet_port(Server),

    Connect = fun() ->
		      {ok, _Socket} = rpc:call(ClientNode, gen_tcp, connect,
                                               [Hostname, Port, [binary]]),
		      %% Make sure that handshake is called before
		      %% client process ends and closes socket.
		      ct:sleep(?SLEEP)
	      end,

    _Client = spawn_link(Connect),

    ssl_test_lib:check_result(Server, {error,closed}).

%%--------------------------------------------------------------------
tls_reset_in_active_once() ->
    [{doc, "Test that ssl_closed is delivered in active once with non-empty buffer, check ERL-420."}].

tls_reset_in_active_once(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {_ClientNode, _ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    TcpOpts = [binary, {reuseaddr, true}],
    Port = ssl_test_lib:inet_port(node()),
    Me = self(),
    Server = fun() ->
                     case proplists:get_value(transport, Config) of
                         socket ->
                             {ok, Listen} = tls_socket_tcp:listen(Port, TcpOpts),
                             Me ! continue,
                             {ok, TcpServerSocket} = socket:accept(Listen),
                             {ok, ServerSocket} = ssl:handshake(TcpServerSocket, ServerOpts),
                             lists:foreach(
                               fun(_) ->
                                       ssl:send(ServerSocket, "some random message\r\n")
                               end, lists:seq(1, 20)),
                             %% Close TCP instead of SSL socket to trigger the bug:
                             socket:close(TcpServerSocket),
                             socket:close(Listen);
                         _ ->
                             {ok, Listen} = gen_tcp:listen(Port, TcpOpts),
                             Me ! continue,
                             {ok, TcpServerSocket} = gen_tcp:accept(Listen),
                             {ok, ServerSocket} = ssl:handshake(TcpServerSocket, ServerOpts),
                             lists:foreach(
                               fun(_) ->
                                       ssl:send(ServerSocket, "some random message\r\n")
                               end, lists:seq(1, 20)),
                             %% Close TCP instead of SSL socket to trigger the bug:
                             gen_tcp:close(TcpServerSocket),
                             gen_tcp:close(Listen)
                     end
	     end,
    spawn_link(Server),
    receive continue -> ok end,
    {ok, Socket} = ssl:connect(Hostname, Port, [{active, false}, {reuseaddr, true} | ClientOpts]),
    Result = tls_closed_in_active_once_loop(Socket),
    ssl:close(Socket),
    case Result of
	ok -> ok;
	_ -> ct:fail(Result)
    end.

%%--------------------------------------------------------------------
tls_closed_in_active_once() ->
    [{doc, "Test that active once can be used to deliver not only all data"
      " but even the close message, see ERL-1409, in normal operation."
      " This is also test, with slightly different circumstances in"
      " the old tls_closed_in_active_once test"
      " renamed tls_reset_in_active_once"}].

tls_closed_in_active_once(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts0 = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    ServerOpts = proplists:delete(cb_info, ServerOpts0),
    {_ClientNode, _ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    TcpOpts = [binary, {reuseaddr, true}],
    Port = ssl_test_lib:inet_port(node()),
    Server = fun() ->
		     {ok, Listen} = gen_tcp:listen(Port, TcpOpts),
		     {ok, TcpServerSocket} = gen_tcp:accept(Listen),
		     {ok, ServerSocket} = ssl:handshake(TcpServerSocket, ServerOpts),
		     lists:foreach(
		       fun(_) ->
			       ssl:send(ServerSocket, "some random message\r\n")
		       end, lists:seq(1, 20)),
		     ssl:close(ServerSocket)
	     end,
    spawn_link(Server),
    {ok, Socket} = ssl:connect(Hostname, Port, [{active, false} | ClientOpts]),
    Result = tls_closed_in_active_once_loop(Socket),
    ssl:close(Socket),
    ok = Result.

%%--------------------------------------------------------------------
tls_closed_in_passive_recv() ->
    [{doc, "The peer sends data and a TCP FIN without close_notify while the"
      " socket, with {exit_on_close, false}, is passive and no recv is"
      " pending. Test that ssl:recv/3 then returns the data followed by"
      " {error, closed}."}].

tls_closed_in_passive_recv(Config) when is_list(Config) ->
    {Socket, Server} = tls_closed_in_passive_setup(Config),
    Result = tls_closed_in_passive_recv_loop(Socket, []),
    tls_closed_in_passive_cleanup(Socket, Server),
    {ok, "Hej"} = Result.

%%--------------------------------------------------------------------
tls_closed_in_passive_active_once() ->
    [{doc, "The peer sends data and a TCP FIN without close_notify while the"
      " socket, with {exit_on_close, false}, is passive and no recv is"
      " pending. Test that {active, once} then delivers the data followed by"
      " ssl_closed."}].

tls_closed_in_passive_active_once(Config) when is_list(Config) ->
    {Socket, Server} = tls_closed_in_passive_setup(Config),
    Result = tls_closed_in_passive_active_once_loop(Socket, []),
    tls_closed_in_passive_cleanup(Socket, Server),
    {ok, "Hej"} = Result.

%%--------------------------------------------------------------------
tls_closed_in_passive_send() ->
    [{doc, "The peer sends data and a TCP FIN without close_notify while the"
      " socket, with {exit_on_close, false}, is passive and no recv is"
      " pending. Test that data can still be sent to the half-closed peer,"
      " and that ssl:recv/3 then returns the data followed by"
      " {error, closed}."}].

tls_closed_in_passive_send(Config) when is_list(Config) ->
    {Socket, Server} = tls_closed_in_passive_setup(Config),
    ok = ssl:send(Socket, "Hopp"),
    Server ! {self(), recv, 4},
    PeerResult = receive {Server, R} -> R end,
    Result = tls_closed_in_passive_recv_loop(Socket, []),
    tls_closed_in_passive_cleanup(Socket, Server),
    {ok, "Hopp"} = PeerResult,
    {ok, "Hej"} = Result.

%%--------------------------------------------------------------------
recv_after_peer_close_notify() ->
    [{doc,"Peer sends data and close_notify, then keeps the transport open "
          "(downgrade close); a later passive recv should deliver the buffered "
          "data and then answer {error, closed} without waiting for the "
          "transport, letting the peer's downgrade close complete"}].
recv_after_peer_close_notify(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_verify_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),

    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    Server  = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
                                         {from, self()},
                                         {mfa, {?MODULE, peer_close_notify_server,
                                                ["hello"]}},
                                         {options, [{active, false} | ServerOpts]}]),
    Port = ssl_test_lib:inet_port(Server),
    {_Client, #sslsocket{} = SslSocket} = ssl_test_lib:start_client([return_socket,
                                                                     {node, ClientNode}, {port, Port},
                                                                     {host, Hostname},
                                                                     {from, self()},
                                                                     {mfa, {ssl_test_lib, no_result, []}},
                                                                     {options, [{active, false} | ClientOpts]}]),
    %% Sleep so the alert is handled before recv starts; if it arrives
    %% after recv has started, the test still passes but goes through the
    %% old "recv already waiting" path rather than the new code. The
    %% connection lingers since the transport is still open (downgrade
    %% close).
    ct:sleep(?SLEEP),
    %% Buffered data must be delivered before the close is reported
    {ok, "hello"} = ssl:recv(SslSocket, 0, 2000),
    %% All data has been delivered; recv must answer {error, closed}
    %% without waiting for the transport to die - the peer is still
    %% waiting for our close_notify in its downgrade close
    {error, closed} = ssl:recv(SslSocket, 0, 2000),
    ok = ssl_test_lib:check_result(Server, {downgraded, ok}),
    ssl_test_lib:close(Server),
    ssl:close(SslSocket).

%%--------------------------------------------------------------------
recv_length_after_peer_close_notify() ->
    [{doc,"Peer sends less data than the requested length and then "
          "close_notify, keeping the transport open; a later recv(N) "
          "should discard the partial data and answer {error, closed} "
          "without waiting for the transport, letting the peer's "
          "downgrade close complete"}].
recv_length_after_peer_close_notify(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_verify_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),

    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    Server  = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
                                         {from, self()},
                                         {mfa, {?MODULE, peer_close_notify_server,
                                                ["ab"]}},
                                         {options, [{active, false} | ServerOpts]}]),
    Port = ssl_test_lib:inet_port(Server),
    {_Client, #sslsocket{} = SslSocket} = ssl_test_lib:start_client([return_socket,
                                                                     {node, ClientNode}, {port, Port},
                                                                     {host, Hostname},
                                                                     {from, self()},
                                                                     {mfa, {ssl_test_lib, no_result, []}},
                                                                     {options, [{active, false} | ClientOpts]}]),
    %% Sleep so the partial data and the close_notify are handled before
    %% recv starts; if the alert arrives after recv has started, the test
    %% still passes but goes through the old "recv already waiting" path
    %% rather than the new code.
    ct:sleep(?SLEEP),
    %% The requested length can never be satisfied; the partial data is
    %% discarded and recv must answer {error, closed} without waiting
    %% for the transport to die
    {error, closed} = ssl:recv(SslSocket, 10, 2000),
    ok = ssl_test_lib:check_result(Server, {downgraded, ok}),
    ssl_test_lib:close(Server),
    ssl:close(SslSocket).

%%--------------------------------------------------------------------
tls_monitor_listener() ->
    [{doc, "Check that TLS server processes are shutdown when listener socket is closed."
      "Note that individual already established connections may live longer."}].

tls_monitor_listener(Config) when is_list(Config) ->
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    Version = ssl_test_lib:protocol_version(Config),
    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),

    Server1 = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
					{from, self()},
                                         {mfa, {ssl_test_lib, send_recv_result_active, []}},
                                         {options, tls_monitor_listen_opts(Version, ServerOpts)}]),
    Port1 = ssl_test_lib:inet_port(Server1),

    Server2 = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
					{from, self()},
                                         {options, tls_monitor_listen_opts(Version, ServerOpts)}]),
    _Port2 = ssl_test_lib:inet_port(Server2),

    2 = count_children(workers, ssl_listen_tracker_sup),

    Sessions = session_info(Version),

    true = (Sessions == 2),

    Client1 = ssl_test_lib:start_client([{node, ClientNode}, {port, Port1},
                                         {host, Hostname},
                                         {from, self()},
                                         {mfa, {ssl_test_lib, send_recv_result_active, []}},
                                         {options, tls_monitor_client_opts(Version, ClientOpts)}
					]),

    ssl_test_lib:check_result(Server1, ok, Client1, ok),
    Monitor = erlang:monitor(process, Server1),
    ssl_test_lib:close(Server1),
    receive
        {'DOWN', Monitor, _, _, _} ->
            ct:sleep(1000)
    end,


    Sessions1 = session_info(Version),
    true = (Sessions1 == 1),

    1 = count_children(workers, ssl_listen_tracker_sup).

%%--------------------------------------------------------------------
tls_tcp_msg() ->
    [{doc,"Test what happens when a tcp tries to connect, i,e. a bad (ssl) packet is sent first"}].

tls_tcp_msg(Config) when is_list(Config) ->
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {_, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    TcpOpts = [binary, {reuseaddr, true}, {active, false}],

    Server = ssl_test_lib:start_upgrade_server_error(
               [{node, ServerNode}, {port, 0},
                {from, self()},
                {timeout, 5000},
                {mfa, {?MODULE, dummy, []}},
                {transport, proplists:get_value(transport, Config)},
                {tcp_options, TcpOpts},
                {ssl_options, ServerOpts}]),
    Port = ssl_test_lib:inet_port(Server),

    {ok, Socket} = gen_tcp:connect(Hostname, Port, [binary, {packet, 0}]),
    ?CT_LOG("connected to Server ~p ~n", [Server]),
    gen_tcp:send(Socket, "<SOME GARBLED NON SSL MESSAGE>"),

    receive
	{tcp_closed, Socket} ->
	    receive
		{Server, {error, Error}} ->
		    ?CT_LOG("Error ~p", [Error])
	    end
    end.
%%--------------------------------------------------------------------
tls_tcp_msg_big() ->
    [{doc,"Test what happens when a tcp tries to connect, i,e. a bad big (ssl) packet is sent first"}].

tls_tcp_msg_big(Config) when is_list(Config) ->
    process_flag(trap_exit, true),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {_, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    TcpOpts = [binary, {reuseaddr, true}],

    Rand = crypto:strong_rand_bytes(?MAX_CIPHER_TEXT_LENGTH+1),
    Server = ssl_test_lib:start_upgrade_server_error([{node, ServerNode}, {port, 0},
						      {from, self()},
						      {timeout, 5000},
						      {mfa, {?MODULE, dummy, []}},
						      {tcp_options, TcpOpts},
                                                      {transport, proplists:get_value(transport, Config)},
						      {ssl_options, ServerOpts}]),
    Port = ssl_test_lib:inet_port(Server),

    {ok, Socket} = gen_tcp:connect(Hostname, Port, [binary, {packet, 0}]),
    ?CT_LOG("connected to Server ~p ~n", [Server]),

    gen_tcp:send(Socket, <<?BYTE(0),
			   ?BYTE(3), ?BYTE(1), ?UINT16(?MAX_CIPHER_TEXT_LENGTH), Rand/binary>>),

    receive
	{tcp_closed, Socket} ->
	    receive
		{Server, {error, timeout}} ->
		    ct:fail("hangs");
		{Server, {error, Error}} ->
		    ?CT_LOG("Error ~p", [Error]);
		{'EXIT', Server, _} ->
		    ok
	    end
    end.

%%--------------------------------------------------------------------
tls_dont_crash_on_handshake_garbage() ->
    [{doc, "Ensure SSL server worker thows an alert on garbage during handshake "
      "instead of crashing and exposing state to user code"}].

tls_dont_crash_on_handshake_garbage(Config) ->
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    Version = ssl_test_lib:protocol_version(Config),
    {_ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    Ciphers = ssl:filter_cipher_suites(ssl:cipher_suites(all, Version),
                                       [{key_exchange, fun(srp_rsa) -> false;
                                                          (srp_dss) -> false;
                                                          (_) -> true
                                                       end}]),


    Server = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
                                        {from, self()},
                                        {mfa, ssl_test_lib, no_result},
                                        {options, [{versions, [Version]}, {ciphers, Ciphers} | ServerOpts]}]),
    Port = ssl_test_lib:inet_port(Server),

    {ok, Socket} = gen_tcp:connect(Hostname, Port, [binary, {active, false}]),

    %% Send hello and garbage record
    ok = gen_tcp:send(Socket,
                      [<<22, 3,3, 49:16, 1, 45:24, 3,3, % client_hello
                         16#deadbeef:256, % 32 'random' bytes = 256 bits
                         0, 6:16, 0,255, 0,61, 0,57, 1, 0 >>, % some hello values
                       <<22, 3,3, 5:16, 92,64,37,228,209>> % garbage
                      ]),
    %% Send unexpected change_cipher_spec
    ok = gen_tcp:send(Socket, <<20, 3,3, 12:16, 111,40,244,7,137,224,16,109,197,110,249,152>>),
    gen_tcp:close(Socket),
    % Ensure we receive an alert, not sudden disconnect
    case Version of
        'tlsv1.3' ->
            ssl_test_lib:check_server_alert(Server, protocol_version);
        _ ->
            ssl_test_lib:check_server_alert(Server, handshake_failure)
    end.

%%--------------------------------------------------------------------
tls_reject_unoffered_cipher_suite() ->
    [{doc, "An on-path attacker forges a TLS-1.2 ServerHello selecting an "
      "anonymous cipher suite the client never offered. A correct client must "
      "reject it with a fatal illegal_parameter alert instead of entering the "
      "anonymous (certificate-less) key exchange, which would bypass "
      "verify_peer. Regression test for the pre TLS-1.3 client cipher suite "
      "check."}].
tls_reject_unoffered_cipher_suite(Config) when is_list(Config) ->
    %% verify_peer with proper cacerts, so the only thing standing between the
    %% client and a server-authentication bypass is the cipher suite check.
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_verify_opts, Config),
    rogue_server_illegal_parameter(cipher_suite, ClientOpts).

%%--------------------------------------------------------------------
tls_reject_unoffered_signature_algorithm() ->
    [{doc, "An on-path attacker, or a server that ignores the client's "
      "signature_algorithms, signs the TLS-1.2 ServerKeyExchange with a "
      "hash/signature algorithm the client never offered (MD5 or SHA-1 "
      "with RSA, neither of which is in the default signature_algs). RFC "
      "5246 7.4.1.4.1 and RFC 9155 sec 5: the client must abort with a "
      "fatal illegal_parameter alert, and must do so before it verifies the "
      "signature. Regression test for the pre TLS-1.3 client ServerKeyExchange "
      "signature algorithm check."}].
tls_reject_unoffered_signature_algorithm(Config) when is_list(Config) ->
    %% The attacker sends a Certificate the client trusts and an offered
    %% ECDHE_RSA suite, so the ServerKeyExchange signature algorithm is the
    %% only thing that can cause the rejection. The signature itself is
    %% random: a client without the check would instead fail later with
    %% decrypt_error, so the expected alert tells the two apart.
    ClientOpts = [{ciphers, [?ALPN_TEST_SUITE_MAP]}
                  | ssl_test_lib:ssl_options(client_rsa_verify_opts, Config)],
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    %% Send the full chain (peer and intermediate) as a real server would.
    Pem = fun(Key) ->
                  [Der || {'Certificate', Der, _} <-
                              ssl_test_lib:pem_to_der(proplists:get_value(Key, ServerOpts))]
          end,
    CertDers = Pem(certfile) ++ Pem(cacertfile),
    %% Check every variant before failing, so all accepted variants are reported.
    Failures = [Reason || HashSign <- [{?MD5, ?RSA}, {?SHA, ?RSA}],
                          Reason <- try rogue_server_alert({ecdhe_rsa_signature_algorithm,
                                                            HashSign, CertDers},
                                                           ClientOpts, illegal_parameter) of
                                        ok -> []
                                    catch
                                        exit:{test_case_failed, R} -> [R]
                                    end],
    case Failures of
        [] -> ok;
        _ -> ct:fail(Failures)
    end.

%%--------------------------------------------------------------------
tls_reject_unoffered_alpn() ->
    [{doc, "An on-path attacker forges a TLS-1.2 ServerHello whose ALPN "
      "extension selects a protocol the client never advertised. A correct "
      "client must reject it with a fatal illegal_parameter alert. Regression "
      "test for the pre TLS-1.3 client ALPN check."}].
tls_reject_unoffered_alpn(Config) when is_list(Config) ->
    ClientOpts0 = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    %% Advertise a single protocol; the attacker will answer with a different
    %% one. Pin the offered cipher suite so the forged ServerHello can echo an
    %% *offered* suite and thereby isolate the ALPN check as the sole reason for
    %% rejection.
    ClientOpts = [{alpn_advertised_protocols, [<<"offered/1">>]},
                  {ciphers, [?ALPN_TEST_SUITE_MAP]} | ClientOpts0],
    rogue_server_illegal_parameter(alpn, ClientOpts).

%%--------------------------------------------------------------------
tls_reject_unsolicited_alpn() ->
    [{doc, "An on-path attacker forges a TLS-1.2 ServerHello carrying an ALPN "
      "extension when the client advertised no ALPN at all. RFC 5246 7.2 "
      "requires an unrequested extension to be rejected with a fatal "
      "unsupported_extension alert (matches the TLS-1.3 client). Regression "
      "test for the pre TLS-1.3 client unsolicited-ALPN check."}].
tls_reject_unsolicited_alpn(Config) when is_list(Config) ->
    ClientOpts0 = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    %% Do NOT advertise any ALPN; the attacker still answers with one. Pin the
    %% offered cipher suite so the forged ServerHello can echo an *offered*
    %% suite and thereby isolate the unsolicited-ALPN check as the sole reason
    %% for rejection.
    ClientOpts = [{ciphers, [?ALPN_TEST_SUITE_MAP]} | ClientOpts0],
    rogue_server_alert(alpn_unsolicited, ClientOpts, unsupported_extension).

%%--------------------------------------------------------------------
tls_reject_non_null_compression() ->
    [{doc, "An on-path attacker forges a TLS ServerHello whose "
      "legacy_compression_method is not null (0). RFC 8446 4.1.3 / RFC 5246 "
      "7.4.1.3: a client that offered only the null method MUST abort with a "
      "fatal illegal_parameter alert. Regression test: previously a non-null "
      "compression byte was rejected only via a generic decode_error, not the "
      "mandated illegal_parameter."}].
tls_reject_non_null_compression(Config) when is_list(Config) ->
    %% Echo an offered cipher suite so the compression byte is the sole reason
    %% for rejection.
    ClientOpts = [{ciphers, [?ALPN_TEST_SUITE_MAP]}
                  | ssl_test_lib:ssl_options(client_rsa_verify_opts, Config)],
    rogue_server_illegal_parameter(compression, ClientOpts).

%%--------------------------------------------------------------------
tls_reject_unauthenticated_ecdhe_rsa() ->
    [{doc, "An on-path attacker answers a TLS-1.2 client with an *offered* "
      "ECDHE_RSA cipher suite but sends no Certificate message and an "
      "unsigned ServerKeyExchange, i.e. anonymous ECDH presented as an "
      "authenticated suite. The client must abort the handshake with a fatal "
      "alert; it must not send ClientKeyExchange, as that would complete the "
      "handshake without any server authentication, bypassing verify_peer, "
      "the trust store and hostname checking. Covers both an absent signature "
      "and an explicit anonymous signature algorithm with an empty signature."}].
tls_reject_unauthenticated_ecdhe_rsa(Config) when is_list(Config) ->
    %% verify_peer with proper cacerts, and an offered ECDHE_RSA suite echoed by
    %% the attacker, so the ServerKeyExchange signature check is the only thing
    %% standing between the client and a server-authentication bypass.
    ClientOpts = [{ciphers, [?ALPN_TEST_SUITE_MAP]}
                  | ssl_test_lib:ssl_options(client_rsa_verify_opts, Config)],
    %% Check every variant before failing, so all accepted variants are reported.
    Failures = [Reason || Kind <- [ecdhe_rsa_no_cert_no_sig,
                                   ecdhe_rsa_no_cert_anon_sig],
                          Reason <- try rogue_server_reject(Kind, ClientOpts) of
                                        ok -> []
                                    catch
                                        exit:{test_case_failed, R} -> [R]
                                    end],
    case Failures of
        [] -> ok;
        _ -> ct:fail(Failures)
    end.

%% Drive a real ssl client against a raw-TCP attacker that hand-forges a
%% TLS-1.2 server flight, and assert the client aborts with illegal_parameter.
rogue_server_illegal_parameter(Kind, ClientOpts) ->
    rogue_server_alert(Kind, ClientOpts, illegal_parameter).

%% As rogue_server_illegal_parameter/2 but asserts a specific fatal alert.
rogue_server_alert(Kind, ClientOpts, ExpectedAlert) ->
    {ok, LSock} = gen_tcp:listen(0, [binary, {active, false},
                                     {reuseaddr, true}, {packet, 0}]),
    {ok, Port} = inet:port(LSock),
    Parent = self(),
    Attacker = spawn_link(fun() -> Parent ! {attacker, run_rogue_server(LSock, Kind)} end),
    Opts = [{versions, ['tlsv1.2']}, {active, false},
            {server_name_indication, disable} | ClientOpts],
    Result = ssl:connect("localhost", Port, Opts, 5000),
    gen_tcp:close(LSock),
    Observed = receive {attacker, O} -> O after 5000 -> unlink(Attacker), timeout end,
    ct:log("ssl:connect returned: ~p~nattacker observed: ~p", [Result, Observed]),
    %% Primary assertion: the client aborts the handshake with the mandated alert.
    case Result of
        {error, {tls_alert, {ExpectedAlert, _}}} ->
            ok;
        Other ->
            ct:fail("Expected ~p alert, client returned ~p "
                    "(attacker observed ~p)", [ExpectedAlert, Other, Observed])
    end,
    %% Secondary assertion: the client must not have proceeded past ServerHello
    %% into the handshake (e.g. ClientKeyExchange, msg type 16).
    case Observed of
        {client_handshake, MsgType} ->
            ct:fail("Client accepted the forged ServerHello and continued the "
                    "handshake (msg type ~p) instead of alerting", [MsgType]);
        _ ->
            ok
    end.

%% Like rogue_server_illegal_parameter/2, but any fatal alert is accepted: the
%% essential property is that the client aborts and never continues the
%% handshake towards an unauthenticated server.
rogue_server_reject(Kind, ClientOpts) ->
    {ok, LSock} = gen_tcp:listen(0, [binary, {active, false},
                                     {reuseaddr, true}, {packet, 0}]),
    {ok, Port} = inet:port(LSock),
    Parent = self(),
    Attacker = spawn_link(fun() -> Parent ! {attacker, run_rogue_server(LSock, Kind)} end),
    Opts = [{versions, ['tlsv1.2']}, {active, false},
            {server_name_indication, disable} | ClientOpts],
    Result = ssl:connect("localhost", Port, Opts, 5000),
    gen_tcp:close(LSock),
    Observed = receive {attacker, O} -> O after 5000 -> unlink(Attacker), timeout end,
    ct:log("~p: ssl:connect returned: ~p~nattacker observed: ~p",
           [Kind, Result, Observed]),
    case Observed of
        {client_handshake, MsgType} ->
            ct:fail("~p: client accepted the unauthenticated server flight and "
                    "continued the handshake (msg type ~p); ssl:connect "
                    "returned ~p", [Kind, MsgType, Result]);
        _ ->
            ok
    end,
    case Result of
        {error, {tls_alert, _}} ->
            ok;
        Other ->
            ct:fail("~p: expected a fatal alert, client returned ~p "
                    "(attacker observed ~p)", [Kind, Other, Observed])
    end.

%% ---- Raw-TCP attacker: forges the TLS-1.2 server flight --------------------
run_rogue_server(LSock, Kind) ->
    {ok, Sock} = gen_tcp:accept(LSock, 5000),
    case rogue_read_record(Sock) of
        {?HANDSHAKE, _ClientHello} ->
            ok = gen_tcp:send(Sock, rogue_server_flight(Kind)),
            Obs = rogue_observe(Sock),
            gen_tcp:close(Sock),
            Obs;
        Other ->
            gen_tcp:close(Sock),
            {error, {unexpected_first_record, Other}}
    end.

rogue_server_flight(cipher_suite) ->
    %% ServerHello selecting the never-offered anonymous suite, no Certificate,
    %% an unsigned anon-DH ServerKeyExchange and ServerHelloDone. On code that
    %% lacks the cipher suite check the client would reply with ClientKeyExchange.
    SH = rogue_server_hello(?ROGUE_ANON_SUITE, <<>>),
    SKE = rogue_anon_server_key_exchange(),
    SHD = rogue_handshake(?SERVER_HELLO_DONE, <<>>),
    rogue_record(?HANDSHAKE, <<SH/binary, SKE/binary, SHD/binary>>);
rogue_server_flight(alpn) ->
    %% ServerHello echoing an *offered* cipher suite but whose ALPN extension
    %% selects a protocol the client never advertised.
    AlpnExt = rogue_alpn_extension(<<"unoffered/1">>),
    SH = rogue_server_hello(?ALPN_TEST_SUITE_BIN, AlpnExt),
    rogue_record(?HANDSHAKE, SH);
rogue_server_flight(alpn_unsolicited) ->
    %% ServerHello echoing an *offered* cipher suite but carrying an ALPN
    %% extension when the client advertised no ALPN at all. RFC 5246 7.2:
    %% an unrequested extension must be rejected with unsupported_extension.
    AlpnExt = rogue_alpn_extension(<<"unsolicited/1">>),
    SH = rogue_server_hello(?ALPN_TEST_SUITE_BIN, AlpnExt),
    rogue_record(?HANDSHAKE, SH);
rogue_server_flight(compression) ->
    %% ServerHello echoing an *offered* cipher suite but with a non-null
    %% legacy_compression_method (1). Must be rejected with illegal_parameter.
    SH = rogue_server_hello_bad_compression(?ALPN_TEST_SUITE_BIN),
    rogue_record(?HANDSHAKE, SH);
rogue_server_flight(ecdhe_rsa_no_cert_no_sig) ->
    %% ServerHello echoing the offered ECDHE_RSA suite, *no* Certificate, a
    %% ServerKeyExchange with ECDH parameters but no signature at all, and
    %% ServerHelloDone. A client that authenticates the server must reject this
    %% instead of replying with ClientKeyExchange.
    rogue_unauthenticated_ecdhe_flight(<<>>);
rogue_server_flight(ecdhe_rsa_no_cert_anon_sig) ->
    %% As above, but the ServerKeyExchange carries a TLS-1.2
    %% SignatureAndHashAlgorithm of {sha256, anonymous} and an empty signature.
    rogue_unauthenticated_ecdhe_flight(<<?SHA256, ?ANON, 0:16>>);
rogue_server_flight({ecdhe_rsa_signature_algorithm, {Hash, Sign}, CertDers}) ->
    %% ServerHello echoing the offered ECDHE_RSA suite, a Certificate the
    %% client trusts, and a ServerKeyExchange whose SignatureAndHashAlgorithm
    %% names an algorithm the client did not offer. The signature itself is
    %% random: a client that checks the algorithm first aborts with
    %% illegal_parameter, one that goes on to verify the signature aborts
    %% with decrypt_error instead.
    rogue_ecdhe_flight(rogue_certificate(CertDers),
                       <<Hash, Sign, 256:16, (crypto:strong_rand_bytes(256))/binary>>).

rogue_unauthenticated_ecdhe_flight(SignaturePart) ->
    rogue_ecdhe_flight(<<>>, SignaturePart).

rogue_ecdhe_flight(CertificateMsg, SignaturePart) ->
    SH = rogue_server_hello(?ALPN_TEST_SUITE_BIN, <<>>),
    {Pub, _Priv} = crypto:generate_key(ecdh, x25519),
    %% ECParameters: curve_type = named_curve (3), namedcurve = x25519;
    %% followed by the ECPoint (opaque<1..2^8-1>).
    Params = <<?NAMED_CURVE, ?TLS13_GROUP_X25519:16, (byte_size(Pub)), Pub/binary>>,
    SKE = rogue_handshake(?SERVER_KEY_EXCHANGE, <<Params/binary, SignaturePart/binary>>),
    SHD = rogue_handshake(?SERVER_HELLO_DONE, <<>>),
    rogue_record(?HANDSHAKE, <<SH/binary, CertificateMsg/binary, SKE/binary, SHD/binary>>).

%% Certificate handshake message holding the given DER certificates.
rogue_certificate(CertDers) ->
    Certs = << <<(byte_size(Der)):24, Der/binary>> || Der <- CertDers >>,
    rogue_handshake(?CERTIFICATE, <<(byte_size(Certs)):24, Certs/binary>>).

rogue_observe(Sock) ->
    case rogue_read_record(Sock) of
        {?HANDSHAKE, <<MsgType, _/binary>>} ->
            {client_handshake, MsgType};
        {?ALERT, <<Level, Desc>>} ->
            {client_alert, Level, Desc};
        {error, closed} ->
            client_closed;
        Other ->
            {other, Other}
    end.

rogue_server_hello(CipherSuite, Extensions) ->
    Random = crypto:strong_rand_bytes(32),
    SessionId = <<>>,
    ExtLen = byte_size(Extensions),
    Body = <<3, 3,                        %% legacy_version = TLS 1.2
             Random/binary,
             (byte_size(SessionId)), SessionId/binary,
             CipherSuite/binary,
             0,                           %% compression = null
             ExtLen:16, Extensions/binary>>,
    rogue_handshake(?SERVER_HELLO, Body).

%% Like rogue_server_hello/2 but with a non-null legacy_compression_method.
rogue_server_hello_bad_compression(CipherSuite) ->
    Random = crypto:strong_rand_bytes(32),
    SessionId = <<>>,
    Body = <<3, 3,                        %% legacy_version = TLS 1.2
             Random/binary,
             (byte_size(SessionId)), SessionId/binary,
             CipherSuite/binary,
             1>>,                          %% compression = DEFLATE (non-null!)
    rogue_handshake(?SERVER_HELLO, Body).

rogue_alpn_extension(Protocol) ->
    ProtoList = <<(byte_size(Protocol)), Protocol/binary>>,
    ExtData = <<(byte_size(ProtoList)):16, ProtoList/binary>>,
    <<?ALPN_EXT:16, (byte_size(ExtData)):16, ExtData/binary>>.

rogue_anon_server_key_exchange() ->
    %% RFC 3526 MODP group 14 (2048-bit), generator 2, unsigned (anon).
    P = <<16#FFFFFFFFFFFFFFFFC90FDAA22168C234C4C6628B80DC1CD129024E088A67CC74020BBEA63B139B22514A08798E3404DDEF9519B3CD3A431B302B0A6DF25F14374FE1356D6D51C245E485B576625E7EC6F44C42E9A637ED6B0BFF5CB6F406B7EDEE386BFB5A899FA5AE9F24117C4B1FE649286651ECE45B3DC2007CB8A163BF0598DA48361C55D39A69163FA8FD24CF5F83655D23DCA3AD961C62F356208552BB9ED529077096966D670C354E4ABC9804F1746C08CA18217C32905E462E36CE3BE39E772C180E86039B2783A2EC07A28FB5C55DF06F4C52C9DE2BCBF6955817183995497CEA956AE515D2261898FA051015728E5A8AACAA68FFFFFFFFFFFFFFFF:2048>>,
    G = <<2>>,
    XPriv = crypto:strong_rand_bytes(32),
    Ys = crypto:mod_pow(2, binary:decode_unsigned(XPriv), binary:decode_unsigned(P)),
    Body = <<(byte_size(P)):16, P/binary,
             (byte_size(G)):16, G/binary,
             (byte_size(Ys)):16, Ys/binary>>,
    rogue_handshake(?SERVER_KEY_EXCHANGE, Body).

rogue_handshake(Type, Body) ->
    <<Type, (byte_size(Body)):24, Body/binary>>.

rogue_record(ContentType, Payload) ->
    <<ContentType, 3, 3, (byte_size(Payload)):16, Payload/binary>>.

rogue_read_record(Sock) ->
    case gen_tcp:recv(Sock, 5, 5000) of
        {ok, <<CT, _Maj, _Min, Len:16>>} ->
            case gen_tcp:recv(Sock, Len, 5000) of
                {ok, Payload} -> {CT, Payload};
                Err -> Err
            end;
        {error, _} = E -> E
    end.

%%--------------------------------------------------------------------
tls13_reject_unsolicited_psk() ->
    [{doc, "A malicious/on-path server sends a complete, otherwise-valid "
      "TLS-1.3 flight (ServerHello, ChangeCipherSpec, encrypted "
      "{EncryptedExtensions, Finished}) that carries a pre_shared_key "
      "extension the client never offered, and NO Certificate/CertificateVerify. "
      "RFC 8446 4.2.11 requires the client to abort with illegal_parameter. On "
      "vulnerable code the verify_peer client instead accepts the unsolicited "
      "PSK, keys the handshake with the zero PSK, skips the certificate states "
      "and connects -- a complete server-authentication bypass "
      "(ANT-2026-HEF8F3FY / OTP-20388). Checked for session_tickets=disabled "
      "(default) and =auto with an empty ticket store."}].
tls13_reject_unsolicited_psk(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_verify_opts, Config),
    ok = rogue_tls13_psk(ClientOpts, []),
    ok = rogue_tls13_psk(ClientOpts, [{session_tickets, auto}]),
    ok.

%%--------------------------------------------------------------------
tls13_reject_missing_key_share() ->
    [{doc, "A malicious/on-path server sends a (non-HRR) TLS-1.3 ServerHello "
      "that omits the mandatory key_share extension. RFC 8446 4.1.3/4.2.8 "
      "requires the client to abort. The client must return an "
      "{error,{tls_alert,{missing_extension,_}}} from ssl:connect, not crash "
      "with function_clause/badmatch in handle_server_hello (GH-12000). "
      "The abort happens on the plaintext ServerHello, before any encrypted "
      "flight, so the forged server only needs to send the ServerHello."}].
tls13_reject_missing_key_share(Config) when is_list(Config) ->
    ClientOpts0 = ssl_test_lib:ssl_options(client_rsa_verify_opts, Config),
    {ok, LSock} = gen_tcp:listen(0, [binary, {active, false},
                                     {reuseaddr, true}, {packet, 0}]),
    {ok, Port} = inet:port(LSock),
    Parent = self(),
    Attacker = spawn_link(fun() ->
                                  Parent ! {attacker, rogue_tls13_no_key_share_server(LSock)}
                          end),
    ClientOpts = [{versions, ['tlsv1.3']},
                  {ciphers, ["TLS_AES_128_GCM_SHA256"]},
                  {supported_groups, [x25519]},
                  {server_name_indication, disable},
                  {active, false} | ClientOpts0],
    Result = ssl:connect("localhost", Port, ClientOpts, 5000),
    gen_tcp:close(LSock),
    Observed = receive {attacker, O} -> O after 5000 -> unlink(Attacker), timeout end,
    ct:log("ssl:connect -> ~p~n attacker -> ~p", [Result, Observed]),
    case Result of
        {error, {missing_extension, _}} ->
            ok;
        {error, {tls_alert, {missing_extension, _}}} ->
            ok;
        {ok, Sock} ->
            ssl:close(Sock),
            ct:fail("Client accepted a TLS-1.3 ServerHello with no key_share "
                    "extension. Attacker observed ~p.", [Observed]);
        Other ->
            ct:fail({unexpected_connect_result, Other})
    end.

%%--------------------------------------------------------------------
tls13_reject_unoffered_key_share_group() ->
    [{doc, "A malicious/on-path server sends a (non-HRR) TLS-1.3 ServerHello "
      "with a key_share for a group the client did not send a key_share "
      "entry for. RFC 8446 4.2.8 requires the client to abort with "
      "illegal_parameter, and it must not crash with function_clause/badmatch "
      "(GH-12001). Both a group that is in the client's supported_groups, "
      "but has no key_share entry, and a group that is not supported at all "
      "must be rejected. The abort happens on the plaintext ServerHello, so "
      "the forged server only needs to send the ServerHello."}].
tls13_reject_unoffered_key_share_group(Config) when is_list(Config) ->
    ClientOpts0 = ssl_test_lib:ssl_options(client_rsa_verify_opts, Config),
    %% Only the most preferred group, x25519, gets a key_share entry
    ClientOpts = [{versions, ['tlsv1.3']},
                  {ciphers, ["TLS_AES_128_GCM_SHA256"]},
                  {supported_groups, [x25519, secp256r1]},
                  {server_name_indication, disable},
                  {active, false} | ClientOpts0],
    %% In supported_groups, but no key_share entry was sent for it
    SupportedNotOffered =
        {?TLS13_GROUP_SECP256R1, <<4, (crypto:strong_rand_bytes(64))/binary>>},
    %% Not in supported_groups at all
    NotSupported = {?TLS13_GROUP_X448, crypto:strong_rand_bytes(56)},
    ok = rogue_unoffered_key_share_group(ClientOpts, SupportedNotOffered),
    ok = rogue_unoffered_key_share_group(ClientOpts, NotSupported).

%% Forge a minimal TLS-1.3 ServerHello that selects TLS-1.3 but carries NO
%% key_share extension (only supported_versions). The client must abort on
%% this plaintext message, so no encrypted flight is needed.
rogue_tls13_no_key_share_server(LSock) ->
    {ok, Sock} = gen_tcp:accept(LSock, 5000),
    {?HANDSHAKE, CHHandshake} = rogue_read_record(Sock),
    SessionId = rogue_tls13_client_session_id(CHHandshake),
    SHBody = rogue_tls13_server_hello_body_no_key_share(SessionId),
    SHHandshake = rogue_handshake(?SERVER_HELLO, SHBody),
    ok = gen_tcp:send(Sock, rogue_record(?HANDSHAKE, SHHandshake)),
    Obs = rogue_observe(Sock),
    gen_tcp:close(Sock),
    Obs.

rogue_tls13_server_hello_body_no_key_share(SessionId) ->
    Random = crypto:strong_rand_bytes(32),
    %% supported_versions selecting TLS-1.3, and deliberately NO key_share.
    SVExt = <<?TLS13_SUPPORTED_VERSIONS_EXT:16, 2:16, 16#03, 16#04>>,
    Exts  = SVExt,
    <<16#03, 16#03, Random/binary,
      (byte_size(SessionId)), SessionId/binary,
      16#13, 16#01, 0,                                %% TLS_AES_128_GCM_SHA256, compression=null
      (byte_size(Exts)):16, Exts/binary>>.

%% Connect a real TLS-1.3 client to a raw-TCP attacker that answers with a
%% ServerHello carrying a key_share for Group, which the client did not
%% send a key_share entry for, and assert the mandated illegal_parameter.
rogue_unoffered_key_share_group(ClientOpts, {Group, KeyExchange}) ->
    {ok, LSock} = gen_tcp:listen(0, [binary, {active, false},
                                     {reuseaddr, true}, {packet, 0}]),
    {ok, Port} = inet:port(LSock),
    Parent = self(),
    Attacker = spawn_link(fun() ->
                                  Parent ! {attacker,
                                            rogue_tls13_unoffered_group_server(LSock, Group,
                                                                               KeyExchange)}
                          end),
    Result = ssl:connect("localhost", Port, ClientOpts, 5000),
    gen_tcp:close(LSock),
    Observed = receive {attacker, O} -> O after 5000 -> unlink(Attacker), timeout end,
    ct:log("group ~.16B: ssl:connect -> ~p~n attacker -> ~p", [Group, Result, Observed]),
    case Result of
        {error, {illegal_parameter, _}} ->
            ok;
        {error, {tls_alert, {illegal_parameter, _}}} ->
            ok;
        {ok, Sock} ->
            ssl:close(Sock),
            ct:fail("Client accepted a TLS-1.3 ServerHello with a key_share for "
                    "a group it did not offer a key_share for (group ~.16B). "
                    "Attacker observed ~p.", [Group, Observed]);
        Other ->
            ct:fail({unexpected_connect_result, Group, Other})
    end.

rogue_tls13_unoffered_group_server(LSock, Group, KeyExchange) ->
    {ok, Sock} = gen_tcp:accept(LSock, 5000),
    {?HANDSHAKE, CHHandshake} = rogue_read_record(Sock),
    SessionId = rogue_tls13_client_session_id(CHHandshake),
    SHBody = rogue_tls13_server_hello_body_group(SessionId, Group, KeyExchange),
    SHHandshake = rogue_handshake(?SERVER_HELLO, SHBody),
    ok = gen_tcp:send(Sock, rogue_record(?HANDSHAKE, SHHandshake)),
    Obs = rogue_observe(Sock),
    gen_tcp:close(Sock),
    Obs.

rogue_tls13_server_hello_body_group(SessionId, Group, KeyExchange) ->
    Random = crypto:strong_rand_bytes(32),
    SVExt  = <<?TLS13_SUPPORTED_VERSIONS_EXT:16, 2:16, 16#03, 16#04>>,
    KSData = <<Group:16, (byte_size(KeyExchange)):16, KeyExchange/binary>>,
    KSExt  = <<?TLS13_KEY_SHARE_EXT:16, (byte_size(KSData)):16, KSData/binary>>,
    Exts   = <<SVExt/binary, KSExt/binary>>,
    <<16#03, 16#03, Random/binary,
      (byte_size(SessionId)), SessionId/binary,
      16#13, 16#01, 0,                                %% TLS_AES_128_GCM_SHA256, compression=null
      (byte_size(Exts)):16, Exts/binary>>.

%% Drive a real TLS-1.3 verify_peer client against a raw-TCP attacker that
%% forges the full flight, and assert the mandated illegal_parameter alert.
rogue_tls13_psk(ClientOpts0, ExtraOpts) ->
    {ok, LSock} = gen_tcp:listen(0, [binary, {active, false},
                                     {reuseaddr, true}, {packet, 0}]),
    {ok, Port} = inet:port(LSock),
    Parent = self(),
    Attacker = spawn_link(fun() -> Parent ! {attacker, rogue_tls13_server(LSock)} end),
    ClientOpts = ExtraOpts ++
        [{versions, ['tlsv1.3']},
         {ciphers, ["TLS_AES_128_GCM_SHA256"]},
         {supported_groups, [x25519]},
         {server_name_indication, disable},
         {active, false} | ClientOpts0],
    Result = ssl:connect("localhost", Port, ClientOpts, 5000),
    gen_tcp:close(LSock),
    Observed = receive {attacker, O} -> O after 5000 -> unlink(Attacker), timeout end,
    ct:log("extra=~p~n ssl:connect -> ~p~n attacker -> ~p",
           [ExtraOpts, Result, Observed]),
    %% With a well-formed flight, a PATCHED client aborts with
    %% illegal_parameter in wait_sh (the unsolicited-PSK check). A
    %% VULNERABLE client instead accepts the unsolicited PSK, skips the
    %% certificate states and returns {ok, Socket} (verified: without the
    %% fix this case fails here with {ok,_}). The reason atom
    %% {unsolicited_pre_shared_key,_} is not rendered into the tls_alert
    %% description string, so we assert on the description + the fact that
    %% a vulnerable client connects.
    case Result of
        {error, {tls_alert, {illegal_parameter, _}}} ->
            ok;
        {ok, Sock} ->
            ssl:close(Sock),
            ct:fail("SERVER-AUTHENTICATION BYPASS: verify_peer client connected "
                    "to a certificate-less server that sent an unsolicited "
                    "pre_shared_key (extra ~p). Attacker observed ~p.",
                    [ExtraOpts, Observed]);
        Other ->
            ct:fail("Expected illegal_parameter for unsolicited pre_shared_key "
                    "(extra ~p); got ~p (attacker ~p)",
                    [ExtraOpts, Other, Observed])
    end.

tls13_reject_unsolicited_alpn() ->
    [{doc, "An on-path/malicious TLS-1.3 server sends an application_layer_"
      "protocol_negotiation extension in EncryptedExtensions while the client "
      "advertised no ALPN at all. RFC 8446 4.2 forbids a server from sending an "
      "extension the client did not offer; the client must abort with "
      "unsupported_extension. Defense-in-depth check in the 1.3 client "
      "(OTP-20486). The remaining server flight is otherwise well-formed so "
      "that only the unsolicited ALPN can be the reason for rejection."}].
tls13_reject_unsolicited_alpn(Config) when is_list(Config) ->
    %% NOTE: the client does NOT advertise alpn_advertised_protocols, so any
    %% ALPN in the server's EncryptedExtensions is unsolicited.
    ClientOpts0 = ssl_test_lib:ssl_options(client_rsa_verify_opts, Config),
    AlpnExt = rogue_alpn_extension(<<"unsolicited/1">>),
    {ok, LSock} = gen_tcp:listen(0, [binary, {active, false},
                                     {reuseaddr, true}, {packet, 0}]),
    {ok, Port} = inet:port(LSock),
    Parent = self(),
    Attacker = spawn_link(
                 fun() ->
                         O = rogue_tls13_server(LSock, #{psk => false,
                                                         ee_exts => AlpnExt}),
                         Parent ! {attacker, O}
                 end),
    ClientOpts = [{versions, ['tlsv1.3']},
                  {ciphers, ["TLS_AES_128_GCM_SHA256"]},
                  {supported_groups, [x25519]},
                  {server_name_indication, disable},
                  {active, false} | ClientOpts0],
    Result = ssl:connect("localhost", Port, ClientOpts, 5000),
    gen_tcp:close(LSock),
    Observed = receive {attacker, O} -> O after 5000 -> unlink(Attacker), timeout end,
    ct:log("ssl:connect -> ~p~n attacker -> ~p", [Result, Observed]),
    %% A patched client aborts with unsupported_extension when it decodes an
    %% ALPN it never advertised. A vulnerable/old client would instead accept
    %% the extension and connect.
    case Result of
        {error, {tls_alert, {unsupported_extension, _}}} ->
            ok;
        {ok, Sock} ->
            ssl:close(Sock),
            ct:fail("Client accepted an unsolicited ALPN extension and connected "
                    "(attacker observed ~p)", [Observed]);
        Other ->
            ct:fail("Expected unsupported_extension for unsolicited ALPN; got ~p "
                    "(attacker ~p)", [Other, Observed])
    end.

tls13_reject_unadvertised_alpn() ->
    [{doc, "A malicious TLS-1.3 server selects, in EncryptedExtensions, an ALPN "
      "protocol the client did advertise ALPN but did not offer this value. "
      "RFC 8446 4.2.1 requires the server to pick one of the offered protocols; "
      "the client must abort with illegal_parameter. Defense-in-depth check in "
      "the 1.3 client (OTP-20486), the not_advertised_alpn clause of "
      "validate_alpn/2. The rest of the server flight is well-formed so that "
      "only the unadvertised ALPN can be the reason for rejection."}].
tls13_reject_unadvertised_alpn(Config) when is_list(Config) ->
    %% The client advertises "offered/1"; the server answers with a different,
    %% unadvertised protocol.
    ClientOpts0 = ssl_test_lib:ssl_options(client_rsa_verify_opts, Config),
    AlpnExt = rogue_alpn_extension(<<"unadvertised/1">>),
    {ok, LSock} = gen_tcp:listen(0, [binary, {active, false},
                                     {reuseaddr, true}, {packet, 0}]),
    {ok, Port} = inet:port(LSock),
    Parent = self(),
    Attacker = spawn_link(
                 fun() ->
                         O = rogue_tls13_server(LSock, #{psk => false,
                                                         ee_exts => AlpnExt}),
                         Parent ! {attacker, O}
                 end),
    ClientOpts = [{versions, ['tlsv1.3']},
                  {ciphers, ["TLS_AES_128_GCM_SHA256"]},
                  {supported_groups, [x25519]},
                  {alpn_advertised_protocols, [<<"offered/1">>]},
                  {server_name_indication, disable},
                  {active, false} | ClientOpts0],
    Result = ssl:connect("localhost", Port, ClientOpts, 5000),
    gen_tcp:close(LSock),
    Observed = receive {attacker, O} -> O after 5000 -> unlink(Attacker), timeout end,
    ct:log("ssl:connect -> ~p~n attacker -> ~p", [Result, Observed]),
    %% A patched client aborts with illegal_parameter when the selected ALPN
    %% is not among the advertised ones. A vulnerable/old client would accept
    %% it and connect.
    case Result of
        {error, {tls_alert, {illegal_parameter, _}}} ->
            ok;
        {ok, Sock} ->
            ssl:close(Sock),
            ct:fail("Client accepted an unadvertised ALPN selection and connected "
                    "(attacker observed ~p)", [Observed]);
        Other ->
            ct:fail("Expected illegal_parameter for unadvertised ALPN; got ~p "
                    "(attacker ~p)", [Other, Observed])
    end.

%% Raw-TCP rogue TLS-1.3 server. No certificate. Sends a valid ServerHello +
%% CCS + encrypted {EncryptedExtensions, Finished} using the RFC 8446 7.1 key
%% schedule so that an UNPATCHED client would complete the handshake.
%%
%% The unsolicited-PSK flight: ServerHello echoes a pre_shared_key and the
%% EncryptedExtensions body is empty.
rogue_tls13_server(LSock) ->
    rogue_tls13_server(LSock, #{psk => true, ee_exts => <<>>}).

%% Generalised raw-TCP rogue TLS-1.3 server. Opts:
%%   psk     => whether the ServerHello echoes a pre_shared_key extension
%%   ee_exts => the raw extensions blob placed inside EncryptedExtensions
rogue_tls13_server(LSock, #{psk := Psk, ee_exts := EEExts}) ->
    {ok, Sock} = gen_tcp:accept(LSock, 5000),
    {?HANDSHAKE, CHHandshake} = rogue_read_record(Sock),
    ClientShare = rogue_tls13_client_x25519(CHHandshake),
    SessionId = rogue_tls13_client_session_id(CHHandshake),

    {ServerPub, ServerPriv} = crypto:generate_key(ecdh, x25519),
    SHBody = rogue_tls13_server_hello_body(ServerPub, SessionId, Psk),
    SHHandshake = rogue_handshake(?SERVER_HELLO, SHBody),

    %% RFC 8446 7.1 handshake secrets (transcript = ClientHello ++ ServerHello).
    Alg = sha256,
    HashLen = 32,
    Shared = crypto:compute_key(ecdh, ClientShare, ServerPriv, x25519),
    Zero = binary:copy(<<0>>, HashLen),
    EarlySecret = tls_v1:hkdf_extract(Alg, Zero, Zero),
    DerivedEarly = rogue_derive_secret(Alg, HashLen, EarlySecret, <<"derived">>, <<>>),
    HSSecret = tls_v1:hkdf_extract(Alg, DerivedEarly, Shared),
    Transcript0 = <<CHHandshake/binary, SHHandshake/binary>>,
    ServerHS = rogue_derive_secret(Alg, HashLen, HSSecret, <<"s hs traffic">>, Transcript0),
    Key = tls_v1:hkdf_expand_label(ServerHS, <<"key">>, <<>>, 16, Alg),
    IV  = tls_v1:hkdf_expand_label(ServerHS, <<"iv">>,  <<>>, 12, Alg),

    EE = <<?ENCRYPTED_EXTENSIONS, (byte_size(EEExts) + 2):24,
           (byte_size(EEExts)):16, EEExts/binary>>,
    Transcript1 = <<Transcript0/binary, EE/binary>>,
    FinKey = tls_v1:hkdf_expand_label(ServerHS, <<"finished">>, <<>>, HashLen, Alg),
    THash = crypto:hash(Alg, Transcript1),
    VerifyData = tls_v1:hmac_hash(Alg, FinKey, THash),
    Finished = <<?FINISHED, (byte_size(VerifyData)):24, VerifyData/binary>>,

    Inner = <<EE/binary, Finished/binary, ?HANDSHAKE>>,
    EncRecord = rogue_tls13_encrypt(Key, IV, 0, Inner),

    ok = gen_tcp:send(Sock, rogue_record(?HANDSHAKE, SHHandshake)),
    ok = gen_tcp:send(Sock, <<20, 3, 3, 1:16, 1>>),   %% ChangeCipherSpec
    ok = gen_tcp:send(Sock, EncRecord),

    Obs = rogue_observe(Sock),
    gen_tcp:close(Sock),
    Obs.

rogue_tls13_server_hello_body(ServerPub, SessionId, Psk) ->
    Random = crypto:strong_rand_bytes(32),
    SVExt  = <<?TLS13_SUPPORTED_VERSIONS_EXT:16, 2:16, 16#03, 16#04>>,
    KSData = <<?TLS13_GROUP_X25519:16, (byte_size(ServerPub)):16, ServerPub/binary>>,
    KSExt  = <<?TLS13_KEY_SHARE_EXT:16, (byte_size(KSData)):16, KSData/binary>>,
    PSKExt = case Psk of
                 true  -> <<?TLS13_PRE_SHARED_KEY_EXT:16, 2:16, 0:16>>;  %% selected_identity = 0
                 false -> <<>>
             end,
    Exts   = <<SVExt/binary, KSExt/binary, PSKExt/binary>>,
    %% RFC 8446 4.1.3: the ServerHello MUST echo the client's
    %% legacy_session_id, otherwise the client aborts with
    %% session_id_echo_mismatch before the pre_shared_key is examined.
    <<16#03, 16#03, Random/binary,
      (byte_size(SessionId)), SessionId/binary,
      16#13, 16#01, 0,                                %% TLS_AES_128_GCM_SHA256, compression=null
      (byte_size(Exts)):16, Exts/binary>>.

rogue_derive_secret(Alg, HashLen, Secret, Label, Messages) ->
    Hash = crypto:hash(Alg, Messages),
    tls_v1:hkdf_expand_label(Secret, Label, Hash, HashLen, Alg).

%% Encrypt one TLS-1.3 record (outer type application_data), RFC 8446 5.2.
rogue_tls13_encrypt(Key, IV, SeqNo, Inner) ->
    TagLen = 16,
    Len = byte_size(Inner) + TagLen,
    AAD = <<?APPLICATION_DATA, 3, 3, Len:16>>,
    Nonce = rogue_tls13_nonce(SeqNo, IV),
    {Enc, Tag} = crypto:crypto_one_time_aead(aes_128_gcm, Key, Nonce, Inner, AAD, TagLen, true),
    Payload = <<Enc/binary, Tag/binary>>,
    <<?APPLICATION_DATA, 3, 3, (byte_size(Payload)):16, Payload/binary>>.

rogue_tls13_nonce(SeqNo, IV) ->
    Padded = <<0:((byte_size(IV) - 8) * 8), SeqNo:64>>,
    crypto:exor(Padded, IV).

%% Parse client's legacy_session_id from the ClientHello handshake message.
rogue_tls13_client_session_id(CHHandshake) ->
    <<_HsType, _HsLen:24, Body/binary>> = CHHandshake,
    <<_LegacyVsn:16, _Random:32/binary, SidLen, Sid:SidLen/binary, _/binary>> = Body,
    Sid.

%% Parse client's x25519 key_share from the ClientHello handshake message.
rogue_tls13_client_x25519(CHHandshake) ->
    <<_HsType, _HsLen:24, Body/binary>> = CHHandshake,
    <<_LegacyVsn:16, _Random:32/binary, R0/binary>> = Body,
    <<SidLen, R1/binary>> = R0,
    <<_Sid:SidLen/binary, R2/binary>> = R1,
    <<CsLen:16, R3/binary>> = R2,
    <<_Cs:CsLen/binary, R4/binary>> = R3,
    <<CompLen, R5/binary>> = R4,
    <<_Comp:CompLen/binary, R6/binary>> = R5,
    <<_ExtsLen:16, Exts/binary>> = R6,
    rogue_tls13_find_key_share(Exts).

rogue_tls13_find_key_share(<<?TLS13_KEY_SHARE_EXT:16, ExtLen:16, ExtData:ExtLen/binary, _/binary>>) ->
    <<_SharesLen:16, Shares/binary>> = ExtData,
    rogue_tls13_find_x25519(Shares);
rogue_tls13_find_key_share(<<_Type:16, ExtLen:16, _ExtData:ExtLen/binary, Rest/binary>>) ->
    rogue_tls13_find_key_share(Rest);
rogue_tls13_find_key_share(<<>>) ->
    ct:fail(client_offered_no_key_share).

rogue_tls13_find_x25519(<<?TLS13_GROUP_X25519:16, KeLen:16, Ke:KeLen/binary, _/binary>>) ->
    Ke;
rogue_tls13_find_x25519(<<_Group:16, KeLen:16, _Ke:KeLen/binary, Rest/binary>>) ->
    rogue_tls13_find_x25519(Rest);
rogue_tls13_find_x25519(<<>>) ->
    ct:fail(client_offered_no_x25519_share).

%%--------------------------------------------------------------------
tls_tcp_error_propagation_in_active_mode() ->
    [{doc,"Test that process receives {ssl_error, Socket, closed} when tcp error ocurres"}].
tls_tcp_error_propagation_in_active_mode(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),

    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),

    Server  = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
					 {from, self()},
					 {mfa, {ssl_test_lib, no_result, []}},
					 {options, ServerOpts}]),
    Port = ssl_test_lib:inet_port(Server),
    {Client, SslSocket} = ssl_test_lib:start_client([return_socket,
                                                     {node, ClientNode}, {port, Port},
                                                     {host, Hostname},
                                                     {from, self()},
                                                     {mfa, {?MODULE, receive_msg, []}},
                                                     {options, ClientOpts}]),
    #sslsocket{connection_handler = Pid} = SslSocket,

    {status, _, _, StatusInfo} = sys:get_status(Pid),
    [_, _,_, _, Prop] = StatusInfo,
    State = ssl_test_lib:state(Prop),
    StaticEnv = State#state.static_env,
    Socket = StaticEnv#static_env.socket,
    %% Fake tcp error
    case proplists:get_value(transport, Config) of
        socket ->
            Pid ! {'$socket', Socket, abort, etimedout};
        _ ->
            Pid ! {tcp_error, Socket, etimedout}
    end,

    ssl_test_lib:check_result(Client, {ssl_closed, SslSocket}).

%%--------------------------------------------------------------------
tls_sup_shutdown() ->
    [{doc,"Test that terminate behaves correctly for exit(shutdown) as done by supervisor at application shutdown"}].
tls_sup_shutdown(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),

    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),

    Server  = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
					 {from, self()},
					 {mfa, {?MODULE, receive_msg, []}},
					 {options, ServerOpts}]),
    Port = ssl_test_lib:inet_port(Server),

    {_, #sslsocket{connection_handler = Pid}} = ssl_test_lib:start_client([return_socket,
                                                                   {node, ClientNode}, {port, Port},
                                                                   {host, Hostname},
                                                                   {from, self()},
                                                                   {mfa, {ssl_test_lib, no_result, []}},
                                                                   {options, [{active, false} | ClientOpts]}]),
    exit(Pid, shutdown),

    receive
        {Server, {ssl_closed, _}} ->
            ok;
        Msg ->
          ct:fail(Msg)
    end.

%%--------------------------------------------------------------------
tls_reject_warning_alert_in_initial_hs() ->
    [{doc,"Test sending warning ALERT instead of client hello"}].
tls_reject_warning_alert_in_initial_hs(Config) when is_list(Config) ->
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {_Clientnode, ServerNode, _Hostname} = ssl_test_lib:run_where(Config),
    {Major, Minor} = case ssl_test_lib:protocol_version(Config, tuple) of
                         ?TLS_1_3 ->
                             ?TLS_1_2;
                         Other ->
                             Other
                     end,

    Server  = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
					 {from, self()},
					 {mfa, {ssl_test_lib, no_result, []}},
					 {options, [{versions, [ssl_test_lib:protocol_version(Config)]} |
                                                    proplists:delete(versions, ServerOpts)]}]),
    Port = ssl_test_lib:inet_port(Server),
    {ok, Socket}  = gen_tcp:connect("localhost", Port, [{active, false}, binary]),
    NoRenegotiateAlert = <<?BYTE(?ALERT), ?BYTE(Major), ?BYTE(Minor), ?UINT16(2), ?BYTE(?WARNING), ?BYTE(?NO_RENEGOTIATION)>>,
    gen_tcp:send(Socket, NoRenegotiateAlert),
    UnexpectedMsgAlert = <<?BYTE(?ALERT), ?BYTE(Major), ?BYTE(Minor), ?UINT16(2), ?BYTE(?FATAL), ?BYTE(?UNEXPECTED_MESSAGE)>>,
    {ok, UnexpectedMsgAlert} = gen_tcp:recv(Socket, 7),
    {error, closed} = gen_tcp:recv(Socket, 0).

%%--------------------------------------------------------------------
tls_reject_fake_warning_alert_in_initial_hs() ->
    [{doc,"Test sending 'fake' warning ALERT covers different function clause pre TLS-1.3"}].
tls_reject_fake_warning_alert_in_initial_hs(Config) when is_list(Config) ->
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {_ClientNode, ServerNode, _Hostname} = ssl_test_lib:run_where(Config),
    {Major, Minor} = case ssl_test_lib:protocol_version(Config, tuple) of
                         ?TLS_1_3 ->
                             ?TLS_1_2;
                         Other ->
                             Other
                     end,
    Server  = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
					 {from, self()},
					 {mfa, {ssl_test_lib, no_result, []}},
					 {options, [{versions, [ssl_test_lib:protocol_version(Config)]} | ServerOpts]}]),
    Port = ssl_test_lib:inet_port(Server),
    {ok, Socket}  = gen_tcp:connect("localhost", Port, [{active, false}, binary]),
    NoRenegotiateAlert = <<?BYTE(?ALERT), ?BYTE(Major), ?BYTE(Minor), ?UINT16(2), ?BYTE(?WARNING), ?BYTE(?UNEXPECTED_MESSAGE)>>,
    gen_tcp:send(Socket, NoRenegotiateAlert),
    UnexpectedMsgAlert = <<?BYTE(?ALERT), ?BYTE(Major), ?BYTE(Minor), ?UINT16(2), ?BYTE(?FATAL), ?BYTE(?UNEXPECTED_MESSAGE)>>,
    {ok, UnexpectedMsgAlert} = gen_tcp:recv(Socket, 7),
    {error, closed} = gen_tcp:recv(Socket, 0).

%%--------------------------------------------------------------------
tls_app_data_in_initial_hs_state() ->
     [{doc,"Test sending application data instead of initial client hello. In TLS-1.3 application data can be sent",
       "in first round trip but not before client hello."}].
tls_app_data_in_initial_hs_state(Config) when is_list(Config) ->
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {_ClientNode, ServerNode, _Hostname} = ssl_test_lib:run_where(Config),
    Version = ssl_test_lib:protocol_version(Config, tuple),
    {Major, Minor} = case Version of
                         ?TLS_1_3 ->
                             ?TLS_1_2;
                         Other ->
                             Other
                     end,
    Server  = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
					 {from, self()},
					 {mfa, {ssl_test_lib, no_result, []}},
					 {options, [{versions, [ssl_test_lib:protocol_version(Config)]} | ServerOpts]}]),
    Port = ssl_test_lib:inet_port(Server),
    {ok, Socket}  = gen_tcp:connect("localhost", Port, [{active, false}, binary]),
    AppData = case Version of
                  ?TLS_1_3 ->
                      <<?BYTE(?APPLICATION_DATA), ?BYTE(3), ?BYTE(3), ?UINT16(4), ?BYTE($F), 
                        ?BYTE($O), ?BYTE($O), ?BYTE(?APPLICATION_DATA)>>;
                  _ ->
                     <<?BYTE(?APPLICATION_DATA), ?BYTE(Major), ?BYTE(Minor), 
                       ?UINT16(3), ?BYTE($F), ?BYTE($O), ?BYTE($O)>>
              end,
    gen_tcp:send(Socket, AppData),
    UnexpectedMsgAlert = <<?BYTE(?ALERT), ?BYTE(Major), ?BYTE(Minor), ?UINT16(2), 
                           ?BYTE(?FATAL), ?BYTE(?UNEXPECTED_MESSAGE)>>,
    {ok, UnexpectedMsgAlert} = gen_tcp:recv(Socket, 7),
    {error, closed} = gen_tcp:recv(Socket, 0).
%%--------------------------------------------------------------------
tls_13_reject_change_cipher_spec_as_first_msg() ->
     [{doc,"change_cipher_spec messages can be sent in TLS-1.3 middlebox_comp_mode, but can not be sent as first msg"}].
tls_13_reject_change_cipher_spec_as_first_msg(Config) when is_list(Config) ->
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {_ClientNode, ServerNode, _Hostname} = ssl_test_lib:run_where(Config),
    Server  = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
                                         {from, self()},
                                         {mfa, {ssl_test_lib, no_result, []}},
                                         {options, [{versions, [ssl_test_lib:protocol_version(Config)]} | ServerOpts]}]),
    Port = ssl_test_lib:inet_port(Server),
    {ok, Socket}  = gen_tcp:connect("localhost", Port, [{active, false}, binary]),
    ChangeCipherSpec = <<?BYTE(?CHANGE_CIPHER_SPEC), ?BYTE(3), ?BYTE(3),
                         ?UINT16(1), ?BYTE(?CHANGE_CIPHER_SPEC_PROTO)>>,
    gen_tcp:send(Socket, ChangeCipherSpec),
    UnexpectedMsgAlert = <<?BYTE(?ALERT), ?BYTE(3), ?BYTE(3), ?UINT16(2),
                           ?BYTE(?FATAL), ?BYTE(?UNEXPECTED_MESSAGE)>>,
    {ok, UnexpectedMsgAlert} = gen_tcp:recv(Socket, 7),
    {error, closed} = gen_tcp:recv(Socket, 0).

%%--------------------------------------------------------------------
tls_13_middlebox_reject_change_cipher_spec_as_first_msg() ->
     [{doc,"change_cipher_spec messages can be sent in TLS-1.3 middlebox_comp_mode, but can not be sent as first msg"}].
tls_13_middlebox_reject_change_cipher_spec_as_first_msg(Config) when is_list(Config) ->
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {_ClientNode, ServerNode, _Hostname} = ssl_test_lib:run_where(Config),
    Server  = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
                                         {from, self()},
                                         {mfa, {ssl_test_lib, no_result, []}},
                                         {options, [{middlebox_comp_mode, false},
                                                    {versions, [ssl_test_lib:protocol_version(Config)]}
                                                   | ServerOpts]}]),
    Port = ssl_test_lib:inet_port(Server),
    {ok, Socket}  = gen_tcp:connect("localhost", Port, [{active, false}, binary]),
    ChangeCipherSpec = <<?BYTE(?CHANGE_CIPHER_SPEC), ?BYTE(3), ?BYTE(3),
                         ?UINT16(1), ?BYTE(?CHANGE_CIPHER_SPEC_PROTO)>>,
    gen_tcp:send(Socket, ChangeCipherSpec),
    UnexpectedMsgAlert = <<?BYTE(?ALERT), ?BYTE(3), ?BYTE(3), ?UINT16(2),
                           ?BYTE(?FATAL), ?BYTE(?UNEXPECTED_MESSAGE)>>,
    {ok, UnexpectedMsgAlert} = gen_tcp:recv(Socket, 7),
    {error, closed} = gen_tcp:recv(Socket, 0).
%%--------------------------------------------------------------------
peername() ->
    [{doc,"Test API function peername/1"}].

peername(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    Server = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
					{from, self()},
			   {mfa, {ssl, peername, []}},
			   {options, ServerOpts}]),
    Port = ssl_test_lib:inet_port(Server),
    Client = ssl_test_lib:start_client([{node, ClientNode}, {port, Port},
					{host, Hostname},
					{from, self()},
					{mfa, {ssl, peername, []}},
					{options, [{port, 0} | ClientOpts]}]),

    ClientPort = ssl_test_lib:inet_port(Client),
    ServerIp = ssl_test_lib:node_to_hostip(ServerNode, server),
    ClientIp = ssl_test_lib:node_to_hostip(ClientNode, client),
    ServerMsg = {ok, {ClientIp, ClientPort}},
    ClientMsg = {ok, {ServerIp, Port}},

    ?CT_LOG("Client ~p  Server ~p ~n", [Client, Server]),

    ssl_test_lib:check_result(Server, ServerMsg, Client, ClientMsg),

    ssl_test_lib:close(Server),
    ssl_test_lib:close(Client).

%%--------------------------------------------------------------------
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
    ServerIp = ssl_test_lib:node_to_hostip(ServerNode, server),
    ClientIp = ssl_test_lib:node_to_hostip(ClientNode, client),
    ServerMsg = {ok, {ServerIp, Port}},
    ClientMsg = {ok, {ClientIp, ClientPort}},

    ?CT_LOG("Client ~p  Server ~p ~n", [Client, Server]),

    ssl_test_lib:check_result(Server, ServerMsg, Client, ClientMsg),

    ssl_test_lib:close(Server),
    ssl_test_lib:close(Client).
%%--------------------------------------------------------------------
tls_server_handshake_timeout() ->
    [{doc,"Test server handshake timeout"}].

tls_server_handshake_timeout(Config) ->
    process_flag(trap_exit, true),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {_, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    check_connection_processes(0),
    Server = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
					{from, self()},
					{timeout, 5000},
					{mfa, {ssl_test_lib,
					       no_result_msg, []}},
					{options, ServerOpts}]),
    Port = ssl_test_lib:inet_port(Server),
    {ok, CSocket} = gen_tcp:connect(Hostname, Port, [binary, {active, true}]),

    receive
	{tcp_closed, CSocket} ->
	    ssl_test_lib:check_result(Server, {error, timeout}),
	    receive
		{'EXIT', Server, _} -> check_connection_processes(0)
	    end
    end.

%%--------------------------------------------------------------------
transport_close() ->
    [{doc, "Test what happens if socket is closed on TCP level after a while of normal operation"}].
transport_close(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    Server =
	ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
				   {from, self()},
				   {mfa, {ssl_test_lib, send_recv_result, []}},
				   {options,  [{active, false} | ServerOpts]}]),
    Port = ssl_test_lib:inet_port(Server),

    {ok, Socket} = case proplists:get_value(transport, Config) of
                       socket ->
                           rpc:call(ClientNode, tls_socket_tcp, connect,
                                    [Hostname,Port,[binary, {active, false}], infinity]);
                       _ ->
                           rpc:call(ClientNode, gen_tcp, connect,
                                    [Hostname,Port,[binary, {active, false}]])
                   end,

    {ok, SslS} = rpc:call(ClientNode, ssl, connect,
			  [Socket,[{active, false}|ClientOpts]]),

    ?CT_LOG("Server ~p ~n", [Server]),
    ok = ssl:send(SslS, "Hello world"),
    {ok,<<"Hello world">>} = ssl:recv(SslS, 11),
    case proplists:get_value(transport, Config) of
        socket ->
            socket:close(Socket);
        _ ->
            gen_tcp:close(Socket)
    end,
    {error, _} = ssl:send(SslS, "Hello world").

%%--------------------------------------------------------------------
transport_close_in_inital_hello() ->
    [{doc, "Test what happens if server dies after calling transport_accept but before initiating handshake."}].
transport_close_in_inital_hello(Config) when is_list(Config) ->
    _ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {_, _, Hostname} = ssl_test_lib:run_where(Config),
    process_flag(trap_exit, true),

    Testcase = self(),

    Acceptor = spawn_link(fun() ->
                                  {ok, Listen} = ssl:listen(0, ServerOpts),
                                  {ok, {_, Port}} = ssl:sockname(Listen),
                                  Testcase ! {port, Port},
                                  {ok, _Accept} = ssl:transport_accept(Listen),
                                  receive
                                      die -> ok
                                  end
                          end),
    Port =  receive
                {port, Port0} ->
                    Port0
            end,

    Connector = spawn_link(fun() ->
                                   {ok, _} = ssl:connect(Hostname, Port,
                                                         [{verify, verify_none}],
                                                         infinity
                                                        )
                           end),


    check_connection_processes(2),

    Acceptor ! die,

    receive
         {'EXIT', Acceptor, _} ->
            ok
    end,
    receive
        {'EXIT', Connector, _} ->
            ok
    end,
    check_connection_processes(0).

check_connection_processes(N) ->
    check_connection_processes(whereis(tls_connection_sup), N, 5).

check_connection_processes(Sup, N, 0) ->
    N = count_children(supervisors, Sup);
check_connection_processes(Sup, N, M) ->
    case count_children(supervisors, Sup) of
        N ->
            ok;
        _ ->
            ct:sleep(500),
            check_connection_processes(Sup, N, M-1)
    end.

%%--------------------------------------------------------------------
emulated_options() ->
    [{doc,"Test API function getopts/2 and setopts/2"}].

emulated_options(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    Values = [{mode, list}, {packet, 0}, {header, 0},
              {active, true},
              {high_watermark, 10_000}, {low_watermark, 4096}],
    %% High and low watermark is emulated on sockets

    %% Shall be the reverse order of Values!
    Options = [low_watermark, high_watermark, active, header, packet, mode],

    NewValues = [{mode, binary}, {active, once}, {high_watermark, 12_000}, {low_watermark, 6_000}],
    %% Shall be the reverse order of NewValues!
    NewOptions = [low_watermark, high_watermark, active, mode],

    Server = ssl_test_lib:start_server(
               [{node, ServerNode}, {port, 0},
                {from, self()},
                {mfa, {?MODULE, tls_socket_options_result,
                       [Options, Values, NewOptions, NewValues]}},
                {options, [{high_watermark, 10_000}|ServerOpts]}]),
    Port = ssl_test_lib:inet_port(Server),
    Client = ssl_test_lib:start_client(
               [{node, ClientNode}, {port, Port},
                {host, Hostname},
                {from, self()},
                {mfa, {?MODULE, tls_socket_options_result,
                       [Options, Values, NewOptions, NewValues]}},
                {options, [{high_watermark, 10_000}|ClientOpts]}]),

    ssl_test_lib:check_result(Server, ok, Client, ok),

    ssl_test_lib:close(Server),

    {ok, Listen} = ssl:listen(0, ServerOpts),
    {ok,[{mode,list}]} = ssl:getopts(Listen, [mode]),
    ok = ssl:setopts(Listen, [{mode, binary}]),
    {ok,[{mode, binary}]} = ssl:getopts(Listen, [mode]),
    {ok,[{recbuf, _}]} = ssl:getopts(Listen, [recbuf]),
    ssl:close(Listen).

accept_pool() ->
    [{doc,"Test having an accept pool."}].
accept_pool(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),

    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    Server0 = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
					{from, self()},
					{accepters, 3},
					{mfa, {ssl_test_lib, send_recv_result_active, []}},
					{options, ServerOpts}]),
    Port = ssl_test_lib:inet_port(Server0),
    [Server1, Server2] = ssl_test_lib:accepters(2),

    Client0 = ssl_test_lib:start_client([{node, ClientNode}, {port, Port},
					 {host, Hostname},
					 {from, self()},
					 {mfa, {ssl_test_lib, send_recv_result_active, []}},
					 {options, ClientOpts}
					]),

    Client1 = ssl_test_lib:start_client([{node, ClientNode}, {port, Port},
					 {host, Hostname},
					 {from, self()},
					 {mfa, {ssl_test_lib, send_recv_result_active, []}},
					 {options, ClientOpts}
					]),

    Client2 = ssl_test_lib:start_client([{node, ClientNode}, {port, Port},
					 {host, Hostname},
					 {from, self()},
					 {mfa, {ssl_test_lib, send_recv_result_active, []}},
					 {options, ClientOpts}
					]),

    ssl_test_lib:check_ok([Server0, Server1, Server2, Client0, Client1, Client2]),

    ssl_test_lib:close(Server0),
    ssl_test_lib:close(Server1),
    ssl_test_lib:close(Server2),
    ssl_test_lib:close(Client0),
    ssl_test_lib:close(Client1),
    ssl_test_lib:close(Client2).

%%--------------------------------------------------------------------
reuseaddr() ->
    [{doc,"Test reuseaddr option"}].

reuseaddr(Config) when is_list(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    Server =
	ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
				   {from, self()},
				   {mfa, {ssl_test_lib, no_result, []}},
				   {options,  [{active, false}, {reuseaddr, true}| ServerOpts]}]),
    Port = ssl_test_lib:inet_port(Server),
    Client =
	ssl_test_lib:start_client([{node, ClientNode}, {port, Port},
				   {host, Hostname},
				   {from, self()},
				   {mfa, {ssl_test_lib, no_result, []}},
				   {options, [{active, false} | ClientOpts]}]),
    ssl_test_lib:close(Server),
    ssl_test_lib:close(Client),

    Server1 =
	ssl_test_lib:start_server([{node, ServerNode}, {port, Port},
				   {from, self()},
				   {mfa, {ssl_test_lib, send_recv_result, []}},
				   {options,  [{active, false}, {reuseaddr, true} | ServerOpts]}]),
    Client1 =
	ssl_test_lib:start_client([{node, ClientNode}, {port, Port},
				   {host, Hostname},
				   {from, self()},
				   {mfa, {ssl_test_lib, send_recv_result, []}},
				   {options, [{active, false} | ClientOpts]}]),

    ssl_test_lib:check_result(Server1, ok, Client1, ok),
    ssl_test_lib:close(Server1),
    ssl_test_lib:close(Client1).

%%--------------------------------------------------------------------
tls_password_correct() ->
    [{doc, "Test that connection is possible with a correct password"}].
tls_password_correct(Config) when is_list(Config) ->
    F = fun (P) ->
                ProtectedClientOpts = ssl_test_lib:ssl_options(client_protected_rsa_opts, Config),
                ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),

                {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
                Server = ssl_test_lib:start_server([{node, ServerNode}, {port, 0},
                                                    {from, self()},
                                                    {mfa, {ssl_test_lib, send_recv_result, []}},
                                                    {options, [{active, false} | ServerOpts]}]),
                Port = ssl_test_lib:inet_port(Server),
                Client = ssl_test_lib:start_client([{node, ClientNode}, {port, Port},
                                                    {host, Hostname},
                                                    {from, self()},
                                                    {mfa,
                                                     {ssl_test_lib, send_recv_result, []}},
                                                    {options,
                                                     [{verify, verify_none},
                                                      {active, false},
                                                      {password, P} | ProtectedClientOpts]}]),
                ssl_test_lib:check_result(Server, ok, Client, ok),
                ssl_test_lib:close(Server),
                ssl_test_lib:close(Client)
        end,
    F(?CORRECT_PASSWORD),
    F(fun() -> ?CORRECT_PASSWORD end).

%%--------------------------------------------------------------------
tls_password_incorrect() ->
    [{doc, "Test that connection is not possible with wrong password"}].
tls_password_incorrect(Config) when is_list(Config) ->
    F = fun (P) ->
                ProtectedClientOpts = ssl_test_lib:ssl_options(client_protected_rsa_opts, Config),
                ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),

                {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
                Server = ssl_test_lib:start_server_error([{node, ServerNode}, {port, 0},
                                                          {from, self()},
                                                          {mfa, ssl_test_lib, no_result},
                                                          {options, [{active, false} | ServerOpts]}]),
                Port = ssl_test_lib:inet_port(Server),
                Client = ssl_test_lib:start_client_error([{node, ClientNode}, {port, Port},
                                                          {host, Hostname},
                                                          {from, self()},
                                                          {mfa, ssl_test_lib, no_result},
                                                          {options,
                                                           [{active, false},
                                                            {verify, verify_none},
                                                            {password, P} | ProtectedClientOpts]}]),
                Results = ssl_test_lib:get_result([Server, Client]),
                Pred = fun({Pid, {error, closed}}) ->
                               Server == Pid;
                          ({Pid, {error, {options, {keyfile, _, {error, _}}}}}) ->
                               Client == Pid;
                          (_) -> false
                       end,
                true = lists:all(Pred, Results)
        end,
    F(?INCORRECT_PASSWORD),
    F(fun() -> ?INCORRECT_PASSWORD end).

%%--------------------------------------------------------------------
tls_password_badarg() ->
    [{doc, "Test that connection is not possible with badarg password"}].
tls_password_badarg(Config) when is_list(Config) ->
    F = fun (P, ServerError, ClientError) ->
                ProtectedClientOpts = ssl_test_lib:ssl_options(client_protected_rsa_opts, Config),
                ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
                {ClientNode, ServerNode, Hostname} = ssl_test_lib:run_where(Config),
                Server = ssl_test_lib:start_server_error([{node, ServerNode}, {port, 0},
                                                          {from, self()},
                                                          {mfa, ssl_test_lib, no_result},
                                                          {timeout, 100},
                                                          {options, [{active, false} | ServerOpts]}]),
                Port = ssl_test_lib:inet_port(Server),
                Client = ssl_test_lib:start_client_error([{node, ClientNode}, {port, Port},
                                                          {host, Hostname},
                                                          {from, self()},
                                                          {mfa, ssl_test_lib, no_result},
                                                          {options,
                                                           [{active, false},
                                                            {verify, verify_none},
                                                            {password, P} | ProtectedClientOpts]}]),
                ssl_test_lib:check_result(Server, ServerError, Client, ClientError)
        end,
    %% {options error comes from ssl app
    F(?BADARG_PASSWORD, {error, timeout},
      {error, {options, {password, ?BADARG_PASSWORD}}}),
    %% {keyfile, badarg} error comes from crypto:macN, also handhsake is initiated
    %% so different server error is observed
    F(fun() -> ?BADARG_PASSWORD end, {error, closed},
      {error, {keyfile,badarg}}).

%%--------------------------------------------------------------------
signature_algs() ->
    [{doc, "Check that listing of signature algorithms for different version and configure combinations"}].
signature_algs(Config) when is_list(Config) ->
    %% The default list holds scheme atoms only, legacy {Hash, Sign} tuples
    %% would duplicate wire values that the scheme atoms already cover.
    true = [] =/= ssl:signature_algs(default, 'tlsv1.3'),
    true = [] == [Alg || Alg <- ssl:signature_algs(default, 'tlsv1.3'), is_tuple(Alg)],
    true = [] == [Alg || Alg <- ssl:signature_algs(exclusive, 'tlsv1.3'), is_tuple(Alg)],
    true = ssl:signature_algs(exclusive, 'tlsv1.3') =/=  ssl:signature_algs(exclusive, 'tlsv1.2'),
    true = length(ssl:signature_algs(default, 'tlsv1.2')) <
        length(ssl:signature_algs(all, 'tlsv1.2')),
    TLS_1_3_All = ssl:signature_algs(all, 'tlsv1.3'),
    true = lists:member(rsa_pkcs1_sha512, TLS_1_3_All) andalso (not lists:member({sha512, rsa}, TLS_1_3_All)),
    true = lists:member(rsa_pkcs1_sha384, TLS_1_3_All) andalso (not lists:member({sha384, rsa}, TLS_1_3_All)),
    true = lists:member(rsa_pkcs1_sha256, TLS_1_3_All) andalso (not lists:member({sha256, rsa}, TLS_1_3_All)),
    true = lists:member(rsa_pkcs1_sha1, TLS_1_3_All) andalso (not lists:member({sha, rsa}, TLS_1_3_All)),
    true = lists:member(ecdsa_sha1, TLS_1_3_All) andalso (not lists:member({sha, ecdsa}, TLS_1_3_All)),
    TLS_1_2_All = ssl:signature_algs(all, 'tlsv1.2'),
    true = (not lists:member(rsa_pkcs1_sha512, TLS_1_2_All)) andalso lists:member({sha512, rsa}, TLS_1_2_All),
    true = (not lists:member(rsa_pkcs1_sha384, TLS_1_2_All)) andalso lists:member({sha384, rsa}, TLS_1_2_All),
    true = (not lists:member(rsa_pkcs1_sha256, TLS_1_2_All)) andalso lists:member({sha256, rsa}, TLS_1_2_All),
    true = (not lists:member(rsa_pkcs1_sha1, TLS_1_2_All)) andalso lists:member({sha, rsa}, TLS_1_2_All),
    true = (not lists:member(ecdsa_sha1, TLS_1_2_All)) andalso lists:member({sha, ecdsa}, TLS_1_2_All),
    All = ssl_cipher:signature_schemes_1_2(ssl:signature_algs(default, 'tlsv1.3')),
    true = length(All) == length(lists:uniq(All)).

%%--------------------------------------------------------------------
%% Internal functions ------------------------------------------------
%%--------------------------------------------------------------------

local_listen(socket, Path) ->
    {ok, Listen} = socket:open(local, stream),
    ok = socket:bind(Listen, #{family => local, path => Path}),
    ok = socket:listen(Listen),
    Listen;
local_listen(_, Path) ->
    {ok, Listen} = gen_tcp:listen(0, [binary, {active, false}, {ifaddr, {local, Path}}]),
    Listen.

local_accept(socket, Listen) ->
    {ok, Socket} = socket:accept(Listen),
    Socket;
local_accept(_, Listen) ->
    {ok, Socket} = gen_tcp:accept(Listen),
    Socket.

local_connect(socket, Path) ->
    {ok, Socket} = socket:open(local, stream),
    ok = socket:connect(Socket, #{family => local, path => Path}),
    Socket;
local_connect(_, Path) ->
    {ok, Socket} = gen_tcp:connect({local, Path}, 0, [binary, {active, false}]),
    Socket.

upgrade_result(Socket) ->
    ssl:setopts(Socket, [{active, true}]),
    ok = ssl:send(Socket, "Hello world"),
    %% Make sure binary is inherited from tcp socket and that we do
    %% not get the list default!
    <<"Hello world">> = ssl_test_lib:active_recv(Socket, length("Hello world")),
    ok.

upgrade_result_new_opts(Socket) ->
    ssl:setopts(Socket, [{active, true}]),
    ok = ssl:send(Socket, "Hello world"),
    %% Make sure list option set in ssl:connect/handshake overrides
    %% previous gen_tcp socket option that was set to binary.
    "Hello world" =  ssl_test_lib:active_recv(Socket, length("Hello world")),
    ok.

tls_downgrade_result(Socket, Pid) ->
    ok = ssl_test_lib:send_recv_result(Socket),
    Pid ! {self(), ready},
    receive
        go ->
            ok
    end,
    case ssl:close(Socket, {self(), 10000})  of
        {ok, {'$socket', _} = TCPSocket} ->
            ok = socket:send(TCPSocket, <<"Downgraded">>),
            {ok, <<"Downgraded">>} = socket:recv(TCPSocket, length("Downgraded")),
            ok;
        {ok, {'$socket', _} = TCPSocket, Bin} ->
            ok = socket:send(TCPSocket, <<"Downgraded">>),
            <<"Downgraded">> = Bin,
            ok;
	{ok, TCPSocket} ->
            inet:setopts(TCPSocket, [{active, true}]),
	    gen_tcp:send(TCPSocket, "Downgraded"),
            <<"Downgraded">> = active_tcp_recv(TCPSocket, length("Downgraded")),
            ok;
	{ok, TCPSocket, Bin} ->
	    gen_tcp:send(TCPSocket, "Downgraded"),
            <<"Downgraded">> = Bin,
            ok;
	{error, timeout} ->
	    ct:comment("Timed out, downgrade aborted"),
	    ok;
	Fail ->
            ct:fail(Fail)
    end.

peer_close_notify_server(Socket, Data) ->
    ok = ssl:send(Socket, Data),
    %% Downgrade close: sends close_notify and keeps the transport open
    %% while waiting for the peer's close_notify. The short timeout keeps
    %% a failing test from leaving the server process blocked for long;
    %% when the test passes, the close returns at once.
    case ssl:close(Socket, {self(), 3000}) of
        {ok, _} -> {downgraded, ok};
        Other -> {downgraded, Other}
    end.

tls_shutdown_result(Socket, server) ->
    ok = ssl:send(Socket, "Hej"),
    ok = ssl:shutdown(Socket, write),
    {ok, "Hej hopp"} = ssl:recv(Socket, 8),
    ok;

tls_shutdown_result(Socket, client) ->
    ok = ssl:send(Socket, "Hej hopp"),
    ok = ssl:shutdown(Socket, write),
    {ok, "Hej"} = ssl:recv(Socket, 3),
    ok.

tls_shutdown_write_result(Socket, server) ->
    ct:sleep(?SLEEP),
    ssl:shutdown(Socket, write);
tls_shutdown_write_result(Socket, client) ->
    ssl:recv(Socket, 0).

tls_shutdown_both_result(Socket, server) ->
    ct:sleep(?SLEEP),
    ssl:shutdown(Socket, read_write);
tls_shutdown_both_result(Socket, client) ->
    ssl:recv(Socket, 0).

tls_closed_in_active_once_loop(Socket) ->
    case ssl:setopts(Socket, [{active, once}]) of
        ok ->
            receive
                {ssl, Socket, _} ->
                    tls_closed_in_active_once_loop(Socket);
                {ssl_closed, Socket} ->
                    ok
            end;
        {error, closed} ->
            {error, ssl_setopt_failed}
    end.

%% Returns a passive client socket with {exit_on_close, false} whose peer has
%% sent "Hej" and then a TCP FIN without close_notify, with the close already
%% received by the connection process while no recv was pending. The peer
%% can still read: send it {From, recv, Length} and it replies
%% {Peer, ssl:recv/3 result}.
tls_closed_in_passive_setup(Config) ->
    ClientOpts = ssl_test_lib:ssl_options(client_rsa_opts, Config),
    ServerOpts = ssl_test_lib:ssl_options(server_rsa_opts, Config),
    {_ClientNode, _ServerNode, Hostname} = ssl_test_lib:run_where(Config),
    {ok, Listen} = ssl:listen(0, [{active, false}, {mode, list} | ServerOpts]),
    {ok, {_, Port}} = ssl:sockname(Listen),
    Self = self(),
    Server = spawn_link(
               fun() ->
                       {ok, TSocket} = ssl:transport_accept(Listen),
                       {ok, ServerSocket} = ssl:handshake(TSocket),
                       ok = ssl:send(ServerSocket, "Hej"),
                       ok = ssl:shutdown(ServerSocket, write),
                       Self ! {self(), peer_closed},
                       tls_closed_in_passive_peer(ServerSocket, Listen)
               end),
    {ok, Socket} = ssl:connect(Hostname, Port, [{active, false}, {mode, list},
                                                {exit_on_close, false} | ClientOpts]),
    receive {Server, peer_closed} -> ok end,
    ct:sleep(?SLEEP),
    {Socket, Server}.

tls_closed_in_passive_peer(Socket, Listen) ->
    receive
        {From, recv, Length} ->
            From ! {self(), ssl:recv(Socket, Length, 2000)},
            tls_closed_in_passive_peer(Socket, Listen);
        stop ->
            ssl:close(Listen)
    end.

tls_closed_in_passive_cleanup(Socket, Server) ->
    ssl:close(Socket),
    unlink(Server),
    Server ! stop.

tls_closed_in_passive_recv_loop(Socket, Acc) ->
    case ssl:recv(Socket, 0, 2000) of
        {ok, Data} ->
            tls_closed_in_passive_recv_loop(Socket, Acc ++ Data);
        {error, closed} ->
            {ok, Acc};
        Other ->
            {Other, Acc}
    end.

tls_closed_in_passive_active_once_loop(Socket, Acc) ->
    ok = ssl:setopts(Socket, [{active, once}]),
    receive
        {ssl, Socket, Data} ->
            tls_closed_in_passive_active_once_loop(Socket, Acc ++ Data);
        {ssl_closed, Socket} ->
            {ok, Acc}
    after 2000 ->
            {no_ssl_closed, Acc}
    end.

receive_msg(_) ->
    receive
	Msg ->
	   Msg
    end.

tls_socket_options_result(Socket, Options, DefaultValues, NewOptions, NewValues) ->
    %% Test get/set emulated opts
    {ok, DefaultValues} = ssl:getopts(Socket, Options),
    ssl:setopts(Socket, NewValues),
    {ok, NewValues} = ssl:getopts(Socket, NewOptions),
    %% Test get/set inet opts
    {ok,[{nodelay,false}]} = ssl:getopts(Socket, [nodelay]),
    ssl:setopts(Socket, [{nodelay, true}]),
    {ok,[{nodelay, true}]} = ssl:getopts(Socket, [nodelay]),
    {ok, All} = ssl:getopts(Socket, []),
    ?CT_LOG("All opts ~p~n", [All]),
    ok.

active_tcp_recv(Socket, N) ->
    active_tcp_recv(Socket, N, []).

active_tcp_recv(_Socket, 0, Acc) ->
    Acc;
active_tcp_recv(Socket, N, Acc) ->
    receive
	{tcp, Socket, Bytes} ->
            active_tcp_recv(Socket, N-size(Bytes),  Acc ++ Bytes)
    end.

tls_monitor_listen_opts('tlsv1.3', Opts) ->
    [{session_tickets, stateful} | Opts];
tls_monitor_listen_opts(_, Opts) ->
    Opts.

tls_monitor_client_opts('tlsv1.3', Opts) ->
    [{session_tickets, auto} | Opts];
tls_monitor_client_opts(_, Opts) ->
    Opts.

session_info('tlsv1.3') ->
    count_children(workers, tls_server_session_ticket_sup);
session_info(_) ->
    count_children(workers, ssl_server_session_cache_sup).

count_children(ChildType, SupRef) ->
    proplists:get_value(ChildType, supervisor:count_children(SupRef)).


new_versions('tlsv1.3') ->
    ['tlsv1.2'];
new_versions('tlsv1.2') ->
    ['tlsv1.1'];
new_versions('tlsv1.1') ->
    ['tlsv1'];
new_versions('tlsv1') ->
    ['tlsv1'].
