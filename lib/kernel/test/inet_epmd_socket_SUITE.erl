%%
%% %CopyrightBegin%
%%
%% SPDX-License-Identifier: Apache-2.0
%%
%% Copyright 2026 Xinfiniin <31664182+Ayubteno@users.noreply.github.com>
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
-module(inet_epmd_socket_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").

-export([all/0, init_per_testcase/2, end_per_testcase/2]).
-export([check_ip_same_subnet/1, check_ip_off_subnet/1]).

all() ->
    [check_ip_same_subnet, check_ip_off_subnet].

init_per_testcase(_Case, Config) ->
    Old = application:get_env(kernel, check_ip),
    application:set_env(kernel, check_ip, true),
    [{old_check_ip, Old} | Config].

end_per_testcase(_Case, Config) ->
    case proplists:get_value(old_check_ip, Config) of
        undefined ->
            application:unset_env(kernel, check_ip);
        {ok, Old} ->
            application:set_env(kernel, check_ip, Old)
    end,
    ok.

%% Loopback is 127.0.0.1/8 on every platform, which makes it a
%% deterministic subnet for these checks: the same-subnet peer is
%% accepted and a peer from a different /8 must be rejected.
check_ip_same_subnet(_Config) ->
    ?assertEqual(ok, inet_epmd_socket:check_ip({127,0,0,1}, {127,0,0,99})).

check_ip_off_subnet(_Config) ->
    ?assertExit(shutdown, inet_epmd_socket:check_ip({127,0,0,1}, {8,8,8,8})).
