%%
%% %CopyrightBegin%
%%
%% SPDX-License-Identifier: Apache-2.0
%%
%% Copyright Ericsson AB 2026. All Rights Reserved.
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

-module(nif_bigint_SUITE_data).
-export([run_tests/0,
         nif_inspect_bigint/1,
         nif_get_bigint_binary/1,
         nif_make_bigint_binary/2,
         nif_make_bigint_bytes/2]).

-nifs([nif_inspect_bigint/1,
       nif_get_bigint_binary/1,
       nif_make_bigint_binary/2,
       nif_make_bigint_bytes/2]).

run_tests() ->
    case erlang:load_nif("./nif_bigint_SUITE_data", 0) of
        ok -> ok;
        Error -> io:format("Failed to load NIF: ~p~n", [Error])
    end,
    io:format("=== Bigint NIF API Tests ===~n", []),
    test_inspect_small(),
    test_inspect_negative(),
    test_make_bigint(),
    test_roundtrip(),
    io:format("=== All tests completed ===~n", []).

test_inspect_small() ->
    io:format("Testing inspect_bigint(255)...", []),
    R1 = nif_inspect_bigint(255),
    case R1 of
        {1, <<255>>} -> io:format(" PASSED~n", []);
        _ -> io:format(" FAILED: Got ~p~n", [R1])
    end,

    io:format("Testing inspect_bigint(256)...", []),
    R2 = nif_inspect_bigint(256),
    case R2 of
        {1, <<1, 0>>} -> io:format(" PASSED~n", []);
        _ -> io:format(" FAILED: Got ~p~n", [R2])
    end.

test_inspect_negative() ->
    io:format("Testing inspect_bigint(-1)...", []),
    R1 = nif_inspect_bigint(-1),
    case R1 of
        {-1, <<1>>} -> io:format(" PASSED~n", []);
        _ -> io:format(" FAILED: Got ~p~n", [R1])
    end,

    io:format("Testing inspect_bigint(-256)...", []),
    R2 = nif_inspect_bigint(-256),
    case R2 of
        {-1, <<1, 0>>} -> io:format(" PASSED~n", []);
        _ -> io:format(" FAILED: Got ~p~n", [R2])
    end.

test_make_bigint() ->
    io:format("Testing make_bigint_binary(1, <<255>>)...", []),
    R1 = nif_make_bigint_binary(1, <<255>>),
    case R1 of
        255 -> io:format(" PASSED~n", []);
        _ -> io:format(" FAILED: Got ~p~n", [R1])
    end,

    io:format("Testing make_bigint_binary(-1, <<1>>)...", []),
    R2 = nif_make_bigint_binary(-1, <<1>>),
    case R2 of
        -1 -> io:format(" PASSED~n", []);
        _ -> io:format(" FAILED: Got ~p~n", [R2])
    end.

test_roundtrip() ->
    io:format("Testing roundtrip for 65535...", []),
    Original = 65535,
    {Sign, Bytes} = nif_inspect_bigint(Original),
    Recreated = nif_make_bigint_bytes(Sign, Bytes),
    case Recreated =:= Original of
        true -> io:format(" PASSED~n", []);
        false -> io:format(" FAILED: Got ~p~n", [Recreated])
    end.

nif_inspect_bigint(_) ->
    erlang:nif_error(undefined).

nif_get_bigint_binary(_) ->
    erlang:nif_error(undefined).

nif_make_bigint_binary(_, _) ->
    erlang:nif_error(undefined).

nif_make_bigint_bytes(_, _) ->
    erlang:nif_error(undefined).
