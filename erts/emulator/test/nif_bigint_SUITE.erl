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

-module(nif_bigint_SUITE).

-include_lib("common_test/include/ct.hrl").
-include_lib("stdlib/include/assert.hrl").

-export([all/0, suite/0, groups/0,
         init_per_suite/1, end_per_suite/1,
         init_per_group/2, end_per_group/2,
         init_per_testcase/2, end_per_testcase/2,
         inspect_bigint_small_positive/1,
         inspect_bigint_small_negative/1,
         inspect_bigint_zero/1,
         inspect_bigint_large/1,
         get_bigint_binary_positive/1,
         get_bigint_binary_negative/1,
         make_bigint_binary_positive/1,
         make_bigint_binary_negative/1,
         make_bigint_bytes_roundtrip/1,
         inspect_zero_consistency/1,
         inspect_binary_consistency/1,
         make_inspect_roundtrip/1]).

-nifs([
       nif_inspect_bigint/1,
       nif_get_bigint_binary/1,
       nif_make_bigint_binary/2,
       nif_make_bigint_bytes/2]).

suite() ->
    [{ct_hooks, [ts_install_cth]}].

all() ->
    [inspect_bigint_small_positive,
     inspect_bigint_small_negative,
     inspect_bigint_zero,
     inspect_bigint_large,
     get_bigint_binary_positive,
     get_bigint_binary_negative,
     make_bigint_binary_positive,
     make_bigint_binary_negative,
     make_bigint_bytes_roundtrip,
     inspect_zero_consistency,
     inspect_binary_consistency,
     make_inspect_roundtrip].

groups() ->
    [].

init_per_suite(Config) ->
    try erlang:load_nif("./nif_bigint_SUITE_data", 0) of
        ok -> Config
    catch
        _:_ -> {skip, "Failed to load NIF"}
    end.

end_per_suite(_Config) ->
    ok.

init_per_group(_GroupName, Config) ->
    Config.

end_per_group(_GroupName, _Config) ->
    ok.

init_per_testcase(_TestCase, Config) ->
    Config.

end_per_testcase(_TestCase, _Config) ->
    ok.

%% ============================================================================
%% Test Cases
%% ============================================================================

inspect_bigint_small_positive(Config) ->
    %% Test small positive integers
    ?assertEqual({1, <<255>>}, nif_inspect_bigint(255)),
    ?assertEqual({1, <<1, 0>>}, nif_inspect_bigint(256)),
    ?assertEqual({1, <<1, 0, 0>>}, nif_inspect_bigint(65536)),
    ?assertEqual({1, <<127>>}, nif_inspect_bigint(127)),
    ok.

inspect_bigint_small_negative(Config) ->
    %% Test small negative integers
    ?assertEqual({-1, <<1>>}, nif_inspect_bigint(-1)),
    ?assertEqual({-1, <<127>>}, nif_inspect_bigint(-127)),
    ?assertEqual({-1, <<128>>}, nif_inspect_bigint(-128)),
    ?assertEqual({-1, <<1, 0>>}, nif_inspect_bigint(-256)),
    ok.

inspect_bigint_zero(Config) ->
    %% Test zero
    {Sign, Bytes} = nif_inspect_bigint(0),
    ?assertEqual(0, Sign),
    %% Zero can be represented as empty or with leading zeros
    ?assert(Bytes == <<>> orelse Bytes == <<0>>),
    ok.

inspect_bigint_large(Config) ->
    %% Test large integers
    Large = 2#111111111111111111111111111111111111111111111111,
    {Sign1, Bytes1} = nif_inspect_bigint(Large),
    ?assertEqual(1, Sign1),
    ?assert(byte_size(Bytes1) > 0),
    {Sign2, Bytes2} = nif_inspect_bigint(-Large),
    ?assertEqual(-1, Sign2),
    ?assert(byte_size(Bytes2) > 0),
    ?assertEqual(byte_size(Bytes1), byte_size(Bytes2)),
    ok.

get_bigint_binary_positive(Config) ->
    %% Test get_bigint_binary with positive integers
    {Sign, Binary} = nif_get_bigint_binary(255),
    ?assertEqual(1, Sign),
    ?assertEqual(<<255>>, Binary),
    ok.

get_bigint_binary_negative(Config) ->
    %% Test get_bigint_binary with negative integers
    {Sign, Binary} = nif_get_bigint_binary(-256),
    ?assertEqual(-1, Sign),
    ?assertEqual(<<1, 0>>, Binary),
    ok.

make_bigint_binary_positive(Config) ->
    %% Test creating positive bigint from binary
    Result = nif_make_bigint_binary(1, <<255>>),
    ?assertEqual(255, Result),
    ok.

make_bigint_binary_negative(Config) ->
    %% Test creating negative bigint from binary
    Result = nif_make_bigint_binary(-1, <<1>>),
    ?assertEqual(-1, Result),
    ok.

make_bigint_bytes_roundtrip(Config) ->
    %% Test creating bigint from bytes and verifying roundtrip
    Original = 65535,
    {Sign, Bytes} = nif_inspect_bigint(Original),
    Recreated = nif_make_bigint_bytes(Sign, Bytes),
    ?assertEqual(Original, Recreated),
    ok.

inspect_zero_consistency(Config) ->
    %% Test that zero is handled consistently
    {Sign1, Bytes1} = nif_inspect_bigint(0),
    ?assertEqual(0, Sign1),

    {Sign2, Bytes2} = nif_get_bigint_binary(0),
    ?assertEqual(0, Sign2),
    ok.

inspect_binary_consistency(Config) ->
    %% Test that inspect_bigint and get_bigint_binary are consistent
    TestValues = [0, 1, -1, 127, -128, 255, -256, 65535, -65536],
    lists:foreach(fun(Value) ->
        {Sign1, Bytes1} = nif_inspect_bigint(Value),
        {Sign2, Bytes2} = nif_get_bigint_binary(Value),
        ?assertEqual(Sign1, Sign2,
                    io_lib:format("Sign mismatch for ~w", [Value])),
        ?assertEqual(Bytes1, Bytes2,
                    io_lib:format("Bytes mismatch for ~w", [Value]))
    end, TestValues),
    ok.

make_inspect_roundtrip(Config) ->
    %% Test roundtrip: inspect -> make -> inspect
    TestValues = [1, -1, 127, -128, 255, -256, 1000, -1000],
    lists:foreach(fun(Value) ->
        {Sign1, Bytes1} = nif_inspect_bigint(Value),
        Recreated = nif_make_bigint_binary(Sign1, Bytes1),
        {Sign2, Bytes2} = nif_inspect_bigint(Recreated),
        ?assertEqual(Sign1, Sign2,
                    io_lib:format("Roundtrip sign mismatch for ~w", [Value])),
        ?assertEqual(Bytes1, Bytes2,
                    io_lib:format("Roundtrip bytes mismatch for ~w", [Value])),
        ?assertEqual(Value, Recreated,
                    io_lib:format("Roundtrip value mismatch for ~w", [Value]))
    end, TestValues),
    ok.

%% ============================================================================
%% NIF Declarations (stubs for testing)
%% ============================================================================

nif_inspect_bigint(_) ->
    erlang:nif_error(undefined).

nif_get_bigint_binary(_) ->
    erlang:nif_error(undefined).

nif_make_bigint_binary(_, _) ->
    erlang:nif_error(undefined).

nif_make_bigint_bytes(_, _) ->
    erlang:nif_error(undefined).
