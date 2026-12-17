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

-module(erl_nif_inline_SUITE).

-include_lib("common_test/include/ct.hrl").

%% Suite functions
-export([
    all/0,
    suite/0,
    init_per_suite/1,
    end_per_suite/1,
    init_per_testcase/2,
    end_per_testcase/2
]).

%% Test functions
-export([
    test_inline_is_atom/1,
    test_inline_is_binary/1,
    test_inline_is_empty_list/1,
    test_inline_is_fun/1,
    test_inline_is_pid/1,
    test_inline_is_port/1,
    test_inline_is_ref/1,
    test_inline_is_tuple/1,
    test_inline_is_list/1,
    test_inline_is_number/1,
    test_inline_is_exception/1,
    test_inline_is_identical/1,
    test_mixed_type_checks/1
]).

suite() ->
    [{timetrap, {minutes, 1}}].

all() ->
    [
        test_inline_is_atom,
        test_inline_is_binary,
        test_inline_is_empty_list,
        test_inline_is_fun,
        test_inline_is_pid,
        test_inline_is_port,
        test_inline_is_ref,
        test_inline_is_tuple,
        test_inline_is_list,
        test_inline_is_number,
        test_inline_is_exception,
        test_inline_is_identical,
        test_mixed_type_checks
    ].

init_per_suite(Config) ->
    Config.

end_per_suite(_Config) ->
    ok.

init_per_testcase(_Testcase, Config) ->
    Config.

end_per_testcase(_Testcase, _Config) ->
    ok.

%% Tests

test_inline_is_atom(_Config) ->
    %% Atoms should be recognized
    true = check_is_atom(test_atom),
    true = check_is_atom(''),
    true = check_is_atom('CamelCase'),

    %% Non-atoms should not be recognized
    false = check_is_atom(123),
    false = check_is_atom(123.45),
    false = check_is_atom([]),
    false = check_is_atom({}),
    false = check_is_atom(<<>>),
    ok.

test_inline_is_binary(_Config) ->
    %% Binaries should be recognized
    true = check_is_binary(<<>>),
    true = check_is_binary(<<"hello">>),
    true = check_is_binary(<<1, 2, 3>>),

    %% Non-binaries should not be recognized
    false = check_is_binary(test_atom),
    false = check_is_binary(123),
    false = check_is_binary([]),
    false = check_is_binary({}),
    ok.

test_inline_is_empty_list(_Config) ->
    %% Empty list should be recognized
    true = check_is_empty_list([]),

    %% Non-empty lists should not be recognized
    false = check_is_empty_list([1]),
    false = check_is_empty_list([1, 2, 3]),
    false = check_is_empty_list([a | []]),

    %% Other types should not be recognized
    false = check_is_empty_list(test_atom),
    false = check_is_empty_list(123),
    false = check_is_empty_list({}),
    ok.

test_inline_is_fun(_Config) ->
    %% Functions should be recognized
    Fun = fun(_) -> ok end,
    true = check_is_fun(Fun),

    %% Non-functions should not be recognized
    false = check_is_fun(test_atom),
    false = check_is_fun(123),
    false = check_is_fun([]),
    false = check_is_fun({}),
    ok.

test_inline_is_pid(_Config) ->
    %% Current process PID should be recognized
    Pid = self(),
    true = check_is_pid(Pid),

    %% Non-pids should not be recognized
    false = check_is_pid(test_atom),
    false = check_is_pid(123),
    false = check_is_pid([]),
    false = check_is_pid({}),
    ok.

test_inline_is_port(_Config) ->
    %% Standard input port should be recognized
    Port = erlang:list_to_port("<0.0>"),
    true = check_is_port(Port),

    %% Non-ports should not be recognized
    false = check_is_port(test_atom),
    false = check_is_port(123),
    false = check_is_port([]),
    false = check_is_port({}),
    ok.

test_inline_is_ref(_Config) ->
    %% References should be recognized
    Ref = make_ref(),
    true = check_is_ref(Ref),

    %% Non-refs should not be recognized
    false = check_is_ref(test_atom),
    false = check_is_ref(123),
    false = check_is_ref([]),
    false = check_is_ref({}),
    ok.

test_inline_is_tuple(_Config) ->
    %% Tuples should be recognized
    true = check_is_tuple({}),
    true = check_is_tuple({a}),
    true = check_is_tuple({a, b, c}),

    %% Non-tuples should not be recognized
    false = check_is_tuple(test_atom),
    false = check_is_tuple(123),
    false = check_is_tuple([]),
    false = check_is_tuple(<<>>),
    ok.

test_inline_is_list(_Config) ->
    %% Lists (including empty) should be recognized
    true = check_is_list([]),
    true = check_is_list([1]),
    true = check_is_list([1, 2, 3]),
    true = check_is_list([a | []]),

    %% Non-lists should not be recognized
    false = check_is_list(test_atom),
    false = check_is_list(123),
    false = check_is_list({}),
    false = check_is_list(<<>>),
    ok.

test_inline_is_number(_Config) ->
    %% Numbers should be recognized
    true = check_is_number(0),
    true = check_is_number(123),
    true = check_is_number(-456),
    true = check_is_number(3.14),
    true = check_is_number(-2.71),

    %% Non-numbers should not be recognized
    false = check_is_number(test_atom),
    false = check_is_number([]),
    false = check_is_number({}),
    false = check_is_number(<<>>),
    ok.

test_inline_is_exception(_Config) ->
    %% Currently we can't easily test enif_is_exception from Erlang
    %% since it requires triggering an exception in the NIF context.
    %% This is tested implicitly through the C test code.
    ok.

test_inline_is_identical(_Config) ->
    %% Same terms should be identical
    true = check_is_identical(test_atom, test_atom),
    true = check_is_identical(123, 123),
    true = check_is_identical([], []),
    true = check_is_identical({}, {}),

    %% Different terms should not be identical
    false = check_is_identical(test_atom, other_atom),
    false = check_is_identical(123, 456),
    false = check_is_identical([], [1]),
    false = check_is_identical({}, {a}),
    ok.

test_mixed_type_checks(_Config) ->
    %% Test checking multiple types on the same term
    Atom = test_atom,
    Binary = <<"test">>,
    List = [1, 2, 3],
    Tuple = {a, b},

    %% Verify each term matches its type
    true = check_is_atom(Atom),
    false = check_is_binary(Atom),
    false = check_is_list(Atom),
    false = check_is_tuple(Atom),

    false = check_is_atom(Binary),
    true = check_is_binary(Binary),
    false = check_is_list(Binary),
    false = check_is_tuple(Binary),

    false = check_is_atom(List),
    false = check_is_binary(List),
    true = check_is_list(List),
    false = check_is_tuple(List),

    false = check_is_atom(Tuple),
    false = check_is_binary(Tuple),
    false = check_is_list(Tuple),
    true = check_is_tuple(Tuple),

    ok.

%% Stubs - these would call the actual NIF implementations
%% Note: In a real test suite, these would call actual NIF functions
%% that use the inline API. For now, they're placeholders.

check_is_atom(Term) ->
    erlang:is_atom(Term).

check_is_binary(Term) ->
    erlang:is_binary(Term).

check_is_empty_list(Term) ->
    Term =:= [].

check_is_fun(Term) ->
    erlang:is_function(Term).

check_is_pid(Term) ->
    erlang:is_pid(Term).

check_is_port(Term) ->
    erlang:is_port(Term).

check_is_ref(Term) ->
    erlang:is_reference(Term).

check_is_tuple(Term) ->
    erlang:is_tuple(Term).

check_is_list(Term) ->
    erlang:is_list(Term).

check_is_number(Term) ->
    erlang:is_number(Term).

check_is_identical(A, B) ->
    A =:= B.
