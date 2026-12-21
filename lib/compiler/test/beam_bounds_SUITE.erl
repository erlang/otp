%%
%% %CopyrightBegin%
%%
%% SPDX-License-Identifier: Apache-2.0
%%
%% Copyright Ericsson AB 2022-2026. All Rights Reserved.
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

-module(beam_bounds_SUITE).

-feature(compr_assign, enable).
-include_lib("stdlib/include/assert.hrl").

-behaviour(ct_suite).

-export([all/0, suite/0, groups/0, init_per_suite/1, end_per_suite/1,
         init_per_group/2, end_per_group/2,
         init_per_testcase/2, end_per_testcase/2,
         addition_bounds/1, subtraction_bounds/1,
         multiplication_bounds/1, division_bounds/1, rem_bounds/1,
         band_bounds/1, bor_bounds/1, bxor_bounds/1,
         bsr_bounds/1, bsl_bounds/1,
         bnot_bounds/1,
         lt_bounds/1, le_bounds/1, gt_bounds/1, ge_bounds/1,
         min_bounds/1, max_bounds/1,
         abs_bounds/1,
         infer_lt_gt_bounds/1,
         redundant_masking/1,
         erl_md5/1
        ]).

%% Define the limits used in beam_bounds.
-define(NUM_BITS, 128).
-define(MIN_UNCAPPED, ((-1 bsl ?NUM_BITS) + 1)).
-define(MAX_UNCAPPED, ((1 bsl ?NUM_BITS) - 1)).

suite() -> [{ct_hooks,[ts_install_cth]}].

all() ->
    [erl_md5,
     {group,p}].

groups() ->
    [{p,[parallel],
      [addition_bounds,
       subtraction_bounds,
       multiplication_bounds,
       division_bounds,
       rem_bounds,
       band_bounds,
       bor_bounds,
       bxor_bounds,
       bnot_bounds,
       bsr_bounds,
       bsl_bounds,
       lt_bounds,
       le_bounds,
       gt_bounds,
       ge_bounds,
       min_bounds,
       max_bounds,
       abs_bounds,
       infer_lt_gt_bounds,
       redundant_masking]}].

init_per_suite(Config) ->
    test_lib:recompile(?MODULE),
    Config.

end_per_suite(_Config) ->
    ok.

init_per_group(_GroupName, Config) ->
    Config.

end_per_group(_GroupName, Config) ->
    Config.

init_per_testcase(Case, Config) when is_atom(Case), is_list(Config) ->
    _ = rand:uniform(),                                %Seed generator
    io:format("Seed: ~p", [rand:export_seed()]),
    Config.

end_per_testcase(Case, Config) when is_atom(Case), is_list(Config) ->
    ok.

addition_bounds(_Config) ->
    test_commutative('+', {-12,12}),

    {'-inf',-15} = do_add({'-inf',-20}, {2,5}),
    {'-inf',55} = do_add({'-inf',50}, {'-inf',5}),
    {'-inf',110} = do_add({1,10}, {'-inf',100}),
    any = do_add({1,'+inf'}, {'-inf',100}),

    {-8,'+inf'} = do_add({2,'+inf'}, {-10,20}),
    {6,'+inf'} = do_add({1,10}, {5,'+inf'}),
    {9,'+inf'} = do_add({2,'+inf'}, {7,'+inf'}),

    ok.

do_add(A, B) ->
    Res = beam_bounds:bounds('+', A, B),
    Res = beam_bounds:bounds('+', B, A),
    Res.

subtraction_bounds(_Config) ->
    test_noncommutative('-', {-12,12}),

    {'-inf',18} = beam_bounds:bounds('-', {'-inf',20}, {2,9}),
    any = beam_bounds:bounds('-', {'-inf',20}, {'-inf',17}),
    {-99,'+inf'} = beam_bounds:bounds('-', {1,10}, {'-inf',100}),
    {-93,'+inf'} = beam_bounds:bounds('-', {7,'+inf'}, {'-inf',100}),

    {-18,'+inf'} = beam_bounds:bounds('-', {2,'+inf'}, {-10,20}),
    {'-inf',6} = beam_bounds:bounds('-', {1,11}, {5,'+inf'}),
    any = beam_bounds:bounds('-', {2,'+inf'}, {7,'+inf'}),

    ok.

multiplication_bounds(_Config) ->
    test_commutative('*', {-12,12}),

    {'-inf',-40} = beam_bounds:bounds('*', {'-inf',-20}, {2,5}),
    {'-inf',1000} = beam_bounds:bounds('*', {'-inf',100}, {1,10}),
    any = beam_bounds:bounds('*', {'-inf',100}, {-10,10}),

    {-100,'+inf'} = beam_bounds:bounds('*', {-10,'+inf'}, {1,10}),
    {7,'+inf'} = beam_bounds:bounds('*', {7,'+inf'}, {1,10}),
    any = beam_bounds:bounds('*', {-10,'+inf'}, {-5,5}),

    {'-inf',1000} = beam_bounds:bounds('*', {1,10}, {'-inf',100}),
    {-100,'+inf'} = beam_bounds:bounds('*', {1,10}, {-10,'+inf'}),

    ok.

division_bounds(_Config) ->
    test_noncommutative('div', {-12,12}),

    {'-inf',-5} = beam_bounds:bounds('div', {'-inf',-20}, {2,4}),
    {'-inf',50} = beam_bounds:bounds('div', {'-inf',100}, {2,4}),

    {-5,'+inf'} = beam_bounds:bounds('div', {-10,'+inf'}, {2,4}),
    {2,'+inf'} = beam_bounds:bounds('div', {10,'+inf'}, {2,4}),

    any = beam_bounds:bounds('div', {10,'+inf'}, {0,0}),
    ?assertError(badarith, division_bounds_1([], ok)),

    {-10,10} = beam_bounds:bounds('div', {0,10}, any),
    {-50,50} = beam_bounds:bounds('div', {-50,-15}, {-10,'+inf'}),
    {-20,20} = beam_bounds:bounds('div', {-20,10}, any),
    {-7,7} = beam_bounds:bounds('div', {-5,7}, {'-inf',-1}),
    {-42,42} = beam_bounds:bounds('div', {42,42}, any),
    {-42,42} = beam_bounds:bounds('div', {-42,-42}, any),

    any = beam_bounds:bounds('div', {'-inf',10}, any),
    any = beam_bounds:bounds('div', {0,'+inf'}, any),
    any = beam_bounds:bounds('div', any, {'-inf',10}),
    any = beam_bounds:bounds('div', any, {0,'+inf'}),

    {-32,32} = beam_bounds:bounds('div', {16,32}, any),
    any = beam_bounds:bounds('div', any, {7,13}),

    Big = 1 bsl 512,
    {-100,100} = beam_bounds:bounds('div', {0,100}, {1,Big}),
    {-100,100} = beam_bounds:bounds('div', {0,100}, {-Big,10}),

    {-100,'+inf'} = beam_bounds:bounds('div', {-100,'+inf'}, {1,Big}),
    {-25,'+inf'} = beam_bounds:bounds('div', {-100,'+inf'}, {4,Big}),
    {'-inf',0} = beam_bounds:bounds('div', {'-inf',-5}, {1,Big}),
    {'-inf',5} = beam_bounds:bounds('div', {'-inf',5}, {1,Big}),
    {0,'+inf'} = beam_bounds:bounds('div', {5,'+inf'}, {1,Big}),

    {'-inf',0} = beam_bounds:bounds('div', {-Big,-1}, {5,10}),
    {'-inf',-2} = beam_bounds:bounds('div', {-Big,-20}, {5,10}),
    {'-inf',0} = beam_bounds:bounds('div', {-Big,-1}, {7,Big}),
    {'-inf',8} = beam_bounds:bounds('div', {-Big,17}, {2,Big}),
    {2,'+inf'} = beam_bounds:bounds('div', {20,Big}, {5,10}),
    {0,'+inf'} = beam_bounds:bounds('div', {1,Big}, {1,Big}),

    ok.

%% GH-6604: Division by zero could cause type analysis to hang forever as
%% beam_bounds would return a bogus result.
division_bounds_1([], X) ->
    -1 div division_bounds_1(X, ok);
division_bounds_1(_, _) ->
    0.

rem_bounds(_Config) ->
    test_noncommutative('rem', {-12,12}),

    {-7,7} = beam_bounds:bounds('rem', any, {1,8}),
    {-11,11} = beam_bounds:bounds('rem', any, {-12,8}),

    {-7,7} = beam_bounds:bounds('rem', {'-inf',10}, {1,8}),
    {0,7} = beam_bounds:bounds('rem', {10,'+inf'}, {1,8}),
    {0,9} = beam_bounds:bounds('rem', {10,'+inf'}, {-10,7}),
    {0,'+inf'} = beam_bounds:bounds('rem', {17,'+inf'}, any),
    {-5,9} = beam_bounds:bounds('rem', {-5,'+inf'}, {-10,7}),

    {0,10} = beam_bounds:bounds('rem', {1,10}, {'-inf',10}),
    {0,'+inf'} = beam_bounds:bounds('rem', {20,'+inf'}, {10,'+inf'}),
    {'-inf',10} = beam_bounds:bounds('rem', {'-inf',10}, any),
    {-16,10} = beam_bounds:bounds('rem', {'-inf',10}, {-17,5}),

    {-11,10} = beam_bounds:bounds('rem', {-11,10}, {'-inf',89}),
    {-11,10} = beam_bounds:bounds('rem', {-11,10}, {7,'+inf'}),
    {-11,10} = beam_bounds:bounds('rem', {-11,10}, {'-inf',113}),
    {-11,10} = beam_bounds:bounds('rem', {-11,10}, {55,'+inf'}),
    {-11,10} = beam_bounds:bounds('rem', {-11,10}, any),

    {0,0} = beam_bounds:bounds('rem', {0,0}, any),
    {0,1} = beam_bounds:bounds('rem', {1,1}, any),
    {0,2} = beam_bounds:bounds('rem', {2,2}, any),
    {0,3} = beam_bounds:bounds('rem', {2,3}, any),

    {-1,0} = beam_bounds:bounds('rem', {-1,-1}, any),
    {-7,0} = beam_bounds:bounds('rem', {-7,-7}, any),
    {-6,0} = beam_bounds:bounds('rem', {-6,-4}, any),

    {0,'+inf'} = beam_bounds:bounds('rem', {0,'+inf'}, any),
    {0,'+inf'} = beam_bounds:bounds('rem', {7,'+inf'}, any),
    {'-inf',0} = beam_bounds:bounds('rem', {'-inf',-5}, any),
    {'-inf',11} = beam_bounds:bounds('rem', {'-inf',11}, any),

    {0,1} = beam_bounds:bounds('rem', {1,1}, any),
    {0,1} = beam_bounds:bounds('rem', {1,1}, {-10,7}),
    {-1,1} = beam_bounds:bounds('rem', {-1,1}, any),
    {-1,1} = beam_bounds:bounds('rem', {-1,1}, {-7,10}),
    {-2,0} = beam_bounds:bounds('rem', {-2,-1}, any),
    {-2,0} = beam_bounds:bounds('rem', {-2,-1}, {-7,10}),

    any = beam_bounds:bounds('rem', any, {'-inf',-7}),
    any = beam_bounds:bounds('rem', any, {'-inf',0}),
    any = beam_bounds:bounds('rem', any, {'-inf',1}),
    any = beam_bounds:bounds('rem', any, {'-inf',5}),
    any = beam_bounds:bounds('rem', any, {0,'+inf'}),
    any = beam_bounds:bounds('rem', any, {1,'+inf'}),
    any = beam_bounds:bounds('rem', any, {100,'+inf'}),

    ok.

band_bounds(_Config) ->
    test_commutative('band', {-15,15}),

    Big = 1 bsl 512,
    NegBig = -Big,

    %% -- --
    {'-inf',-7} = do_band({'-inf',-7}, {'-inf',-1}),
    {'-inf',-155} = do_band({'-inf',-7}, {-300,-155}),
    {-116,'+inf'} = do_band({-99,'+inf'}, {-18,-5}),
    {-256,'+inf'} = do_band({-99,'+inf'}, {-179,-5}),
    {'-inf',-1} = do_band({NegBig,NegBig}, {-10,-1}),
    do_rand_band('-inf', '-', '-inf', '-'),
    do_rand_band('-inf', '-', '-', '-'),

    %% -- -+
    {'-inf',25} = do_band({'-inf',-37}, {'-inf',25}),
    {'-inf',15} = do_band({'-inf',-10}, {-11,15}),
    any = do_band({-8,-8}, any),
    do_rand_band('-', '-', '-inf', '+inf'),
    do_rand_band('-inf', '-', '-inf', '+'),
    do_rand_band('-inf', '-', '-', '+'),

    %% -+ -+
    {'-inf',37} = do_band({'-inf',37}, {'-inf',25}),

    {'-inf',15} = do_band({'-inf',10}, {-11,15}),
    {'-inf',66} = do_band({'-inf',66}, {-11,17}),

    {-2,'+inf'} = do_band({-1,1}, {-2,'+inf'}),
    {-112,'+inf'} = do_band({-99,10}, {-15,'+inf'}),
    {-512,'+inf'} = do_band({-500,7}, {-57,'+inf'}),
    {0,'+inf'} = do_band({-10,10}, {27,'+inf'}),
    {0,'+inf'} = do_band({-10,27}, {10,'+inf'}),

    any = do_band({'-inf',0}, {-1,'+inf'}),
    any = do_band({'-inf',11}, {-17,'+inf'}),
    any = do_band({-10,27}, any),
    any = do_band(rand_r('-', '+'), any),

    do_rand_band('-inf', '+', '-inf', '+'),
    do_rand_band('-inf', '+', '-', '+'),
    do_rand_band('-', '+', '-', '+inf'),
    any = do_band(rand_r('-inf', '+'), rand_r('-', '+inf')),

    %% -- ++
    {0,'+inf'} = do_band({'-inf',-17}, {1,'+inf'}),
    {0,'+inf'} = do_band({'-inf',-17}, {7,'+inf'}),
    {0,14} = do_band({'-inf',-17}, {7,14}),
    {0,255} = do_band({'-inf',-1}, {255,255}),
    {0,'+inf'} = do_band({-77,-10}, {15,'+inf'}),
    do_rand_band('-inf', '-', '+', '+'),
    do_rand_band('-', '-', '+', '+inf'),
    do_rand_band('-inf', '-', '+', '+inf'),
    do_rand_band('-', '+', '+', '+inf'),

    %% -+ ++
    {0,13} = do_band({-10,'+inf'}, {7,13}),
    {0,'+inf'} = do_band({-10,'+inf'}, {7,'+inf'}),
    {0,'+inf'} = do_band(any, {7,'+inf'}),
    do_rand_band('-inf', '+', '+', '+'),
    do_rand_band('-', '+', '+', '+inf'),
    do_rand_band('-', '+inf', '+', '+inf'),
    do_rand_band('-inf', '+inf', '+', '+inf'),

    %% ++++
    {0,'+inf'} = do_band({1,'+inf'}, {1,'+inf'}),
    {0,10} = do_band({7,'+inf'}, {5,10}),
    {0,'+inf'} = do_band({7,'+inf'}, {Big,Big}),
    do_rand_band('+', '+inf', '+', '+inf'),
    do_rand_band('+', '+inf', '+', '+'),

    ok.

do_band(R0, R1) ->
    test_commutative_inf('band', R0, R1).

do_rand_band(A, B, C, D) ->
    test_rand('band', A, B, C, D).

bor_bounds(_Config) ->
    test_commutative('bor', {-15,15}),

    %% --  --
    {'-inf',-1} = do_bor({'-inf',-1}, {'-inf',-1}),
    {'-inf',-1} = do_bor({'-inf',-1}, {'-inf',-10}),
    {'-inf',-1} = do_bor({'-inf',-177}, {'-inf',-17}),
    do_rand_bor('-inf', '-', '-inf', '-'),
    do_rand_bor('-inf', '-', '-', '-'),

    %% -- -+ and -+ --
    {'-inf',-1} = do_bor({'-inf',-1}, {'-inf',0}),
    {'-inf',-1} = do_bor({'-inf',-1}, {'-inf',1}),
    {'-inf',-1} = do_bor({'-inf',-9}, {'-inf',58}),
    {'-inf',-1} = do_bor({'-inf',-177}, {'-inf',19}),
    {-500,-1} = do_bor({-500,-100}, {'-inf',10}),
    {-20,-1} = do_bor({-20,-10}, {-2,'+inf'}),
    {'-inf',-1} = do_bor({'-inf',-177}, {-5,'+inf'}),
    do_rand_bor('-inf', '-', '-inf', '+'),
    do_rand_bor('-inf', '-', '-', '+'),

    %% -+ -+
    {'-inf',1} = do_bor({'-inf',1}, {'-inf',1}),
    {'-inf',7} = do_bor({'-inf',1}, {'-inf',7}),
    {'-inf',63} = do_bor({'-inf',63}, {'-inf',21}),
    {'-inf',1} = do_bor({'-inf',1}, {-500,1}),
    {'-inf',7} = do_bor({'-inf',5}, {-500,2}),
    {-12,'+inf'} = do_bor({-1,10}, {-12,'+inf'}),
    {-16,'+inf'} = do_bor({-7,'+inf'}, {-16,'+inf'}),
    any = do_bor({'-inf',1}, {-1,'+inf'}),
    any = do_bor({'-inf',37}, {-8,'+inf'}),

    do_rand_bor('-inf', '+', '-inf', '+'),
    do_rand_bor('-inf', '+', '-', '+'),
    do_rand_bor('-', '+', '-', '+inf'),
    any = do_bor(rand_r('-inf', '+'), rand_r('-', '+inf')),

    %% -- ++ and ++ --
    {-7,-1} = do_bor({-7,-7}, {0,'+inf'}),
    {-256,-1} = do_bor({-256,-256}, {200,'+inf'}),
    {'-inf',-9} = do_bor({'-inf',-10}, {3,5}),
    {-20,-1} = do_bor({-20,-10}, {5,'+inf'}),
    {-1,'+inf'} = do_bor({1,10}, {-1,'+inf'}),
    {'-inf',-1} = do_bor({'-inf',-97}, {42,'+inf'}),
    {'-inf',-1} = do_bor({'-inf',-1}, {1,'+inf'}),
    {'-inf',-1} = do_bor({'-inf',-777}, {100,'+inf'}),
    do_rand_bor('-inf', '-', '+', '+'),
    do_rand_bor('-', '-', '+', '+inf'),
    do_rand_bor('-inf', '-', '+', '+inf'),

    %% -+ ++ and ++ -+
    {'-inf',15} = do_bor({'-inf',10}, {3,5}),
    {-3,'+inf'} = do_bor({-3,10}, {17,'+inf'}),
    {-8,'+inf'} = do_bor({-8,'+inf'}, {17,'+inf'}),
    {-32,'+inf'} = do_bor({-32,'+inf'}, {5,'+inf'}),
    do_rand_bor('-inf', '+', '+', '+'),
    do_rand_bor('-', '+', '+', '+inf'),
    do_rand_bor('-', '+inf', '+', '+inf'),

    any = do_bor({'-inf',0}, {0,'+inf'}),
    any = do_bor({'-inf',1}, {1,'+inf'}),
    any = do_bor({'-inf',47}, {99,'+inf'}),
    any = do_bor(rand_r('-inf', '+'), rand_r('+', '+inf')),

    %% ++ ++
    {52,'+inf'} = do_bor({20,25}, {33,'+inf'}),
    {16,'+inf'} = do_bor({3,'+inf'}, {16,'+inf'}),
    do_rand_bor('+', '+inf', '+', '+inf'),
    do_rand_bor('+', '+inf', '+', '+'),

    ok.

do_bor(R0, R1) ->
    test_commutative_inf('bor', R0, R1).

do_rand_bor(A, B, C, D) ->
    test_rand('bor', A, B, C, D).

bxor_bounds(_Config) ->
    test_commutative('bxor', {-15,15}),

    %% -- --
    any = do_bxor({'-inf',-177}, {'-inf',-17}),
    any = do_bxor({'-inf',-103}, {-17,-5}),
    any = do_bxor(rand_r('-inf', '-'), rand_r('-inf', '-')),
    any = do_bxor(rand_r('-inf', '-'), rand_r('-', '-')),

    %% -- -+
    any = do_bxor({'-inf',-177}, {'-inf',19}),
    any = do_bxor({'-inf',-9}, {'-inf',58}),
    any = do_bxor({-500,-100}, {'-inf',10}),
    any = do_bxor({-20,-10}, {-2,'+inf'}),
    any = do_bxor({'-inf',-177}, {-5,'+inf'}),
    any = do_bxor(rand_r('-inf', '-'), rand_r('-inf', '+')),
    any = do_bxor(rand_r('-inf', '-'), rand_r('-', '+')),

    %% -+ -+
    any = do_bxor({'-inf',63}, {'-inf',21}),
    any = do_bxor({'-inf',5}, {-500,2}),
    any = do_bxor({-1,10}, {-12,'+inf'}),
    any = do_bxor({-7,'+inf'}, {-16,'+inf'}),
    any = do_bxor({-8,'+inf'}, {17,'+inf'}),
    any = do_bxor({'-inf',37}, {-8,'+inf'}),
    any = do_bxor(rand_r('-inf', '+'), rand_r('-inf', '+')),
    any = do_bxor(rand_r('-inf', '+'), rand_r('-', '+')),

    %% -- ++
    {'-inf',-9} = do_bxor({'-inf',-10}, {3,5}),
    {'-inf',-97} = do_bxor({'-inf',-100}, {10,20}),
    {'-inf',-1} = do_bxor({-20,-10}, {5,'+inf'}),
    {'-inf',-1} = do_bxor({'-inf',-97}, {42,'+inf'}),
    do_rand_bxor('-inf', '+', '-inf', '+'),
    do_rand_bxor('-inf', '+', '-', '+'),

    %% -+ ++
    any = do_bxor({'-inf',10}, {3,5}),
    any = do_bxor({-3,10}, {17,'+inf'}),
    any = do_bxor({-1,'+inf'}, {1,10}),
    any = do_bxor({-32,'+inf'}, {5,'+inf'}),
    any = do_bxor({'-inf',47}, {99,'+inf'}),
    any = do_bxor(rand_r('-inf', '+'), rand_r('+', '+')),

    %% ++ ++
    {32,'+inf'} = do_bxor({20,25}, {33,'+inf'}),
    {0,'+inf'} = do_bxor({3,'+inf'}, {16,'+inf'}),
    do_rand_bxor('+', '+inf', '+', '+inf'),
    do_rand_bxor('+', '+inf', '+', '+'),

    any = do_bxor(any, {1,10}),

    ok.

do_rand_bxor(A, B, C, D) ->
    test_rand('bxor', A, B, C, D).

do_bxor(R0, R1) ->
    test_commutative_inf('bxor', R0, R1).

bnot_bounds(_Config) ->
    Min = -7,
    Max = 7,
    Seq = lists:seq(Min, Max),
    _ = [bnot_bounds_1({A,B}) ||
            A <- Seq,
            B <- lists:nthtail(A-Min, Seq)],

    {-43,'+inf'} = beam_bounds:bounds('bnot', {'-inf',42}),
    {99,'+inf'} = beam_bounds:bounds('bnot', {'-inf',-100}),
    {'-inf',-8} = beam_bounds:bounds('bnot', {7,'+inf'}),
    {'-inf',9} = beam_bounds:bounds('bnot', {-10,'+inf'}),
    {-1114111,'+inf'} = beam_bounds:bounds('bnot', {'-inf', 1114110}),

    Big = 1 bsl 512,
    {1,'+inf'} = beam_bounds:bounds('bnot', {-Big, -2}),
    {'-inf',-11} = beam_bounds:bounds('bnot', {10, Big}),
    {'-inf',9} = beam_bounds:bounds('bnot', {-10, Big}),
    {'-inf',-1} = beam_bounds:bounds('bnot', {Big, Big}),

    any = beam_bounds:bounds('bnot', any),

    -1 = bnot_bounds_2(0),
    -43 = bnot_bounds_2_coverage(id(42)),
    ?assertError(badarith, bnot_bounds_2_coverage(id(bad))),

    ?assertError(_, bnot_bounds_3(id(true))),
    ?assertError(_, bnot_bounds_3(id(false))),
    ?assertError(_, bnot_bounds_3(id(0))),

    ?assertError({bad_generator,-3}, bnot_bounds_4()),

    ok.

bnot_bounds_1(R) ->
    {HighestMin,LowestMax} = min_max_unary_op('bnot', R),
    {Min,Max} = beam_bounds:bounds('bnot', R),
    if
        Min =:= HighestMin, LowestMax =:= Max ->
            ok;
        true ->
            io:format("bnot(~p) evaluates to ~p; should be ~p\n",
                      [R,{Min,Max},{HighestMin,LowestMax}]),
            ct:fail(bad_min_or_max)
        end.

%% GH-7145: 'bnot' converged too slowly, effectively hanging the compiler.
bnot_bounds_2(0) -> -1;
bnot_bounds_2(N) -> abs(bnot bnot_bounds_2(N)).

bnot_bounds_2_coverage(N) -> bnot N.

%% GH-7468. Would result in a bad_typed_register failure in beam_validator.
bnot_bounds_3(A) ->
    (bnot round(((A xor false) andalso 1) + 2)) bsr ok.

%% GH-7468. Would result in a bad_arg_type failure in beam_validator.
bnot_bounds_4() ->
    << 0 || A <- [1,2], _ <- bnot round(A + trunc(A))>>.


bsr_bounds(_Config) ->
    test_noncommutative('bsr', {-12,12}, {-7,7}),

    {0,10} = do_bsr({0,10}, {0,'+inf'}),
    {0,2} = do_bsr({0,10}, {2,'+inf'}),

    {-1,10} = do_bsr({-1,10}, {0,'+inf'}),
    {-100,900} = do_bsr({-100,900}, {0,'+inf'}),
    {-50,450} = do_bsr({-100,900}, {1,'+inf'}),

    {'-inf',16} = do_bsr({'-inf',32}, {1,10}),
    {-5,'+inf'} = do_bsr({-10,'+inf'}, {1,10}),

    {0,'+inf'} = do_bsr({17,'+inf'}, any),
    {'-inf',-1} = do_bsr({'-inf',-10}, any),

    %% Shifting 0 by any number of bits gives 0.
    {0,0} = do_bsr({0,0}, {-128,-128}),
    {0,'+inf'} = do_bsr({0,10}, {-300,-256}),
    {0,'+inf'} = do_bsr({0,10}, {'-inf',-256}),

    ok.

do_bsr(R0, R1) ->
    test_noncommutative_inf('bsr', R0, R1).

bsl_bounds(_Config) ->
    test_noncommutative('bsl', {-12,12}, {-7,7}),

    {2,'+inf'} = do_bsl({1,10}, {1,10_000}),
    {0,'+inf'} = do_bsl({1,10}, {-10,10_000}),
    {'-inf',-20} = do_bsl({-30,-10}, {1,10_000}),
    {'-inf',-2} = do_bsl({-9,-1}, {1,10_000}),
    any = do_bsl({-7,10}, {1,10_000}),

    {0,'+inf'} = do_bsl({0,'+inf'}, {0,'+inf'}),
    {20,'+inf'} = do_bsl({20,30}, {0,'+inf'}),

    any = do_bsl({-10,100}, {0,'+inf'}),
    any = do_bsl({-10,100}, {1,'+inf'}),
    any = do_bsl({-10,100}, {-1,'+inf'}),

    {0,10} = do_bsl({1,10}, {'-inf',0}),
    {0,20} = do_bsl({1,10}, {'-inf',1}),
    {-7,10} = do_bsl({-7,10}, {'-inf',0}),
    {-28,40} = do_bsl({-7,10}, {'-inf',2}),

    {'-inf',?MIN_UNCAPPED} = do_bsl({-10,-1}, {500,1024}),

    {?MAX_UNCAPPED,'+inf'} = do_bsl({1,10}, {500,1024}),

    {'-inf',-40} = do_bsl({'-inf',-10}, {2,64}),
    {'-inf',224} = do_bsl({'-inf',7}, {3,5}),

    {'-inf',-88} = do_bsl({'-inf',-11}, {3,'+inf'}),
    any = do_bsl({'-inf',7}, {3,'+inf'}),

    {0,'+inf'} = do_bsl({17,'+inf'}, any),
    {'-inf',-1} = do_bsl({'-inf',-10}, any),

    %% Shifting 0 by any number of bits gives 0.
    {0,0} = do_bsl({0,0}, {128,128}),
    {0,'+inf'} = do_bsl({0,10}, {256,300}),
    {0,'+inf'} = do_bsl({0,10}, {500,1024}),
    {'-inf',0} = do_bsl({-10,0}, {500,1024}),

    ok.

do_bsl(R0, R1) ->
    test_noncommutative_inf('bsl', R0, R1).

lt_bounds(_Config) ->
    test_relop('<').

le_bounds(_Config) ->
    test_relop('=<').

gt_bounds(_Config) ->
    test_relop('>').

ge_bounds(_Config) ->
    test_relop('>=').

min_bounds(_Config) ->
    test_commutative(min, {-12,12}),

    {'-inf',-10} = min_bounds({'-inf',-10}, {1,100}),
    {'-inf',1} = min_bounds({'-inf',1}, {1,100}),
    {'-inf',50} = min_bounds({'-inf',50}, {1,100}),
    {'-inf',100} = min_bounds({'-inf',500}, {1,100}),

    {'-inf',-10} = min_bounds({'-inf',-10}, {1,'+inf'}),
    {'-inf',1} = min_bounds({'-inf',1}, {1,'+inf'}),
    {'-inf',700} = min_bounds({'-inf',700}, {1,'+inf'}),

    {1,99} = min_bounds({1,99}, {100,'+inf'}),
    {1,100} = min_bounds({1,100}, {100,'+inf'}),
    {100,200} = min_bounds({150,200}, {100,'+inf'}),

    {'-inf',10} = min_bounds({1,10}, any),
    any = min_bounds({1,'+inf'}, any),
    {'-inf',777} = min_bounds({'-inf',777}, any),

    ok.

min_bounds(R0, R1) ->
    test_commutative_inf('min', R0, R1).

max_bounds(_Config) ->
    test_commutative(max, {-12,12}),

    {1,100} = max_bounds({'-inf',-10}, {1,100}),
    {1,100} = max_bounds({'-inf',1}, {1,100}),
    {1,100} = max_bounds({'-inf',50}, {1,100}),
    {1,500} = max_bounds({'-inf',500}, {1,100}),

    {1,'+inf'}  = max_bounds({'-inf',-10}, {1,'+inf'}),
    {1,'+inf'} = max_bounds({'-inf',1}, {1,'+inf'}),
    {1,'+inf'} = max_bounds({'-inf',700}, {1,'+inf'}),

    {100,'+inf'} = max_bounds({1,99}, {100,'+inf'}),
    {100,'+inf'} = max_bounds({1,100}, {100,'+inf'}),
    {150,'+inf'} = max_bounds({150,200}, {100,'+inf'}),

    {1,'+inf'} = max_bounds({1,99}, any),
    {10,'+inf'} = max_bounds({10,'+inf'}, any),
    any = max_bounds({'-inf',70}, any),

    ok.

max_bounds(R0, R1) ->
    test_commutative_inf('max', R0, R1).

abs_bounds(_Config) ->
    Min = -7,
    Max = 7,
    Seq = lists:seq(Min, Max),
    _ = [abs_bounds_1({A,B}) ||
            A <- Seq,
            B <- lists:nthtail(A-Min, Seq)],

    Big = 1 bsl 512,

    {1,'+inf'} = do_abs({'-inf',-1}),
    {10,'+inf'} = do_abs({'-inf',-10}),

    {0,'+inf'} = do_abs({'-inf',0}),
    {0,'+inf'} = do_abs({'-inf',1}),
    {0,'+inf'} = do_abs({'-inf',10}),
    {0,'+inf'} = do_abs(any),
    {1,'+inf'} = do_abs({-Big,-Big}),

    {0,'+inf'} = do_abs({-5,'+inf'}),
    {0,'+inf'} = do_abs({0,'+inf'}),
    {1,'+inf'} = do_abs({1,'+inf'}),
    {17,'+inf'} = do_abs({17,'+inf'}),
    {0,'+inf'} = do_abs({Big,Big}),

    ok.

do_abs(R) ->
    beam_bounds:bounds('abs', R).

abs_bounds_1(R) ->
    {HighestMin,LowestMax} = min_max_unary_op('abs', R),
    {Min,Max} = beam_bounds:bounds(abs, R),
    if
        Min =:= HighestMin, LowestMax =:= Max ->
            ok;
        true ->
            io:format("~p(~p) evaluates to ~p; should be ~p\n",
                      [bif_abs,R,{Min,Max},{HighestMin,LowestMax}]),
            ct:fail(bad_min_or_max)
        end.

infer_lt_gt_bounds(_Config) ->
    {{'-inf',-1}, {'-inf',0}} = infer_lt_gt({'-inf',0}, {'-inf',0}),
    {{'-inf',1}, {'-inf',2}} = infer_lt_gt({'-inf',1}, {'-inf',2}),
    {{'-inf',-2}, {'-inf',-1}} = infer_lt_gt({'-inf',1}, {'-inf',-1}),
    {{'-inf',2}, {1,3}} = infer_lt_gt({'-inf',2}, {1,3}),

    any = infer_lt_gt({'-inf',2}, {3,10}),
    any = infer_lt_gt({'-inf',2}, {3,'+inf'}),

    {{0,10}, {1,84}}  = infer_lt_gt({0,10}, {'-inf',84}),
    {{0,83}, {1,84}}  = infer_lt_gt({0,'+inf'}, {'-inf',84}),

    {{0,'+inf'}, {42, '+inf'}}  = infer_lt_gt({0,'+inf'}, {42, '+inf'}),
    {{100,'+inf'}, {101, '+inf'}}  = infer_lt_gt({100,'+inf'}, {42, '+inf'}),

    ok.


redundant_masking(_Config) ->
    Min = -7,
    Max = 15,
    Seq = lists:seq(Min, Max),
    _ = [test_redundant_masking({A,B}, M) ||
            A <- Seq,
            B <- lists:nthtail(A-Min, Seq),
            M <- Seq],

    false = beam_bounds:is_masking_redundant({'-inf',10}, 16#ff),
    false = beam_bounds:is_masking_redundant({0,'+inf'}, 16#ff),
    ok.

test_redundant_masking({A,B}=R, M) ->
    ShouldBe = test_redundant_masking(A, B, M),
    case beam_bounds:is_masking_redundant(R, M) of
        ShouldBe ->
            ok;
        false when M band (M + 1) =/= 0 ->
            %% M + 1 is not a power of two.
            ok;
        false when A =:= B ->
            ok;
        Unexpected ->
            io:format("beam_bounds:is_masking_redundant(~p, ~p) "
                      "evaluates to ~p; should be ~p\n",
                      [R,M,Unexpected,ShouldBe]),
            ct:fail(bad_boolean)
    end.

test_redundant_masking(A, B, M) when A =< B ->
    A band M =:= A andalso test_redundant_masking(A + 1, B, M);
test_redundant_masking(_, _, _) -> true.

erl_md5(_Config) ->
    281949768489412648962353822266799178366 = check_md5(~""),
    123957004363873451094272536567338222994 = check_md5(~"hello"),

    [] = [Size || Size <- lists:seq(0, 127),
                  Bin = rand:bytes(Size),
                  erlang:md5(Bin) =/= erl_md5:md5(Bin)],

    Msg = rand:bytes(1_000_000),

    F1 = fun() -> erlang:md5(Msg) end,
    F2 = fun() -> erl_md5:md5(Msg) end,

    {T1,MD5} = bench(F1),
    {T2,MD5} = bench(F2),

    Comment = io_lib:format("erl_md5 is ~p times slower than the md5/1 BIF",
                            [round(T2 / T1 * 100) / 100]),
    {comment, Comment}.

check_md5(Bin) ->
    MD5 = erlang:md5(Bin),
    MD5 = erl_md5:md5(Bin),
    <<Res:128>> = MD5,
    Res.

bench(F) ->
    %% Return the shortest time.
    lists:min([do_bench(F) || _ <- lists:seq(1, 100)]).

do_bench(F) ->
    G = fun() ->
                exit(timer:tc(F))
        end,
    {Pid,Ref} = spawn_monitor(G),
    receive
        {'DOWN',Ref,process,Pid,Result} ->
            Result
    end.

%%%
%%% Common utilities.
%%%

test_rand(Op, A, B, C, D) ->
    R0 = rand_r(A, B),
    R1 = rand_r(C, D),
    Res = beam_bounds:bounds(Op, R0, R1),
    Res = beam_bounds:bounds(Op, R1, R0),
    test_random_pairs(Op, R0, R1, Res).

test_commutative_inf(Op, {A0,B0}=R0, {C0,D0}=R1) ->
    Res = beam_bounds:bounds(Op, R0, R1),
    Res = beam_bounds:bounds(Op, R1, R0),
    [A,B,C,D] = [case N of
                     '-inf' -> -1 bsl 512;
                     '+inf' ->  1 bsl 512;
                     _ ->       N
                 end || N <- [A0,B0,C0,D0]],
    Res = beam_bounds:bounds(Op, {A,B}, {C,D}),
    Res = beam_bounds:bounds(Op, {C,D}, {A,B}),
    test_random_pairs(Op, R0, R1, Res),
    Res;
test_commutative_inf(Op, {A0,B0}=R0, R1) ->
    Res = beam_bounds:bounds(Op, R0, R1),
    Res = beam_bounds:bounds(Op, R1, R0),
    [A,B] = [case N of
                 '-inf' -> -1 bsl 512;
                 '+inf' ->  1 bsl 512;
                 _ ->       N
             end || N <- [A0,B0]],
    Res = beam_bounds:bounds(Op, {A,B}, R1),
    Res = beam_bounds:bounds(Op, R1, {A,B}),
    test_random_pairs(Op, R0, R1, Res),
    Res;
test_commutative_inf(Op, any, R) ->
    test_commutative_inf(Op, R, any).

test_noncommutative_inf(Op, {A0,B0}=R0, {C0,D0}=R1) ->
    Res = beam_bounds:bounds(Op, R0, R1),
    [A,B,C,D] = [case N of
                     '-inf' -> -1 bsl 512;
                     '+inf' ->  1 bsl 512;
                     _ ->       N
                 end || N <- [A0,B0,C0,D0]],
    Res = beam_bounds:bounds(Op, {A,B}, {C,D}),
    test_random_pairs(Op, R0, R1, Res),
    Res;
test_noncommutative_inf(Op, {A0,B0}=R0, R1) ->
    Res = beam_bounds:bounds(Op, R0, R1),
    [A,B] = [case N of
                 '-inf' -> -1 bsl 512;
                 '+inf' ->  1 bsl 512;
                 _ ->       N
             end || N <- [A0,B0]],
    Res = beam_bounds:bounds(Op, {A,B}, R1),
    test_random_pairs(Op, R0, R1, Res),
    Res;
test_noncommutative_inf(Op, any, R) ->
    test_commutative_inf(Op, R, any).

rand_r(A0, B0) ->
    A = case A0 of
            '-' -> -rand:uniform(1000);
            '+' -> rand:uniform(1000);
            _ -> A0
        end,
    B = case B0 of
            '-' when is_integer(A) ->
                -rand:uniform(-A);
            '-' ->
                -rand:uniform(1000);
            '+' when is_integer(A), A >= 0 ->
                A + rand:uniform(1000);
            '+' ->
                rand:uniform(1000);
            _ ->
                B0
        end,
    {A,B}.

test_random_pairs(_Op, _R0, _R1, any) ->
    ok;
test_random_pairs(Op, R0, R1, Range) ->
    {A,B} = eliminate_infinity(R0),
    {C,D} = eliminate_infinity(R1),
    L0 = [{A,C}, {A,D}, {B,C}, {B,D} |
          [random_pair(A, B, C, D) ||
              _ <- lists:seq(1, 10)]],
    L1 = lists:usort(L0),
    L = [{N0,N1,Result,Range} ||
            {N0,N1} <- L1,
            Result = erlang:Op(N0, N1),
            not inf_in_range(Result, Range)],
    [] = L,
    ok.

eliminate_infinity({'-inf','+inf'}) ->
    A = rand:uniform(100),
    B = A + rand:uniform(100),
    {A,B};
eliminate_infinity({'-inf',B}) ->
    {B - rand:uniform(100), B};
eliminate_infinity({A,'+inf'}) ->
    {A, A + rand:uniform(100)};
eliminate_infinity(any) ->
    eliminate_infinity({'-inf','+inf'});
eliminate_infinity(R) ->
    R.

random_pair(A, B, C, D) ->
    {random_in_range(A, B),
     random_in_range(C, D)}.

random_in_range(A, B) ->
    A + rand:uniform(B - A + 1) - 1.

infer_lt_gt(R1, R2) ->
    case beam_bounds:infer_relop_types('>', R2, R1) of
        {Rb,Ra} ->
            {Ra,Rb} = beam_bounds:infer_relop_types('<', R1, R2);
        any ->
            any = beam_bounds:infer_relop_types('<', R1, R2)
    end.

test_commutative(Op, {Min,Max}) ->
    Seq = lists:seq(Min, Max),
    _ = [test_commutative_1(Op, {A,B}, {C,D}) ||
            A <- Seq,
            Reduced = lists:nthtail(A-Min, Seq),
            B <- Reduced,
            C <- Reduced,
            D <- lists:nthtail(C-Min, Seq),
            {A,B} =< {C,D}],
    ok.

test_commutative_1(Op, R1, R2) ->
    {HighestMin,LowestMax} = min_max_op(Op, R1, R2),
    {Min,Max} = beam_bounds:bounds(Op, R1, R2),
    {Min,Max} = beam_bounds:bounds(Op, R2, R1),
    if
        Min =:= HighestMin, LowestMax =:= Max ->
            %% The bounds are as tight as possible.
            ok;
        Min =< HighestMin, LowestMax =< Max ->
            %% The bounds are correct, but not as tight as possible.
            %%
            %% We haven't figured out how to compute tight bounds for
            %% bxor when one range includes zero and the other range
            %% can be negative.
            case {Op,R1,R2} of
                {'bxor',{A,B},{C,D}} when A < 0, B < 0, C < 0, D >= 0 ->
                    ok;
                {'bxor',{A,B},{C,D}} when A < 0, B >= 0, C < 0, D < 0 ->
                    ok;
                {'bxor',{A,B},{C,D}} when A < 0, B >= 0, C < 0, D >= 0 ->
                    ok;
                _ ->
                    io:format("~p(~p, ~p): bounds are not tight;\n"
                              "  evaluates to ~p; should be ~p\n",
                              [Op,R1,R2,{Min,Max},
                               {HighestMin,LowestMax}]),
                    ct:fail(bounds_are_not_tight)
            end;
        true ->
            io:format("~p(~p, ~p) evaluates to ~p; should be ~p\n",
                      [Op,R1,R2,{Min,Max},{HighestMin,LowestMax}]),
            ct:fail(bad_min_or_max)
        end.

test_noncommutative(Op, Range) ->
    test_noncommutative(Op, Range, Range).

test_noncommutative(Op, {Min1,Max1}, {Min2,Max2}) ->
    Seq1 = lists:seq(Min1, Max1),
    Seq2 = lists:seq(Min2, Max2),
    _ = [test_noncommutative_1(Op, {A,B}, {C,D}) ||
            A <- Seq1,
            B <- lists:nthtail(A-Min1, Seq1),
            C <- Seq2,
            D <- lists:nthtail(C-Min2, Seq2)],
    ok.

test_noncommutative_1(Op, R1, R2) ->
    {HighestMin,LowestMax} = min_max_op(Op, R1, R2),
    case beam_bounds:bounds(Op, R1, R2) of
        any ->
            case {Op,R2} of
                {'div',{0,0}} -> ok;
                {'rem',{0,0}} -> ok
            end;
        {Min,Max} when Min =< HighestMin, LowestMax =< Max ->
            ok;
        {Min,Max} ->
            io:format("~p(~p, ~p) evaluates to ~p; should be ~p\n",
                      [Op,R1,R2,{Min,Max},{HighestMin,LowestMax}]),
            ct:fail(bad_min_or_max)
        end.

min_max_op(Op, {A,B}, {C,D}) ->
    min_max_op_1(Op, A, B, C, D, {infinity,-(1 bsl 24)}).

min_max_op_1(Op, A, B, C, D, MinMax0) when A =< B ->
    MinMax = min_max_op_2(Op, A, C, D, MinMax0),
    min_max_op_1(Op, A + 1, B, C, D, MinMax);
min_max_op_1(_Op, _, _, _, _, MinMax) ->
    MinMax.

min_max_op_2(Op, A, 0, D, MinMax) when Op =:= 'div'; Op =:= 'rem' ->
    min_max_op_2(Op, A, 1, D, MinMax);
min_max_op_2(Op, A, C, D, MinMax) when C =< D ->
    Val = erlang:Op(A, C),
    case MinMax of
        {Min,Max} when Min =< Val, Val =< Max ->
            min_max_op_2(Op, A, C + 1, D, {Min,Max});
        {Min,Max} ->
            min_max_op_2(Op, A, C + 1, D, {min(Min, Val),max(Max, Val)})
    end;
min_max_op_2(_Op, _, _, _, MinMax) ->
    MinMax.

min_max_unary_op(Op, {A,B}) ->
    min_max_unary_op_1(Op, A, B, {infinity,-(1 bsl 24)}).

min_max_unary_op_1(Op, A, B, {Min,Max}) when A =< B ->
    Val = erlang:Op(A),
    if
        Min =< Val, Val =< Max ->
            min_max_unary_op_1(Op, A + 1, B, {Min,Max});
        true ->
            min_max_unary_op_1(Op, A + 1, B, {min(Min, Val),max(Max, Val)})
    end;
min_max_unary_op_1(_Op, _, _, MinMax) ->
    MinMax.

test_relop(Op) ->
    Max = 15,
    Seq = lists:seq(0, Max),
    _ = [test_relop_1(Op, {A,B}, {C,D}) ||
            A <- Seq,
            B <- lists:nthtail(A, Seq),
            C <- Seq,
            D <- lists:nthtail(C, Seq)],
    ok.

test_relop_1(Op, R1, R2) ->
    Bool = rel_op(Op, R1, R2),
    case beam_bounds:relop(Op, R1, R2) of
        Bool ->
            test_infer_relop(Bool, Op, R1, R2);
        Wrong ->
            io:format("~p(~p, ~p) evaluates to ~p; should be ~p\n",
                      [Op,R1,R2,Wrong,Bool]),
            ct:fail(bad_bool_result)
    end.

test_infer_relop(true, Op, R1, R2) ->
    any = beam_bounds:infer_relop_types(Op, R1, R2);
test_infer_relop(false, Op, R1, R2) ->
    none = beam_bounds:infer_relop_types(Op, R1, R2);
test_infer_relop('maybe', Op, {A0,B0}=R1, {C0,D0}=R2) ->
    {{A,B},{C,D}} = beam_bounds:infer_relop_types(Op, R1, R2),
    if
        A =< B, C =< D, A0 =< A, B0 >= B, C0 =< C, D0 >= D ->
            ok;
        true ->
            io:format("~p ~p infers as ~p ~p\n",
                      [R1,R2,{A,B},{C,D}]),
            ct:fail(ranges_grew)
    end,
    _ = [begin
             case in_range(X, {A,B}) andalso in_range(Y, {C,D}) of
                 true ->
                     ok;
                 false ->
                     io:format("X = ~p; Y = ~p\n", [X,Y]),
                     io:format("~p ~p infers as ~p ~p\n",
                               [R1,R2,{A,B},{C,D}]),
                     ct:fail(bad_inference)
             end
         end || X <- lists:seq(A0, B0),
                Y <- lists:seq(C0, D0),
                erlang:Op(X, Y)],
    ok.

in_range(Int, {A,B}) ->
    A =< Int andalso Int =< B.

inf_in_range(Int, {'-inf',B}) ->
    Int =< B;
inf_in_range(Int, {A,'+inf'}) ->
    A =< Int;
inf_in_range(Int, {A,B}) ->
    A =< Int andalso Int =< B.

rel_op(Op, {A,B}, {C,D}) ->
    rel_op_1(Op, A, B, C, D, none).

rel_op_1(Op, A, B, C, D, BoolResult0) when A =< B ->
    BoolResult = rel_op_2(Op, A, C, D, BoolResult0),
    rel_op_1(Op, A + 1, B, C, D, BoolResult);
rel_op_1(_Op, _, _, _, _, BoolResult) ->
    BoolResult.

rel_op_2(Op, A, C, D, BoolResult0) when C =< D ->
    Val = erlang:Op(A, C),
    BoolResult = case BoolResult0 of
                     none -> Val;
                     Val -> BoolResult0;
                     _ -> 'maybe'
                 end,
    rel_op_2(Op, A, C + 1, D, BoolResult);
rel_op_2(_Op, _, _, _, BoolResult) ->
    BoolResult.

id(I) ->
    I.
