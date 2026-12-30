%%
%% %CopyrightBegin%
%%
%% SPDX-License-Identifier: Apache-2.0
%%
%% Copyright Ericsson AB 2012-2025. All Rights Reserved.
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

-module(testMultipleLevels).
-export([main/1,long_names/0]).

main(_) ->
    Data = {'Top',{short,"abc"},{long,"a long string follows here"}},
    roundtrip('Top', Data).

long_names() ->
    [One,Two,Three] = [list_to_atom("component-" ++ N ++ "-" ++
                                        lists:duplicate(70, $x)) ||
                          N <- ["one","two","three"]],
    Other = list_to_atom("other-" ++ atom_to_list(Three)),
    Data = #{One => #{Two => [#{Three => #{a => 1}, Other => {b,true}},
                              #{Three => #{a => 2},
                                Other => {c,[#{d => 3},#{d => 4}]}}]}},
    asn1_test_lib:roundtrip('LongNames', 'T', Data).

roundtrip(T, V) ->
    asn1_test_lib:roundtrip('MultipleLevels', T, V).
