%%
%% %CopyrightBegin%
%%
%% SPDX-License-Identifier: Apache-2.0
%%
%% Copyright Ericsson AB 2002-2025. All Rights Reserved.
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
-module(testOpenTypeImplicitTag).

-export([main/1]).

-include_lib("common_test/include/ct.hrl").


main(jer) ->
    roundtrip('Seq', {'Seq',<<"123">>,<<"456">>,12,<<"789">>}),
    roundtrip('Seq', {'Seq',<<"4711">>,asn1_NOVALUE,12,<<"1137">>}),
    roundtrip('Nested', {'Nested',<<"1">>,<<"2">>,<<"3">>}),
    ok;
main(Rules) ->
    roundtrip('Seq', {'Seq',<<1,1,255>>,<<1,1,255>>,12,<<1,1,255>>}),
    roundtrip('Seq', {'Seq',<<1,1,255>>,asn1_NOVALUE,12,<<1,1,255>>}),
    Enc = roundtrip('Nested', {'Nested',<<1,1,255>>,<<1,1,0>>,<<2,1,5>>}),
    case Rules of
	ber ->
	    %% The inner tag in front of an open type is explicit, and
	    %% the implicit outer tag replaces it.
	    <<16#30,15,16#A1,3,1,1,16#FF,16#A3,3,1,1,0,16#A5,3,2,1,5>> = Enc;
	_ ->
	    ok
    end,
    ok.


roundtrip(T, V) ->
    asn1_test_lib:roundtrip('OpenTypeImplicitTag', T, V).
