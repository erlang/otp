%%
%% %CopyrightBegin%
%%
%% SPDX-License-Identifier: Apache-2.0
%%
%% Copyright Ericsson AB 2003-2025. All Rights Reserved.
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
-module(testDER).

-export([test/0,test_maps/0]).

-include_lib("common_test/include/ct.hrl").

test() ->
    Val = {'Set',12,{version,214},true},
    roundtrip_enc('Set', Val, <<49,12,1,1,255,2,2,0,214,161,3,2,1,12>>),
    
    ValSof = [{version,12},{message,"PrintableString"},
	      {message,"Print"},{version,11}],
    ValSofSorted = [{version,11},{version,12},
		    {message,"Print"},{message,"PrintableString"}],
    roundtrip_enc('SetOf', ValSof, ValSofSorted,
		  <<49,30,2,1,11,2,1,12,19,5,80,114,105,110,116,19,15,80,
		    114,105,110,116,97,98,108,101,83,116,114,105,110,103>>),

    ValSO = [{'Seq2',1,true},{'Seq2',120000,false},{'Seq2',3,true}],
    roundtrip('SO', ValSO),

    %% The components of a SET are sorted by tag, but not the fields
    %% of the record.
    roundtrip_enc('Set3', {'Set3',1,2,true},
                  <<49,15,160,3,2,1,2,161,3,1,1,255,162,3,2,1,1>>),
    roundtrip_enc('Set3', {'Set3',1,2,asn1_NOVALUE},
                  <<49,10,160,3,2,1,2,162,3,2,1,1>>),
    roundtrip_enc('Seq3', {'Seq3',{'Set3',1,2,asn1_NOVALUE}}, <<48,0>>),
    roundtrip_enc('Seq3', {'Seq3',{'Set3',2,1,asn1_NOVALUE}},
                  <<48,12,49,10,160,3,2,1,1,162,3,2,1,2>>).

test_maps() ->
    roundtrip_enc('Set3', #{c => 1, a => 2, b => true},
                  <<49,15,160,3,2,1,2,161,3,1,1,255,162,3,2,1,1>>),
    roundtrip_enc('Set3', #{c => 1, a => 2},
                  <<49,10,160,3,2,1,2,162,3,2,1,1>>),
    roundtrip_enc('Seq3', #{s => #{c => 1, a => 2}}, <<48,0>>),
    roundtrip_enc('Seq3', #{s => #{c => 2, a => 1}},
                  <<48,12,49,10,160,3,2,1,1,162,3,2,1,2>>).

roundtrip(T, V) ->
    asn1_test_lib:roundtrip('DERSpec', T, V).

roundtrip_enc(T, V, Enc) ->
    Enc = asn1_test_lib:roundtrip_enc('DERSpec', T, V).

roundtrip_enc(T, V, Expected, Enc) ->
    Enc = asn1_test_lib:roundtrip_enc('DERSpec', T, V, Expected).
