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
-module(string_prop).
-compile([export_all, nowarn_export_all]).

-include_lib("common_test/include/ct_property_test.hrl").

%% Property tests for the `string` module.
%%
%% Two kinds of properties:
%%
%%  * Invariants (prop_*): content conservation, consistency between
%%    functions, independence of the chardata representation and the
%%    type of the result.
%%
%%  * Grapheme cluster boundaries (prop_gc_*): the result must equal a
%%    reference computed on string:to_graphemes/1 of the whole string,
%%    as the module documentation says the functions work on grapheme
%%    clusters (GH-12206, GH-12223).
%%
%%  * Invalid UTF-8 (prop_invalid_utf8): the module documentation says
%%    the functions can crash for non-valid input, but a function that
%%    returns must not lose, add or reorder bytes of the input.

-define(NUMTESTS, 1000).

%%%%%%%%%%%%%%%%%%
%%% Invariants %%%
%%%%%%%%%%%%%%%%%%

%% length/1 counts the clusters of to_graphemes/1, and the clusters
%% contain all code points in order.
prop_length() ->
    numtests(
      ?FORALL(S, str(),
              begin
                  Cs = cps(S),
                  Gs = string:to_graphemes(S),
                  string:length(S) =:= length(Gs)
                      andalso flat(Gs) =:= Cs
              end)).

%% next_grapheme/1 steps through the same clusters as to_graphemes/1.
prop_next_grapheme() ->
    numtests(
      ?FORALL(S, str(),
              next_graphemes(S) =:= string:to_graphemes(S))).

%% reverse/1 reverses the list of grapheme clusters.
prop_reverse() ->
    numtests(
      ?FORALL(S, str(),
              cps(string:reverse(S)) =:=
                  flat(lists:reverse(string:to_graphemes(S))))).

%% slice/3 picks whole clusters by position.
prop_slice() ->
    numtests(
      ?FORALL({S, Start, Len}, {str(), choose(0, 12), choose(0, 12)},
              begin
                  Gs = string:to_graphemes(S),
                  Exp = flat(lists:sublist(Gs, Start + 1, Len)),
                  cps(string:slice(S, Start, Len)) =:= Exp
              end)).

%% find/3 returns a suffix of the string that starts with the pattern.
prop_find() ->
    numtests(
      ?FORALL({{S, P}, Dir}, {str_pat(), elements([leading, trailing])},
              case string:find(S, P, Dir) of
                  nomatch -> true;
                  R ->
                      Cs = cps(S), Rs = cps(R),
                      lists:suffix(Rs, Cs) andalso lists:prefix(cps(P), Rs)
              end)).

%% Joining the parts of split/3 with the pattern gives the string back.
prop_split() ->
    numtests(
      ?FORALL({{S, P}, Dir}, {str_pat(), elements([leading, trailing, all])},
              begin
                  Parts = string:split(S, P, Dir),
                  ?WHENFAIL(report(S, P, Parts),
                            flat(lists:join(cps(P), [cps(X) || X <- Parts]))
                            =:= cps(S))
              end)).

%% replace/4 is split/3 joined with the replacement.
prop_replace() ->
    numtests(
      ?FORALL({{S, P}, Dir}, {str_pat(), elements([leading, trailing, all])},
              begin
                  Rep = "<>",
                  Exp = flat(lists:join(Rep, [cps(X) || X <- string:split(S, P, Dir)])),
                  cps(string:replace(S, P, Rep, Dir)) =:= Exp
              end)).

%% trim/3 removes only separator code points, and only from the
%% trimmed end(s).
prop_trim() ->
    numtests(
      ?FORALL({{S, P}, Dir}, {str_pat(), elements([leading, trailing, both])},
              begin
                  Seps = seps(P),
                  Cs = cps(S),
                  Rs = cps(string:trim(S, Dir, Seps)),
                  ?WHENFAIL(report(S, P, Rs), trimmed(Dir, Rs, Cs, Seps))
              end)).

trimmed(leading, Rs, Cs, Seps) ->
    lists:suffix(Rs, Cs)
        andalso only(lists:sublist(Cs, length(Cs) - length(Rs)), Seps);
trimmed(trailing, Rs, Cs, Seps) ->
    lists:prefix(Rs, Cs)
        andalso only(lists:nthtail(length(Rs), Cs), Seps);
trimmed(both, [], Cs, Seps) ->
    only(Cs, Seps);
trimmed(both, Rs, Cs, Seps) ->
    case infix(Rs, Cs) of
        {ok, Pre, Post} -> only(Pre, Seps) andalso only(Post, Seps);
        false -> false
    end.

%% take/2,3,4 split the string in two parts without losing anything.
prop_take() ->
    numtests(
      ?FORALL({{S, P}, Compl, Dir},
              {str_pat(), elements([false, true]), elements([leading, trailing])},
              begin
                  {L, T} = string:take(S, seps(P), Compl, Dir),
                  cps(L) ++ cps(T) =:= cps(S)
              end)).

%% lexemes/2 drops only separators and never returns empty lexemes.
prop_lexemes() ->
    numtests(
      ?FORALL({S, P}, str_pat(),
              begin
                  Seps = seps(P),
                  Lex = [cps(L) || L <- string:lexemes(S, Seps)],
                  not lists:member([], Lex)
                      andalso drop(flat(Lex), Seps) =:= drop(cps(S), Seps)
              end)).

%% nth_lexeme/3 returns the same lexemes as lexemes/2.
prop_nth_lexeme() ->
    numtests(
      ?FORALL({S, P}, str_pat(),
              begin
                  Seps = seps(P),
                  Lex = [cps(L) || L <- string:lexemes(S, Seps)],
                  ByN = [cps(string:nth_lexeme(S, N, Seps))
                         || N <- lists:seq(1, length(Lex))],
                  ?WHENFAIL(report(S, P, {Lex, ByN}), Lex =:= ByN)
              end)).

%% Every function gives the same answer for the same string as a flat
%% list, a binary or mixed (deep) chardata.
prop_representation() ->
    numtests(
      ?FORALL({{Cs, P}, Op}, {str_pat_cps(), elements(ops())},
              begin
                  Rs = [norm(Op, catch_op(Op, build(R, Cs), build(RP, P)))
                        || R <- [list, bin, deep, {mixed, 1}, {mixed, 2}],
                           RP <- [list, bin, deep, {mixed, 1}]],
                  ?WHENFAIL(io:format("Op ~p~n string ~w~n pattern ~w~n results ~p~n",
                                      [Op, Cs, P, Rs]),
                            length(lists:usort(Rs)) =:= 1)
              end)).

%% Unless otherwise specified the result has the type of the input: for
%% a binary string (and binary pattern) every part of the result is a
%% binary; for a flat list the result contains no binaries.
prop_result_type() ->
    numtests(
      ?FORALL({{Cs, P}, Op, R}, {str_pat_cps(), elements(typed_ops()), elements([list, bin])},
              begin
                  Res = catch_op(Op, build(R, Cs), build(R, P), build(R, "<>")),
                  ?WHENFAIL(io:format("Op ~p (~p)~n string ~w~n pattern ~w~n result ~w~n",
                                      [Op, R, Cs, P, Res]),
                            typed(R, parts(Op, Res)))
              end)).

%% Operations whose result type follows the input type.
typed_ops() ->
    ops() -- [length, to_graphemes, reverse, next_grapheme, {pad, 12}].

parts(_, {crash, _, _} = C) -> [C];
parts(_, nomatch) -> [];
parts(Op, L) when Op =:= lexemes; Op =:= lines; element(1, Op) =:= split; element(1, Op) =:= replace -> L;
parts(_, {A, B}) -> [A, B];
parts(_, X) -> [X].

typed(bin, Parts) -> lists:all(fun is_binary/1, Parts);
typed(list, Parts) -> not lists:any(fun has_binary/1, Parts).

has_binary(B) when is_binary(B) -> true;
has_binary(L) when is_list(L) -> lists:any(fun has_binary/1, L);
has_binary(_) -> false.

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%%% Grapheme cluster boundary properties %%%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

%% GH-12223
prop_gc_prefix() -> gc_prop(prefix).

%% GH-12206
prop_gc_find() -> gc_prop({find, elements([leading, trailing])}).
prop_gc_split() -> gc_prop({split, elements([leading, trailing, all])}).
prop_gc_replace() -> gc_prop({replace, elements([leading, trailing, all])}).
prop_gc_trim() -> gc_prop({trim, elements([leading, trailing, both])}).
prop_gc_take() -> gc_prop({take, elements([leading, trailing])}).
prop_gc_take_complement() -> gc_prop({take_complement, elements([leading, trailing])}).
prop_gc_lexemes() -> gc_prop(lexemes).
prop_gc_nth_lexeme() -> gc_prop(nth_lexeme).
prop_gc_chomp() -> gc_prop(chomp).
prop_gc_lines() -> gc_prop(lines).

gc_prop(OpGen) ->
    numtests(
      ?FORALL({{Cs, P}, Op, R, RP}, {str_pat_cps(), OpGen, repr(), repr()},
              begin
                  Exp = ref(Op, Cs, P),
                  Act = norm(Op, catch_op(Op, build(R, Cs), build(RP, P))),
                  ?WHENFAIL(io:format("Op ~p (string ~p, pattern ~p)~n"
                                      " string   ~w~n pattern  ~w~n"
                                      " actual   ~w~n expected ~w~n",
                                      [Op, R, RP, Cs, P, Act, Exp]),
                            Act =:= Exp)
              end)).

%%%%%%%%%%%%%%%%%%%%
%%% Invalid UTF-8 %%%
%%%%%%%%%%%%%%%%%%%%

%% A function may raise on invalid UTF-8, but a returned result must be
%% made of the bytes of the input: nothing lost, added or reordered.
prop_invalid_utf8() ->
    numtests(
      ?FORALL({S, P, Op}, {invalid_str(), pat_valid(), elements(invalid_ops())},
              begin
                  Res = try {ok, inv_op(Op, S, P)}
                        catch error:_ -> raised
                        end,
                  ?WHENFAIL(io:format("Op ~p~n string  ~w~n pattern ~w~n result  ~w~n",
                                      [Op, S, P, Res]),
                            Res =:= raised orelse conserved(Op, S, P, element(2, Res)))
              end)).

invalid_ops() ->
    [prefix, {find, leading}, {find, trailing},
     {split, leading}, {split, trailing}, {split, all},
     {take, leading}, {take, trailing}, take_complement,
     {trim, leading}, {trim, trailing}, {trim, both},
     lexemes, slice, to_graphemes, next_grapheme, next_codepoint, lines].

%% Separators are ASCII so that they can be removed at byte level.
-define(INV_SEPS, [$a, $\s, $,]).

inv_op(prefix, S, P) -> string:prefix(S, P);
inv_op({find, D}, S, P) -> string:find(S, P, D);
inv_op({split, D}, S, P) -> string:split(S, P, D);
inv_op({take, D}, S, _) -> string:take(S, ?INV_SEPS, false, D);
inv_op(take_complement, S, _) -> string:take(S, ?INV_SEPS, true);
inv_op({trim, D}, S, _) -> string:trim(S, D, ?INV_SEPS);
inv_op(lexemes, S, _) -> string:lexemes(S, ?INV_SEPS);
inv_op(slice, S, _) -> string:slice(S, 1, 2);
inv_op(to_graphemes, S, _) -> string:to_graphemes(S);
inv_op(next_grapheme, S, _) -> string:next_grapheme(S);
inv_op(next_codepoint, S, _) -> string:next_codepoint(S);
inv_op(lines, S, _) -> string:lines(S).

conserved(prefix, _, _, nomatch) -> true;
conserved(prefix, S, P, R) -> <<(bytes(P))/binary, (bytes(R))/binary>> =:= bytes(S);
conserved({find, _}, _, _, nomatch) -> true;
conserved({find, _}, S, P, R) ->
    is_suffix(bytes(R), bytes(S)) andalso is_bprefix(bytes(P), bytes(R));
conserved({split, _}, S, P, Parts) ->
    join_bytes(Parts, bytes(P)) =:= bytes(S);
conserved({take, _}, S, _, {L, T}) -> <<(bytes(L))/binary, (bytes(T))/binary>> =:= bytes(S);
conserved(take_complement, S, _, {L, T}) -> <<(bytes(L))/binary, (bytes(T))/binary>> =:= bytes(S);
conserved({trim, _}, S, _, R) ->
    bytes(R) =:= <<>> orelse binary:match(bytes(S), bytes(R)) =/= nomatch;
conserved(lexemes, S, _, Lex) ->
    lists:all(fun(L) -> bytes(L) =/= <<>> end, Lex)
        andalso drop_bytes(bytes(Lex)) =:= drop_bytes(bytes(S));
conserved(slice, S, _, R) -> bytes(R) =:= <<>> orelse binary:match(bytes(S), bytes(R)) =/= nomatch;
%% One line per LF, plus one if bytes follow the last LF, and only
%% line endings are removed.
conserved(lines, S, _, Ls) ->
    Parts = binary:split(bytes(S), <<"\n">>, [global]),
    Expect = case lists:last(Parts) of
                 <<>> -> length(Parts) - 1;
                 _ -> length(Parts)
             end,
    length(Ls) =:= Expect
        andalso lists:all(fun(L) -> binary:match(bytes(L), <<"\n">>) =:= nomatch end, Ls)
        andalso drop_crlf(bytes(Ls)) =:= drop_crlf(bytes(S));
conserved(to_graphemes, S, _, Gs) -> bytes(Gs) =:= bytes(S);
conserved(Op, S, _, R) when Op =:= next_grapheme; Op =:= next_codepoint ->
    case R of
        [] -> bytes(S) =:= <<>>;
        {error, Rest} -> bytes(Rest) =:= bytes(S);       %% nothing consumed
        [G|Rest] -> <<(bytes(G))/binary, (bytes(Rest))/binary>> =:= bytes(S)
    end;
conserved(_, _, _, _) -> false.

%% Raw byte image of chardata: code points UTF-8 encoded, binaries as
%% they are (valid or not), improper tails followed. Anything else, e.g.
%% a leaked internal error tuple, gives bytes that never match.
bytes(B) when is_binary(B) -> B;
bytes(C) when is_integer(C) -> <<C/utf8>>;
bytes([]) -> <<>>;
bytes([H|T]) -> <<(bytes(H))/binary, (bytes(T))/binary>>;
bytes(Other) -> term_to_binary({not_chardata, Other}).

join_bytes([P], _) -> bytes(P);
join_bytes([P|Ps], Sep) -> <<(bytes(P))/binary, Sep/binary, (join_bytes(Ps, Sep))/binary>>.

drop_bytes(B) -> << <<C>> || <<C>> <= B, not lists:member(C, ?INV_SEPS) >>.

drop_crlf(B) -> << <<C>> || <<C>> <= B, C =/= $\r, C =/= $\n >>.

is_suffix(S, B) ->
    SS = byte_size(S), BS = byte_size(B),
    SS =< BS andalso binary_part(B, BS - SS, SS) =:= S.

is_bprefix(P, B) ->
    byte_size(P) =< byte_size(B) andalso binary_part(B, 0, byte_size(P)) =:= P.

%%%%%%%%%%%%%%%%%%
%%% Generators %%%
%%%%%%%%%%%%%%%%%%

%% Code points chosen to exercise each grapheme cluster rule.
cp() ->
    frequency(alphabet()).

alphabet() ->
    [{6, choose($a, $e)},
     {2, oneof([$\s, $;, $,])},
     {3, oneof([$\r, $\n])},                  %% GB3, GB4, GB5
     {3, oneof([16#301, 16#308])},            %% Extend (GB9)
     {1, 16#200D},                            %% ZWJ (GB9, GB11)
     {2, oneof([16#1F1EA, 16#1F1F8])},        %% Regional indicator (GB12, GB13)
     {1, oneof([16#1F468, 16#1F469, 16#A9])}, %% Extended_Pictographic (GB11)
     {1, 16#1F3FB},                           %% Emoji modifier (Extend)
     {2, oneof([16#915, 16#937])},            %% InCB Consonant (GB9c)
     {2, 16#94D},                             %% InCB Linker, virama (GB9c)
     {1, 16#93E},                             %% SpacingMark (GB9a)
     {1, oneof([16#AC00, 16#AC01])},          %% Precomposed Hangul LV, LVT
     {1, oneof([16#600, 16#11A84])},          %% Prepend (GB9b)
     {1, oneof([16#1100, 16#1161, 16#11A8])}, %% Hangul jamo L, V, T (GB6-GB8)
     %% Random code points from some scripts
     {3, choose(16#80, 16#FF)},               %% Latin-1, incl. C1 controls
     {1, choose(16#100, 16#24F)},             %% Latin Extended-A/B
     {1, choose(16#370, 16#3FF)},             %% Greek
     {1, choose(16#400, 16#4FF)},             %% Cyrillic, incl. Extend marks
     {1, choose(16#5D0, 16#5EA)},             %% Hebrew
     {1, choose(16#E01, 16#E3A)},             %% Thai, incl. Extend marks
     {1, choose(16#3041, 16#30FF)},           %% Kana, incl. Extend marks
     {1, choose(16#4E00, 16#9FFF)},           %% CJK
     {1, choose(16#AC00, 16#D7A3)},           %% Hangul syllables
     {1, any_cp()}].

any_cp() ->
    oneof([choose(0, 16#D7FF), choose(16#E000, 16#10FFFF)]).

%% Strings are built from single code points and from short sequences
%% that form multi code point clusters, so that the interesting
%% neighbours are common.
cps_gen() ->
    ?LET(Parts, non_empty(resize(8, list(frequency([{3, ?LET(C, cp(), [C])},
                                                    {1, cluster()}])))),
         lists:append(Parts)).

cluster() ->
    oneof([[$\r, $\n],
           [$a, 16#301],
           [16#1F1EA, 16#1F1F8],
           [16#1F1EA, 16#1F1EA, 16#1F1F8],
           [16#915, 16#94D, 16#937],
           [16#915, 16#93E],
           [16#1F468, 16#200D, 16#1F469],
           [16#1F468, 16#1F3FB, 16#200D, 16#1F469],
           [16#600, $a],
           [16#1100, 16#1161, 16#11A8]]).

%% The pattern is usually a part of the string, so that it is found.
pat_gen(Cs) ->
    frequency([{3, ?LET({I, L}, {choose(1, length(Cs)), choose(1, 3)},
                        lists:sublist(Cs, I, L))},
               {2, ?LET(L, choose(1, 4), lists:sublist(Cs, L))},
               {1, non_empty(resize(3, list(cp())))}]).

str_pat_cps() ->
    ?LET(Cs, cps_gen(), ?LET(P, pat_gen(Cs), {Cs, P})).

%% String and pattern as chardata, in any representation.
str_pat() ->
    ?LET({{Cs, P}, R1, R2}, {str_pat_cps(), repr(), repr()},
         {build(R1, Cs), build(R2, P)}).

str() ->
    ?LET({Cs, R}, {cps_gen(), repr()}, build(R, Cs)).

repr() ->
    oneof([list, bin, deep, {mixed, choose(1, 3)}]).

%% Chardata with at least one invalid UTF-8 sequence in a binary,
%% possibly with an improper (binary) tail.
invalid_str() ->
    ?LET({Pre, Bad, Post}, {seg_list(), bad_bin(), seg_list()},
         oneof([Bad,
                Pre ++ [Bad | Post],
                improper(Pre, Bad)])).

seg_list() ->
    resize(3, list(?LET({Cs, R}, {cps_gen(), repr()}, build(R, Cs)))).

bad_bin() ->
    ?LET({Cs1, B, Cs2}, {cps_gen(), bad_bytes(), cps_gen()},
         oneof([B,
                <<(unicode:characters_to_binary(Cs1))/binary, B/binary>>,
                <<(unicode:characters_to_binary(Cs1))/binary, B/binary,
                  (unicode:characters_to_binary(Cs2))/binary>>])).

bad_bytes() ->
    elements([<<128>>, <<191>>, <<255>>, <<254>>,
              <<192,128>>, <<193,191>>,           %% overlong
              <<224,128,128>>,                    %% overlong 3-byte
              <<237,160,128>>,                    %% surrogate
              <<244,144,128,128>>,                %% above 16#10FFFF
              <<240,159,144>>, <<226,157>>, <<194>>]). %% truncated

improper([], Tail) -> Tail;
improper([H|T], Tail) -> [H|improper(T, Tail)].

pat_valid() ->
    ?LET({Cs, R}, {non_empty(resize(2, list(cp()))), repr()}, build(R, Cs)).

build(list, Cs) -> Cs;
build(bin, Cs) -> unicode:characters_to_binary(Cs);
build(deep, Cs) -> [[C] || C <- Cs];
build({mixed, N}, Cs) ->
    %% Alternate binary and list chunks, cut at code point positions
    %% (possibly inside a grapheme cluster).
    mixed(Cs, N, bin).

mixed([], _, _) -> [];
mixed(Cs, N, Type) ->
    {H, T} = lists:split(min(N, length(Cs)), Cs),
    Chunk = case Type of
                bin -> unicode:characters_to_binary(H);
                list -> H
            end,
    [Chunk | mixed(T, N, other(Type))].

other(bin) -> list;
other(list) -> bin.

numtests(Prop) ->
    ?MOD_eqc:numtests(?NUMTESTS, Prop).

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%%% Operations under test %%%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

ops() ->
    [length, to_graphemes, reverse, next_grapheme, prefix,
     {find, leading}, {find, trailing},
     {split, leading}, {split, trailing}, {split, all},
     {replace, leading}, {replace, trailing}, {replace, all},
     {trim, leading}, {trim, trailing}, {trim, both},
     {take, leading}, {take, trailing},
     {take_complement, leading}, {take_complement, trailing},
     lexemes, nth_lexeme, chomp, {slice, 1, 3}, {pad, 12}, casefold, uppercase,
     lines].

catch_op(Op, S, P) ->
    catch_op(Op, S, P, "<>").

catch_op(Op, S, P, Rep) ->
    try op(Op, S, P, Rep)
    catch Class:Reason -> {crash, Class, Reason}
    end.

op(length, S, _, _) -> string:length(S);
op(to_graphemes, S, _, _) -> string:to_graphemes(S);
op(reverse, S, _, _) -> string:reverse(S);
op(next_grapheme, S, _, _) -> next_graphemes(S);
op(prefix, S, P, _) -> string:prefix(S, P);
op({find, D}, S, P, _) -> string:find(S, P, D);
op({split, D}, S, P, _) -> string:split(S, P, D);
op({replace, D}, S, P, Rep) -> string:replace(S, P, Rep, D);
op({trim, D}, S, P, _) -> string:trim(S, D, api_seps(P));
op({take, D}, S, P, _) -> string:take(S, api_seps(P), false, D);
op({take_complement, D}, S, P, _) -> string:take(S, api_seps(P), true, D);
op(lexemes, S, P, _) -> string:lexemes(S, api_seps(P));
op(nth_lexeme, S, P, _) -> string:nth_lexeme(S, 2, api_seps(P));
op(chomp, S, _, _) -> string:chomp(S);
op({slice, St, L}, S, _, _) -> string:slice(S, St, L);
op({pad, N}, S, _, _) -> string:pad(S, N);
op(casefold, S, _, _) -> string:casefold(S);
op(uppercase, S, _, _) -> string:uppercase(S);
op(lines, S, _, _) -> string:lines(S).

%% Normalise a result to flat code point lists so that different
%% representations can be compared.
norm(_, {crash, _, _} = C) -> C;
norm(_, nomatch) -> nomatch;
norm(_, N) when is_integer(N) -> N;
norm(Op, Parts) when Op =:= to_graphemes; Op =:= next_grapheme ->
    [gc_cps(G) || G <- Parts];
norm(Op, Parts) when Op =:= lexemes; Op =:= lines; element(1, Op) =:= split ->
    [cps(X) || X <- Parts];
norm(_, {A, B}) -> {cps(A), cps(B)};
norm(_, S) -> cps(S).

%%%%%%%%%%%%%%%%%
%%% Reference %%%
%%%%%%%%%%%%%%%%%

%% Reference implementations working on the grapheme clusters of the
%% whole string. Separators and patterns only match whole clusters.
ref(prefix, Cs, P) ->
    case match_at(gcs(Cs), P) of
        {ok, After} -> flat(After);
        no -> nomatch
    end;
ref({find, D}, Cs, P) ->
    case pick(D, hits(gcs(Cs), P)) of
        none -> nomatch;
        {_, At} -> flat(At)
    end;
ref({split, all}, Cs, P) ->
    [flat(X) || X <- split_all(gcs(Cs), P, [], [])];
ref({split, D}, Cs, P) ->
    case pick(D, hits(gcs(Cs), P)) of
        none -> [Cs];
        {Before, At} ->
            {ok, After} = match_at(At, P),
            [flat(Before), flat(After)]
    end;
ref({replace, D}, Cs, P) ->
    flat(lists:join("<>", ref({split, D}, Cs, P)));
ref(chomp, Cs, _) ->
    trim_ref(trailing, Cs, fun(G) -> G =:= $\n orelse G =:= [$\r, $\n] end);
ref({trim, D}, Cs, P) ->
    trim_ref(D, Cs, is_sep(P));
ref({take, leading}, Cs, P) ->
    {L, T} = lists:splitwith(is_sep(P), gcs(Cs)),
    {flat(L), flat(T)};
ref({take, trailing}, Cs, P) ->
    {RT, RL} = lists:splitwith(is_sep(P), lists:reverse(gcs(Cs))),
    {flat(lists:reverse(RL)), flat(lists:reverse(RT))};
ref({take_complement, leading}, Cs, P) ->
    {L, T} = lists:splitwith(is_not_sep(P), gcs(Cs)),
    {flat(L), flat(T)};
ref({take_complement, trailing}, Cs, P) ->
    {RT, RL} = lists:splitwith(is_not_sep(P), lists:reverse(gcs(Cs))),
    {flat(lists:reverse(RL)), flat(lists:reverse(RT))};
ref(nth_lexeme, Cs, P) ->
    case ref(lexemes, Cs, P) of
        [_, L2 | _] -> L2;
        _ -> []
    end;
ref(lexemes, Cs, P) ->
    IsSep = is_sep(P),
    [flat(L) || L <- lex(gcs(Cs), IsSep, [], []), L =/= []];
%% Lines end at the clusters "\n" and "\r\n"; empty lines are kept,
%% but a line ending at the end does not start a new line.
ref(lines, Cs, _) ->
    IsEnd = fun(G) -> G =:= $\n orelse G =:= [$\r, $\n] end,
    Ls = [flat(L) || L <- lex(gcs(Cs), IsEnd, [], [])],
    case lists:last(Ls) of
        [] -> lists:droplast(Ls);
        _ -> Ls
    end.

trim_ref(D, Cs, IsSep) ->
    Gs0 = gcs(Cs),
    Gs1 = case D of
              trailing -> Gs0;
              _ -> lists:dropwhile(IsSep, Gs0)
          end,
    Gs2 = case D of
              leading -> Gs1;
              _ -> lists:reverse(lists:dropwhile(IsSep, lists:reverse(Gs1)))
          end,
    flat(Gs2).

gcs(Cs) -> string:to_graphemes(Cs).

is_sep(P) ->
    Seps = gc_seps(P),
    fun(G) -> lists:member(G, Seps) end.

is_not_sep(P) ->
    IsSep = is_sep(P),
    fun(G) -> not IsSep(G) end.

%% The clusters Gs start with exactly the code points P.
match_at(Gs, []) -> {ok, Gs};
match_at([G|Gs], P) ->
    case lists:prefix(gc_cps(G), P) of
        true -> match_at(Gs, lists:nthtail(length(gc_cps(G)), P));
        false -> no
    end;
match_at([], _) -> no.

%% All matches as {ClustersBefore, ClustersFromMatch}, left to right.
hits(Gs, P) -> hits(Gs, P, []).
hits([], _, _) -> [];
hits([G|Rest] = Gs, P, Before) ->
    Hit = case match_at(Gs, P) of
              {ok, _} -> [{lists:reverse(Before), Gs}];
              no -> []
          end,
    Hit ++ hits(Rest, P, [G|Before]).

pick(_, []) -> none;
pick(leading, [H|_]) -> H;
pick(trailing, Hs) -> lists:last(Hs).

split_all([], _, Cur, Acc) ->
    lists:reverse([lists:reverse(Cur)|Acc]);
split_all([G|Rest] = Gs, P, Cur, Acc) ->
    case match_at(Gs, P) of
        {ok, After} -> split_all(After, P, [], [lists:reverse(Cur)|Acc]);
        no -> split_all(Rest, P, [G|Cur], Acc)
    end.

lex([], _, Cur, Acc) ->
    lists:reverse([lists:reverse(Cur)|Acc]);
lex([G|Gs], IsSep, Cur, Acc) ->
    case IsSep(G) of
        true -> lex(Gs, IsSep, [], [lists:reverse(Cur)|Acc]);
        false -> lex(Gs, IsSep, [G|Cur], Acc)
    end.

%%%%%%%%%%%%%%%
%%% Helpers %%%
%%%%%%%%%%%%%%%

cps(S) -> unicode:characters_to_list(S).

gc_cps(G) when is_integer(G) -> [G];
gc_cps(G) -> G.

flat(Gs) -> lists:append([gc_cps(G) || G <- Gs]).

%% Single code point separators, for the invariant properties.
seps(P) -> lists:usort(cps(P)).

%% The grapheme clusters of P as separators, e.g. "\r\n" or [$a, 16#301].
gc_seps(P) -> lists:usort(string:to_graphemes(P)).

%% gc_seps/1 as passed to the API: a cluster of one code point may also
%% be written as a list, e.g. "\n" (here for odd code points).
api_seps(P) ->
    [if is_integer(G), G rem 2 =:= 1 -> [G]; true -> G end || G <- gc_seps(P)].

drop(Cs, Seps) -> [C || C <- Cs, not lists:member(C, Seps)].

only(Cs, Seps) -> lists:all(fun(C) -> lists:member(C, Seps) end, Cs).

%% Find Sub as a contiguous part of Cs: {ok, Before, After}.
infix(Sub, Cs) -> infix(Sub, Cs, []).
infix(Sub, Cs, Rev) ->
    case lists:prefix(Sub, Cs) of
        true -> {ok, lists:reverse(Rev), lists:nthtail(length(Sub), Cs)};
        false when Cs =:= [] -> false;
        false -> infix(Sub, tl(Cs), [hd(Cs)|Rev])
    end.

next_graphemes(S) ->
    case string:next_grapheme(S) of
        [G|Rest] -> [G | next_graphemes(Rest)];
        [] -> []
    end.

report(S, P, Res) ->
    io:format("string  ~w~npattern ~w~nresult  ~w~n", [cps(S), cps(P), Res]).
