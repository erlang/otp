%%
%% %CopyrightBegin%
%%
%% SPDX-License-Identifier: Apache-2.0
%%
%% Copyright Ericsson AB 1996-2026. All Rights Reserved.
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
%% A string library that works on grapheme clusters. The searching
%% functions only match on grapheme cluster boundaries.
%%
%% GC (grapheme cluster) implies that the length of string 'ß↑e̊' is 3 though
%% it is represented by the codepoints [223,8593,101,778] or the
%% utf8 binary <<195,159,226,134,145,101,204,138>>
%%
%% And that searching for strings or graphemes finds the correct positions:
%%
%% find("eeeee̊eee", "e̊") -> "e̊ee".:
%% find("1£4e̊abcdef", "e") -> "ef"
%%
%% Most functions expect all input to be normalized to one form,
%% see unicode:characters_to_nfc and unicode:characters_to_nfd functions.
%% When appending strings no checking is done to verify that the
%% result is valid unicode strings.
%%
%% The functions may crash for invalid utf-8 input.
%%
%% Return value should be kept consistent when return type is
%% unicode:chardata() i.e. binary input => binary output,
%% list input => list output mixed input => mixed output
%%
-module(string).
-moduledoc """
String processing functions.

This module provides functions for string processing.

A string in this module is represented by `t:unicode:chardata/0`, that is, a
list of codepoints, binaries with UTF-8-encoded codepoints (_UTF-8 binaries_),
or a mix of the two.

```text
"abcd"               is a valid string
<<"abcd">>           is a valid string
["abcd"]             is a valid string
<<"abc..åäö"/utf8>>  is a valid string
<<"abc..åäö">>       is NOT a valid string,
                     but a binary with Latin-1-encoded codepoints
[<<"abc">>, "..åäö"] is a valid string
[atom]               is NOT a valid string
```

This module operates on grapheme clusters. A _grapheme cluster_ is a
user-perceived character, which can be represented by several codepoints.

```text
"å"  [229] or [97, 778]
"e̊"  [101, 778]
```

The string length of "ß↑e̊" is 3, even though it is represented by the codepoints
`[223,8593,101,778]` or the UTF-8 binary `<<195,159,226,134,145,101,204,138>>`.

Splitting and appending strings is to be done on grapheme clusters borders.
There is no verification that the results of appending strings are valid or
normalized.

Most of the functions expect all input to be normalized to one form, see for
example `unicode:characters_to_nfc_list/1`.

Language or locale specific handling of input is not considered in any function.

The functions can crash for non-valid input strings. For example, the functions
expect UTF-8 binaries but not all functions verify that all binaries are encoded
correctly.

Unless otherwise specified the return value type is the same as the input type.
That is, binary input returns binary output, list input returns a list output,
and mixed input can return a mixed output.

```erlang
1> string:trim("  sarah  ").
"sarah"
2> string:trim(<<"  sarah  ">>).
<<"sarah">>
3> string:lexemes("foo bar", " ").
["foo","bar"]
4> string:lexemes(<<"foo bar">>, " ").
[<<"foo">>,<<"bar">>]
```

Note that `"\r\n"` (`[$\r,$\n]`) is one grapheme cluster according to the
Unicode Standard. A search for `"\n"` therefore does not match the line
ending in `"a\r\nb"`. Functions that take a list of separators, such as
`lexemes/2`, `trim/3` and `take/2`, can be given both line endings:
`[$\n, "\r\n"]`. The search pattern of `find/3`, `split/3` and
`replace/4` is a single string, so search for `"\r\n"` and `"\n"`
separately. `lines/1` splits text at both line endings.

This module has been reworked in Erlang/OTP 20 to handle `t:unicode:chardata/0`
and operate on grapheme clusters. The
[`old functions`](`m:string#obsolete-api-functions`) that only work on Latin-1
lists as input are still available but should not be used, they will be
deprecated in a future release.

## Overlapping Functions

Some of the general string functions can seem to overlap each other. The reason
is that this string package is the combination of two earlier packages and all
functions of both packages have been retained.
""".

-export([is_empty/1, length/1, to_graphemes/1,
         reverse/1,
         equal/2, equal/3, equal/4,
         slice/2, slice/3,
         pad/2, pad/3, pad/4, trim/1, trim/2, trim/3, chomp/1,
         take/2, take/3, take/4,
         lexemes/2, nth_lexeme/3,
         uppercase/1, lowercase/1, titlecase/1,casefold/1,
         prefix/2,
         split/2,split/3,replace/3,replace/4,
         lines/1,
         find/2,find/3,
         jaro_similarity/2,
         next_codepoint/1, next_grapheme/1
        ]).

-export([to_float/1, to_integer/1]).

%% Old (will be deprecated) lists/string API kept for backwards compability
-export([len/1, concat/2, % equal/2, (extended in the new api)
         chr/2,rchr/2,str/2,rstr/2,
	 span/2,cspan/2,substr/2,substr/3, tokens/2,
         chars/2,chars/3]).
-export([copies/2,words/1,words/2,strip/1,strip/2,strip/3,
	 sub_word/2,sub_word/3,left/2,left/3,right/2,right/3,
	 sub_string/2,sub_string/3,centre/2,centre/3, join/2]).
-export([to_upper/1, to_lower/1]).
%%
-import(lists,[member/2]).
-compile({no_auto_import,[length/1]}).
-compile({inline, [unstack/2, unstack/1, push_front/2, push_cont/2, search_compile/1]}).
-include("swar_ascii.hrl").
%% Code points that attach to nothing on their right, and only to ZWJ
%% on their left (U+00A9, U+00AE are Extended_Pictographic): Latin-1
%% and Latin Extended, CJK ideographs, kana.
-define(PLAIN_CP(CP), is_integer(CP), ?PLAIN_RANGE(CP)).
-define(PLAIN_RANGE(CP),
        ((16#A0 =< CP andalso CP =< 16#2FF) orelse     % Latin, IPA, modifiers
         (16#4E00 =< CP andalso CP =< 16#9FFF) orelse  % CJK ideographs
         (16#3041 =< CP andalso CP =< 16#3096) orelse  % Hiragana
         (16#30A1 =< CP andalso CP =< 16#30FA))).      % Katakana

-define(IS_RI(CP), (16#1F1E6 =< CP andalso CP =< 16#1F1FF)).

%% Guard: CP1 and CP2 are code points and CP1 is a cluster of its own.
%% True if CP1 attaches to nothing on its right (below 256 except
%% CR, or PLAIN_RANGE) and CP2 to nothing on its left (below U+0300, or
%% PLAIN_RANGE).
-define(SINGLE_CP(CP1, CP2),
        is_integer(CP1, 0, 16#10FFFF), is_integer(CP2, 0, 16#10FFFF),
        ((CP1 < 256 andalso CP1 =/= $\r) orelse ?PLAIN_RANGE(CP1))
        andalso (CP2 < 16#300 orelse ?PLAIN_RANGE(CP2)) ).

-export_type([grapheme_cluster/0]).

-doc "A user-perceived character, consisting of one or more codepoints.".
-type grapheme_cluster() :: char() | [char()].
-type direction() :: 'leading' | 'trailing'.

-dialyzer({no_improper_lists, [push_cont/2, length_b/4, str_to_map/2]}).
%%% BIFs internal (not documented) should not to be used outside of this module
%%% May be removed
-export([list_to_float/1, list_to_integer/1]).

%% Uses bifs: string:list_to_float/1 and string:list_to_integer/1
-doc false.
-spec list_to_float(String) -> {Float, Rest} | {'error', Reason} when
      String :: string(),
      Float :: float(),
      Rest :: string(),
      Reason :: 'no_float' | 'not_a_list'.

list_to_float(_) ->
    erlang:nif_error(undef).

-doc false.
-spec list_to_integer(String) -> {Int, Rest} | {'error', Reason} when
      String :: string(),
      Int :: integer(),
      Rest :: string(),
      Reason :: 'no_integer' | 'not_a_list'.

list_to_integer(String) ->
    Base = 10,
    case erts_internal:list_to_integer(String, Base) of
        {_, _}=Result ->
            Result;
        big ->
            {Binary, Tail} = split_string(String),
            try binary_to_integer(Binary) of
                N ->
                    {N, Tail}
            catch
                error:system_limit ->
                    {error, system_limit}
            end;
        Reason ->
            {error, Reason}
    end.

split_string([C|Cs]) when C =:= $+; C =:= $- ->
    split_string(Cs, [C]);
split_string(Cs) ->
    split_string(Cs, []).

split_string([C|Cs], Acc) when is_integer(C, $0, $9) ->
    split_string(Cs, [C|Acc]);
split_string(Cs, Acc) ->
    {list_to_binary(lists:reverse(Acc)),Cs}.

%%% End of BIFs

%% Check if string is the empty string
-doc """
Returns `true` if `String` is the empty string, otherwise `false`.

_Example:_

```erlang
1> string:is_empty("foo").
false
2> string:is_empty(["",<<>>]).
true
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec is_empty(String::unicode:chardata()) -> boolean().
is_empty([]) -> true;
is_empty(<<>>) -> true;
is_empty([L|R]) -> is_empty(L) andalso is_empty(R);
is_empty(_) -> false.

%% Count the number of grapheme clusters in chardata
-doc """
Returns the number of grapheme clusters in `String`.

_Example:_

```erlang
1> string:length("ß↑e̊").
3
2> string:length(<<195,159,226,134,145,101,204,138>>).
3
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec length(String::unicode:chardata()) -> non_neg_integer().
length(<<CP1/utf8, Bin/binary>>) ->
    length_b(Bin, CP1, [], 0);
length(CD) ->
    length_1(CD, 0).

%% Convert a string to a list of grapheme clusters
-doc """
Converts `String` to a list of grapheme clusters.

_Example:_

```erlang
1> string:to_graphemes("ß↑e̊").
[223,8593,[101,778]]
2> string:to_graphemes(<<"ß↑e̊"/utf8>>).
[223,8593,[101,778]]
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec to_graphemes(String::unicode:chardata()) -> [grapheme_cluster()].
to_graphemes(CD) when is_list(CD) ->
    case is_ascii_list(CD) of
        true -> CD;
        false -> to_graphemes_list(CD)
    end;
to_graphemes(CD) ->
    to_graphemes_bin(CD).

%% Compare two strings return boolean, assumes that the input are
%% normalized to same form, see unicode:characters_to_nfX_xxx(..)
-doc(#{equiv => equal(A, B, false)}).
-doc(#{group => <<"Functions">>}).
-spec equal(A, B) -> boolean() when
      A::unicode:chardata(),
      B::unicode:chardata().
equal(A,B) when is_binary(A), is_binary(B) ->
    A =:= B;
equal(A,B) ->
    equal_1(A,B).

%% Compare two strings return boolean, assumes that the input are
%% normalized to same form, see unicode:characters_to_nfX_xxx(..)
%% does casefold on the fly
-doc(#{equiv => equal(A, B, IgnoreCase, none)}).
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec equal(A, B, IgnoreCase) -> boolean() when
      A::unicode:chardata(),
      B::unicode:chardata(),
      IgnoreCase :: boolean().
equal(A, B, false) ->
    equal(A,B);
equal(A, B, true) ->
    equal_nocase(A,B).

%% Compare two strings return boolean
%% if specified does casefold and normalization on the fly
-doc """
Returns `true` if `A` and `B` are equal, otherwise `false`.

If `IgnoreCase` is `true` the function does [`casefold`ing](`casefold/1`) on the
fly before the equality test.

If `Norm` is not `none` the function applies normalization on the fly before the
equality test. There are four available normalization forms:
[`nfc`](`unicode:characters_to_nfc_list/1`),
[`nfd`](`unicode:characters_to_nfd_list/1`),
[`nfkc`](`unicode:characters_to_nfkc_list/1`), and
[`nfkd`](`unicode:characters_to_nfkd_list/1`).

_Example:_

```erlang
1> string:equal("åäö", <<"åäö"/utf8>>).
true
2> string:equal("åäö", unicode:characters_to_nfd_binary("åäö")).
false
3> string:equal("åäö", unicode:characters_to_nfd_binary("ÅÄÖ"), true, nfc).
true
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec equal(A, B, IgnoreCase, Norm) -> boolean() when
      A :: unicode:chardata(),
      B :: unicode:chardata(),
      IgnoreCase :: boolean(),
      Norm :: 'none' | 'nfc' | 'nfd' | 'nfkc' | 'nfkd'.
equal(A, B, Case, none) ->
    equal(A,B,Case);
equal(A, B, false, Norm) ->
    equal_norm(A, B, Norm);
equal(A, B, true, Norm) ->
    equal_norm_nocase(A, B, Norm).

%% Reverse grapheme clusters
-doc """
Returns the reverse list of the grapheme clusters in `String`.

_Example:_

```erlang
1> Reverse = string:reverse(unicode:characters_to_nfd_binary("ÅÄÖ")).
[[79,776],[65,776],[65,778]]
2> io:format("%% ~ts~n",[Reverse]).
%% ÖÄÅ
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec reverse(String::unicode:chardata()) -> [grapheme_cluster()].
reverse(<<CP1/utf8, Rest/binary>>) ->
    reverse_b(Rest, CP1, []);
reverse(CD) ->
    reverse_1(CD, []).

%% Slice a string and return rest of string
%% Note: counts grapheme_clusters
-doc(#{equiv => slice(String, Start, infinity)}).
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec slice(String, Start) -> Slice when
      String::unicode:chardata(),
      Start :: non_neg_integer(),
      Slice :: unicode:chardata().
slice(CD, N) when is_integer(N), N >= 0 ->
    case slice_l0(CD, N) of
        [] when is_binary(CD) -> <<>>;
        Res -> Res
    end.

-doc """
Returns a substring of `String` of at most `Length` grapheme clusters, starting
at position `Start`.

_Example:_

```erlang
1> string:slice(<<"He̊llö Wörld"/utf8>>, 4).
<<"ö Wörld"/utf8>>
2> string:slice(["He̊llö ", <<"Wörld"/utf8>>], 4,4).
"ö Wö"
3> string:slice(["He̊llö ", <<"Wörld"/utf8>>], 4,50).
"ö Wörld"
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec slice(String, Start, Length) -> Slice when
      String::unicode:chardata(),
      Start :: non_neg_integer(),
      Length :: 'infinity' | non_neg_integer(),
      Slice :: unicode:chardata().
slice(CD, N, Length)
  when is_integer(N), N >= 0, is_integer(Length), Length > 0 ->
    case slice_l0(CD, N) of
        [] when is_binary(CD) -> <<>>;
        L -> slice_trail(L, Length)
    end;
slice(CD, N, infinity) when is_integer(N), N >= 0 ->
    case slice_l0(CD, N) of
        [] when is_binary(CD) -> <<>>;
        Res -> Res
    end;
slice(CD, _, 0) ->
    case is_binary(CD) of
        true  -> <<>>;
        false -> []
    end.

%% Pad a string to desired length
-doc(#{equiv => pad(String, Length, trailing)}).
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec pad(String, Length) -> unicode:charlist() when
      String ::unicode:chardata(),
      Length :: integer().
pad(CD, Length) ->
    pad(CD, Length, trailing, $\s).

-doc(#{equiv => pad(String, Length, Dir, $\s)}).
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec pad(String, Length, Dir) -> unicode:charlist() when
      String ::unicode:chardata(),
      Length :: integer(),
      Dir :: direction() | 'both'.
pad(CD, Length, Dir) ->
    pad(CD, Length, Dir, $\s).

-doc """
Pads `String` to `Length` with grapheme cluster `Char`. `Dir`, which can be
`leading`, `trailing`, or `both`, indicates where the padding should be added.

_Example:_

```erlang
1> string:pad(<<"He̊llö"/utf8>>, 8).
[<<72,101,204,138,108,108,195,182>>,32,32,32]
2> io:format("%% '~ts'~n",[string:pad("He̊llö", 8, leading)]).
%% '   He̊llö'
3> io:format("%% '~ts'~n",[string:pad("He̊llö", 8, both)]).
%% ' He̊llö  '
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec pad(String, Length, Dir, Char) -> unicode:charlist() when
      String ::unicode:chardata(),
      Length :: integer(),
      Dir :: direction() | 'both',
      Char :: grapheme_cluster().
pad(CD, Length, leading, Char) when is_integer(Length) ->
    Len = length(CD),
    [lists:duplicate(max(0, Length-Len), Char), CD];
pad(CD, Length, trailing, Char) when is_integer(Length) ->
    Len = length(CD),
    [CD|lists:duplicate(max(0, Length-Len), Char)];
pad(CD, Length, both, Char) when is_integer(Length) ->
    Len = length(CD),
    Size = max(0, Length-Len),
    Pre = lists:duplicate(Size div 2, Char),
    Post = case Size rem 2 of
               1 -> [Char];
               _ -> []
           end,
    [Pre, CD, Pre|Post].

%%  Strip characters from whitespace or Separator in Direction
-doc(#{equiv => trim(String, both)}).
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec trim(String) -> unicode:chardata() when
      String :: unicode:chardata().
trim(Str) ->
    trim(Str, both).

-doc """
Equivalent to [`trim(String, Dir, Whitespace})`](`trim/3`) where 
`Whitespace` is the set of nonbreakable whitespace codepoints, defined
as Pattern_White_Space in
[Unicode Standard Annex #31](http://unicode.org/reports/tr31/).
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec trim(String, Dir) -> unicode:chardata() when
      String :: unicode:chardata(),
      Dir :: direction() | 'both'.
trim(Bin, both) when is_binary(Bin) ->
    trim(trim_l(Bin, unicode_util:pattern_whitespace()), trailing);
trim(Bin, trailing) when is_binary(Bin) ->
    case is_ascii_bin(Bin) of
        true -> trim_ascii_end(Bin, byte_size(Bin));
        false -> trim_n(Bin, trailing, unicode_util:pattern_whitespace())
    end;
trim(Str, Dir) when Dir =:= leading; Dir =:= trailing; Dir =:= both ->
    trim_n(Str, Dir, unicode_util:pattern_whitespace()).

-doc """
Returns a string, where leading or trailing, or both, `Characters` have been
removed.

`Dir` which can be `leading`, `trailing`, or `both`, indicates from
which direction characters are to be removed.

Note that `[$\r,$\n]` is one grapheme cluster according to the Unicode
Standard.

_Example:_

```erlang
1> string:trim("\t  Hello  \n").
"Hello"
2> string:trim(<<"\t  Hello  \n">>, leading).
<<"Hello  \n">>
3> string:trim(<<".Hello.\n">>, trailing, "\n.").
<<".Hello">>
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec trim(String, Dir, Characters) -> unicode:chardata() when
      String :: unicode:chardata(),
      Dir :: direction() | 'both',
      Characters :: [grapheme_cluster()].
trim(Str, Dir, Seps) when is_list(Seps), (Dir =:= leading orelse
                                           Dir =:= trailing orelse
                                           Dir =:= both) ->
    trim_n(Str, Dir, norm_seps(Seps)).

%% Seps is normalised, see norm_seps/1.
trim_n(Str, _, []) ->
    Str;
trim_n(Str, leading, [Sep])
  when is_list(Str), is_integer(Sep, 0, 255) ->
    trim_ls(Str, Sep);
trim_n(Str, leading, Sep) ->
    trim_l(Str, Sep);
trim_n(Str, trailing, [Sep])
  when is_list(Str), is_integer(Sep, 0, 255) ->
    trim_ts(Str, Sep, [], []);
trim_n(Str, trailing, Seps0) ->
    Seps = search_pattern_n(Seps0),
    case is_binary(Str) of
        true ->
            trim_tb(Str, 0, Seps);
        false ->
            trim_t(Str, 0, Seps, [], [])
    end;
trim_n(Str, both, Sep) ->
    trim_n(trim_n(Str, leading, Sep), trailing, Sep).

%% Delete trailing newlines or \r\n
-doc """
Returns a string where any trailing `\n` or `\r\n` have been removed from
`String`.

_Example:_

```erlang
1> string:chomp(<<"\nHello\n\n">>).
<<"\nHello">>
2> string:chomp("\nHello\r\r\n").
"\nHello\r"
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec chomp(String::unicode:chardata()) -> unicode:chardata().
chomp(Str) ->
    trim_n(Str, trailing, [[$\r,$\n],$\n]).

%% Split String into two parts where the leading part consists of Characters
-doc(#{equiv => take(String, Characters, false)}).
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec take(String, Characters) -> {Leading, Trailing} when
      String::unicode:chardata(),
      Characters::[grapheme_cluster()],
      Leading::unicode:chardata(),
      Trailing::unicode:chardata().
take(Str, Sep) ->
    take(Str, Sep, false, leading).
-doc(#{equiv => take(String, Characters, Complement, leading)}).
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec take(String, Characters, Complement) -> {Leading, Trailing} when
      String::unicode:chardata(),
      Characters::[grapheme_cluster()],
      Complement::boolean(),
      Leading::unicode:chardata(),
      Trailing::unicode:chardata().
take(Str, Sep, Complement) ->
    take(Str, Sep, Complement, leading).
-doc """
Takes characters from `String` as long as the characters are members of set
`Characters` or the complement of set `Characters`. `Dir`, which can be
`leading` or `trailing`, indicates from which direction characters are to be
taken.

_Example:_

```erlang
1> string:take("abc0z123", lists:seq($a,$z)).
{"abc","0z123"}
2> string:take(<<"abc0z123">>, lists:seq($0,$9), true, leading).
{<<"abc">>,<<"0z123">>}
3> string:take("abc0z123", lists:seq($0,$9), false, trailing).
{"abc0z","123"}
4> string:take(<<"abc0z123">>, lists:seq($a,$z), true, trailing).
{<<"abc0z">>,<<"123">>}
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec take(String, Characters, Complement, Dir) -> {Leading, Trailing} when
      String::unicode:chardata(),
      Characters::[grapheme_cluster()],
      Complement::boolean(),
      Dir::direction(),
      Leading::unicode:chardata(),
      Trailing::unicode:chardata().
take(Str, [], Complement, Dir) ->
    Empty = case is_binary(Str) of true -> <<>>; false -> [] end,
    case {Complement,Dir} of
        {false, leading} -> {Empty, Str};
        {false, trailing} -> {Str, Empty};
        {true,  leading} -> {Str, Empty};
        {true,  trailing} -> {Empty, Str}
    end;
take(Str, Sep, false, leading) ->
    take_l(Str, norm_seps(Sep), []);
take(Str, Sep0, true, leading) ->
    Sep = search_pattern(Sep0),
    take_lc(Str, Sep, []);
take(Str, Sep0, Complement, trailing) when is_boolean(Complement) ->
    Sep = search_pattern(Sep0),
    case is_binary(Str) of
        true ->
            take_tb(Str, 0, Sep, Complement);
        false ->
            take_t(Str, 0, Sep, Complement, [], [], [])
    end.

%% Uppercase all chars in Str
-doc """
Converts `String` to uppercase.

See also `titlecase/1`.

_Example:_

```erlang
1> string:uppercase("Michał").
"MICHAŁ"
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec uppercase(String::unicode:chardata()) -> unicode:chardata().
uppercase(CD) when is_list(CD) ->
    try uppercase_list(CD, false)
    catch unchanged -> CD
    end;
uppercase(<<CP1/utf8, Rest/binary>>=Orig) ->
    try uppercase_bin(CP1, Rest, false) of
        List -> cs_to_utf8(List)
    catch unchanged -> Orig
    end;
uppercase(<<>>) ->
    <<>>;
uppercase(Bin) ->
    error({badarg, Bin}).


%% Lowercase all chars in Str
-doc """
Converts `String` to lowercase.

Notice that function `casefold/1` should be used when converting a string to be
tested for equality.

_Example:_

```erlang
1> string:lowercase(string:uppercase("Michał")).
"michał"
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec lowercase(String::unicode:chardata()) -> unicode:chardata().
lowercase(CD) when is_list(CD) ->
    try lowercase_list(CD, false)
    catch unchanged -> CD
    end;
lowercase(<<CP1/utf8, Rest/binary>>=Orig) ->
    try lowercase_bin(CP1, Rest, false) of
        List -> cs_to_utf8(List)
    catch unchanged -> Orig
    end;
lowercase(<<>>) ->
    <<>>;
lowercase(Bin) ->
    error({badarg, Bin}).


%% Make a titlecase of the first char in Str
-doc """
Converts `String` to titlecase.

_Example:_

```erlang
1> string:titlecase("ß is a SHARP s").
"Ss is a SHARP s"
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec titlecase(String::unicode:chardata()) -> unicode:chardata().
titlecase(CD) when is_list(CD) ->
    case unicode_util:titlecase(CD) of
        [GC|Tail] -> push_front(GC,Tail);
        Empty -> Empty
    end;
titlecase(CD) when is_binary(CD) ->
    case unicode_util:titlecase(CD) of
        [CP|Chars] when is_integer(CP) -> <<CP/utf8,Chars/binary>>;
        [CPs|Chars] ->
            << << <<CP/utf8>> || CP <- CPs>>/binary, Chars/binary>>;
        [] -> <<>>
    end.

%% Make a comparable string of the Str should be used for equality tests only
-doc """
Converts `String` to a case-agnostic comparable string. Function
[`casefold/1`](`casefold/1`) is preferred over [`lowercase/1`](`lowercase/1`)
when two strings are to be compared for equality. See also `equal/4`.

_Example:_

```erlang
1> string:casefold("Ω and ẞ SHARP S").
"ω and ss sharp s"
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec casefold(String::unicode:chardata()) -> unicode:chardata().
casefold(CD) when is_list(CD) ->
    try casefold_list(CD, false)
    catch unchanged -> CD
    end;
casefold(<<CP1/utf8, Rest/binary>>=Orig) ->
    try casefold_bin(CP1, Rest, false) of
        List -> cs_to_utf8(List)
    catch unchanged -> Orig
    end;
casefold(<<>>) ->
    <<>>;
casefold(Bin) ->
    error({badarg, Bin}).

-doc """
Argument `String` is expected to start with a valid text represented integer
(the digits are ASCII values). Remaining characters in the string after the
integer are returned in `Rest`.

_Example:_

```erlang
1> {I1,Is} = string:to_integer("33+22"),
   {I2,[]} = string:to_integer(Is),
   I1-I2.
11
2> string:to_integer("0.5").
{0,".5"}
3> string:to_integer("x=2").
{error,no_integer}
```
""".
-doc(#{group => <<"Functions">>}).
-spec to_integer(String) -> {Int, Rest} | {'error', Reason} when
      String :: unicode:chardata(),
      Int :: integer(),
      Rest :: unicode:chardata(),
      Reason :: 'no_integer' | badarg.

to_integer(String) ->
    try take(String, "+-0123456789") of
        {Head, Tail} ->
            case is_empty(Head) of
                true -> {error, no_integer};
                false ->
                    List = cs_to_list(Head),
                    case string:list_to_integer(List) of
                        {error, _} = Err -> Err;
                        {Int, Rest} ->
                            to_number(String, Int, Rest, List, Tail)
                    end
            end
    catch _:_ -> {error, badarg}
    end.

-doc """
Argument `String` is expected to start with a valid text represented float (the
digits are ASCII values). Remaining characters in the string after the float are
returned in `Rest`.

_Example:_

```erlang
1> {F1,Fs} = string:to_float("1.0-1.0e-1"),
   {F2,[]} = string:to_float(Fs),
   F1+F2.
0.9
2> string:to_float("3/2=1.5").
{error,no_float}
3> string:to_float("-1.5eX").
{-1.5,"eX"}
```
""".
-doc(#{group => <<"Functions">>}).
-spec to_float(String) -> {Float, Rest} | {'error', Reason} when
      String :: unicode:chardata(),
      Float :: float(),
      Rest :: unicode:chardata(),
      Reason :: 'no_float' | 'badarg'.

to_float(String) ->
    try take(String, "+-0123456789eE.,") of
        {Head, Tail} ->
            case is_empty(Head) of
                true -> {error, no_float};
                false ->
                    List = cs_to_list(Head),
                    case string:list_to_float(List) of
                        {error, _} = Err -> Err;
                        {Float, Rest} ->
                            to_number(String, Float, Rest, List, Tail)
                    end
            end
    catch _:_ -> {error, badarg}
    end.

to_number(String, Number, Rest, List, _Tail) when is_binary(String) ->
    BSz = erlang:length(List)-erlang:length(Rest),
    <<_:BSz/binary, Cont/binary>> = String,
    {Number, Cont};
to_number(_, Number, Rest, _, Tail) ->
    {Number, concat(Rest,Tail)}.

%% Return the remaining string with prefix removed or else nomatch
-doc """
If `Prefix` is the prefix of `String`, removes it and returns the remainder of
`String`, otherwise returns `nomatch`.

_Example:_

```erlang
1> string:prefix(<<"prefix of string">>, "pre").
<<"fix of string">>
2> string:prefix("pre", "prefix").
nomatch
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec prefix(String::unicode:chardata(), Prefix::unicode:chardata()) ->
                    'nomatch' | unicode:chardata().
prefix(Str, Prefix0) ->
    Result = case cs_to_list(Prefix0) of
                 [] -> Str;
                 Prefix -> prefix_gc(Str, Prefix)
             end,
    case Result of
        [] when is_binary(Str) -> <<>>;
        Res -> Res
    end.

%% split String with the first occurrence of SearchPattern, return list of splits
-doc(#{equiv => split(String, SearchPattern, leading)}).
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec split(String, SearchPattern) -> [unicode:chardata()] when
      String :: unicode:chardata(),
      SearchPattern :: unicode:chardata().
split(String, SearchPattern) ->
    split(String, SearchPattern, leading).

%% split String with SearchPattern, return list of splits
-doc """
Splits `String` where `SearchPattern` is encountered and return the remaining
parts. `Where`, default `leading`, indicates whether the `leading`, the
`trailing` or `all` encounters of `SearchPattern` will split `String`.

_Example:_

```erlang
1> string:split("ab..bc..cd", "..").
["ab","bc..cd"]
2> string:split(<<"ab..bc..cd">>, "..", trailing).
[<<"ab..bc">>,<<"cd">>]
3> string:split(<<"ab..bc....cd">>, "..", all).
[<<"ab">>,<<"bc">>,<<>>,<<"cd">>]
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec split(String, SearchPattern, Where) -> [unicode:chardata()] when
      String :: unicode:chardata(),
      SearchPattern :: unicode:chardata(),
      Where :: direction() | 'all'.
split(String, SearchPattern, Where) ->
    case cs_to_list(SearchPattern) of
        [] ->
            [String];
        [C|_] = Needle ->
            case split_1(String, Needle, Where, [], [], {C, gc_class(C), undefined}) of
                {_Curr, []} -> [String];
                {_Curr, Acc} when Where =:= trailing -> Acc;
                {Curr, Acc} when Where =:= all -> lists:reverse([Curr|Acc]);
                Acc when is_list(Acc) -> Acc
            end
    end.

-doc """
Splits `String` into lines and returns them without their line endings.

A line ends with `"\n"` or `"\r\n"`. A `"\r"` that is not followed by
`"\n"` does not end a line.

A line ending at the end of `String` does not start a new line, so an
empty `String` gives `[]`, and `"a\n"` gives `["a"]`.

_Example:_

```erlang
1> string:lines("a\nb\r\nc").
["a","b","c"]
2> string:lines(<<"a\r\n\r\nb\n">>).
[<<"a">>,<<>>,<<"b">>]
3> string:lines("no line ending").
["no line ending"]
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP @OTP-20598@">>}).
-spec lines(String) -> [unicode:chardata()] when
      String :: unicode:chardata().
lines(Bin) when is_binary(Bin) ->
    lines_bin(binary:split(Bin, <<"\n">>, [global]));
lines(Str) when is_list(Str) ->
    lines_l(Str, [], [], []).

lines_l([$\n|Cs], Stack, Line, Lines) ->
    lines_l(Cs, Stack, [], [line_done(Line)|Lines]);
lines_l([C|Cs], Stack, Line, Lines) when is_integer(C) ->
    lines_l(Cs, Stack, [C|Line], Lines);
lines_l([L|Cs], Stack, Line, Lines) ->
    lines_l(L, [Cs|Stack], Line, Lines);
lines_l(<<$\n,Bin/binary>>, Stack, Line, Lines) ->
    lines_l(Bin, Stack, [], [line_done(Line)|Lines]);
lines_l(Bin, Stack, Line, Lines) when is_binary(Bin) ->
    Bins = binary:split(Bin, [~"\r\n", ~"\n"], [global]),
    lines_b(Bins, Stack, Line, Lines);
lines_l([], [Cs|Stack], Line, Lines) ->
    lines_l(Cs, Stack, Line, Lines);
lines_l([], [], Line, Lines) ->
    case is_empty(Line) of
        true  -> lists:reverse(Lines);
        false -> lists:reverse(Lines, [unstack(Line)])
    end.

lines_b([Part], Stack, Line, Lines) ->
    lines_l([], Stack, line_push(Part, Line), Lines);
lines_b([Part|Parts], Stack, [], Lines) ->
    lines_b(Parts, Stack, [], [Part|Lines]);
lines_b([Part|Parts], Stack, Line, Lines) ->
    lines_b(Parts, Stack, [], [unstack(line_push(Part, Line))|Lines]).

line_push(Bin, [<<>>]) -> [Bin];
line_push(<<>>, []) -> [<<>>];
line_push(<<>>, Line) -> Line;
line_push(Bin, Line) -> [Bin|Line].

%% The line ended with a LF: drop a CR before it.
line_done([$\r|Line]) ->
    unstack(Line);
line_done([Bin|Line]) when is_binary(Bin) ->
    case cr_drop(Bin) of
        <<>> when Line =/= [] -> unstack(Line);
        Bin1 -> unstack([Bin1|Line])
    end;
line_done(Line) ->
    unstack(Line).

lines_bin([<<>>]) -> [];
lines_bin([Last]) -> [Last];
lines_bin([Line|Lines]) ->
    [cr_drop(Line)|lines_bin(Lines)].

cr_drop(Bin) ->
    Sz = byte_size(Bin) - 1,
    case Bin of
        <<_:Sz/binary, $\r>> ->           %% Test the last byte first:
            <<Line:Sz/binary, _>> = Bin,  %% the sub-binary is only built for a CR.
            Line;
        _ -> %% For <<>>, Sz is -1 and the match also fails.
            Bin
    end.

%% Replace the first SearchPattern in String with Replacement
-doc(#{equiv => replace(String, SearchPattern, Replacement, leading)}).
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec replace(String, SearchPattern, Replacement) ->
                     [unicode:chardata()] when
      String :: unicode:chardata(),
      SearchPattern :: unicode:chardata(),
      Replacement :: unicode:chardata().
replace(String, SearchPattern, Replacement) ->
    lists:join(Replacement, split(String, SearchPattern)).

%% Replace Where SearchPattern in String with Replacement
-doc """
Replaces `SearchPattern` in `String` with `Replacement`. `Where`, indicates whether
the `leading`, the `trailing` or `all` encounters of `SearchPattern` are to be replaced.

Can be implemented as:

```erlang
lists:join(Replacement, split(String, SearchPattern, Where)).
```

_Example:_

```erlang
1> string:replace(<<"ab..cd..ef">>, "..", "*").
[<<"ab">>,"*",<<"cd..ef">>]
2> string:replace(<<"ab..cd..ef">>, "..", "*", all).
[<<"ab">>,"*",<<"cd">>,"*",<<"ef">>]
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec replace(String, SearchPattern, Replacement, Where) ->
                     [unicode:chardata()] when
      String :: unicode:chardata(),
      SearchPattern :: unicode:chardata(),
      Replacement :: unicode:chardata(),
      Where :: direction() | 'all'.
replace(String, SearchPattern, Replacement, Where) ->
    lists:join(Replacement, split(String, SearchPattern, Where)).

%% Split Str into a list of chardata separated by one of the grapheme
%% clusters in Seps
-doc """
Returns a list of lexemes in `String`, separated by the grapheme clusters in
`SeparatorList`.

Notice that, as shown in this example, two or more adjacent separator graphemes
clusters in `String` are treated as one. That is, there are no empty strings in
the resulting list of lexemes. See also `split/3` which returns empty strings.

Notice that `[$\r,$\n]` is one grapheme cluster.

_Example:_

```erlang
1> string:lexemes("abc de̊fxxghix jkl\r\nfoo", "x e" ++ [[$\r,$\n]]).
["abc","de̊f","ghi","jkl","foo"]
2> string:lexemes(<<"abc de̊fxxghix jkl\r\nfoo"/utf8>>, "x e" ++ [$\r,$\n]).
[<<"abc">>,<<"de̊f"/utf8>>,<<"ghi">>,<<"jkl\r\nfoo">>]
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec lexemes(String::unicode:chardata(),
              SeparatorList::[grapheme_cluster()]) ->
                     [unicode:chardata()].
lexemes([], _) -> [];
lexemes(Str, []) -> [Str];
lexemes(Str, Seps0) when is_list(Seps0) ->
    Seps = search_pattern(Seps0),
    lexemes_m(Str, Seps, []).

-doc """
Returns lexeme number `N` in `String`, where lexemes are separated by the
grapheme clusters in `SeparatorList`.

_Example:_

```erlang
1> string:nth_lexeme("abc.de̊f.ghiejkl", 3, ".e").
"ghi"
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec nth_lexeme(String, N, SeparatorList) -> unicode:chardata() when
      String::unicode:chardata(),
      N::pos_integer(),
      SeparatorList::[grapheme_cluster()].

nth_lexeme(Str, 1, []) -> Str;
nth_lexeme(Str, N, Seps0) when is_list(Seps0), is_integer(N), N > 0 ->
    Seps = search_pattern(Seps0),
    nth_lexeme_m(Str, Seps, N).

%% find first SearchPattern in String return rest of string
-doc(#{equiv => find(String, SearchPattern, leading)}).
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec find(String, SearchPattern) -> unicode:chardata() | 'nomatch' when
      String::unicode:chardata(),
      SearchPattern::unicode:chardata().
find(String, SearchPattern) ->
    find(String, SearchPattern, leading).

%% find SearchPattern in String (search in Dir direction) return rest of string
-doc """
Removes anything before `SearchPattern` in `String` and returns the remainder of
the string or `nomatch` if `SearchPattern` is not found. `Dir`, which can be
`leading` or `trailing`, indicates from which direction characters are to be
searched.

_Example:_

```erlang
1> string:find("ab..cd..ef", ".").
"..cd..ef"
2> string:find(<<"ab..cd..ef">>, "..", trailing).
<<"..ef">>
3> string:find(<<"ab..cd..ef">>, "x", leading).
nomatch
4> string:find("ab..cd..ef", "x", trailing).
nomatch
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec find(String, SearchPattern, Dir) -> unicode:chardata() | 'nomatch' when
      String::unicode:chardata(),
      SearchPattern::unicode:chardata(),
      Dir::direction().
find(String, SearchPattern, Dir) ->
    case cs_to_list(SearchPattern) of
        [] ->
            String;
        [C|_] = Needle when Dir =:= leading ->
            element(1, find_s(String, Needle, {C, gc_class(C), undefined}));
        [C|_] = Needle when Dir =:= trailing ->
            find_r(String, Needle, {C, gc_class(C), undefined}, nomatch)
    end.

-doc """
Returns a float between `+0.0` and `1.0` representing the
[Jaro similarity](https://en.wikipedia.org/wiki/Jaro%E2%80%93Winkler_distance)
between the given strings. Strings with a higher similarity will score closer
to `1.0`, with `+0.0` meaning no similarity and `1.0` meaning an exact match.

_Example:_

```erlang
1> string:jaro_similarity("ditto", "ditto").
1.0
2> string:jaro_similarity("foo", "bar").
+0.0
3> string:jaro_similarity("michelle", "michael").
0.8690476190476191
4> string:jaro_similarity(<<"Édouard"/utf8>>, <<"Claude">>).
0.5317460317460317
```

The Jaro distance between two strings can be calculated with
`JaroDistance = 1.0 - JaroSimilarity`.
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 27.0">>}).
-spec jaro_similarity(String1, String2) -> Similarity when
      String1 :: unicode:chardata(),
      String2 :: unicode:chardata(),
      Similarity :: float(). %% Between +0.0 and 1.0
jaro_similarity(A0, B0) ->
    {A, ALen} = str_to_gcl_and_length(A0),
    {B, BLen} = str_to_indexmap(B0),
    Dist = max(1, max(ALen, BLen) div 2),
    {AM, BM} = jaro_match(A, B, -Dist, Dist, [], []),
    if
        ALen =:= 0 andalso BLen =:= 0 ->
            1.0;
        ALen =:= 0 orelse BLen =:= 0 ->
            0.0;
        AM =:= [] ->
            0.0;
        true ->
            {M,T} = jaro_calc_mt(AM, BM, 0, 0),
            (M/ALen + M/BLen + (M-T/2)/M) / 3
    end.

jaro_match([A|As], B0, Min, Max, AM, BM) ->
    case jaro_detect(maps:get(A, B0, []), Min, Max) of
        {false, Remain} ->
            B = B0#{A => Remain},
            jaro_match(As, B, Min+1, Max+1, AM, BM);
        {J, Remain} ->
            B = B0#{A => Remain},
            jaro_match(As, B, Min+1, Max+1, [A|AM], add_rsorted({J,A},BM))
    end;
jaro_match(_A, _B, _Min, _Max, AM, BM) ->
    {AM, BM}.

jaro_detect([Idx|Rest], Min, Max) when Min < Idx, Idx < Max ->
    {Idx, Rest};
jaro_detect([Idx|Rest], Min, Max) when Idx < Max ->
    jaro_detect(Rest, Min, Max);
jaro_detect(Remain, _, _) ->
    {false, Remain}.

jaro_calc_mt([CharA|AM], [{_, CharA}|BM], M, T) ->
    jaro_calc_mt(AM, BM, M+1, T);
jaro_calc_mt([_|AM], [_|BM], M, T) ->
    jaro_calc_mt(AM, BM, M+1, T+1);
jaro_calc_mt([], [], M, T) ->
    {M, T}.

%% Fetch first grapheme cluster and return rest in tail
-doc """
Returns the first grapheme cluster in `String` and the rest of `String` in the
tail. Returns an empty list if `String` is empty or an `{error, String}` tuple
if the next byte is invalid.

_Example:_

```erlang
1> string:next_grapheme(unicode:characters_to_binary("e̊fg")).
["e̊"|<<"fg">>]
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec next_grapheme(String::unicode:chardata()) ->
                           maybe_improper_list(grapheme_cluster(),unicode:chardata()) |
                           {error,unicode:chardata()}.
next_grapheme(CD) -> unicode_util:gc(CD).

%% Fetch first codepoint and return rest in tail
-doc """
Returns the first codepoint in `String` and the rest of `String` in the tail.
Returns an empty list if `String` is empty or an `{error, String}` tuple if the
next byte is invalid.

_Example:_

```erlang
1> string:next_codepoint(unicode:characters_to_binary("e̊fg")).
[101|<<"̊fg"/utf8>>]
```
""".
-doc(#{group => <<"Functions">>,since => <<"OTP 20.0">>}).
-spec next_codepoint(String::unicode:chardata()) ->
                            maybe_improper_list(char(),unicode:chardata()) |
                            {error,unicode:chardata()}.
next_codepoint(CD) -> unicode_util:cp(CD).

%% Internals

to_graphemes_list([CP1|[CP2|_]=Cont]) when ?SINGLE_CP(CP1,CP2) ->
    [CP1|to_graphemes_list(Cont)];
to_graphemes_list(CD) ->
    to_graphemes_gc(CD).

to_graphemes_bin(<<CP1, Rest/binary>> = Bin) when CP1 < 128, CP1 =/= $\r ->
    case Rest of
        <<CP2, _/binary>> when CP2 < 128 -> [CP1|to_graphemes_bin(Rest)];
        _ -> to_graphemes_gc(Bin)
    end;
to_graphemes_bin(Bin) ->
    to_graphemes_gc(Bin).

to_graphemes_gc(CD0) ->
    case unicode_util:gc(CD0) of
        [GC|CD] when is_binary(CD), is_integer(GC), GC < 128 ->
            [GC|to_graphemes_bin(CD)];
        [GC|CD] -> [GC|to_graphemes_list(CD)];
        [] -> [];
        {error, Err} -> error({badarg, Err})
    end.

is_ascii_list([CP|Cs]) when is_integer(CP), 0 =< CP, CP < 128, CP =/= $\r ->
    is_ascii_list(Cs);
is_ascii_list([]) -> true;
is_ascii_list(_) -> false.

length_1([CP1|[CP2|_]=Cont], N) when ?SINGLE_CP(CP1,CP2) ->
    length_1(Cont, N+1);
length_1(Str, N) ->
    length_disp(Str, N).

%% Dispatch for the non-flat-ASCII cases. Kept in a separate function so the
%% hot two-clause flat-ASCII-list loop above is not slowed by these clauses
%% sharing its pattern-match decision tree.
length_disp([CP1,Bin|Cont], N)
  when is_integer(CP1, 0, 255), CP1 =/= $\r, is_binary(Bin) ->
    length_b(Bin, CP1, Cont, N);
length_disp([Bin|Cont], N) when is_binary(Bin) ->
    case Bin of
        <<CP1/utf8, Rest/binary>> -> length_b(Rest, CP1, Cont, N);
        <<>> -> length_1(Cont, N);
        _ -> length_gc([Bin|Cont], N)
    end;
length_disp(Bin, N) when is_binary(Bin) ->
    case Bin of
        <<CP1/utf8, Rest/binary>> -> length_b(Rest, CP1, [], N);
        <<>> -> N;
        _ -> length_gc(Bin, N)
    end;
length_disp(Str, N) ->
    length_gc(Str, N).

length_gc(Str, N) ->
    case unicode_util:gc(Str) of
        [] -> N;
        [_|Rest] -> length_1(Rest, N+1);
        {error, Err} -> error({badarg, Err})
    end.

%% Binary fast path: 8 single-byte UTF-8 units per step.
length_b(<<W:56, B, Rest/binary>>, CP1, Cont, N)
  when CP1 =/= $\r, B =/= $\r,
       CP1 < 128, B < 128,
       ?are_all_ascii_len_swar(W) ->
    length_b(Rest, B, Cont, N+8);
length_b(<<CP2/utf8, Rest/binary>>, CP1, Cont, N)
  when ?SINGLE_CP(CP1,CP2) ->
    length_b(Rest, CP2, Cont, N+1);
length_b(<<>>, CP1, Cont, N) ->
    case Cont of
        [] -> N+1;
        _ -> length_gc([CP1|Cont], N)
    end;
length_b(Bin0, CP1, Cont, N) ->
    [_|Cont1] = unicode_util:gc([CP1,Bin0|Cont]),
    case unicode_util:cp(Cont1) of
        [] -> N+1;
        [CP3|Bin] when is_binary(Bin) -> length_b(Bin, CP3, [], N+1);
        [_|_] = Rest -> length_gc(Rest, N+1);
        {error, Err} -> error({badarg, Err})
    end.

equal_1([A|AR], [B|BR]) when is_integer(A), is_integer(B) ->
    A =:= B andalso equal_1(AR, BR);
equal_1([], BR) -> is_empty(BR);
equal_1(A0,B0) ->
    case {unicode_util:cp(A0), unicode_util:cp(B0)} of
        {[CP|A],[CP|B]} -> equal_1(A,B);
        {[], []} -> true;
        {L1,L2} when is_list(L1), is_list(L2) -> false
    end.

equal_nocase(A, A) -> true;
equal_nocase(A0, B0) ->
    case {unicode_util:cp(unicode_util:casefold(A0)),
          unicode_util:cp(unicode_util:casefold(B0))} of
        {[CP|A],[CP|B]} -> equal_nocase(A,B);
        {[], []} -> true;
        {L1,L2} when is_list(L1), is_list(L2) -> false
    end.

equal_norm(A, A, _Norm) -> true;
equal_norm(A0, B0, Norm) ->
    case {unicode_util:cp(unicode_util:Norm(A0)),
          unicode_util:cp(unicode_util:Norm(B0))} of
        {[CP|A],[CP|B]} -> equal_norm(A,B, Norm);
        {[], []} -> true;
        {L1,L2} when is_list(L1), is_list(L2) -> false
    end.

equal_norm_nocase(A, A, _Norm) -> true;
equal_norm_nocase(A0, B0, Norm) ->
    case {unicode_util:cp(unicode_util:casefold(unicode_util:Norm(A0))),
          unicode_util:cp(unicode_util:casefold(unicode_util:Norm(B0)))} of
        {[CP|A],[CP|B]} -> equal_norm_nocase(A,B, Norm);
        {[], []} -> true;
        {L1,L2} when is_list(L1), is_list(L2) -> false
    end.

reverse_1([CP1|[CP2|_]=Cont], Acc) when ?SINGLE_CP(CP1,CP2) ->
    reverse_1(Cont, [CP1|Acc]);
reverse_1(CD, Acc) ->
    case unicode_util:gc(CD) of
        [GC|Rest] -> reverse_1(Rest, [GC|Acc]);
        [] -> Acc;
        {error, Err} -> error({badarg, Err})
    end.

reverse_b(<<CP2/utf8, Rest/binary>>, CP1, Acc)
  when ?SINGLE_CP(CP1,CP2) ->
    reverse_b(Rest, CP2,  [CP1|Acc]);
reverse_b(Bin0, CP1, Acc) ->
    [GC|Bin1] = unicode_util:gc([CP1|Bin0]),
    case unicode_util:cp(Bin1) of
        [] -> [GC|Acc];
        [CP3|Bin] -> reverse_b(Bin, CP3, [GC|Acc]);
        {error, Err} -> error({badarg, Err})
    end.

slice_l0(<<CP1/utf8, Bin/binary>>, N) when is_integer(N), N > 0 ->
    slice_lb(Bin, CP1, N);
slice_l0(L, N) ->
    slice_l(L, N).

slice_l([CP1|[CP2|_]=Cont], N)
  when ?SINGLE_CP(CP1,CP2), is_integer(N), N > 0 ->
    slice_l(Cont, N-1);
slice_l(CD, N) when is_integer(N), N > 0 ->
    case unicode_util:gc(CD) of
        [_|Cont] -> slice_l(Cont, N-1);
        [] -> [];
        {error, Err} -> error({badarg, Err})
    end;
slice_l(Cont, 0) ->
    Cont.

slice_lb(<<W:56, B, Bin/binary>>, CP1, N)
  when CP1 < 128, CP1 =/= $\r, B < 128, B =/= $\r, N > 8,
       ?are_all_ascii_len_swar(W) ->
    slice_lb(Bin, B, N-8);
slice_lb(<<CP2/utf8, Bin/binary>>, CP1, N)
  when ?SINGLE_CP(CP1,CP2), N > 1 ->
    slice_lb(Bin, CP2, N-1);
slice_lb(Bin, CP1, N) ->
    [_|Rest] = unicode_util:gc([CP1|Bin]),
    if N > 1 ->
            case unicode_util:cp(Rest) of
                [CP2|Cont] -> slice_lb(Cont, CP2, N-1);
                [] -> <<>>;
                {error, Err} -> error({badarg, Err})
            end;
       N =:= 1 ->
            Rest
    end.

slice_trail(Orig, N) when is_binary(Orig) ->
    case Orig of
        <<CP1/utf8, Bin/binary>> when N > 0 ->
            Length = slice_bin(Bin, CP1, N),
            Sz = byte_size(Orig) - Length,
            <<Keep:Sz/binary, _/binary>> = Orig,
            Keep;
        <<_, _/binary>> when N > 0 ->
            error({badarg, Orig});
        _ ->
            <<>>
    end;
slice_trail(CD, N) when is_list(CD) ->
    slice_list(CD, N).

slice_list([CP1|[CP2|_]=Cont], N) when ?SINGLE_CP(CP1,CP2),N > 0 ->
    [CP1|slice_list(Cont, N-1)];
slice_list(CD, N) when N > 0 ->
    case unicode_util:gc(CD) of
        [GC|Cont] -> push_front(GC, slice_list(Cont, N-1));
        [] -> [];
        {error, Err} -> error({badarg, Err})
    end;
slice_list(_, 0) ->
    [].

slice_bin(<<W:56, B, Bin/binary>>, CP1, N)
  when CP1 < 128, CP1 =/= $\r, B < 128, B =/= $\r, N > 8,
       ?are_all_ascii_len_swar(W) ->
    slice_bin(Bin, B, N-8);
slice_bin(<<CP2/utf8, Bin/binary>>, CP1, N) when ?SINGLE_CP(CP1,CP2), N > 0 ->
    slice_bin(Bin, CP2, N-1);
slice_bin(CD, CP1, N) when N > 0 ->
    [_|Bin] = unicode_util:gc([CP1|CD]),
    case unicode_util:cp(Bin) of
        [CP2|Cont] -> slice_bin(Cont, CP2, N-1);
        [] -> 0;
        {error, Err} -> error({badarg, Err})
    end;
slice_bin(CD, CP1, 0) ->
    byte_size(CD)+byte_size(<<CP1/utf8>>).

uppercase_list([CP1|[CP2|_]=Cont], _Changed)
  when is_integer(CP1, $a, $z),
       is_integer(CP2, 0, 255) ->
    [CP1-32|uppercase_list(Cont, true)];
uppercase_list([CP1|[CP2|_]=Cont], Changed)
  when is_integer(CP1, 0, 127),
       is_integer(CP2, 0, 255) ->
    [CP1|uppercase_list(Cont, Changed)];
uppercase_list([], true) ->
    [];
uppercase_list([], false) ->
    throw(unchanged);
uppercase_list(CPs0, Changed) ->
    case unicode_util:uppercase(CPs0) of
        [Char|CPs] when Char =:= hd(CPs0) -> [Char|uppercase_list(CPs, Changed)];
        [Char|CPs] -> push_front(Char,uppercase_list(CPs, true));
        [] -> uppercase_list([], Changed)
    end.

uppercase_bin(CP1, <<CP2/utf8, Bin/binary>>, _Changed)
  when is_integer(CP1, $a, $z), CP2 < 256 ->
    [CP1-32|uppercase_bin(CP2, Bin, true)];
uppercase_bin(CP1, <<CP2/utf8, Bin/binary>>, Changed)
  when is_integer(CP1, 0, 127), CP2 < 256 ->
    [CP1|uppercase_bin(CP2, Bin, Changed)];
uppercase_bin(CP1, Bin, Changed) ->
    case unicode_util:uppercase([CP1|Bin]) of
        [CP1|CPs] ->
            case unicode_util:cp(CPs) of
                [Next|Rest] when is_integer(Next), Next >= 0 ->
                    [CP1|uppercase_bin(Next, Rest, Changed)];
                [] when Changed ->
                    [CP1];
                [] ->
                    throw(unchanged);
                {error, Err} ->
                    error({badarg, Err})
            end;
        [Char|CPs] ->
            case unicode_util:cp(CPs) of
                [Next|Rest] when is_integer(Next), Next >= 0 ->
                    [Char|uppercase_bin(Next, Rest, true)];
                [] ->
                    [Char];
                {error, Err} ->
                    error({badarg, Err})
            end
    end.

lowercase_list([CP1|[CP2|_]=Cont], _Changed)
  when is_integer(CP1, $A, $Z),
       is_integer(CP2, 0, 255) ->
    [CP1+32|lowercase_list(Cont, true)];
lowercase_list([CP1|[CP2|_]=Cont], Changed)
  when is_integer(CP1, 0, 127),
       is_integer(CP2, 0, 255) ->
    [CP1|lowercase_list(Cont, Changed)];
lowercase_list([], true) ->
    [];
lowercase_list([], false) ->
    throw(unchanged);
lowercase_list(CPs0, Changed) ->
    case unicode_util:lowercase(CPs0) of
        [Char|CPs] when Char =:= hd(CPs0) -> [Char|lowercase_list(CPs, Changed)];
        [Char|CPs] -> push_front(Char,lowercase_list(CPs, true));
        [] -> lowercase_list([], Changed)
    end.

lowercase_bin(CP1, <<CP2/utf8, Bin/binary>>, _Changed)
  when is_integer(CP1, $A, $Z), CP2 < 256 ->
    [CP1+32|lowercase_bin(CP2, Bin, true)];
lowercase_bin(CP1, <<CP2/utf8, Bin/binary>>, Changed)
  when is_integer(CP1, 0, 127), CP2 < 256 ->
    [CP1|lowercase_bin(CP2, Bin, Changed)];
lowercase_bin(CP1, Bin, Changed) ->
    case unicode_util:lowercase([CP1|Bin]) of
        [CP1|CPs] ->
            case unicode_util:cp(CPs) of
                [Next|Rest] when is_integer(Next), Next >= 0 ->
                    [CP1|lowercase_bin(Next, Rest, Changed)];
                [] when Changed ->
                    [CP1];
                [] ->
                    throw(unchanged);
                {error, Err} ->
                    error({badarg, Err})
            end;
        [Char|CPs] ->
            case unicode_util:cp(CPs) of
                [Next|Rest] when is_integer(Next), Next >= 0 ->
                    [Char|lowercase_bin(Next, Rest, true)];
                [] ->
                    [Char];
                {error, Err} ->
                    error({badarg, Err})
            end
    end.

casefold_list([CP1|[CP2|_]=Cont], _Changed)
  when is_integer(CP1, $A, $Z),
       is_integer(CP2, 0, 255) ->
    [CP1+32|casefold_list(Cont, true)];
casefold_list([CP1|[CP2|_]=Cont], Changed)
  when is_integer(CP1, 0, 127),
       is_integer(CP2, 0, 255) ->
    [CP1|casefold_list(Cont, Changed)];
casefold_list([], true) ->
    [];
casefold_list([], false) ->
    throw(unchanged);
casefold_list(CPs0, Changed) ->
    case unicode_util:casefold(CPs0) of
        [Char|CPs] when Char =:= hd(CPs0) -> [Char|casefold_list(CPs, Changed)];
        [Char|CPs] -> push_front(Char,casefold_list(CPs, true));
        [] -> casefold_list([], Changed)
    end.

casefold_bin(CP1, <<CP2/utf8, Bin/binary>>, _Changed)
  when is_integer(CP1, $A, $Z), CP2 < 256 ->
    [CP1+32|casefold_bin(CP2, Bin, true)];
casefold_bin(CP1, <<CP2/utf8, Bin/binary>>, Changed)
  when is_integer(CP1, 0, 127), CP2 < 256 ->
    [CP1|casefold_bin(CP2, Bin, Changed)];
casefold_bin(CP1, Bin, Changed) ->
    case unicode_util:casefold([CP1|Bin]) of
        [CP1|CPs] ->
            case unicode_util:cp(CPs) of
                [Next|Rest] when is_integer(Next), Next >= 0 ->
                    [CP1|casefold_bin(Next, Rest, Changed)];
                [] when Changed ->
                    [CP1];
                [] ->
                    throw(unchanged);
                {error, Err} ->
                    error({badarg, Err})
            end;
        [Char|CPs] ->
            case unicode_util:cp(CPs) of
                [Next|Rest] when is_integer(Next), Next >= 0 ->
                    [Char|casefold_bin(Next, Rest, true)];
                [] ->
                    [Char];
                {error, Err} ->
                    error({badarg, Err})
            end
    end.

%% Fast path for ascii searching for one character in lists
trim_ls([CP1|[CP2|_]=Cont]=Str, Sep)
  when ?SINGLE_CP(CP1,CP2) ->
    case Sep of
        CP1 -> trim_ls(Cont, Sep);
        _ -> Str
    end;
trim_ls(Str, Sep) ->
    trim_l(Str, [Sep]).

trim_l([CP1|[CP2|_]=Cont]=Str, Sep)
  when ?SINGLE_CP(CP1,CP2) ->
    case lists:member(CP1, Sep) of
        true -> trim_l(Cont, Sep);
        false -> Str
    end;
trim_l([Bin|Cont0], Sep) when is_binary(Bin) ->
    case bin_search_inv(Bin, Cont0, Sep) of
        {nomatch, _, Cont} -> trim_l(Cont, Sep);
        Keep -> Keep
    end;
trim_l(Str, Sep) when is_list(Str) ->
    case unicode_util:gc(Str) of
        [C|Cs] ->
            case lists:member(C, Sep) of
                true -> trim_l(Cs, Sep);
                false -> Str
            end;
        [] -> []
    end;
trim_l(Bin, Sep) when is_binary(Bin) ->
    case bin_search_inv(Bin, [], Sep) of
        {nomatch,_,_} -> <<>>;
        [Keep] -> Keep
    end.

%% Trailing trim, tail recursive. Acc is everything seen so far and Keep
%% the same up to the last non-separator cluster, both reversed. At the
%% end Keep is the result.
trim_ts([CP1|[CP2|_]=Cont], Sep, Acc, Keep) when ?SINGLE_CP(CP1, CP2) ->
    Acc1 = [CP1|Acc],
    case CP1 of
        Sep -> trim_ts(Cont, Sep, Acc1, Keep);
        _ -> trim_ts(Cont, Sep, Acc1, Acc1)
    end;
trim_ts([Sep], Sep, _Acc, Keep) ->
    unstack(Keep);
trim_ts([CP], _Sep, Acc, _Keep) when is_integer(CP) ->
    unstack([CP|Acc]);
trim_ts([Bin|_]=Str, Sep, Acc, Keep) when is_binary(Bin) ->
    trim_t(Str, 0, search_pattern_n([Sep]), Acc, Keep);
trim_ts(Str, Sep, Acc, Keep) when is_list(Str) ->
    case unicode_util:gc(Str) of
        [Sep|Rest] -> trim_ts(Rest, Sep, push_gc(Sep, Acc), Keep);
        [GC|Rest] -> Acc1 = push_gc(GC, Acc), trim_ts(Rest, Sep, Acc1, Acc1);
        [] -> unstack(Keep);
        {error, Err} -> error({badarg, Err})
    end;
trim_ts(Bin, Sep, Acc, Keep) ->
    trim_t(Bin, 0, search_pattern_n([Sep]), Acc, Keep).

trim_t([CP1|[CP2|_]=Cont], _, {GCs,_,_}=Seps, Acc, Keep) when ?SINGLE_CP(CP1, CP2) ->
    Acc1 = [CP1|Acc],
    case lists:member(CP1, GCs) of
        true -> trim_t(Cont, 0, Seps, Acc1, Keep);
        false -> trim_t(Cont, 0, Seps, Acc1, Acc1)
    end;
trim_t([<<>>|Cont], 0, Seps, Acc, Keep) ->
    trim_t(Cont, 0, Seps, Acc, Keep);
trim_t([Bin|Cont0], N, {GCs,_,_}=Seps0, Acc, Keep) when is_binary(Bin) ->
    <<_:N/binary, Rest/binary>> = Bin,
    Seps = search_compile(Seps0),
    case bin_search(Rest, Cont0, Seps) of
        {nomatch, Used, Cont} ->
            Acc1 = push(Used, push(Bin, Acc)),
            trim_t(Cont, 0, Seps, Acc1, Acc1);
        [SepStart|Cont1] ->
            case bin_search_inv(SepStart, Cont1, GCs) of
                {nomatch, Used, Cont} ->
                    %% Separators from SepStart to the end of Bin.
                    Acc1 = push(Used, push(Bin, Acc)),
                    case byte_size(Bin) - byte_size(SepStart) of
                        0 ->
                            trim_t(Cont, 0, Seps, Acc1, Keep);
                        KeepSz ->
                            <<Pre:KeepSz/binary, _/binary>> = Bin,
                            trim_t(Cont, 0, Seps, Acc1, [Pre|Acc])
                    end;
                [NonSep|Cont] when is_binary(NonSep) ->
                    KeepSz = byte_size(Bin) - byte_size(NonSep),
                    trim_t([Bin|Cont], KeepSz, Seps, Acc, Keep)
            end
    end;
trim_t(Str, 0, {GCs,_,_}=Seps, Acc, Keep) when is_list(Str) ->
    case unicode_util:gc(Str) of
        [GC|Cs1] ->
            Acc1 = push_gc(GC, Acc),
            case lists:member(GC, GCs) of
                true -> trim_t(Cs1, 0, Seps, Acc1, Keep);
                false -> trim_t(Cs1, 0, Seps, Acc1, Acc1)
            end;
        [] -> unstack(Keep);
        {error, Err} -> error({badarg, Err})
    end;
trim_t(Bin, N, Seps, Acc, Keep) when is_binary(Bin) ->
    case trim_tb(Bin, N, Seps) of
        <<>> -> unstack(Keep);
        Kept -> unstack([Kept|Acc])
    end.

%% Look at the whole binary, as the general search raises on some malformed
%% UTF-8 even when the last byte is not whitespace.
is_ascii_bin(<<W:56, Rest/binary>>) when W band ?SWAR_MASK80 =:= 0 ->
    is_ascii_bin(Rest);
is_ascii_bin(<<C, Rest/binary>>) when C < 128 ->
    is_ascii_bin(Rest);
is_ascii_bin(Bin) ->
    Bin =:= <<>>.

%% CR and LF are whitespace both separately and as a cluster.
trim_ascii_end(Bin, N) when N > 0 ->
    case binary:at(Bin, N - 1) of
        C when C =:= $\s; C >= $\t, C =< $\r -> trim_ascii_end(Bin, N - 1);
        _ when N =:= byte_size(Bin) -> Bin;
        _ -> binary:part(Bin, 0, N)
    end;
trim_ascii_end(_, 0) ->
    <<>>.

%% A binary: the part up to its last non-separator cluster.
trim_tb(Bin, N, {GCs,_,_}=Seps0) ->
    <<_:N/binary, Rest/binary>> = Bin,
    Seps = search_compile(Seps0),
    case bin_search(Rest, [], Seps) of
        {nomatch,_,_} -> Bin;
        [SepStart] ->
            case bin_search_inv(SepStart, [], GCs) of
                {nomatch,_,_} ->
                    KeepSz = byte_size(Bin) - byte_size(SepStart),
                    <<Keep:KeepSz/binary, _/binary>> = Bin,
                    Keep;
                [NonSep] ->
                    KeepSz = byte_size(Bin) - byte_size(NonSep),
                    trim_tb(Bin, KeepSz, Seps)
            end
    end.

take_l([CP1|[CP2|_]=Cont]=Str, Seps, Acc)
  when ?SINGLE_CP(CP1,CP2) ->
    case lists:member(CP1, Seps) of
        true -> take_l(Cont, Seps, [CP1|Acc]);
        false -> {unstack(Acc), Str}
    end;
take_l([Bin|Cont0], Seps, Acc) when is_binary(Bin) ->
    case bin_search_inv(Bin, Cont0, Seps) of
        {nomatch, Used, Cont} ->
            take_l(Cont, Seps, [cs_to_utf8([Bin|Used])|Acc]);
        [Bin1|_]=After when is_binary(Bin1) ->
            First = byte_size(Bin) - byte_size(Bin1),
            <<Keep:First/binary, _/binary>> = Bin,
            {unstack(Keep,Acc), After}
    end;
take_l(Str, Seps, Acc) when is_list(Str) ->
    case unicode_util:gc(Str) of
        [C|Cs] ->
            case lists:member(C, Seps) of
                true -> take_l(Cs, Seps, push_gc(C, Acc));
                false -> {unstack(Acc), Str}
            end;
        [] -> {unstack(Acc), []}
    end;
take_l(Bin, Seps, Acc) when is_binary(Bin) ->
    case bin_search_inv(Bin, [], Seps) of
        {nomatch,_,_} ->
            {unstack(Bin, Acc), <<>>};
        [After] ->
            First = byte_size(Bin) - byte_size(After),
            <<Keep:First/binary, _/binary>> = Bin,
            {unstack(Keep, Acc), After}
    end.

take_lc([CP1|[CP2|_]=Cont]=Str0, {GCs,_,_}=Seps, Acc)
  when ?SINGLE_CP(CP1, CP2) ->
    case lists:member(CP1, GCs) of
        false -> take_lc(Cont, Seps, [CP1|Acc]);
        true  -> {unstack(Acc), Str0}
    end;
take_lc([Bin|Cont0], Seps0, Acc) when is_binary(Bin) ->
    Seps = search_compile(Seps0),
    case bin_search(Bin, Cont0, Seps) of
        {nomatch, Used, Cont} ->
            take_lc(Cont, Seps, [cs_to_utf8([Bin|Used])|Acc]);
        [Bin1|_]=After when is_binary(Bin1) ->
            First = byte_size(Bin) - byte_size(Bin1),
            <<Keep:First/binary, _/binary>> = Bin,
            {unstack(Keep,Acc), After}
    end;
take_lc(Str, Seps, Acc) when is_list(Str) ->
    take_lc_gc(Str, Seps, Acc);
take_lc(Bin, Seps0, Acc) when is_binary(Bin) ->
    Seps = search_compile(Seps0),
    case bin_search(Bin, [], Seps) of
        {nomatch,_,_} ->
            {unstack(Bin, Acc), <<>>};
        [After] ->
            First = byte_size(Bin) - byte_size(After),
            <<Keep:First/binary, _/binary>> = Bin,
            {unstack(Keep, Acc), After}
    end.

take_lc_gc(Str, {GCs,_,_}=Seps, Acc) ->
    case unicode_util:gc(Str) of
        [C|Cs] ->
            case lists:member(C, GCs) of
                false -> take_lc(Cs, Seps, push_gc(C, Acc));
                true  -> {unstack(Acc), Str}
            end;
        [] -> {unstack(Acc), []};
        {error, Err} -> error({badarg, Err})
    end.


%% Trailing take. A cluster is a tail cluster if it is
%% a separator, or with Compl not a separator. Acc is everything seen
%% so far, Keep the same up to the last non-tail cluster, and TAcc the
%% tail clusters after it, all reversed. The result is {Keep, TAcc}.
take_t([CP1|[CP2|_]=Cont], _, {GCs,_,_}=Seps, Compl, Acc, Keep, TAcc)
  when ?SINGLE_CP(CP1, CP2) ->
    Acc1 = [CP1|Acc],
    case lists:member(CP1, GCs) =/= Compl of
        true -> take_t(Cont, 0, Seps, Compl, Acc1, Keep, [CP1|TAcc]);
        false -> take_t(Cont, 0, Seps, Compl, Acc1, Acc1, [])
    end;
take_t([<<>>|Cont], 0, Seps, Compl, Acc, Keep, TAcc) ->
    take_t(Cont, 0, Seps, Compl, Acc, Keep, TAcc);
take_t([Bin|Cont0], N, Seps0, Compl, Acc, Keep, TAcc) when is_binary(Bin) ->
    <<_:N/binary, Rest/binary>> = Bin,
    Seps = search_compile(Seps0),
    case take_tail_start(Rest, Cont0, Seps, Compl) of
        {nomatch, Used, Cont} ->
            %% cs_to_utf8/1 also checks the encoding of Bin.
            Acc1 = [cs_to_utf8([Bin|Used])|Acc],
            take_t(Cont, 0, Seps, Compl, Acc1, Acc1, []);
        [TStart|Cont1] ->
            case take_tail_end(TStart, Cont1, Seps, Compl) of
                {nomatch, Used, Cont} ->
                    %% Tail clusters from TStart to the end of Bin.
                    Acc1 = push(Used, push(Bin, Acc)),
                    case byte_size(Bin) - byte_size(TStart) of
                        0 ->
                            TAcc1 = push(Used, push(Bin, TAcc)),
                            take_t(Cont, 0, Seps, Compl, Acc1, Keep, TAcc1);
                        KeepSz ->
                            <<Pre:KeepSz/binary, End/binary>> = Bin,
                            take_t(Cont, 0, Seps, Compl, Acc1, [Pre|Acc],
                                   push(Used, [End]))
                    end;
                [Next|Cont] when is_binary(Next) ->
                    KeepSz = byte_size(Bin) - byte_size(Next),
                    take_t([Bin|Cont], KeepSz, Seps, Compl, Acc, Keep, TAcc)
            end
    end;
take_t(Str, 0, {GCs,_,_}=Seps, Compl, Acc, Keep, TAcc) when is_list(Str) ->
    case unicode_util:gc(Str) of
        [GC|Cs1] ->
            Acc1 = push_gc(GC, Acc),
            case lists:member(GC, GCs) =/= Compl of
                true -> take_t(Cs1, 0, Seps, Compl, Acc1, Keep, push_gc(GC, TAcc));
                false -> take_t(Cs1, 0, Seps, Compl, Acc1, Acc1, [])
            end;
        [] -> {unstack(Keep), unstack(TAcc)};
        {error, Err} -> error({badarg, Err})
    end;
take_t(Bin, N, Seps, Compl, Acc, Keep, TAcc) when is_binary(Bin) ->
    case take_tb(Bin, N, Seps, Compl) of
        {<<>>, _} -> {unstack(Keep), unstack([Bin|TAcc])};
        {Before, End} -> {unstack([Before|Acc]), End}
    end.

%% The start of the first tail cluster, and the start of the first
%% non-tail cluster after it.
take_tail_start(Bin, Cont, Seps, false) -> bin_search(Bin, Cont, Seps);
take_tail_start(Bin, Cont, {GCs,_,_}, true) -> bin_search_inv(Bin, Cont, GCs).

take_tail_end(Bin, Cont, {GCs,_,_}, false) -> bin_search_inv(Bin, Cont, GCs);
take_tail_end(Bin, Cont, Seps, true) -> bin_search(Bin, Cont, Seps).

%% A binary: split before its trailing tail clusters.
take_tb(Bin, N, Seps0, Compl) ->
    <<_:N/binary, Rest/binary>> = Bin,
    Seps = search_compile(Seps0),
    case take_tail_start(Rest, [], Seps, Compl) of
        {nomatch,_,_} -> {Bin, <<>>};
        [TStart] ->
            case take_tail_end(TStart, [], Seps, Compl) of
                {nomatch,_,_} ->
                    KeepSz = byte_size(Bin) - byte_size(TStart),
                    <<Before:KeepSz/binary, End/binary>> = Bin,
                    {Before, End};
                [Next] ->
                    take_tb(Bin, byte_size(Bin) - byte_size(Next), Seps, Compl)
            end
    end.

prefix_gc(Str, []) ->
    Str;
prefix_gc(Bin, Prefix) when is_binary(Bin) ->
    prefix_bin(Bin, Prefix);
prefix_gc([CP1|[CP2|_]=Cont], [CP1|Prefix]) when ?SINGLE_CP(CP1,CP2) ->
    prefix_gc(Cont, Prefix);
prefix_gc([CP1|_], [CP|_]) when is_integer(CP1), CP1 =/= CP ->
    nomatch;
prefix_gc(Str, Prefix) ->
    prefix_gc_1(Str, Prefix).

prefix_bin(<<CP1/utf8, Rest/binary>> = Bin, [CP|Prefix] = Prefix0) ->
    if
        CP1 =/= CP ->
            nomatch;
        CP1 < 128, CP1 =/= $\r ->
            case Rest of
                <<CP2, _/binary>> when CP2 < 128 -> prefix_bin(Rest, Prefix);
                _ -> prefix_gc_1(Bin, Prefix0)
            end;
        true ->
            prefix_gc_1(Bin, Prefix0)
    end;
prefix_bin(Bin, []) ->
    Bin;
prefix_bin(Bin, Prefix) ->
    prefix_gc_1(Bin, Prefix).

prefix_gc_1(Str, Prefix) ->
    case unicode_util:gc(Str) of
        [CP|Rest] when is_integer(CP) ->
            case Prefix of
                [CP|Prefix1] -> prefix_gc(Rest, Prefix1);
                _ -> nomatch
            end;
        [GC|Rest] ->
            case prefix_strip(GC, Prefix) of
                nomatch -> nomatch;
                Prefix1 -> prefix_gc(Rest, Prefix1)
            end;
        [] -> nomatch;
        {error, Err} -> error({badarg, Err})
    end.

prefix_strip([CP|GC], [CP|Prefix]) -> prefix_strip(GC, Prefix);
prefix_strip([], Prefix) -> Prefix;
prefix_strip(_, _) -> nomatch.

%% Str starts on a cluster boundary. Curr is the reversed chardata
%% since the last match, St the find/3 search state.
split_1([], _Needle, _Where, Curr, Acc, _St) ->
    {unstack(Curr), Acc};
split_1(Bin, Needle, Where, Curr, Acc, St) when is_binary(Bin) ->
    split_bin(Bin, 0, 0, [], Needle, Where, Curr, Acc, split_bp(St, Needle, Where));
split_1([Bin|Cont], Needle, Where, Curr, Acc, St) when is_binary(Bin) ->
    split_bin(Bin, 0, 0, Cont, Needle, Where, Curr, Acc, split_bp(St, Needle, Where));
split_1([A|[B|_]=Rest], Needle, Where, Curr, Acc, {C,_,_}=St)
  when ?SINGLE_CP(A, B), A =/= C ->
    split_1(Rest, Needle, Where, [A|Curr], Acc, St);
split_1([A|_]=Str, Needle, Where, Curr, Acc, {C,_,_}=St)
  when is_integer(A), A =/= C ->
    split_step(Str, Needle, Where, Curr, Acc, St);
split_1(Str, Needle, Where, Curr, Acc, St) ->
    case prefix_gc(Str, Needle) of
        nomatch ->
            split_step(Str, Needle, Where, Curr, Acc, St);
        After when Where =:= leading ->
            [unstack(Curr), After];
        After when Where =:= all ->
            split_1(After, Needle, Where, [], [unstack(Curr)|Acc], St);
        After -> %% trailing: remember the match and look for a later one.
            split_step(Str, Needle, Where, Curr, [unstack(Curr), After], St)
    end.

%% trailing and all match the pattern repeatedly: compile it at once.
split_bp({C, Class, undefined}, Needle, Where) when Where =/= leading ->
    NB = cs_to_utf8(Needle),
    {C, Class, {binary:compile_pattern(NB), NB}};
split_bp(St, Needle, _Where) ->
    find_bp(St, Needle).

%% Move past one cluster.
split_step(Str, Needle, Where, Curr, Acc, St) ->
    case unicode_util:gc(Str) of
        [GC|Rest] -> split_1(Rest, Needle, Where, push_gc(GC, Curr), Acc, St);
        [] -> {unstack(Curr), Acc};
        {error, Err} -> error({badarg, Err})
    end.

%% Curr holds the chardata before Bin.
split_bin(Bin, _Safe, _Start, Cont, Needle, Where, Curr, Acc, St)
  when byte_size(Bin) =:= 0 ->
    case {Cont, Curr} of
        {[], []} -> {Bin, Acc};
        _ -> split_1(Cont, Needle, Where, Curr, Acc, St)
    end;
split_bin(Bin, Safe, Start, Cont, Needle, Where, Curr, Acc, St0) ->
    case find_bin(Bin, Safe, Start, Cont, Needle, St0) of
        {nomatch, Used, Cont1, St} ->
            split_1(Cont1, Needle, Where, push(Used, [Bin|Curr]), Acc, St);
        {match, W, End, St} ->
            <<Pre:W/binary, Tail/binary>> = Bin,
            Before = unstack(Pre, Curr),
            After = case End of
                        E when is_integer(E) ->
                            <<_:E/binary, R/binary>> = Bin,
                            push_cont(R, Cont);
                        _ ->
                            End
                    end,
            case Where of
                leading ->
                    [Before, After];
                all ->
                    split_1(After, Needle, Where, [], [Before|Acc], St);
                trailing ->
                    split_next(Bin, Tail, Cont, Needle, Curr, [Before, After], St)
            end
    end.

%% trailing: continue one cluster after a match at Tail.
split_next(Bin, Tail, Cont, Needle, Curr, Acc, St) ->
    case unicode_util:gc(push_cont(Tail, Cont)) of
        [_|BinR] when Cont =:= [], is_binary(BinR) ->
            Next = byte_size(Bin) - byte_size(BinR),
            split_bin(Bin, Next, Next, Cont, Needle, trailing, Curr, Acc, St);
        [_|[BinR|Cont]] when is_binary(BinR) ->
            Next = byte_size(Bin) - byte_size(BinR),
            split_bin(Bin, Next, Next, Cont, Needle, trailing, Curr, Acc, St);
        [GC|Rest] ->
            %% The cluster ends at or after the end of Bin.
            {nomatch, Used, Cont1} = gc_cross(GC, byte_size(Tail), Rest, Cont),
            NewCurr = push(Used, [Bin|Curr]),
            split_1(Cont1, Needle, trailing, NewCurr, Acc, St);
        {error, Err} ->
            error({badarg, Err})
    end.

lexemes_m([GC|[CP2|_]=Cs0], {GCs,_,_}=Seps0, Ts) when ?SINGLE_CP(GC,CP2) ->
    case lists:member(GC, GCs) of
        true ->
            lexemes_m(Cs0, Seps0, Ts);
        false ->
            Seps = search_compile(Seps0),
            {Lexeme,Rest} = lexeme_pick(Cs0, Seps, [GC]),
            lexemes_m(Rest, Seps, [Lexeme|Ts])
    end;
lexemes_m([Bin|Cont0], {GCs,_,_}=Seps0, Ts) when is_binary(Bin) ->
    case bin_search_inv(Bin, Cont0, GCs) of
        {nomatch,_,Cont} ->
            lexemes_m(Cont, Seps0, Ts);
        Cs ->
            Seps = search_compile(Seps0),
            {Lexeme,Rest} = lexeme_pick(Cs, Seps, []),
            lexemes_m(Rest, Seps, [Lexeme|Ts])
    end;
lexemes_m(Cs0, {GCs, _, _}=Seps0, Ts) when is_list(Cs0) ->
    case unicode_util:gc(Cs0) of
        [C|Cs] ->
            case lists:member(C, GCs) of
                true  ->
                    lexemes_m(Cs, Seps0, Ts);
                false ->
                    Seps = search_compile(Seps0),
                    {Lexeme,Rest} = lexeme_pick(Cs0, Seps, []),
                    lexemes_m(Rest, Seps, [Lexeme|Ts])
            end;
        [] ->
            lists:reverse(Ts)
    end;
lexemes_m(Bin, {GCs,_,_}=Seps0, Ts) when is_binary(Bin) ->
    case bin_search_inv(Bin, [], GCs) of
        {nomatch,_,_} ->
            lists:reverse(Ts);
        [Cs] ->
            Seps = search_compile(Seps0),
            {Lexeme,Rest} = lexeme_pick(Cs, Seps, []),
            lexemes_m(Rest, Seps, push(Lexeme,Ts))
    end.

lexeme_pick([GC|[CP2|_]=Cs1], {GCs,_,_}=Seps, Tkn) when ?SINGLE_CP(GC,CP2) ->
    case lists:member(GC, GCs) of
        true -> {unstack(Tkn), Cs1};
        false -> lexeme_pick(Cs1, Seps, [GC|Tkn])
    end;
lexeme_pick([Bin|Cont0], Seps, Tkn) when is_binary(Bin) ->
    case bin_search(Bin, Cont0, Seps) of
        {nomatch, Used, Cont} ->
            lexeme_pick(Cont, Seps, lists:reverse(Used, [Bin|Tkn]));
        [Left|_Cont] = Cs ->
            Bytes = byte_size(Bin) - byte_size(Left),
            <<Lexeme:Bytes/binary, _/binary>> = Bin,
            {unstack(Lexeme, Tkn), Cs}
    end;
lexeme_pick(Cs0, {GCs, _, _} = Seps, Tkn) when is_list(Cs0) ->
    case unicode_util:gc(Cs0) of
        [] ->
            {unstack(Tkn), []};
        [GC|Cs2] ->
            case lists:member(GC, GCs) of
                true -> {unstack(Tkn), Cs2};
                false -> lexeme_pick(Cs2, Seps, push_gc(GC, Tkn))
            end
    end;
lexeme_pick(Bin, Seps, Tkn) when is_binary(Bin) ->
    case bin_search(Bin, [], Seps) of
        {nomatch,_,_} ->
            {unstack(Bin,Tkn), []};
        [Left] ->
            Bytes = byte_size(Bin) - byte_size(Left),
            <<Lexeme:Bytes/binary, _/binary>> = Bin,
            {unstack(Lexeme, Tkn), Left}
    end.

nth_lexeme_m([Bin|Cont0], {GCs,_,_}=Seps0, N) when is_binary(Bin) ->
    case bin_search_inv(Bin, Cont0, GCs) of
        {nomatch,_,Cont} ->
            nth_lexeme_m(Cont, Seps0, N);
        Cs when N > 1 ->
            Rest = lexeme_skip(Cs, Seps0),
            nth_lexeme_m(Rest, Seps0, N-1);
        Cs ->
            Seps = search_compile(Seps0),
            {Lexeme,_} = lexeme_pick(Cs, Seps, []),
            Lexeme
    end;
nth_lexeme_m(Cs0, {GCs, _, _}=Seps0, N) when is_list(Cs0) ->
    case unicode_util:gc(Cs0) of
        [C|Cs] ->
            case lists:member(C, GCs) of
                true ->
                    nth_lexeme_m(Cs, Seps0, N);
                false when N > 1 ->
                    Cs1 = lexeme_skip(Cs0, Seps0),
                    nth_lexeme_m(Cs1, Seps0, N-1);
                false ->
                    Seps = search_compile(Seps0),
                    {Lexeme,_} = lexeme_pick(Cs0, Seps, []),
                    Lexeme
            end;
        [] ->
            []
    end;
nth_lexeme_m(Bin, {GCs,_,_}=Seps0, N) when is_binary(Bin) ->
    Seps = search_compile(Seps0),
    case bin_search_inv(Bin, [], GCs) of
        [Cs] when N > 1 ->
            Cs1 = lexeme_skip(Cs, Seps),
            nth_lexeme_m(Cs1, Seps, N-1);
        [Cs] ->
            {Lexeme,_} = lexeme_pick(Cs, Seps, []),
            Lexeme;
        {nomatch,_,_} ->
            <<>>
    end.

lexeme_skip([GC|[CP2|_]=Cs], {GCs,_,_}=Seps) when ?SINGLE_CP(GC,CP2) ->
    case lists:member(GC, GCs) of
        true  -> Cs;
        false -> lexeme_skip(Cs, Seps)
    end;
lexeme_skip([Bin|Cont0], Seps0) when is_binary(Bin) ->
    Seps = search_compile(Seps0),
    case bin_search(Bin, Cont0, Seps) of
        {nomatch,_,Cont} -> lexeme_skip(Cont, Seps);
        Cs ->
            case unicode_util:gc(Cs) of
                [_|Rest] -> Rest;
                {error, Err} -> error({badarg, Err})
            end
    end;
lexeme_skip(Cs0, {GCs, _CPs, _} = Seps) when is_list(Cs0) ->
    case unicode_util:gc(Cs0) of
        [] ->
            [];
        [GC|Cs2] ->
            case lists:member(GC, GCs) of
                true -> Cs2;
                false -> lexeme_skip(Cs2, Seps)
            end
    end;
lexeme_skip(Bin, Seps0) when is_binary(Bin) ->
    Seps = search_compile(Seps0),
    case bin_search(Bin, [], Seps) of
        {nomatch,_,_} -> <<>>;
        [Left] ->
            case unicode_util:gc(Left) of
                [_] -> <<>>;
                [_|Rest] -> Rest;
                {error, Err} -> error({badarg, Err})
            end
    end.

%% St = {C, C_Class, BinPattern}
find_r(Str, Needle, St0, Res) ->
    case find_s(Str, Needle, St0) of
        {nomatch, _} ->
            Res;
        {Hit, St} ->
            case unicode_util:gc(Hit) of
                [_|Rest] -> find_r(Rest, Needle, St, Hit);
                [] -> Hit
            end
    end.

find_s([], _Needle, St) ->
    {nomatch, St};
find_s(Bin, Needle, St) when is_binary(Bin) ->
    find_s_bin(Bin, [], Needle, St);
find_s([Bin|Cont], Needle, St) when is_binary(Bin) ->
    find_s_bin(Bin, Cont, Needle, St);
find_s([A|[B|_]=Rest], Needle, {C,_,_}=St) when ?SINGLE_CP(A, B), A =/= C ->
    find_s(Rest, Needle, St);
find_s([A|_]=Str, Needle, {C,_,_}=St) when is_integer(A), A =/= C ->
    find_step(Str, Needle, St);
find_s([A|Rest0]=Str, Needle, St) ->
    case prefix_gc(Str, Needle) of
        nomatch ->
            case Rest0 of
                [B|_] when ?SINGLE_CP(A, B) -> find_s(Rest0, Needle, St);
                _ -> find_step(Str, Needle, St)
            end;
        _ ->
            {Str, St}
    end.

find_s_bin(Bin, Cont, Needle, St0) ->
    case find_bin(Bin, 0, 0, Cont, Needle, find_bp(St0, Needle)) of
        {match, W, _After, St} ->
            <<_:W/binary, Tail/binary>> = Bin,
            {push_cont(Tail, Cont), St};
        {nomatch, _Used, Cont1, St} ->
            find_s(Cont1, Needle, St)
    end.

%% Move past one cluster.
find_step(Str, Needle, St) ->
    case unicode_util:gc(Str) of
        [_|Rest] -> find_s(Rest, Needle, St);
        [] -> {nomatch, St};
        {error, Err} -> error({badarg, Err})
    end.

%% The pattern starts as the raw binary and is compiled when
%% binary:match/3 is called a second time; compiling costs more than a
%% single match.
find_bp({C, JoinsLeft, undefined}, Needle) ->
    NB = cs_to_utf8(Needle),
    {C, JoinsLeft, {NB, NB}};
find_bp(St, _Needle) ->
    St.

find_bpc({C, JoinsLeft, {NB, NB}}) ->
    {C, JoinsLeft, {binary:compile_pattern(NB), NB}};
find_bpc(St) ->
    St.

%% Returns {match, W, After = BinIndex|Chars, St} |
%%         {nomatch, Used, Cont1, St} (as in cont_at_gc/3)
find_bin(Bin, Safe, Start, Cont, Needle, {_,_,{NP,NB}}=St) ->
    case binary:match(Bin, NP, [{scope, {Start, byte_size(Bin) - Start}}]) of
        nomatch when Cont =:= []; Cont =:= <<>> ->
            {nomatch, [], [], St};
        nomatch ->
            SpanStart = max(Start, byte_size(Bin) - byte_size(NB) + 1),
            find_span(Bin, Safe, SpanStart, Cont, Needle, St);
        {W, Len} ->
            case is_gc_start(Bin, W, Safe, St) of
                true ->
                    find_check_match(Bin, W, Len, Cont, Needle, St);
                {false, Safe1} ->
                    find_bin(Bin, Safe1, max(W + 1, Safe1), Cont, Needle, find_bpc(St))
            end
    end.

find_check_match(Bin, W, Len, Cont, Needle, St) ->
    case is_gc_end(Bin, W + Len, Cont, Needle) of
        true ->
            {match, W, W + Len, St};
        false ->
            <<_:W/binary, Tail/binary>> = Bin,
            case prefix_gc(push_cont(Tail, Cont), Needle) of
                nomatch ->
                    find_bin(Bin, W, W + 1, Cont, Needle, find_bpc(St));
                After ->
                    {match, W, After, St}
            end
    end.

%% Candidates in the last bytes of Bin that may continue into Cont.
find_span(Bin, Safe, Start, Cont, [C|_] = Needle, {_,_,{_,NB}}=St) ->
    Size = byte_size(Bin),
    case binary:match(Bin, <<C/utf8>>, [{scope, {Start, Size - Start}}]) of
        nomatch ->
            {nomatch, Used, Cont1} = cont_at_gc(Bin, Safe, Cont),
            %% Pass on the compiled pattern to the next chunk.
            {nomatch, Used, Cont1, find_bpc(St)};
        {W, _} ->
            <<_:W/binary, Tail/binary>> = Bin,
            case binary:longest_common_prefix([Tail, NB]) =:= byte_size(Tail) of
                false ->
                    find_span(Bin, Safe, W + 1, Cont, Needle, St);
                true ->
                    case is_gc_start(Bin, W, Safe, St) of
                        true ->
                            case prefix_gc(push_cont(Tail, Cont), Needle) of
                                nomatch -> find_span(Bin, W, W + 1, Cont, Needle, St);
                                After -> {match, W, After, St}
                            end;
                        {false, Safe1} ->
                            find_span(Bin, Safe1, max(W + 1, Safe1), Cont, Needle, St)
                    end
            end
    end.

%% Is the GC continuing after?
is_gc_end(Bin, E, Cont, _Needle) when E =:= byte_size(Bin) ->
    is_empty(Cont);
is_gc_end(Bin, E, _Cont, Needle) ->
    case binary:at(Bin, E) < 128 andalso lists:last(Needle) of
        false -> false;
        $\r -> false;
        L when L < 128 -> true;
        L -> [L, $a] =:= unicode_util:gc([L, $a])
    end.

%% Is offset W in Bin a cluster boundary? Safe is a known boundary
%% =< W. Returns true or {false, NewSafe}.
is_gc_start(_Bin, W, W, _St) ->
    true;
is_gc_start(Bin, W, Safe, {C, Class, _}) ->
    case prev_cp(Bin, W) of
        invalid ->
            find_walk(Bin, Safe, W);
        P when Class =/= joins_left, P < 128, P =/= $\r ->
            true;
        P when Class =:= plain, ?PLAIN_CP(P) ->
            true;
        P when ?IS_RI(P), ?IS_RI(C) ->
            %% GB12, GB13: a boundary after an even number of regional
            %% indicators; with an odd number, there is one before the
            %% last of them.
            case ri_count(Bin, W, Safe, 0) rem 2 of
                0 -> true;
                1 -> {false, W - 4}
            end;
        P when Class =:= context ->
            %% GB9c and GB11 look past Extend, ZWJ and linkers;
            %% otherwise P alone decides.
            case gc_class(P) =:= joins_left of
                true -> find_walk(Bin, resync_point(Bin, P, W, Safe), W);
                false -> find_pair(P, C, Safe)
            end;
        P ->
            find_pair(P, C, Safe)
    end.

find_pair(P, C, Safe) ->
    case unicode_util:gc([P, C]) of
        [P, C] -> true;
        _ -> {false, Safe}
    end.

%% Regional indicators (4 bytes each) ending at W, back to Safe.
ri_count(Bin, W, Safe, N) when W - 4 >= Safe ->
    case Bin of
        <<_:(W-4)/binary, 16#F0, 16#9F, 16#87, B, _/binary>> when 16#A6 =< B, B =< 16#BF ->
            ri_count(Bin, W - 4, Safe, N + 1);
        _ ->
            N
    end;
ri_count(_Bin, _W, _Safe, N) ->
    N.

%% Step back from W to the nearest certain boundary after Safe, or Safe.
resync_point(Bin, Y, W, Safe) ->
    Wy = W - cp_bytes(Y),
    case Wy > Safe andalso prev_cp(Bin, Wy) of
        X when is_integer(X) ->
            case certain_boundary(X, Y) of
                true -> Wy;
                false -> resync_point(Bin, X, Wy, Safe)
            end;
        _ ->
            Safe
    end.

%% Is there certainly a cluster boundary between X and Y, whatever
%% precedes X? Yes if the rules for Y only look at one code point back
%% and they break.
certain_boundary(X, Y) when X < 128, X =/= $\r, Y < 128 ->
    true;
certain_boundary(X, Y) ->
    gc_class(Y) =/= context andalso unicode_util:gc([X, Y]) =:= [X, Y].

%% Walk clusters from boundary O (< W) until reaching or passing W;
%% returns true or {false, LastBoundaryBeforeW}.
find_walk(Bin, Safe, W) ->
    <<_:Safe/binary, Tail/binary>> = Bin,
    case gc_skip(Tail, W - Safe) of
        {0, _} -> true;
        {Over, _} -> {false, W + Over}
    end.

%% Walk clusters from a boundary in Str until at least Left bytes are
%% consumed. Returns {Over, Rest}: Rest starts on a boundary, Over bytes
%% after the requested position (0 = exactly there).
gc_skip(Str, Left) when Left =< 0 ->
    {-Left, Str};
gc_skip(Str, Left) ->
    case unicode_util:gc(Str) of
        [GC|Rest] -> gc_skip(Rest, Left - gc_bytes(GC));
        [] -> {0, []};
        {error, Err} -> error({badarg, Err})
    end.

%% The code point ending just before offset W (W > 0), or invalid. The
%% guards check the encoded size, so the code point ends exactly at W.
prev_cp(Bin, W) ->
    case Bin of
        <<_:(W-1)/binary, CP, _/binary>> when CP < 16#80 -> CP;
        <<_:(W-2)/binary, CP/utf8, _/binary>> when 16#80 =< CP, CP < 16#800 -> CP;
        <<_:(W-3)/binary, CP/utf8, _/binary>> when 16#800 =< CP, CP < 16#10000 -> CP;
        <<_:(W-4)/binary, CP/utf8, _/binary>> when 16#10000 =< CP -> CP;
        _ -> invalid
    end.

%% How the cluster rules treat a needle starting with CP:
%%   joins_left: Extend, ZWJ or SpacingMark; a boundary before it only
%%               follows a control.
%%   context:    regional indicator, Extended_Pictographic or an Indic
%%               consonant; the rules look further back than one code
%%               point (GB9c, GB11, GB12, GB13).
%%   plain:      the previous code point alone decides.
gc_class(CP) when CP =:= 16#A9; CP =:= 16#AE ->
    %% (C) and (R) are Extended_Pictographic.
    context;
gc_class(CP) when CP < 16#300 ->
    %% ASCII, Latin-1, Latin Extended.
    plain;
gc_class(CP) when ?PLAIN_CP(CP) ->
    plain;
gc_class(CP) ->
    case unicode_util:gc([$a, CP]) of
        [$a|_] when 16#1F1E6 =< CP, CP =< 16#1F1FF -> context;
        [$a|_] ->
            case unicode_util:gc([16#1F468, 16#200D, CP]) =:= [[16#1F468, 16#200D, CP]]
                orelse unicode_util:gc([16#915, 16#94D, CP]) =:= [[16#915, 16#94D, CP]] of
                true -> context;
                false -> plain
            end;
        _ -> joins_left
    end.

gc_bytes(CP) when is_integer(CP) -> cp_bytes(CP);
gc_bytes(GC) -> lists:sum([cp_bytes(CP) || CP <- GC]).

cp_bytes(CP) when CP < 16#80 -> 1;
cp_bytes(CP) when CP < 16#800 -> 2;
cp_bytes(CP) when CP < 16#10000 -> 3;
cp_bytes(_) -> 4.

%% These are used to avoid creating lists around binaries
%% might be unnecessary, is there a better solution?
%% Reversed accumulators: push/2 and push_gc/2 add to
%% them; unstack/1,2 return the result in order.
unstack(Token, []) -> Token;
unstack(BinPart, [C]) when is_integer(C) -> <<C/utf8, BinPart/binary>>;
unstack(<<>>, [B]) when is_binary(B) -> B;
unstack(<<>>, Tkn) -> lists:reverse(Tkn);
unstack(BinPart, Cs) -> lists:reverse(Cs, [BinPart]).

unstack([B]) when is_binary(B) -> B;
unstack(L) when is_list(L) -> lists:reverse(L).

push(<<>>, L) -> L;
push([], L) -> L;
push(Token, L) -> [Token|L].

%% Push the cluster GC onto the reversed accumulator Acc.
push_gc(CP, Acc) when is_integer(CP) -> [CP|Acc];
push_gc(GC, Acc) -> lists:reverse(GC, Acc).

%% Forward chardata: push_front/2 adds a cluster, push_cont/2 a chunk
%% of a continuation.
push_front(Char, <<>>) when is_integer(Char) -> [Char];
push_front(Char, <<>>) when is_list(Char) -> Char;
push_front(Char, Bin) when is_binary(Bin) -> [Char,Bin];
push_front(Char, Str) when is_integer(Char) -> [Char|Str];
push_front(GC, Str) when is_list(GC) -> GC ++ Str.

push_cont(Bin, []) -> Bin;
push_cont(<<>>, St) -> St;
push_cont(Bin, St) -> [Bin|St].

%% Binary special
bin_search(Bin, Cont, {Seps,_,BP}) ->
    bin_search_loop(Bin, 0, 0, BP, Cont, Seps).

%% The cluster class of a separator start, only needed for a hit that
%% is not after ASCII.
sep_class(CP, _) when CP < 128 ->
    plain;
sep_class(CP, _) ->
    gc_class(CP).

%% Need to work with [<<$a>>, <<778/utf8>>],
%% i.e. å in nfd form  $a "COMBINING RING ABOVE", and with PREPEND
%% characters like "ARABIC NUMBER SIGN" 1536 <<216,128>>, whose cluster
%% may continue in the next part of the chardata.
search_pattern({_,_,_}=P) -> P;
search_pattern(Seps) ->
    search_pattern_n(norm_seps(Seps)).

search_pattern_n(Seps) ->
    {Seps, search_cp(Seps), undefined}.

%% A cluster of one code point can also be given as a list, e.g. "\n",
%% but unicode_util:gc/1 returns it as the integer.
norm_seps(Seps) ->
    case has_single_list(Seps) of
        true -> [norm_sep(Sep) || Sep <- Seps];
        false -> Seps
    end.

has_single_list([[CP]|_]) when is_integer(CP) -> true;
has_single_list([_|Seps]) -> has_single_list(Seps);
has_single_list(_) -> false.

norm_sep([CP]) when is_integer(CP) -> CP;
norm_sep(Sep) -> Sep.

search_compile({Sep, CPs, undefined}) ->
    {Sep, CPs, binary:compile_pattern(bin_pattern(CPs))};
search_compile({_,_,_}=Compiled) -> Compiled.

search_cp([CP|Seps]) when is_integer(CP) ->
    [CP|search_cp(Seps)];
search_cp([Pattern|Seps]) ->
    [CP|_] = unicode_util:cp(Pattern),
    [CP|search_cp(Seps)];
search_cp([]) -> [].

bin_pattern([CP|Seps]) ->
    [<<CP/utf8>>|bin_pattern(Seps)];
bin_pattern([]) -> [].

%% Search Bin for a separator cluster that starts on a cluster boundary.
%% Safe is a known boundary =< Start. Returns the chardata starting at
%% the separator, or {nomatch, Cont1} where Cont1 is the rest of Cont
%% from the first boundary in it.
bin_search_loop(Bin, Start, Safe, BP, Cont, Seps) when Start < byte_size(Bin) ->
    case binary:match(Bin, BP, [{scope, {Start, byte_size(Bin) - Start}}]) of
        nomatch ->
            cont_at_gc(Bin, Safe, Cont);
        {W, _} ->
            case Bin of
                <<_:(W-1)/binary, P, CP1/utf8, CP2/utf8, _/binary>>
                  when ?SINGLE_CP(CP1, CP2) ->
                    if P < 128, P =/= $\r ->
                            %% After ASCII (not CR) W is a boundary, and CP1 is a
                            %% cluster of its own.
                            bin_search_cp(Bin, W, CP1, BP, Cont, Seps);
                       true ->
                            case is_gc_start(Bin, W, Safe, {CP1, sep_class(CP1, BP), undefined}) of
                                true ->
                                    bin_search_cp(Bin, W, CP1, BP, Cont, Seps);
                                {false, Safe1} ->
                                    bin_search_loop(Bin, max(W + 1, Safe1), Safe1, BP, Cont, Seps)
                            end
                    end;
                <<_:W/binary, CP1/utf8, CP2/utf8, _/binary>>
                  when W =:= Safe, ?SINGLE_CP(CP1, CP2) -> %% Separator first
                    bin_search_cp(Bin, W, CP1, BP, Cont, Seps);
                <<_:W/binary, CP/utf8, _/binary>> ->
                    case is_gc_start(Bin, W, Safe, {CP, sep_class(CP, BP), undefined}) of
                        true ->
                            bin_search_gc(Bin, W, BP, Cont, Seps);
                        {false, Safe1} ->
                            bin_search_loop(Bin, max(W + 1, Safe1), Safe1, BP, Cont, Seps)
                    end
            end
    end;
bin_search_loop(Bin, _Start, Safe, _BP, Cont, _Seps) ->
    cont_at_gc(Bin, Safe, Cont).

%% The cluster at W is the single code point C.
bin_search_cp(Bin, W, C, BP, Cont, Seps) ->
    case lists:member(C, Seps) of
        true ->
            <<_:W/binary, Rest/binary>> = Bin,
            [Rest|Cont];
        false ->
            bin_search_loop(Bin, W + 1, W + 1, BP, Cont, Seps)
    end.

%% W is a cluster boundary where a separator code point starts.
bin_search_gc(Bin, W, BP, [], Seps) ->
    <<_:W/binary, Rest/binary>> = Bin,
    case unicode_util:gc(Rest) of
        [GC|Rest1] ->
            case lists:member(GC, Seps) of
                true -> [Rest];
                false when Rest1 =:= [] -> {nomatch, [], []};
                false ->
                    Next = byte_size(Bin) - byte_size(Rest1),
                    bin_search_loop(Bin, Next, Next, BP, [], Seps)
            end;
        {error, Err} ->
            error({badarg, Err})
    end;
bin_search_gc(Bin, W, BP, Cont, Seps) ->
    <<_:W/binary, Rest/binary>> = Bin,
    Str = [Rest|Cont],
    case unicode_util:gc(Str) of
        [GC|Rest1] ->
            case lists:member(GC, Seps) of
                true ->
                    Str;
                false ->
                    case Rest1 of
                        [BinR|Cont] when is_binary(BinR) ->
                            Next = byte_size(Bin) - byte_size(BinR),
                            bin_search_loop(Bin, Next, Next, BP, Cont, Seps);
                        _ ->
                            %% The cluster ends at or after the end of Bin.
                            gc_cross(GC, byte_size(Rest), Rest1, Cont)
                    end
            end;
        {error, Err} ->
            error({badarg, Err})
    end.

%% Safe is a cluster boundary in Bin. Returns {nomatch, Used, Cont1}: Cont1 is
%% Cont from its first cluster boundary, Used the code points of Cont
%% before it, which belong to the last cluster of Bin. Cont is returned
%% as is when Bin ends on a boundary.
cont_at_gc(Bin, Safe, Cont) ->
    case is_empty(Cont) of
        true ->
            {nomatch, [], []};
        false when Safe =:= byte_size(Bin) ->
            {nomatch, [], Cont};
        false ->
            Last = binary:last(Bin),
            %% An ASCII character ends its cluster unless the next
            %% code point is Extend, ZWJ or SpacingMark (all >=
            %% U+0300). Invalid UTF-8 takes the slow path, which
            %% raises badarg.
            case unicode_util:cp(Cont) of
                [CP|_] when CP < 16#300, Last < 128, Last =/= $\r ->
                    {nomatch, [], Cont};
                _ ->
                    %% Walk from a boundary close to the end.
                    Size = byte_size(Bin),
                    Start = case prev_cp(Bin, Size) of
                                invalid -> Safe;
                                Y -> resync_point(Bin, Y, Size, Safe)
                            end,
                    <<_:Start/binary, Tail/binary>> = Bin,
                    cont_cross(push_cont(Tail, Cont), Size - Start, Cont)
            end
    end.

cont_cross(Str, Left, Cont) ->
    case unicode_util:gc(Str) of
        [GC|Rest] ->
            case Left - gc_bytes(GC) of
                L when L > 0 -> cont_cross(Rest, L, Cont);
                _ -> gc_cross(GC, Left, Rest, Cont)
            end;
        {error, Err} ->
            error({badarg, Err})
    end.

%% The cluster GC starts InBin bytes before the end of a binary and
%% ends at or after it; Rest is what follows GC. Returns
%% {nomatch, Used, Cont1} as in cont_at_gc/3: Used are the code points
%% of GC after the binary. Cont is returned as is when nothing crosses.
gc_cross(GC, InBin, Rest, Cont) ->
    case cp_drop(GC, InBin) of
        [] -> {nomatch, [], Cont};
        Used -> {nomatch, Used, Rest}
    end.

%% The code points of GC after its first InBin bytes. 
cp_drop(GC, 0) -> GC;
cp_drop([CP|CPs], InBin) when InBin > 0 -> cp_drop(CPs, InBin - cp_bytes(CP));
cp_drop(CP, InBin) when is_integer(CP) -> 0 = InBin - cp_bytes(CP), [].

%% Skip separator clusters. Returns the chardata from the first
%% non-separator, or {nomatch, Used, Cont1} as in cont_at_gc/3.
bin_search_inv(<<>>, Cont, _) ->
    {nomatch, [], Cont};
bin_search_inv(Bin, Cont, [Sep]) ->
    bin_search_inv_1(Bin, Cont, Sep);
bin_search_inv(Bin, Cont, Seps) ->
    bin_search_inv_n(Bin, Cont, Seps).

bin_search_inv_1(<<CP1/utf8, BinRest/binary>>=Bin0, Cont, Sep) ->
    case BinRest of
        <<CP2/utf8, _/binary>> when ?SINGLE_CP(CP1, CP2) ->
            case CP1 of
                Sep -> bin_search_inv_1(BinRest, Cont, Sep);
                _ -> [Bin0|Cont]
            end;
        _ when Cont =:= [] ->
            case unicode_util:gc(Bin0) of
                [Sep|Bin] -> bin_search_inv_1(Bin, Cont, Sep);
                _ -> [Bin0|Cont]
            end;
        _ ->
            case unicode_util:gc([Bin0|Cont]) of
                [Sep|[Bin|Cont]] when is_binary(Bin) ->
                    bin_search_inv_1(Bin, Cont, Sep);
                [Sep|Cs] ->
                    gc_cross(Sep, byte_size(Bin0), Cs, Cont);
                _ -> [Bin0|Cont]
            end
    end;
bin_search_inv_1(<<>>, Cont, _Sep) ->
    {nomatch, [], Cont};
bin_search_inv_1([], Cont, _Sep) ->
    {nomatch, [], Cont};
bin_search_inv_1(Bin, _, _) ->
    error({badarg, Bin}).


bin_search_inv_n(<<CP1/utf8, BinRest/binary>>=Bin0, Cont, Seps) ->
    case BinRest of
        <<CP2/utf8, _/binary>> when ?SINGLE_CP(CP1, CP2) ->
            case lists:member(CP1,Seps) of
                true -> bin_search_inv_n(BinRest, Cont, Seps);
                false -> [Bin0|Cont]
            end;
        _ when Cont =:= [] ->
            case unicode_util:gc(Bin0) of
                [GC|Bin] ->
                    case lists:member(GC, Seps) of
                        true -> bin_search_inv_n(Bin, Cont, Seps);
                        false -> [Bin0|Cont]
                    end;
                _ ->
                    [Bin0|Cont]
            end;
        _ ->
            case unicode_util:gc([Bin0|Cont]) of
                [GC|Cs0] ->
                    case lists:member(GC, Seps) of
                        false ->
                            [Bin0|Cont];
                        true ->
                            case Cs0 of
                                [Bin|Cont] when is_binary(Bin) ->
                                    bin_search_inv_n(Bin, Cont, Seps);
                                _ ->
                                    gc_cross(GC, byte_size(Bin0), Cs0, Cont)
                            end
                    end;
                _ ->
                    [Bin0|Cont]
            end
    end;
bin_search_inv_n(<<>>, Cont, _Sep) ->
    {nomatch, [], Cont};
bin_search_inv_n([], Cont, _Sep) ->
    {nomatch, [], Cont};
bin_search_inv_n(Bin, _, _) ->
    error({badarg, Bin}).




%% Returns GC list and length
str_to_gcl_and_length(S0) ->
    gcl_and_length(unicode_util:gc(S0), [], 0).

gcl_and_length([C|Str], Acc, N) ->
    gcl_and_length(unicode_util:gc(Str), [C|Acc], N+1);
gcl_and_length([], Acc, N) ->
    {lists:reverse(Acc), N};
gcl_and_length({error, Err}, _, _) ->
    error({badarg, Err}).

%% Returns GC map with index and length
str_to_indexmap(S) ->
    [M|L] = str_to_map(unicode_util:gc(S), 0),
    {M,L}.

str_to_map([], L) -> [#{}|L];
str_to_map([G | Gs], I) ->
    [M|L] = str_to_map(unicode_util:gc(Gs), I+1),
    [maps:put(G, [I | maps:get(G, M, [])], M)| L];
str_to_map({error,Error}, _) ->
    error({badarg, Error}).

%% Add in decreasing order
add_rsorted(A, [H|_]=BM) when A > H ->
    [A|BM];
add_rsorted(A, [H|BM]) ->
    [H|add_rsorted(A,BM)];
add_rsorted(A, []) ->
    [A].

cs_to_utf8(IoData) ->
    case unicode:characters_to_binary(IoData) of
        {_,_,Rest} -> error({badarg, Rest});
        Bin -> Bin
    end.

cs_to_list(IoData) ->
    case is_ascii_list(IoData) of
        true ->
            IoData;
        false ->
            case unicode:characters_to_list(IoData) of
                {_,_,Rest} -> error({badarg, Rest});
                List -> List
            end
    end.

%%---------------------------------------------------------------------------
%% OLD lists API kept for backwards compability
%%---------------------------------------------------------------------------

%% Robert's bit

%% len(String)
%%  Return the length of a string.

-doc """
Returns the number of characters in `String`.

This function is [obsolete](`m:string#obsolete-api-functions`). Use `length/1`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec len(String) -> Length when
      String :: string(),
      Length :: non_neg_integer().

len(S) -> erlang:length(S).

%% equal(String1, String2)
%%  Test if 2 strings are equal.

%% -spec equal(String1, String2) -> boolean() when
%%       String1 :: string(),
%%       String2 :: string().

%% equal(S, S) -> true;
%% equal(_, _) -> false.

%% concat(String1, String2)
%%  Concatenate 2 strings.

-doc """
Concatenates `String1` and `String2` to form a new string `String3`, which is
returned.

This function is [obsolete](`m:string#obsolete-api-functions`). Use
`[String1, String2]` as `Data` argument, and call `unicode:characters_to_list/2`
or `unicode:characters_to_binary/2` to flatten the output.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec concat(String1, String2) -> String3 when
      String1 :: string(),
      String2 :: string(),
      String3 :: string().

concat(S1, S2) -> S1 ++ S2.

%% chr(String, Char)
%% rchr(String, Char)
%%  Return the first/last index of the character in a string.

-doc """
Returns the index of the first occurrence of `Character` in `String`. Returns
`0` if `Character` does not occur.

This function is [obsolete](`m:string#obsolete-api-functions`). Use `find/2`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec chr(String, Character) -> Index when
      String :: string(),
      Character :: char(),
      Index :: non_neg_integer().

chr(S, C) when is_integer(C) -> chr(S, C, 1).

chr([C|_Cs], C, I) -> I;
chr([_|Cs], C, I) -> chr(Cs, C, I+1);
chr([], _C, _I) -> 0.

-doc """
Returns the index of the last occurrence of `Character` in `String`. Returns `0`
if `Character` does not occur.

This function is [obsolete](`m:string#obsolete-api-functions`). Use `find/3`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec rchr(String, Character) -> Index when
      String :: string(),
      Character :: char(),
      Index :: non_neg_integer().

rchr(S, C) when is_integer(C) -> rchr(S, C, 1, 0).

rchr([C|Cs], C, I, _L) ->			%Found one, now find next!
    rchr(Cs, C, I+1, I);
rchr([_|Cs], C, I, L) ->
    rchr(Cs, C, I+1, L);
rchr([], _C, _I, L) -> L.

%% str(String, SubString)
%% rstr(String, SubString)
%% index(String, SubString)
%%  Return the first/last index of the sub-string in a string.
%%  index/2 is kept for backwards compatibility.

-doc """
Returns the position where the first occurrence of `SubString` begins in
`String`. Returns `0` if `SubString` does not exist in `String`.

This function is [obsolete](`m:string#obsolete-api-functions`). Use `find/2`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec str(String, SubString) -> Index when
      String :: string(),
      SubString :: string(),
      Index :: non_neg_integer().

str(S, Sub) when is_list(Sub) -> str(S, Sub, 1).

str([C|S], [C|Sub], I) ->
    case l_prefix(Sub, S) of
	true -> I;
	false -> str(S, [C|Sub], I+1)
    end;
str([_|S], Sub, I) -> str(S, Sub, I+1);
str([], _Sub, _I) -> 0.

-doc """
Returns the position where the last occurrence of `SubString` begins in
`String`. Returns `0` if `SubString` does not exist in `String`.

This function is [obsolete](`m:string#obsolete-api-functions`). Use `find/3`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec rstr(String, SubString) -> Index when
      String :: string(),
      SubString :: string(),
      Index :: non_neg_integer().

rstr(S, Sub) when is_list(Sub) -> rstr(S, Sub, 1, 0).

rstr([C|S], [C|Sub], I, L) ->
    case l_prefix(Sub, S) of
	true -> rstr(S, [C|Sub], I+1, I);
	false -> rstr(S, [C|Sub], I+1, L)
    end;
rstr([_|S], Sub, I, L) -> rstr(S, Sub, I+1, L);
rstr([], _Sub, _I, L) -> L.

l_prefix([C|Pre], [C|String]) -> l_prefix(Pre, String);
l_prefix([], String) when is_list(String) -> true;
l_prefix(Pre, String) when is_list(Pre), is_list(String) -> false.

%% span(String, Chars) -> Length.
%% cspan(String, Chars) -> Length.

-doc """
Returns the length of the maximum initial segment of `String`, which consists
entirely of characters from `Chars`.

This function is [obsolete](`m:string#obsolete-api-functions`). Use `take/2`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec span(String, Chars) -> Length when
      String :: string(),
      Chars :: string(),
      Length :: non_neg_integer().

span(S, Cs) when is_list(Cs) -> span(S, Cs, 0).

span([C|S], Cs, I) ->
    case member(C, Cs) of
	true -> span(S, Cs, I+1);
	false -> I
    end;
span([], _Cs, I) -> I.

-doc """
Returns the length of the maximum initial segment of `String`, which consists
entirely of characters not from `Chars`.

This function is [obsolete](`m:string#obsolete-api-functions`). Use `take/3`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec cspan(String, Chars) -> Length when
      String :: string(),
      Chars :: string(),
      Length :: non_neg_integer().

cspan(S, Cs) when is_list(Cs) -> cspan(S, Cs, 0).

cspan([C|S], Cs, I) ->
    case member(C, Cs) of
	true -> I;
	false -> cspan(S, Cs, I+1)
    end;
cspan([], _Cs, I) -> I.

%% substr(String, Start)
%% substr(String, Start, Length)
%%  Extract a sub-string from String.

-doc(#{equiv => substr(String, Start, string:length(String) - Start + 1)}).
-doc(#{group => <<"Obsolete API functions">>}).
-spec substr(String, Start) -> SubString when
      String :: string(),
      SubString :: string(),
      Start :: pos_integer().

substr(String, 1) when is_list(String) -> 
    String;
substr(String, S) when is_integer(S), S > 1 ->
    substr2(String, S).

-doc """
Returns a substring of `String`, starting at position `Start`, and ending at the
end of the string or at length `Length`.

This function is [obsolete](`m:string#obsolete-api-functions`). Use `slice/3`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec substr(String, Start, Length) -> SubString when
      String :: string(),
      SubString :: string(),
      Start :: pos_integer(),
      Length :: non_neg_integer().

substr(String, S, L) when is_integer(S), S >= 1, is_integer(L), L >= 0 ->
    substr1(substr2(String, S), L).

substr1([C|String], L) when L > 0 -> [C|substr1(String, L-1)];
substr1(String, _L) when is_list(String) -> [].	     %Be nice!

substr2(String, 1) when is_list(String) -> String;
substr2([_|String], S) -> substr2(String, S-1).

%% tokens(String, Seperators).
%%  Return a list of tokens seperated by characters in Seperators.

-doc """
Returns a list of tokens in `String`, separated by the characters in
`SeparatorList`.

Notice that two or more adjacent separator characters
in `String` are treated as one. That is, there are no empty strings in the
resulting list of tokens.

This function is [obsolete](`m:string#obsolete-api-functions`). Use `lexemes/2`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec tokens(String, SeparatorList) -> Tokens when
      String :: string(),
      SeparatorList :: string(),
      Tokens :: [Token :: nonempty_string()].

tokens(S, Seps) ->
    case Seps of
	[] ->
	    case S of
		[] -> [];
		[_|_] -> [S]
	    end;
	[C] ->
	    tokens_single_1(lists:reverse(S), C, []);
	[_|_] ->
	    tokens_multiple_1(lists:reverse(S), Seps, [])
    end.

tokens_single_1([Sep|S], Sep, Toks) ->
    tokens_single_1(S, Sep, Toks);
tokens_single_1([C|S], Sep, Toks) ->
    tokens_single_2(S, Sep, Toks, [C]);
tokens_single_1([], _, Toks) ->
    Toks.

tokens_single_2([Sep|S], Sep, Toks, Tok) ->
    tokens_single_1(S, Sep, [Tok|Toks]);
tokens_single_2([C|S], Sep, Toks, Tok) ->
    tokens_single_2(S, Sep, Toks, [C|Tok]);
tokens_single_2([], _Sep, Toks, Tok) ->
    [Tok|Toks].

tokens_multiple_1([C|S], Seps, Toks) ->
    case member(C, Seps) of
	true -> tokens_multiple_1(S, Seps, Toks);
	false -> tokens_multiple_2(S, Seps, Toks, [C])
    end;
tokens_multiple_1([], _Seps, Toks) ->
    Toks.

tokens_multiple_2([C|S], Seps, Toks, Tok) ->
    case member(C, Seps) of
	true -> tokens_multiple_1(S, Seps, [Tok|Toks]);
	false -> tokens_multiple_2(S, Seps, Toks, [C|Tok])
    end;
tokens_multiple_2([], _Seps, Toks, Tok) ->
    [Tok|Toks].

-doc(#{equiv => chars(Character, Number, [])}).
-doc(#{group => <<"Obsolete API functions">>}).
-spec chars(Character, Number) -> String when
      Character :: char(),
      Number :: non_neg_integer(),
      String :: string().

chars(C, N) -> chars(C, N, []).

-doc """
Returns a string consisting of `Number` characters `Character`. Optionally, the
string can end with string `Tail`.

This function is [obsolete](`m:string#obsolete-api-functions`). Use
`lists:duplicate/2`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec chars(Character, Number, Tail) -> String when
      Character :: char(),
      Number :: non_neg_integer(),
      Tail :: string(),
      String :: string().

chars(C, N, Tail) when is_integer(N), N > 0 ->
    chars(C, N-1, [C|Tail]);
chars(C, 0, Tail) when is_integer(C) ->
    Tail.

%% Torbjörn's bit.

%%% COPIES %%%

-doc """
Returns a string containing `String` repeated `Number` times.

This function is [obsolete](`m:string#obsolete-api-functions`). Use
`lists:duplicate/2`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec copies(String, Number) -> Copies when
      String :: string(),
      Copies :: string(),
      Number :: non_neg_integer().

copies(CharList, Num) when is_list(CharList), is_integer(Num), Num >= 0 ->
    copies(CharList, Num, []).

copies(_CharList, 0, R) ->
    R;
copies(CharList, Num, R) ->
    copies(CharList, Num-1, CharList++R).

%%% WORDS %%%

-doc(#{equiv => words(String, $\s)}).
-doc(#{group => <<"Obsolete API functions">>}).
-spec words(String) -> Count when
      String :: string(),
      Count :: pos_integer().

words(String) -> words(String, $\s).

-doc """
Returns the number of words in `String`, separated by blanks or `Character`.

This function is [obsolete](`m:string#obsolete-api-functions`). Use `lexemes/2`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec words(String, Character) -> Count when
      String :: string(),
      Character :: char(),
      Count :: pos_integer().

words(String, Char) when is_integer(Char) ->
    w_count(strip(String, both, Char), Char, 0).

w_count([], _, Num) -> Num+1;
w_count([H|T], H, Num) -> w_count(strip(T, left, H), H, Num+1);
w_count([_H|T], Char, Num) -> w_count(T, Char, Num).

%%% SUB_WORDS %%%

-doc(#{equiv => sub_word(String, Number, $\s)}).
-doc(#{group => <<"Obsolete API functions">>}).
-spec sub_word(String, Number) -> Word when
      String :: string(),
      Word :: string(),
      Number :: pos_integer().

sub_word(String, Index) -> sub_word(String, Index, $\s).

-doc """
Returns the word in position `Number` of `String`. Words are separated by blanks
or `Character`s.

This function is [obsolete](`m:string#obsolete-api-functions`). Use
`nth_lexeme/3`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec sub_word(String, Number, Character) -> Word when
      String :: string(),
      Word :: string(),
      Number :: pos_integer(),
      Character :: char().

sub_word(String, Index, Char) when is_integer(Index), is_integer(Char) ->
    case words(String, Char) of
	Num when Num < Index ->
	    [];
	_Num ->
	    s_word(strip(String, left, Char), Index, Char, 1, [])
    end.

s_word([], _, _, _,Res) -> lists:reverse(Res);
s_word([Char|_],Index,Char,Index,Res) -> lists:reverse(Res);
s_word([H|T],Index,Char,Index,Res) -> s_word(T,Index,Char,Index,[H|Res]);
s_word([Char|T],Stop,Char,Index,Res) when Index < Stop -> 
    s_word(strip(T,left,Char),Stop,Char,Index+1,Res);
s_word([_|T],Stop,Char,Index,Res) when Index < Stop -> 
    s_word(T,Stop,Char,Index,Res).

%%% STRIP %%%

-doc(#{equiv => strip(String, both)}).
-doc(#{group => <<"Obsolete API functions">>}).
-spec strip(string()) -> string().

strip(String) -> strip(String, both).

-doc(#{equiv => strip(String, Direction, $\s)}).
-doc(#{group => <<"Obsolete API functions">>}).
-spec strip(String, Direction) -> Stripped when
      String :: string(),
      Stripped :: string(),
      Direction :: 'left' | 'right' | 'both'.

strip(String, left) -> strip_left(String, $\s);
strip(String, right) -> strip_right(String, $\s);
strip(String, both) ->
    strip_right(strip_left(String, $\s), $\s).

-doc """
Returns a string, where leading or trailing, or both, blanks or a number of
`Character` have been removed.

`Direction`, which can be `left`, `right`, or
`both`, indicates from which direction blanks are to be removed.
[`strip/1`](`strip/1`) is equivalent to [`strip(String, both)`](`strip/2`).

This function is [obsolete](`m:string#obsolete-api-functions`). Use `trim/3`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec strip(String, Direction, Character) -> Stripped when
      String :: string(),
      Stripped :: string(),
      Direction :: 'left' | 'right' | 'both',
      Character :: char().

strip(String, right, Char) -> strip_right(String, Char);
strip(String, left, Char) -> strip_left(String, Char);
strip(String, both, Char) ->
    strip_right(strip_left(String, Char), Char).

strip_left([Sc|S], Sc) ->
    strip_left(S, Sc);
strip_left([_|_]=S, Sc) when is_integer(Sc) -> S;
strip_left([], Sc) when is_integer(Sc) -> [].

strip_right([Sc|S], Sc) ->
    case strip_right(S, Sc) of
	[] -> [];
	T  -> [Sc|T]
    end;
strip_right([C|S], Sc) ->
    [C|strip_right(S, Sc)];
strip_right([], Sc) when is_integer(Sc) ->
    [].

%%% LEFT %%%

-doc(#{equiv => left(String, Number, $\s)}).
-doc(#{group => <<"Obsolete API functions">>}).
-spec left(String, Number) -> Left when
      String :: string(),
      Left :: string(),
      Number :: non_neg_integer().

left(String, Len) when is_integer(Len) -> left(String, Len, $\s).

-doc """
Returns `String` with the length adjusted in accordance with `Number`. The left
margin is fixed. If [`length(String)`](`length/1`) < `Number`, then `String` is
padded with blanks or `Character`s.

This function is [obsolete](`m:string#obsolete-api-functions`). Use `pad/2` or
`pad/3`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec left(String, Number, Character) -> Left when
      String :: string(),
      Left :: string(),
      Number :: non_neg_integer(),
      Character :: char().

left(String, Len, Char) when is_integer(Len), is_integer(Char) ->
    Slen = erlang:length(String),
    if
	Slen > Len -> substr(String, 1, Len);
	Slen < Len -> l_pad(String, Len-Slen, Char);
	Slen =:= Len -> String
    end.

l_pad(String, Num, Char) -> String ++ chars(Char, Num).

%%% RIGHT %%%

-doc(#{equiv => right(String, Number, $\s)}).
-doc(#{group => <<"Obsolete API functions">>}).
-spec right(String, Number) -> Right when
      String :: string(),
      Right :: string(),
      Number :: non_neg_integer().

right(String, Len) when is_integer(Len) -> right(String, Len, $\s).

-doc """
Returns `String` with the length adjusted in accordance with `Number`. The right
margin is fixed. If the length of `(String)` < `Number`, then `String` is padded
with blanks or `Character`s.

This function is [obsolete](`m:string#obsolete-api-functions`). Use `pad/3`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec right(String, Number, Character) -> Right when
      String :: string(),
      Right :: string(),
      Number :: non_neg_integer(),
      Character :: char().

right(String, Len, Char) when is_integer(Len), is_integer(Char) ->
    Slen = erlang:length(String),
    if
	Slen > Len -> substr(String, Slen-Len+1);
	Slen < Len -> r_pad(String, Len-Slen, Char);
	Slen =:= Len -> String
    end.

r_pad(String, Num, Char) -> chars(Char, Num, String).

%%% CENTRE %%%

-doc(#{equiv => centre(String, Number, $\s)}).
-doc(#{group => <<"Obsolete API functions">>}).
-spec centre(String, Number) -> Centered when
      String :: string(),
      Centered :: string(),
      Number :: non_neg_integer().

centre(String, Len) when is_integer(Len) -> centre(String, Len, $\s).

-doc """
Returns a string, where `String` is centered in the string and surrounded by
blanks or `Character`. The resulting string has length `Number`.

This function is [obsolete](`m:string#obsolete-api-functions`). Use `pad/3`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec centre(String, Number, Character) -> Centered when
      String :: string(),
      Centered :: string(),
      Number :: non_neg_integer(),
      Character :: char().

centre(String, 0, Char) when is_list(String), is_integer(Char) ->
    [];                       % Strange cases to centre string
centre(String, Len, Char) when is_integer(Len), is_integer(Char) ->
    Slen = erlang:length(String),
    if
	Slen > Len -> substr(String, (Slen-Len) div 2 + 1, Len);
	Slen < Len ->
	    N = (Len-Slen) div 2,
	    r_pad(l_pad(String, Len-(Slen+N), Char), N, Char);
	Slen =:= Len -> String
    end.

%%% SUB_STRING %%%

-doc(#{equiv => sub_string(String, Start, string:length(String))}).
-doc(#{group => <<"Obsolete API functions">>}).
-spec sub_string(String, Start) -> SubString when
      String :: string(),
      SubString :: string(),
      Start :: pos_integer().

sub_string(String, Start) -> substr(String, Start).

-doc """
Returns a substring of `String`, starting at position `Start` to the end of the
string, or to and including position `Stop`.

This function is [obsolete](`m:string#obsolete-api-functions`). Use `slice/3`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec sub_string(String, Start, Stop) -> SubString when
      String :: string(),
      SubString :: string(),
      Start :: pos_integer(),
      Stop :: pos_integer().

sub_string(String, Start, Stop) when is_integer(Start), is_integer(Stop) ->
    substr(String, Start, Stop - Start + 1).

%% ISO/IEC 8859-1 (latin1) letters are converted, others are ignored
%%

to_lower_char(C) when is_integer(C, $A, $Z) ->
    C + 32;
to_lower_char(C) when is_integer(C, 16#C0, 16#D6) ->
    C + 32;
to_lower_char(C) when is_integer(C, 16#D8, 16#DE) ->
    C + 32;
to_lower_char(C) ->
    C.

to_upper_char(C) when is_integer(C, $a, $z) ->
    C - 32;
to_upper_char(C) when is_integer(C, 16#E0, 16#F6) ->
    C - 32;
to_upper_char(C) when is_integer(C, 16#F8, 16#FE) ->
    C - 32;
to_upper_char(C) ->
    C.

-doc """
The specified string or character is case-converted. Notice that the supported
character set is ISO/IEC 8859-1 (also called Latin 1); all values outside this
set are unchanged.

This function is [obsolete](`m:string#obsolete-api-functions`) use
`lowercase/1`, `titlecase/1` or `casefold/1`.
""".

-doc(#{group => <<"Obsolete API functions">>}).
-spec to_lower(String) -> Result when
                  String :: io_lib:latin1_string(),
                  Result :: io_lib:latin1_string()
	    ; (Char) -> CharResult when
                  Char :: char(),
                  CharResult :: char().

to_lower(S) when is_list(S) ->
    [to_lower_char(C) || C <- S];
to_lower(C) when is_integer(C) ->
    to_lower_char(C).

-doc """
The specified string or character is case-converted. Notice that the supported
character set is ISO/IEC 8859-1 (also called Latin 1); all values outside this
set are unchanged.

This function is [obsolete](`m:string#obsolete-api-functions`) use
`uppercase/1`, `titlecase/1` or `casefold/1`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec to_upper(String) -> Result when
                  String :: io_lib:latin1_string(),
                  Result :: io_lib:latin1_string()
	    ; (Char) -> CharResult when
                  Char :: char(),
                  CharResult :: char().

to_upper(S) when is_list(S) ->
    [to_upper_char(C) || C <- S];
to_upper(C) when is_integer(C) ->
    to_upper_char(C).

-doc """
Returns a string with the elements of `StringList` separated by the string in
`Separator`.

This function is [obsolete](`m:string#obsolete-api-functions`). Use
`lists:join/2`.
""".
-doc(#{group => <<"Obsolete API functions">>}).
-spec join(StringList, Separator) -> String when
      StringList :: [string()],
      Separator :: string(),
      String :: string().

join([], Sep) when is_list(Sep) ->
    [];
join([H|T], Sep) ->
    H ++ lists:append([Sep ++ X || X <- T]).
