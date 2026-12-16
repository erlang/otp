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

%% Support for the -nif_archive(true). attribute. The compiler generates
%% an on_load function that calls erlang:load_nif/2 with the result of
%% load_info/1. This module is not meant to be called directly.
-module(erl_nif_archive).
-moduledoc false.

-export([load_info/1]).

-doc false.
-spec load_info(module()) -> #{memory := binary()}.
load_info(Module) ->
    AppDir = filename:dirname(filename:dirname(code:which(Module))),
    PrivDir = filename:join(AppDir, "priv"),
    Name = lib_name(Module),
    Files = case erl_prim_loader:list_dir(PrivDir) of
                {ok, Fs} -> Fs;
                error -> []
            end,
    case [F || F <- Files, filename:rootname(F) =:= Name] of
        [File] ->
            {ok, Bin} = erl_prim_loader:read_file(filename:join(PrivDir, File)),
            #{memory => Bin};
        _ ->
            erlang:error({nif_library_not_found, PrivDir, Name})
    end.

%% The shared object is named after the module. Elixir modules are
%% named 'Elixir.Foo', so the prefix is dropped.
lib_name(Module) ->
    case atom_to_list(Module) of
        "Elixir." ++ Rest -> Rest;
        Name -> Name
    end.
