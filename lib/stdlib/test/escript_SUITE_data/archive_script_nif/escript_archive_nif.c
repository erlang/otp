/*
 * %CopyrightBegin%
 *
 * SPDX-License-Identifier: Apache-2.0
 *
 * Copyright Ericsson AB 2026. All Rights Reserved.
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 *
 * %CopyrightEnd%
 */
#include <erl_nif.h>

static ERL_NIF_TERM value(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[])
{
    (void)argc;
    (void)argv;
    return enif_make_atom(env, "loaded_from_escript_archive");
}

static ErlNifFunc nif_funcs[] = {
    {"value", 0, value}
};

static int load(ErlNifEnv* env, void** priv, ERL_NIF_TERM load_info)
{
  (void)priv;
  /* The list returned by init/0 must be passed as the load info. */
  return enif_is_list(env, load_info) ? 0 : 1;
}

ERL_NIF_INIT(escript_archive_nif, nif_funcs, load, NULL, NULL, NULL)
