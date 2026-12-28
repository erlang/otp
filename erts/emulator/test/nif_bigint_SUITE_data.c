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
#include <string.h>

/* Test wrapper for enif_inspect_bigint */
static ERL_NIF_TERM nif_inspect_bigint(ErlNifEnv* env, int argc,
                                       const ERL_NIF_TERM argv[]) {
    int sign;
    unsigned char buffer[256];
    int bytes;
    ErlNifBinary bin;

    bytes = enif_inspect_bigint(env, argv[0], &sign, buffer, sizeof(buffer));

    if (bytes == 0) {
        return enif_make_badarg(env);  /* Not an integer */
    }

    if (bytes > sizeof(buffer)) {
        return enif_make_badarg(env);  /* Buffer too small (shouldn't happen with 256 bytes) */
    }

    if (!enif_alloc_binary(bytes, &bin)) {
        return enif_make_badarg(env);
    }
    if (bytes > 0) {
        memcpy(bin.data, buffer, bytes);
    }

    ERL_NIF_TERM bytes_term = enif_make_binary(env, &bin);
    return enif_make_tuple2(env, enif_make_int(env, sign), bytes_term);
}

/* Test wrapper for enif_get_bigint_binary */
static ERL_NIF_TERM nif_get_bigint_binary(ErlNifEnv* env, int argc,
                                          const ERL_NIF_TERM argv[]) {
    int sign;
    ErlNifBinary bin;

    if (!enif_get_bigint_binary(env, argv[0], &sign, &bin)) {
        return enif_make_badarg(env);
    }

    ERL_NIF_TERM result = enif_make_tuple2(env,
                                           enif_make_int(env, sign),
                                           enif_make_binary(env, &bin));
    enif_release_binary(&bin);
    return result;
}

/* Test wrapper for enif_make_bigint_binary */
static ERL_NIF_TERM nif_make_bigint_binary(ErlNifEnv* env, int argc,
                                           const ERL_NIF_TERM argv[]) {
    int sign;
    ErlNifBinary bin;

    if (!enif_get_int(env, argv[0], &sign)) {
        return enif_make_badarg(env);
    }

    if (!enif_inspect_binary(env, argv[1], &bin)) {
        return enif_make_badarg(env);
    }

    ErlNifBinary bin_copy;
    enif_alloc_binary(bin.size, &bin_copy);
    memcpy(bin_copy.data, bin.data, bin.size);

    ERL_NIF_TERM result = enif_make_bigint_binary(env, sign, &bin_copy);
    enif_release_binary(&bin_copy);
    return result;
}

/* Test wrapper for enif_make_bigint_bytes */
static ERL_NIF_TERM nif_make_bigint_bytes(ErlNifEnv* env, int argc,
                                          const ERL_NIF_TERM argv[]) {
    int sign;
    ErlNifBinary bin;

    if (!enif_get_int(env, argv[0], &sign)) {
        return enif_make_badarg(env);
    }

    if (!enif_inspect_binary(env, argv[1], &bin)) {
        return enif_make_badarg(env);
    }

    return enif_make_bigint_bytes(env, sign, bin.data, bin.size);
}

static ErlNifFunc nif_funcs[] = {
    {"nif_inspect_bigint", 1, nif_inspect_bigint},
    {"nif_get_bigint_binary", 1, nif_get_bigint_binary},
    {"nif_make_bigint_binary", 2, nif_make_bigint_binary},
    {"nif_make_bigint_bytes", 2, nif_make_bigint_bytes}
};

ERL_NIF_INIT(nif_bigint_SUITE_data, nif_funcs, NULL, NULL, NULL, NULL)
