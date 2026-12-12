/*
 * %CopyrightBegin%
 *
 * SPDX-License-Identifier: Apache-2.0
 *
 * Copyright Ericsson AB 2010-2025. All Rights Reserved.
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

#include "common.h"

/*****************************************************************
 *
 * This file has functions for compatibility with cryptolibs
 * lacking the EVP_Digest API.
 *
 * See mac.c for the implementation using the EVP interface.
 *
 ****************************************************************/

#if defined(HAVE_CMAC) && !defined(HAVE_EVP_PKEY_new_CMAC_key)

#include "cmac.h"
#include "cipher.h"
#include "info.h"

struct cmac_context
{
    ErlNifMutex* mtx;
    CMAC_CTX* ctx;
    int finalized;
};

ErlNifResourceType* cmac_context_rtype;

static void cmac_context_dtor(ErlNifEnv* env, struct cmac_context*);

int init_cmac_ctx(ErlNifEnv* env, ErlNifBinary* rt_buf)
{
    cmac_context_rtype = enif_open_resource_type(env, NULL,
                                                 resource_name("cmac_context", rt_buf),
                                                 (ErlNifResourceDtor*)cmac_context_dtor,
                                                 ERL_NIF_RT_CREATE | ERL_NIF_RT_TAKEOVER,
                                                 NULL);
    if (cmac_context_rtype == NULL)
        goto err;

    return 1;

err:
    PRINTF_ERR0("CRYPTO: Could not open resource type 'cmac_context'");
    return 0;
}

static void cmac_context_dtor(ErlNifEnv* env, struct cmac_context* obj)
{
    if (obj == NULL)
        return;

    if (obj->ctx)
        CMAC_CTX_free(obj->ctx);

    if (obj->mtx != NULL)
        enif_mutex_destroy(obj->mtx);
}

ERL_NIF_TERM cmac_init_nif(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[])
{ /* (cmac, Type, Key) */
    struct cmac_context* obj = NULL;
    const struct cipher_type_t* cipherp = NULL;
    ErlNifBinary key;
    ERL_NIF_TERM ret;

    ASSERT(argc == 3);

    if (argv[0] != atom_cmac)
    {
        ret = EXCP_BADARG_N(env, 0, "Bad mac type");
        goto out;
    }

    if (!enif_inspect_binary(env, argv[2], &key))
    {
        ret = EXCP_BADARG_N(env, 2, "Bad key");
        goto out;
    }

    if (!(cipherp = get_cipher_type(argv[1], key.size)))
    {
        if (!get_cipher_type_no_key(argv[1]))
            ret = EXCP_BADARG_N(env, 1, "Unknown cipher");
        else
            ret = EXCP_BADARG_N(env, 2, "Bad key size");
        goto out;
    }

    if (CIPHER_FORBIDDEN_IN_FIPS(cipherp))
    {
        ret = EXCP_NOTSUP_N(env, 1, "Cipher algorithm not supported in FIPS");
        goto out;
    }

    if (cipherp->cipher.p == NULL)
    {
        ret = EXCP_NOTSUP_N(env, 1, "Unsupported cipher algorithm");
        goto out;
    }

    if (EVP_CIPHER_block_size(cipherp->cipher.p) < 0)
    {
        ret = EXCP_ERROR(env, "Bad cipher block size");
        goto out;
    }

    if ((obj = enif_alloc_resource(cmac_context_rtype, sizeof(struct cmac_context))) == NULL)
    {
        ret = EXCP_ERROR(env, "Can't allocate cmac_context_rtype");
        goto out;
    }
    memset(obj, 0, sizeof(struct cmac_context));

    if ((obj->ctx = CMAC_CTX_new()) == NULL)
    {
        ret = EXCP_ERROR(env, "Can't create CMAC_CTX");
        goto out;
    }

    if ((obj->mtx = enif_mutex_create("crypto.cmac")) == NULL)
    {
        ret = EXCP_ERROR(env, "Can't create crypto.cmac mutex");
        goto out;
    }

    if (!CMAC_Init(obj->ctx, key.data, key.size, cipherp->cipher.p, NULL))
    {
        ret = EXCP_ERROR(env, "Can't initialize CMAC_CTX");
        goto out;
    }

    ret = enif_make_resource(env, obj);

out:
    if (obj)
        enif_release_resource(obj);

    return ret;
}

ERL_NIF_TERM cmac_update_nif(ErlNifEnv* env, ERL_NIF_TERM state, struct cmac_context* obj,
                             ERL_NIF_TERM data, int ref_arg_num, int text_arg_num)
{
    ErlNifBinary text;
    ERL_NIF_TERM ret;

    if (!enif_inspect_binary(env, data, &text))
    {
        ret = EXCP_BADARG_N(env, text_arg_num, "Bad text");
        goto out;
    }

    enif_mutex_lock(obj->mtx);
    if (obj->finalized)
    {
        ret = EXCP_BADARG_N(env, ref_arg_num, "Ref already finalized");
        goto unlock;
    }

    if (!CMAC_Update(obj->ctx, text.data, text.size))
    {
        ret = EXCP_ERROR(env, "Can't update CMAC_CTX");
        goto unlock;
    }

    CONSUME_REDS(env, text);
    ret = state;

unlock:
    enif_mutex_unlock(obj->mtx);

out:
    return ret;
}

ERL_NIF_TERM cmac_final_nif(ErlNifEnv* env, struct cmac_context* obj, int ref_arg_num)
{
    ErlNifBinary ret_bin;
    int ret_bin_alloc = 0;
    size_t size;
    ERL_NIF_TERM ret;

    enif_mutex_lock(obj->mtx);
    if (obj->finalized)
    {
        ret = EXCP_BADARG_N(env, ref_arg_num, "Ref already finalized");
        goto out;
    }

    if (!CMAC_Final(obj->ctx, NULL, &size))
    {
        ret = EXCP_ERROR(env, "Can't check required size");
        goto out;
    }

    if (!enif_alloc_binary(size, &ret_bin))
    {
        ret = EXCP_ERROR(env, "Can't allocate ret_bin");
        goto out;
    }
    ret_bin_alloc = 1;

    obj->finalized = 1;
    if (!CMAC_Final(obj->ctx, ret_bin.data, &size))
    {
        ret = EXCP_ERROR(env, "Can't finalize CMAC_CTX");
        goto out;
    }

    ret = enif_make_binary(env, &ret_bin);
    ret_bin_alloc = 0;

out:
    enif_mutex_unlock(obj->mtx);
    if (ret_bin_alloc)
        enif_release_binary(&ret_bin);

    return ret;
}

int cmac_low_level(ErlNifEnv* env,
                   ErlNifBinary key_bin, const EVP_CIPHER* cipher, ErlNifBinary text,
                   ErlNifBinary *ret_bin, int *ret_bin_alloc, ERL_NIF_TERM *return_term)
{
    CMAC_CTX *ctx = NULL;
    int size;

    if ((ctx = CMAC_CTX_new()) == NULL)
        goto local_err;

    if (!CMAC_Init(ctx, key_bin.data, key_bin.size, cipher, NULL))
        goto local_err;

    if (!CMAC_Update(ctx, text.data, text.size))
        goto local_err;

    if ((size = EVP_CIPHER_block_size(cipher)) < 0)
        goto local_err;

    if (!enif_alloc_binary((size_t)size, ret_bin))
        goto local_err;
    *ret_bin_alloc = 1;
                
    if (!CMAC_Final(ctx, ret_bin->data, &ret_bin->size))
        goto local_err;

    CMAC_CTX_free(ctx);

    CONSUME_REDS(env, text);
    return 1;

 local_err:
    if (ctx)
        CMAC_CTX_free(ctx);

    *return_term = EXCP_ERROR(env,"Compat cmac");
    return 0;
}

#endif
