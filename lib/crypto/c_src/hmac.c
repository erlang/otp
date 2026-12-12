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


/*****************************************************************
 *
 * This file has functions for compatibility with cryptolibs
 * lacking the EVP_Digest API.
 *
 * See mac.c for the implementation using the EVP interface.
 *
 ****************************************************************/

#include "hmac.h"
#include "digest.h"
#include "info.h"

#if !defined(HAS_EVP_PKEY_CTX) || DISABLE_EVP_HMAC

struct hmac_context
{
    ErlNifMutex* mtx;
    int finalized;
    HMAC_CTX* ctx;
};

ErlNifResourceType* hmac_context_rtype;

static void hmac_context_dtor(ErlNifEnv* env, struct hmac_context*);

int init_hmac_ctx(ErlNifEnv *env, ErlNifBinary* rt_buf) {
    hmac_context_rtype = enif_open_resource_type(env, NULL,
                                                 resource_name("hmac_context", rt_buf),
						 (ErlNifResourceDtor*) hmac_context_dtor,
						 ERL_NIF_RT_CREATE|ERL_NIF_RT_TAKEOVER,
						 NULL);
    if (hmac_context_rtype == NULL)
        goto err;

    return 1;

 err:
    PRINTF_ERR0("CRYPTO: Could not open resource type 'hmac_context'");
    return 0;
}

static void hmac_context_dtor(ErlNifEnv* env, struct hmac_context *obj)
{
    if (obj == NULL)
        return;

    if (obj->ctx)
        HMAC_CTX_free(obj->ctx);

    if (obj->mtx != NULL)
        enif_mutex_destroy(obj->mtx);
}

ERL_NIF_TERM hmac_init_nif(ErlNifEnv* env, int argc, const ERL_NIF_TERM argv[])
{/* (hmac, Type, Key) */
    struct digest_type_t *digp = NULL;
    ErlNifBinary         key;
    ERL_NIF_TERM         ret;
    struct hmac_context  *obj = NULL;

    ASSERT(argc == 3);

    if ((digp = get_digest_type(argv[1])) == NULL) {
        ret = EXCP_BADARG_N(env, 1, "Bad digest algorithm for HMAC");
        goto out;
    }

    if (!enif_inspect_binary(env, argv[2], &key)) {
        ret = EXCP_BADARG_N(env, 2, "Bad key");
        goto out;
    }

    if (key.size > INT_MAX) {
        ret = EXCP_BADARG_N(env, 2, "Too long key");
        goto out;
    }

    if (DIGEST_FORBIDDEN_IN_FIPS(digp)) {
        ret = EXCP_NOTSUP_N(env, 1, "Digest algorithm for HMAC forbidden in FIPS");
        goto out;
    }

    if (digp->md.p == NULL) {
        ret = EXCP_NOTSUP_N(env, 1, "Unsupported digest algorithm");
        goto out;
    }

    if ((obj = enif_alloc_resource(hmac_context_rtype, sizeof(struct hmac_context))) == NULL) {
        ret = EXCP_ERROR(env, "Can't allocate hmac_context_rtype");
        goto out;
    }
    memset(obj, 0, sizeof(struct hmac_context));

    if ((obj->ctx = HMAC_CTX_new()) == NULL) {
        ret = EXCP_ERROR(env, "Can't create HMAC_CTX");
        goto out;
    }

    if ((obj->mtx = enif_mutex_create("crypto.hmac")) == NULL) {
        ret = EXCP_ERROR(env, "Can't create crypto.hmac mutex");
        goto out;
    }

#if OPENSSL_VERSION_NUMBER >= PACKED_OPENSSL_VERSION_PLAIN(1,0,0)
    // Check the return value of HMAC_Init: it may fail in FIPS mode
    // for disabled algorithms
    if (!HMAC_Init_ex(obj->ctx, key.data, (int)key.size, digp->md.p, NULL)) {
        ret = EXCP_ERROR(env, "Can't initialize HMAC_CTX");
        goto out;
    }
#else
    // In ancient versions of OpenSSL, this was a void function.
    HMAC_Init_ex(obj->ctx, key.data, (int)key.size, digp->md.p, NULL);
#endif

    ret = enif_make_resource(env, obj);

out:
    if (obj)
        enif_release_resource(obj);
    return ret;
}

ERL_NIF_TERM hmac_update_nif(ErlNifEnv* env, ERL_NIF_TERM state, struct hmac_context* obj,
                             ERL_NIF_TERM data, int ref_arg_num, int text_arg_num)
{
    ErlNifBinary text;
    ERL_NIF_TERM ret;

    if (!enif_inspect_binary(env, data, &text)) {
        ret = EXCP_BADARG_N(env, text_arg_num, "Bad text");
        goto out;
    }

    enif_mutex_lock(obj->mtx);
    if (obj->finalized) {
        ret = EXCP_BADARG_N(env, ref_arg_num, "Ref already finalized");
        goto unlock;
    }

#if OPENSSL_VERSION_NUMBER >= PACKED_OPENSSL_VERSION_PLAIN(1,0,0)
    if (!HMAC_Update(obj->ctx, text.data, text.size)) {
        ret = EXCP_ERROR(env, "Can't update HMAC_CTX");
        goto unlock;
    }
#else
    // In ancient versions of OpenSSL, this was a void function.
    HMAC_Update(obj->ctx, text.data, text.size);
#endif

    CONSUME_REDS(env, text);
    ret = state;

unlock:
    enif_mutex_unlock(obj->mtx);

out:
    return ret;
}

ERL_NIF_TERM hmac_final_nif(ErlNifEnv* env, struct hmac_context* obj, int ref_arg_num)
{
    ERL_NIF_TERM ret;
    unsigned char mac_buf[EVP_MAX_MD_SIZE];
    unsigned char * mac_bin;
    unsigned int mac_len;

    enif_mutex_lock(obj->mtx);
    if (obj->finalized) {
        ret = EXCP_BADARG_N(env, ref_arg_num, "Ref already finalized");
        goto out;
    }

    obj->finalized = 1;
#if OPENSSL_VERSION_NUMBER >= PACKED_OPENSSL_VERSION_PLAIN(1,0,0)
    if (!HMAC_Final(obj->ctx, mac_buf, &mac_len)) {
        ret = EXCP_ERROR(env, "Can't finalize HMAC_CTX");
        goto out;
    }
#else
    // In ancient versions of OpenSSL, this was a void function.
    HMAC_Final(obj->ctx, mac_buf, &mac_len);
#endif

    if ((mac_bin = enif_make_new_binary(env, mac_len, &ret)) == NULL) {
        ret = EXCP_ERROR(env, "Can't allocate mac_bin");
        goto out;
    }

    memcpy(mac_bin, mac_buf, mac_len);

out:
    enif_mutex_unlock(obj->mtx);

    return ret;
}



int hmac_low_level(ErlNifEnv* env, const EVP_MD *md,
                   ErlNifBinary key_bin, ErlNifBinary text,
                   ErlNifBinary *ret_bin, int *ret_bin_alloc, ERL_NIF_TERM *return_term)
{
    unsigned int size_int;
    size_t size;
    unsigned char buff[EVP_MAX_MD_SIZE];

    if (HMAC(md,
             key_bin.data, (int)key_bin.size,
             text.data, text.size,
             buff, &size_int) == NULL)
        {
            *return_term = EXCP_ERROR(env, "HMAC sign failed");
            return 0;
        }

    size = (size_t)size_int; /* Otherwise "size" is unused in 0.9.8.... */
    ASSERT(0 < size && size <= EVP_MAX_MD_SIZE);
    if (!enif_alloc_binary(size, ret_bin))
        {
            *return_term = EXCP_ERROR(env, "Alloc binary");
            return 0;
        }
    *ret_bin_alloc = 1;

    memcpy(ret_bin->data, buff, size);
    CONSUME_REDS(env, text);
                    
    return 1;
}

#endif
