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

/* Inline NIF API functions for high-performance type checking and inspection.
 *
 * This header provides inline versions of frequently-called NIF API functions
 * that are normally external function calls. By using these inline versions,
 * C/C++ NIF libraries can benefit from aggressive compiler inlining and
 * optimization, particularly in tight loops with repeated type checks.
 *
 * This file is automatically included by erl_nif.h when ERL_NIF_USE_INLINE_API
 * is defined. Users should define this before including erl_nif.h:
 *
 *     #define ERL_NIF_USE_INLINE_API
 *     #include "erl_nif.h"
 *
 * This will replace the normal function calls with inline versions. The inline
 * API is only available when this header is explicitly enabled, ensuring that
 * existing code is not affected.
 *
 * Note: Inline API functions require access to the internal Erlang term
 * representation and are not available in all configurations (e.g., Windows
 * with dynamic NIF loading).
 */

#ifndef __ERL_NIF_INLINE_H__
#define __ERL_NIF_INLINE_H__

#ifdef __cplusplus
extern "C" {
#endif

/* This header assumes that ERL_NIF_TERM and ErlNifEnv are already defined
 * by erl_nif.h before this file is included.
 */

/* Term representation macros needed for inlining.
 * These are extracted from internal headers and duplicated here to avoid
 * exposing internal implementation details.
 */

#define _TAG_PRIMARY_SIZE 2
#define _TAG_PRIMARY_MASK 0x3
#define TAG_PRIMARY_HEADER 0x0
#define TAG_PRIMARY_LIST 0x1
#define TAG_PRIMARY_BOXED 0x2
#define TAG_PRIMARY_IMMED1 0x3

#define _TAG_IMMED1_SIZE 4
#define _TAG_IMMED1_MASK 0xF
#define _TAG_IMMED1_PID ((0x0 << _TAG_PRIMARY_SIZE) | TAG_PRIMARY_IMMED1)
#define _TAG_IMMED1_PORT ((0x1 << _TAG_PRIMARY_SIZE) | TAG_PRIMARY_IMMED1)
#define _TAG_IMMED1_IMMED2 ((0x2 << _TAG_PRIMARY_SIZE) | TAG_PRIMARY_IMMED1)
#define _TAG_IMMED1_SMALL ((0x3 << _TAG_PRIMARY_SIZE) | TAG_PRIMARY_IMMED1)

#define _TAG_IMMED2_SIZE 6
#define _TAG_IMMED2_MASK 0x3F
#define _TAG_IMMED2_ATOM ((0x0 << _TAG_IMMED1_SIZE) | _TAG_IMMED1_IMMED2)
#define _TAG_IMMED2_NIL ((0x3 << _TAG_IMMED1_SIZE) | _TAG_IMMED1_IMMED2)

#define _TAG_HEADER_MASK 0xFC
#define _TAG_HEADER_FUN ((0x5 << _TAG_PRIMARY_SIZE) | TAG_PRIMARY_HEADER)
#define _TAG_HEADER_BIGNUM ((0x2 << _TAG_PRIMARY_SIZE) | TAG_PRIMARY_HEADER)
#define _TAG_HEADER_BIGNUM2 ((0x3 << _TAG_PRIMARY_SIZE) | TAG_PRIMARY_HEADER)
#define _TAG_HEADER_FLOAT ((0x6 << _TAG_PRIMARY_SIZE) | TAG_PRIMARY_HEADER)
#define _TAG_HEADER_BITSTRING ((0x8 << _TAG_PRIMARY_SIZE) | TAG_PRIMARY_HEADER)
#define _TAG_HEADER_BITSTRING2 ((0x9 << _TAG_PRIMARY_SIZE) | TAG_PRIMARY_HEADER)
#define _TAG_HEADER_ARITY ((0x0 << _TAG_PRIMARY_SIZE) | TAG_PRIMARY_HEADER)
#define _TAG_HEADER_MAP ((0xB << _TAG_PRIMARY_SIZE) | TAG_PRIMARY_HEADER)
#define _TAG_HEADER_EXTERNAL_PID ((0xC << _TAG_PRIMARY_SIZE) | TAG_PRIMARY_HEADER)
#define _TAG_HEADER_EXTERNAL_PORT ((0xD << _TAG_PRIMARY_SIZE) | TAG_PRIMARY_HEADER)
#define _TAG_HEADER_EXTERNAL_REF ((0xE << _TAG_PRIMARY_SIZE) | TAG_PRIMARY_HEADER)

/* THE_NON_VALUE definition - used for exception checking */
#define ENIF_INLINE_THE_NON_VALUE (TAG_PRIMARY_HEADER)

/* Helper macros for term type checking */
#define ENIF_INLINE_IS_ATOM(term)                                             \
  (((term) & _TAG_IMMED2_MASK) == _TAG_IMMED2_ATOM)

#define ENIF_INLINE_IS_NIL(term)                                              \
  ((term) == (_TAG_IMMED2_NIL))

#define ENIF_INLINE_PRIMARY_TAG(term)                                         \
  ((term) & _TAG_PRIMARY_MASK)

#define ENIF_INLINE_IS_BOXED(term)                                            \
  (ENIF_INLINE_PRIMARY_TAG(term) == TAG_PRIMARY_BOXED)

#define ENIF_INLINE_IS_LIST(term)                                             \
  (ENIF_INLINE_PRIMARY_TAG(term) == TAG_PRIMARY_LIST)

#define ENIF_INLINE_BOXED_VAL(term)                                           \
  ((ERL_NIF_TERM*)((term) - TAG_PRIMARY_BOXED))

#define ENIF_INLINE_HEADER_VAL(ptr)                                           \
  (*(ERL_NIF_TERM*)(ptr))

#define ENIF_INLINE_HEADER_TAG(hdr)                                           \
  ((hdr) & _TAG_HEADER_MASK)

#define ENIF_INLINE_IS_INTERNAL_PID(term)                                     \
  (((term) & _TAG_IMMED1_MASK) == _TAG_IMMED1_PID)

#define ENIF_INLINE_IS_INTERNAL_PORT(term)                                    \
  (((term) & _TAG_IMMED1_MASK) == _TAG_IMMED1_PORT)

#define ENIF_INLINE_IS_EXTERNAL_HEADER(hdr)                                   \
  (ENIF_INLINE_HEADER_TAG(hdr) >= _TAG_HEADER_EXTERNAL_PID &&                 \
   ENIF_INLINE_HEADER_TAG(hdr) <= _TAG_HEADER_EXTERNAL_REF)

#define ENIF_INLINE_IS_EXTERNAL_PID_HEADER(hdr)                               \
  (ENIF_INLINE_HEADER_TAG(hdr) == _TAG_HEADER_EXTERNAL_PID)

#define ENIF_INLINE_IS_EXTERNAL_PORT_HEADER(hdr)                              \
  (ENIF_INLINE_HEADER_TAG(hdr) == _TAG_HEADER_EXTERNAL_PORT)

#define ENIF_INLINE_IS_EXTERNAL_REF_HEADER(hdr)                               \
  (ENIF_INLINE_HEADER_TAG(hdr) == _TAG_HEADER_EXTERNAL_REF)

#define _TAG_HEADER_REF ((0x4 << _TAG_PRIMARY_SIZE) | TAG_PRIMARY_HEADER)

#define ENIF_INLINE_IS_REF_HEADER(hdr)                                        \
  (ENIF_INLINE_HEADER_TAG(hdr) == _TAG_HEADER_REF ||                          \
   ENIF_INLINE_IS_EXTERNAL_REF_HEADER(hdr))

#define ENIF_INLINE_IS_ARITY_HEADER(hdr)                                      \
  (ENIF_INLINE_HEADER_TAG(hdr) == _TAG_HEADER_ARITY)

#define ENIF_INLINE_IS_BITSTRING_HEADER(hdr)                                  \
  ((ENIF_INLINE_HEADER_TAG(hdr) == _TAG_HEADER_BITSTRING) ||                  \
   (ENIF_INLINE_HEADER_TAG(hdr) == _TAG_HEADER_BITSTRING2))

#define ENIF_INLINE_IS_FUN_HEADER(hdr)                                        \
  (ENIF_INLINE_HEADER_TAG(hdr) == _TAG_HEADER_FUN)

#define ENIF_INLINE_IS_FLOAT_HEADER(hdr)                                      \
  (ENIF_INLINE_HEADER_TAG(hdr) == _TAG_HEADER_FLOAT)

#define ENIF_INLINE_IS_BIGNUM_HEADER(hdr)                                     \
  ((ENIF_INLINE_HEADER_TAG(hdr) == _TAG_HEADER_BIGNUM) ||                     \
   (ENIF_INLINE_HEADER_TAG(hdr) == _TAG_HEADER_BIGNUM2))

#define ENIF_INLINE_IS_INTEGER(term)                                          \
  (((term) & _TAG_IMMED1_MASK) == _TAG_IMMED1_SMALL ||                        \
   (ENIF_INLINE_IS_BOXED(term) &&                                             \
    ENIF_INLINE_IS_BIGNUM_HEADER(ENIF_INLINE_HEADER_VAL(ENIF_INLINE_BOXED_VAL(term)))))

#define ENIF_INLINE_IS_FLOAT(term)                                            \
  (ENIF_INLINE_IS_BOXED(term) &&                                              \
   ENIF_INLINE_IS_FLOAT_HEADER(ENIF_INLINE_HEADER_VAL(ENIF_INLINE_BOXED_VAL(term))))

#define ENIF_INLINE_IS_NUMBER(term)                                           \
  (ENIF_INLINE_IS_INTEGER(term) || ENIF_INLINE_IS_FLOAT(term))

#define ENIF_INLINE_BITSTRING_SIZE(term)                                      \
  (*(ERL_NIF_TERM*)((ERL_NIF_TERM*)(term) + 1))

#define ENIF_INLINE_TAIL_BITS(size)                                           \
  ((size) & 0x7)

/* Inline type-checking functions */

static inline int enif_is_atom_inline(ErlNifEnv* env, ERL_NIF_TERM term) {
  (void)env;
  return ENIF_INLINE_IS_ATOM(term);
}

static inline int enif_is_binary_inline(ErlNifEnv* env, ERL_NIF_TERM term) {
  (void)env;
  if (ENIF_INLINE_IS_BOXED(term)) {
    ERL_NIF_TERM hdr = ENIF_INLINE_HEADER_VAL(ENIF_INLINE_BOXED_VAL(term));
    if (ENIF_INLINE_IS_BITSTRING_HEADER(hdr)) {
      ERL_NIF_TERM bs_size = ENIF_INLINE_BITSTRING_SIZE(ENIF_INLINE_BOXED_VAL(term));
      return ENIF_INLINE_TAIL_BITS(bs_size) == 0;
    }
  }
  return 0;
}

static inline int enif_is_empty_list_inline(ErlNifEnv* env, ERL_NIF_TERM term) {
  (void)env;
  return ENIF_INLINE_IS_NIL(term);
}

static inline int enif_is_fun_inline(ErlNifEnv* env, ERL_NIF_TERM term) {
  (void)env;
  if (ENIF_INLINE_IS_BOXED(term)) {
    ERL_NIF_TERM hdr = ENIF_INLINE_HEADER_VAL(ENIF_INLINE_BOXED_VAL(term));
    return ENIF_INLINE_IS_FUN_HEADER(hdr);
  }
  return 0;
}

static inline int enif_is_pid_inline(ErlNifEnv* env, ERL_NIF_TERM term) {
  (void)env;
  if (ENIF_INLINE_IS_INTERNAL_PID(term)) {
    return 1;
  }
  if (ENIF_INLINE_IS_BOXED(term)) {
    ERL_NIF_TERM hdr = ENIF_INLINE_HEADER_VAL(ENIF_INLINE_BOXED_VAL(term));
    return ENIF_INLINE_IS_EXTERNAL_PID_HEADER(hdr);
  }
  return 0;
}

static inline int enif_is_port_inline(ErlNifEnv* env, ERL_NIF_TERM term) {
  (void)env;
  if (ENIF_INLINE_IS_INTERNAL_PORT(term)) {
    return 1;
  }
  if (ENIF_INLINE_IS_BOXED(term)) {
    ERL_NIF_TERM hdr = ENIF_INLINE_HEADER_VAL(ENIF_INLINE_BOXED_VAL(term));
    return ENIF_INLINE_IS_EXTERNAL_PORT_HEADER(hdr);
  }
  return 0;
}

static inline int enif_is_ref_inline(ErlNifEnv* env, ERL_NIF_TERM term) {
  (void)env;
  if (ENIF_INLINE_IS_BOXED(term)) {
    ERL_NIF_TERM hdr = ENIF_INLINE_HEADER_VAL(ENIF_INLINE_BOXED_VAL(term));
    return ENIF_INLINE_IS_REF_HEADER(hdr);
  }
  return 0;
}

static inline int enif_is_tuple_inline(ErlNifEnv* env, ERL_NIF_TERM term) {
  (void)env;
  if (ENIF_INLINE_IS_BOXED(term)) {
    ERL_NIF_TERM hdr = ENIF_INLINE_HEADER_VAL(ENIF_INLINE_BOXED_VAL(term));
    return ENIF_INLINE_IS_ARITY_HEADER(hdr);
  }
  return 0;
}

static inline int enif_is_list_inline(ErlNifEnv* env, ERL_NIF_TERM term) {
  (void)env;
  return ENIF_INLINE_IS_LIST(term) || ENIF_INLINE_IS_NIL(term);
}

static inline int enif_is_number_inline(ErlNifEnv* env, ERL_NIF_TERM term) {
  (void)env;
  return ENIF_INLINE_IS_NUMBER(term);
}

static inline int enif_is_identical_inline(ERL_NIF_TERM lhs, ERL_NIF_TERM rhs) {
  return lhs == rhs;
}

/* Note: enif_is_exception is not included in the inline API because it
 * requires accessing the internal ErlNifEnv structure, which is not
 * fully defined in the public API. Use the external function instead.
 */

#ifdef __cplusplus
}
#endif

#endif /* __ERL_NIF_INLINE_H__ */
