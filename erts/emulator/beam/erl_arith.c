/*
 * %CopyrightBegin%
 *
 * SPDX-License-Identifier: Apache-2.0
 *
 * Copyright Ericsson AB 1999-2026. All Rights Reserved.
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

/*
 * Arithmetic functions formerly found in beam_emu.c
 * now available as bifs as erl_db_util and db_match_compile needs
 * them.
 */


#ifdef HAVE_CONFIG_H
#  include "config.h"
#endif

#include "sys.h"
#include "erl_vm.h"
#include "global.h"
#include "erl_process.h"
#include "error.h"
#include "bif.h"
#include "big.h"
#include "atom.h"

#if !HEAP_ON_C_STACK
#  define DECLARE_TMP(VariableName,N,P)  \
     Eterm *VariableName = (((P)->scheduler_data->erl_arith_tmp_heap) + (2 * N))
#else
#  define DECLARE_TMP(VariableName,N,P) \
     Eterm VariableName[2]
#endif

static ERTS_INLINE void maybe_shrink(Process* p, Eterm* hp, Eterm res, Uint alloc)
{
    Uint actual;

    if (is_immed(res)) {
        ASSERT(!(p->heap <= hp && hp < p->htop));
        erts_heap_frag_shrink(p, hp);
    } else if ((actual = bignum_header_arity(*hp)+1) < alloc) {
        ASSERT(!(p->heap <= hp && hp < p->htop));
        erts_heap_frag_shrink(p, hp+actual);
    }
}

static void bump_reds_linear(Process *p, Uint sz)
{
    /* Bump reductions if this is a real process, as opposed to a
     * pseudo-process created by `erlang:match_spec_test/3`. Reductions
     * must not be bumped for a pseudo-process because in a debug
     * build the lock checker would complain that the main lock is
     * not being held. */
    if (p->htop) {
        Uint max_sz = CONTEXT_REDS * ERTS_ARITH_WORDS_PER_REDUCTION;

        if (sz >= max_sz) {
            BUMP_ALL_REDS(p);
        } else {
            BUMP_REDS(p, sz / ERTS_ARITH_WORDS_PER_REDUCTION + 1);
        }
    }
}

static void bump_reds_quadratic(Process *p, Uint sz1, Uint sz2)
{
    /* See the comment for bump_reds_linear(). */
    if (p->htop) {
        Uint max_sz = CONTEXT_REDS * ERTS_ARITH_WORDS_PER_REDUCTION;

        if (sz1 >= max_sz || sz2 >= max_sz) {
            BUMP_ALL_REDS(p);
        } else {
            BUMP_REDS(p, sz1 * sz2 / ERTS_ARITH_WORDS_PER_REDUCTION + 1);
        }
    }
}

/*
 * BIF interfaces. They will only be from match specs and
 * when a BIF is applied.
 */

BIF_RETTYPE splus_1(BIF_ALIST_1)
{
    if (is_number(BIF_ARG_1)) {
	BIF_RET(BIF_ARG_1);
    } else {
	BIF_ERROR(BIF_P, BADARITH);
    }
} 

BIF_RETTYPE splus_2(BIF_ALIST_2)
{
    BIF_RET(erts_mixed_plus(BIF_P, BIF_ARG_1, BIF_ARG_2));
} 

BIF_RETTYPE sminus_1(BIF_ALIST_1)
{
    BIF_RET(erts_unary_minus(BIF_P, BIF_ARG_1));
} 

BIF_RETTYPE sminus_2(BIF_ALIST_2)
{
    BIF_RET(erts_mixed_minus(BIF_P, BIF_ARG_1, BIF_ARG_2));
} 

BIF_RETTYPE stimes_2(BIF_ALIST_2)
{
    BIF_RET(erts_mixed_times(BIF_P, BIF_ARG_1, BIF_ARG_2));
} 

BIF_RETTYPE div_2(BIF_ALIST_2)
{
    BIF_RET(erts_mixed_div(BIF_P, BIF_ARG_1, BIF_ARG_2));
} 

BIF_RETTYPE intdiv_2(BIF_ALIST_2)
{
    Eterm q, r;

    if (BIF_ARG_2 == SMALL_ZERO) {
	BIF_ERROR(BIF_P, BADARITH);
    }
    if (is_both_small(BIF_ARG_1,BIF_ARG_2)){
	Sint ires = signed_val(BIF_ARG_1) / signed_val(BIF_ARG_2);
	if (IS_SSMALL(ires))
	    BIF_RET(make_small(ires));
    } 
    if (!erts_int_div_rem(BIF_P, BIF_ARG_1, BIF_ARG_2, &q, &r)) {
        BIF_RET(THE_NON_VALUE);
    }
    BIF_RET(q);
} 

BIF_RETTYPE rem_2(BIF_ALIST_2)
{
    Eterm q, r;

    if (BIF_ARG_2 == SMALL_ZERO) {
	BIF_ERROR(BIF_P, BADARITH);
    }
    if (is_both_small(BIF_ARG_1,BIF_ARG_2)){
	/* Is this really correct? Isn't there a difference between 
	   remainder and modulo that is not defined in C? Well, I don't
	   remember, this is the way it's done in beam_emu anyway... */
	BIF_RET(make_small(signed_val(BIF_ARG_1) % signed_val(BIF_ARG_2)));
    }
    if (!erts_int_div_rem(BIF_P, BIF_ARG_1, BIF_ARG_2, &q, &r)) {
        BIF_RET(THE_NON_VALUE);
    }
    BIF_RET(r);
} 

BIF_RETTYPE band_2(BIF_ALIST_2)
{
    if (is_both_small(BIF_ARG_1,BIF_ARG_2)){
	BIF_RET(BIF_ARG_1 & BIF_ARG_2);
    } 
    BIF_RET(erts_band(BIF_P, BIF_ARG_1, BIF_ARG_2));
} 

BIF_RETTYPE bor_2(BIF_ALIST_2)
{
    if (is_both_small(BIF_ARG_1,BIF_ARG_2)){
	BIF_RET(BIF_ARG_1 | BIF_ARG_2);
    } 
    BIF_RET(erts_bor(BIF_P, BIF_ARG_1, BIF_ARG_2));
} 

BIF_RETTYPE bxor_2(BIF_ALIST_2)
{
    if (is_both_small(BIF_ARG_1,BIF_ARG_2)){
	BIF_RET(make_small(signed_val(BIF_ARG_1) ^ signed_val(BIF_ARG_2)));
    } 
    BIF_RET(erts_bxor(BIF_P, BIF_ARG_1, BIF_ARG_2));
} 


static Eterm
erts_shift(Process* p, Eterm arg1, Eterm arg2, int right)
{
    Sint i;
    Sint ires;
    DECLARE_TMP(tmp_big1,0,p);
    Eterm* bigp;
    Uint need;

    if (right) {
	if (is_small(arg2)) {
	    i = -signed_val(arg2);
	    if (is_small(arg1)) {
		goto small_shift;
	    } else if (is_big(arg1)) {
		if (i == 0) {
		    BIF_RET(arg1);
		}
		goto big_shift;
	    }
	} else if (is_big(arg2)) {
	    /*
	     * N bsr NegativeBigNum == N bsl MAX_SMALL
	     * N bsr PositiveBigNum == N bsl MIN_SMALL
	     */
	    arg2 = make_small(bignum_header_is_neg(*big_val(arg2)) ?
			      MAX_SMALL : MIN_SMALL);
	    goto do_bsl;
	}
    } else {
    do_bsl:
	if (is_small(arg2)) {
	    i = signed_val(arg2);

	    if (is_small(arg1)) {
	    small_shift:
		ires = signed_val(arg1);
	     
		if (i == 0 || ires == 0) {
		    BIF_RET(arg1);
		} else if (i < 0)  { /* Right shift */
		    i = -i;
		    if (i >= SMALL_BITS-1) {
			arg1 = (ires < 0) ? SMALL_MINUS_ONE : SMALL_ZERO;
		    } else {
			arg1 = make_small(ires >> i);
		    }
		    BIF_RET(arg1);
		} else if (i < SMALL_BITS-1) { /* Left shift */
		    if ((ires > 0 && ((~(Uint)0 << ((SMALL_BITS-1)-i)) & ires) == 0) ||
			((~(Uint)0 << ((SMALL_BITS-1)-i)) & ~ires) == 0) {
			arg1 = make_small(ires << i);
			BIF_RET(arg1);
		    }
		}
		arg1 = small_to_big(ires, tmp_big1);

	    big_shift:
		if (i > 0) {	/* Left shift. */
		    ires = big_size(arg1) + (i / D_EXP);
		} else {	/* Right shift. */
		    ires = big_size(arg1);
		    if (ires <= (-i / D_EXP))
			ires = 3;
		    else
			ires -= (-i / D_EXP);
		}

		/*
		 * Slightly conservative check the size to avoid
		 * allocating huge amounts of memory for bignums that 
		 * clearly would overflow the arity in the header
		 * word.
		 */
		if (ires-8 > BIG_ARITY_MAX) {
		    BIF_ERROR(p, SYSTEM_LIMIT);
		}
		need = BIG_NEED_SIZE(ires+1);
		bigp = HeapFragOnlyAlloc(p, need);
		arg1 = big_lshift(arg1, i, bigp);
		maybe_shrink(p, bigp, arg1, need);
                bump_reds_linear(p, need);
		if (is_nil(arg1)) {
		    /*
                     * This result must have been only slightly larger
		     * than allowed since it wasn't caught by the
		     * previous test.
		     */
		    BIF_ERROR(p, SYSTEM_LIMIT);
		}
		BIF_RET(arg1);
	    } else if (is_big(arg1)) {
		if (i == 0) {
		    BIF_RET(arg1);
		}
		goto big_shift;
	    }
	} else if (is_big(arg2)) {
	    if (bignum_header_is_neg(*big_val(arg2))) {
		/*
		 * N bsl NegativeBigNum is either 0 or -1, depending on
		 * the sign of N. Since we don't believe this case
		 * is common, do the calculation with the minimum
		 * amount of code.
		 */
		arg2 = make_small(MIN_SMALL);
		goto do_bsl;
	    } else if (is_small(arg1) || is_big(arg1)) {
		/*
		 * N bsl PositiveBigNum is too large to represent,
                 * unless N is 0.
		 */
                if (arg1 == make_small(0)) {
                    BIF_RET(arg1);
                }
		BIF_ERROR(p, SYSTEM_LIMIT);
	    }
	}
    }
    BIF_ERROR(p, BADARITH);
}

Eterm erts_bsl(Process* p, Eterm arg1, Eterm arg2) {
    return erts_shift(p, arg1, arg2, 0);
}

Eterm erts_bsr(Process* p, Eterm arg1, Eterm arg2) {
    return erts_shift(p, arg1, arg2, 1);
}

BIF_RETTYPE bsl_2(BIF_ALIST_2)
{
    BIF_RET(erts_bsl(BIF_P, BIF_ARG_1, BIF_ARG_2));
}

BIF_RETTYPE bsr_2(BIF_ALIST_2)
{
    BIF_RET(erts_bsr(BIF_P, BIF_ARG_1, BIF_ARG_2));
}

BIF_RETTYPE bnot_1(BIF_ALIST_1)
{
    Eterm ret;

    if (is_small(BIF_ARG_1)) {
	ret = make_small(~signed_val(BIF_ARG_1));
    } else if (is_big(BIF_ARG_1)) {
	Uint need = BIG_NEED_SIZE(big_size(BIF_ARG_1)+1);
	Eterm* bigp = HeapFragOnlyAlloc(BIF_P, need);

	ret = big_bnot(BIF_ARG_1, bigp);
	maybe_shrink(BIF_P, bigp, ret, need);
        bump_reds_linear(BIF_P, need);
	if (is_nil(ret)) {
	    BIF_ERROR(BIF_P, SYSTEM_LIMIT);
	}
    } else {
	BIF_ERROR(BIF_P, BADARITH);
    }
    BIF_RET(ret);
} 

/*
 * Implementation and interfaces for the rest of the runtime system.
 * The functions that follow are only used in match specs and when
 * arithmetic functions are applied.
 */

Eterm
erts_mixed_plus(Process* p, Eterm arg1, Eterm arg2)
{
    DECLARE_TMP(tmp_big1,0,p);
    DECLARE_TMP(tmp_big2,1,p);
    Eterm res;
    Eterm hdr;
    FloatDef f1, f2;
    dsize_t sz1, sz2, sz;
    int need_heap;
    Eterm* hp;
    Sint ires;

    ERTS_FP_CHECK_INIT(p);
    switch (arg1 & _TAG_PRIMARY_MASK) {
    case TAG_PRIMARY_IMMED1:
	switch ((arg1 & _TAG_IMMED1_MASK) >> _TAG_PRIMARY_SIZE) {
	case (_TAG_IMMED1_SMALL >> _TAG_PRIMARY_SIZE):
	    switch (arg2 & _TAG_PRIMARY_MASK) {
	    case TAG_PRIMARY_IMMED1:
		switch ((arg2 & _TAG_IMMED1_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_IMMED1_SMALL >> _TAG_PRIMARY_SIZE):
		    ires = signed_val(arg1) + signed_val(arg2);
		    if (IS_SSMALL(ires)) {
			return make_small(ires);
		    } else {
			hp = HeapFragOnlyAlloc(p, 2);
			res = small_to_big(ires, hp);
			return res;
		    }
		default:
		badarith:
		    p->freason = BADARITH;
		    return THE_NON_VALUE;
		}
	    case TAG_PRIMARY_BOXED:
		hdr = *boxed_val(arg2);
		switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
		case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE):
		    if (arg1 == SMALL_ZERO) {
			return arg2;
		    }
		    arg1 = small_to_big(signed_val(arg1), tmp_big1);
		    goto do_big;
		case (_TAG_HEADER_FLOAT >> _TAG_PRIMARY_SIZE):
		    f1.fd = signed_val(arg1);
		    GET_DOUBLE(arg2, f2);
		    goto do_float;
		default:
		    goto badarith;
		}
	    }
	default:
	    goto badarith;
	}
    case TAG_PRIMARY_BOXED:
	hdr = *boxed_val(arg1);
	switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
	case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
	case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE):
	    switch (arg2 & _TAG_PRIMARY_MASK) {
	    case TAG_PRIMARY_IMMED1:
		switch ((arg2 & _TAG_IMMED1_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_IMMED1_SMALL >> _TAG_PRIMARY_SIZE):
		    if (arg2 == SMALL_ZERO) {
			return arg1;
		    }
		    arg2 = small_to_big(signed_val(arg2), tmp_big2);
		    goto do_big;
		default:
		    goto badarith;
		}
	    case TAG_PRIMARY_BOXED:
		hdr = *boxed_val(arg2);
		switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
		case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE):
		do_big:
		    sz1 = big_size(arg1);
		    sz2 = big_size(arg2);
		    sz = MAX(sz1, sz2)+1;
		    need_heap = BIG_NEED_SIZE(sz);
		    hp = HeapFragOnlyAlloc(p, need_heap);
		    res = big_plus(arg1, arg2, hp);
		    maybe_shrink(p, hp, res, need_heap);
                    bump_reds_linear(p, need_heap);
		    if (is_nil(res)) {
			p->freason = SYSTEM_LIMIT;
			return THE_NON_VALUE;
		    }
		    return res;
		case (_TAG_HEADER_FLOAT >> _TAG_PRIMARY_SIZE):
		    if (big_to_double(arg1, &f1.fd) < 0) {
			goto badarith;
		    }
		    GET_DOUBLE(arg2, f2);
		    goto do_float;
		default:
		    goto badarith;
		}
            default:
                goto badarith;
        }
	case (_TAG_HEADER_FLOAT >> _TAG_PRIMARY_SIZE):
	    switch (arg2 & _TAG_PRIMARY_MASK) {
	    case TAG_PRIMARY_IMMED1:
		switch ((arg2 & _TAG_IMMED1_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_IMMED1_SMALL >> _TAG_PRIMARY_SIZE):
		    GET_DOUBLE(arg1, f1);
		    f2.fd = signed_val(arg2);
		    goto do_float;
		default:
		    goto badarith;
		}
	    case TAG_PRIMARY_BOXED:
		hdr = *boxed_val(arg2);
		switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
		case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE):
		    GET_DOUBLE(arg1, f1);
		    if (big_to_double(arg2, &f2.fd) < 0) {
			goto badarith;
		    }
		    goto do_float;
		case (_TAG_HEADER_FLOAT >> _TAG_PRIMARY_SIZE):
		    GET_DOUBLE(arg1, f1);
		    GET_DOUBLE(arg2, f2);

		do_float:
		    f1.fd = f1.fd + f2.fd;
		    ERTS_FP_ERROR(p, f1.fd, goto badarith);
		    hp = HeapFragOnlyAlloc(p, FLOAT_SIZE_OBJECT);
		    res = make_float(hp);
		    PUT_DOUBLE(f1, hp);
		    return res;
		default:
		    goto badarith;
		}
	    default:
		goto badarith;
	    }
	}
    default:
	goto badarith;
    }
}

/*
 * While "-value" is generally the same as "0 - value",
 * that's not true for floats due to positive and negative
 * zeros, so we implement unary minus as its own operation.
 */
Eterm
erts_unary_minus(Process* p, Eterm arg)
{
    Eterm hdr, res;
    FloatDef f;
    dsize_t sz;
    int need_heap;
    Eterm* hp;
    Sint ires;

    ERTS_FP_CHECK_INIT(p);
    switch (arg & _TAG_PRIMARY_MASK) {
    case TAG_PRIMARY_IMMED1:
        switch ((arg & _TAG_IMMED1_MASK) >> _TAG_PRIMARY_SIZE) {
        case (_TAG_IMMED1_SMALL >> _TAG_PRIMARY_SIZE):
            ires = -signed_val(arg);
            if (IS_SSMALL(ires)) {
                return make_small(ires);
            } else {
                hp = HeapFragOnlyAlloc(p, 2);
                res = small_to_big(ires, hp);
                return res;
            }
        default:
        badarith:
            p->freason = BADARITH;
            return THE_NON_VALUE;
        }
    case TAG_PRIMARY_BOXED:
        hdr = *boxed_val(arg);
        switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
        case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
        case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE): {
            DECLARE_TMP(zero_buf,0,p);
            Eterm zero = make_big(zero_buf);
            zero_buf[0] = make_pos_bignum_header(1);
            zero_buf[1] = 0;
            sz = big_size(arg);
            need_heap = BIG_NEED_SIZE(sz);
            hp = HeapFragOnlyAlloc(p, need_heap);
            res = big_minus(zero, arg, hp);
            maybe_shrink(p, hp, res, need_heap);
            ASSERT(is_not_nil(res));
            bump_reds_linear(p, need_heap);
            return res;
        }
        case (_TAG_HEADER_FLOAT >> _TAG_PRIMARY_SIZE):
            GET_DOUBLE(arg, f);
            f.fd = -f.fd;
            ERTS_FP_ERROR(p, f.fd, goto badarith);
            hp = HeapFragOnlyAlloc(p, FLOAT_SIZE_OBJECT);
            res = make_float(hp);
            PUT_DOUBLE(f, hp);
            return res;
        default:
            goto badarith;
        }
    default:
        goto badarith;
    }
}


Eterm
erts_mixed_minus(Process* p, Eterm arg1, Eterm arg2)
{
    DECLARE_TMP(tmp_big1,0,p);
    DECLARE_TMP(tmp_big2,1,p);
    Eterm hdr;
    Eterm res;
    FloatDef f1, f2;
    dsize_t sz1, sz2, sz;
    int need_heap;
    Eterm* hp;
    Sint ires;

    ERTS_FP_CHECK_INIT(p);
    switch (arg1 & _TAG_PRIMARY_MASK) {
    case TAG_PRIMARY_IMMED1:
	switch ((arg1 & _TAG_IMMED1_MASK) >> _TAG_PRIMARY_SIZE) {
	case (_TAG_IMMED1_SMALL >> _TAG_PRIMARY_SIZE):
	    switch (arg2 & _TAG_PRIMARY_MASK) {
	    case TAG_PRIMARY_IMMED1:
		switch ((arg2 & _TAG_IMMED1_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_IMMED1_SMALL >> _TAG_PRIMARY_SIZE):
		    ires = signed_val(arg1) - signed_val(arg2);
		    if (IS_SSMALL(ires)) {
			return make_small(ires);
		    } else {
			hp = HeapFragOnlyAlloc(p, 2);
			res = small_to_big(ires, hp);
			return res;
		    }
		default:
		badarith:
		    p->freason = BADARITH;
		    return THE_NON_VALUE;
		}
	    case TAG_PRIMARY_BOXED:
		hdr = *boxed_val(arg2);
		switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
		case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE):
		    arg1 = small_to_big(signed_val(arg1), tmp_big1);
		    goto do_big;
		case (_TAG_HEADER_FLOAT >> _TAG_PRIMARY_SIZE):
		    f1.fd = signed_val(arg1);
		    GET_DOUBLE(arg2, f2);
		    goto do_float;
		default:
		    goto badarith;
		}
	    }
	default:
	    goto badarith;
	}
    case TAG_PRIMARY_BOXED:
	hdr = *boxed_val(arg1);
	switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
	case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
	case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE):
	    switch (arg2 & _TAG_PRIMARY_MASK) {
	    case TAG_PRIMARY_IMMED1:
		switch ((arg2 & _TAG_IMMED1_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_IMMED1_SMALL >> _TAG_PRIMARY_SIZE):
		    if (arg2 == SMALL_ZERO) {
			return arg1;
		    }
		    arg2 = small_to_big(signed_val(arg2), tmp_big2);

		do_big:
		    sz1 = big_size(arg1);
		    sz2 = big_size(arg2);
		    sz = MAX(sz1, sz2)+1;
		    need_heap = BIG_NEED_SIZE(sz);
		    hp = HeapFragOnlyAlloc(p, need_heap);
		    res = big_minus(arg1, arg2, hp);
                    maybe_shrink(p, hp, res, need_heap);
                    bump_reds_linear(p, sz);
		    if (is_nil(res)) {
			p->freason = SYSTEM_LIMIT;
			return THE_NON_VALUE;
		    }
		    return res;
		default:
		    goto badarith;
		}
	    case TAG_PRIMARY_BOXED:
		hdr = *boxed_val(arg2);
		switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
		case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE):
		    goto do_big;
		case (_TAG_HEADER_FLOAT >> _TAG_PRIMARY_SIZE):
		    if (big_to_double(arg1, &f1.fd) < 0) {
			goto badarith;
		    }
		    GET_DOUBLE(arg2, f2);
		    goto do_float;
		default:
		    goto badarith;
		}
            default:
                    goto badarith;
	    }
	case (_TAG_HEADER_FLOAT >> _TAG_PRIMARY_SIZE):
	    switch (arg2 & _TAG_PRIMARY_MASK) {
	    case TAG_PRIMARY_IMMED1:
		switch ((arg2 & _TAG_IMMED1_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_IMMED1_SMALL >> _TAG_PRIMARY_SIZE):
		    GET_DOUBLE(arg1, f1);
		    f2.fd = signed_val(arg2);
		    goto do_float;
		default:
		    goto badarith;
		}
	    case TAG_PRIMARY_BOXED:
		hdr = *boxed_val(arg2);
		switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
		case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE):
		    GET_DOUBLE(arg1, f1);
		    if (big_to_double(arg2, &f2.fd) < 0) {
			goto badarith;
		    }
		    goto do_float;
		case (_TAG_HEADER_FLOAT >> _TAG_PRIMARY_SIZE):
		    GET_DOUBLE(arg1, f1);
		    GET_DOUBLE(arg2, f2);

		do_float:
		    f1.fd = f1.fd - f2.fd;
		    ERTS_FP_ERROR(p, f1.fd, goto badarith);
		    hp = HeapFragOnlyAlloc(p, FLOAT_SIZE_OBJECT);
		    res = make_float(hp);
		    PUT_DOUBLE(f1, hp);
		    return res;
		default:
		    goto badarith;
		}
	    default:
		goto badarith;
	    }
	}
    default:
	goto badarith;
    }
}

Eterm
erts_mixed_times(Process* p, Eterm arg1, Eterm arg2)
{
    DECLARE_TMP(tmp_big1,0,p);
    DECLARE_TMP(tmp_big2,1,p);
    Eterm hdr;
    Eterm res;
    FloatDef f1, f2;
    dsize_t sz1, sz2, sz;
    int need_heap;
    Eterm* hp;

    ERTS_FP_CHECK_INIT(p);
    switch (arg1 & _TAG_PRIMARY_MASK) {
    case TAG_PRIMARY_IMMED1:
	switch ((arg1 & _TAG_IMMED1_MASK) >> _TAG_PRIMARY_SIZE) {
	case (_TAG_IMMED1_SMALL >> _TAG_PRIMARY_SIZE):
	    switch (arg2 & _TAG_PRIMARY_MASK) {
	    case TAG_PRIMARY_IMMED1:
		switch ((arg2 & _TAG_IMMED1_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_IMMED1_SMALL >> _TAG_PRIMARY_SIZE):
		    if ((arg1 == SMALL_ZERO) || (arg2 == SMALL_ZERO)) {
			return(SMALL_ZERO);
		    } else if (arg1 == SMALL_ONE) {
			return(arg2);
		    } else if (arg2 == SMALL_ONE) {
			return(arg1);
		    } else {
                        DeclareUseTmpHeapProc(big_res,3,p);

			/*
			 * The following code is optimized for the case that
			 * result is small (which should be the most common case
			 * in practice).
			 */
			res = small_times(signed_val(arg1), signed_val(arg2), big_res);
                        if (is_not_small(res)) {
			    /*
			     * The result is a big number.
			     * Allocate a heap fragment and copy the result.
			     * Be careful to allocate exactly what we need
			     * to not leave any holes.
			     */
			    Uint arity;
			    
			    ASSERT(is_big(res));
			    hdr = big_res[0];
			    arity = bignum_header_arity(hdr);
			    ASSERT(arity == 1 || arity == 2);
			    hp = HeapFragOnlyAlloc(p, arity+1);
			    res = make_big(hp);
			    *hp++ = hdr;
			    *hp++ = big_res[1];
			    if (arity > 1) {
				*hp = big_res[2];
			    }
			}
                        UnUseTmpHeapProc(big_res,p);
                        return res;
		    }
		default:
		badarith:
		    p->freason = BADARITH;
		    return THE_NON_VALUE;
		}
	    case TAG_PRIMARY_BOXED:
		hdr = *boxed_val(arg2);
		switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
		case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE):
		    if (arg1 == SMALL_ZERO)
			return(SMALL_ZERO);
		    if (arg1 == SMALL_ONE)
			return(arg2);
		    arg1 = small_to_big(signed_val(arg1), tmp_big1);
		    sz = 2 + big_size(arg2);
		    goto do_big;
		case (_TAG_HEADER_FLOAT >> _TAG_PRIMARY_SIZE):
		    f1.fd = signed_val(arg1);
		    GET_DOUBLE(arg2, f2);
		    goto do_float;
		default:
		    goto badarith;
		}
            default:
	        goto badarith;
        }
        default:
	    goto badarith;
    }
    case TAG_PRIMARY_BOXED:
	hdr = *boxed_val(arg1);
	switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
	case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
	case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE):
	    switch (arg2 & _TAG_PRIMARY_MASK) {
	    case TAG_PRIMARY_IMMED1:
		switch ((arg2 & _TAG_IMMED1_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_IMMED1_SMALL >> _TAG_PRIMARY_SIZE):
		    if (arg2 == SMALL_ZERO)
			return(SMALL_ZERO);
		    if (arg2 == SMALL_ONE)
			return(arg1);
		    arg2 = small_to_big(signed_val(arg2), tmp_big2);
		    sz = 2 + big_size(arg1);
		    goto do_big;
		default:
		    goto badarith;
		}
	    case TAG_PRIMARY_BOXED:
		hdr = *boxed_val(arg2);
		switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
		case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE):
		    sz1 = big_size(arg1);
		    sz2 = big_size(arg2);
		    sz = sz1 + sz2;

		do_big:
		    need_heap = BIG_NEED_SIZE(sz);
#ifdef DEBUG
                    need_heap++;
#endif
                    hp = HeapFragOnlyAlloc(p, need_heap);

#ifdef DEBUG
                    hp[need_heap-1] = ERTS_HOLE_MARKER;
#endif
		    res = big_times(arg1, arg2, hp);
                    ASSERT(hp[need_heap-1] == ERTS_HOLE_MARKER);

		    /*
		     * Note that the result must be big in this case, since
		     * at least one operand was big to begin with, and
		     * the absolute value of the other is > 1.
		     */

                    maybe_shrink(p, hp, res, need_heap);

                    /* Conservative estimate of effort, assuming
                     * schoolbook multiplication. */
                    bump_reds_quadratic(p, big_size(arg1), big_size(arg2));
		    if (is_nil(res)) {
                        p->freason = SYSTEM_LIMIT;
                        return THE_NON_VALUE;
                    }
                    return res;
		case (_TAG_HEADER_FLOAT >> _TAG_PRIMARY_SIZE):
		    if (big_to_double(arg1, &f1.fd) < 0) {
			goto badarith;
		    }
		    GET_DOUBLE(arg2, f2);
		    goto do_float;
		default:
		    goto badarith;
		}
            default:
                goto badarith;
	}
	case (_TAG_HEADER_FLOAT >> _TAG_PRIMARY_SIZE):
	    switch (arg2 & _TAG_PRIMARY_MASK) {
	    case TAG_PRIMARY_IMMED1:
		switch ((arg2 & _TAG_IMMED1_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_IMMED1_SMALL >> _TAG_PRIMARY_SIZE):
		    GET_DOUBLE(arg1, f1);
		    f2.fd = signed_val(arg2);
		    goto do_float;
		default:
		    goto badarith;
		}
	    case TAG_PRIMARY_BOXED:
		hdr = *boxed_val(arg2);
		switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
		case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE):
		    GET_DOUBLE(arg1, f1);
		    if (big_to_double(arg2, &f2.fd) < 0) {
			goto badarith;
		    }
		    goto do_float;
		case (_TAG_HEADER_FLOAT >> _TAG_PRIMARY_SIZE):
		    GET_DOUBLE(arg1, f1);
		    GET_DOUBLE(arg2, f2);

		do_float:
		    f1.fd = f1.fd * f2.fd;
		    ERTS_FP_ERROR(p, f1.fd, goto badarith);
		    hp = HeapFragOnlyAlloc(p, FLOAT_SIZE_OBJECT);
		    res = make_float(hp);
		    PUT_DOUBLE(f1, hp);
		    return res;
		default:
		    goto badarith;
		}
	    default:
		goto badarith;
	    }
	}
    default:
	goto badarith;
    }
}

Eterm
erts_mul_add(Process* p, Eterm arg1, Eterm arg2, Eterm arg3, Eterm* pp)
{
    DECLARE_TMP(tmp_big1,0,p);
    DECLARE_TMP(tmp_big2,1,p);
    DECLARE_TMP(tmp_big3,2,p);
    Eterm hdr;
    Eterm res;
    Eterm big_arg1, big_arg2, big_arg3;
    dsize_t sz1, sz2, sz3, sz;
    int need_heap;
    Eterm* hp;
    Eterm product;

    big_arg1 = arg1;
    big_arg2 = arg2;
    big_arg3 = arg3;
    switch (big_arg1 & _TAG_PRIMARY_MASK) {
    case TAG_PRIMARY_IMMED1:
        if (is_not_small(big_arg1)) {
            break;
        }
        big_arg1 = small_to_big(signed_val(big_arg1), tmp_big1);
        ERTS_FALLTHROUGH();
    case TAG_PRIMARY_BOXED:
        hdr = *boxed_val(big_arg1);
        switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
        case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
        case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE):
            switch (big_arg2 & _TAG_PRIMARY_MASK) {
            case TAG_PRIMARY_IMMED1:
                if (is_not_small(big_arg2)) {
                    break;
                }
                big_arg2 = small_to_big(signed_val(big_arg2), tmp_big2);
                ERTS_FALLTHROUGH();
            case TAG_PRIMARY_BOXED:
                hdr = *boxed_val(big_arg2);
                switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
                case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
                case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE):
                    switch (big_arg3 & _TAG_PRIMARY_MASK) {
                    case TAG_PRIMARY_IMMED1:
                        if (is_not_small(big_arg3)) {
                            break;
                        }
                        big_arg3 = small_to_big(signed_val(big_arg3), tmp_big3);
                        ERTS_FALLTHROUGH();
                    case TAG_PRIMARY_BOXED:
                        hdr = *boxed_val(big_arg3);
                        switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
                        case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
                        case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE):
                            sz1 = big_size(big_arg1);
                            sz2 = big_size(big_arg2);
                            sz3 = big_size(big_arg3);
                            sz = sz1 + sz2;
                            sz = MAX(sz, sz3) + 1;
                            need_heap = BIG_NEED_SIZE(sz);
#ifdef DEBUG
                            need_heap++;
#endif
                            hp = HeapFragOnlyAlloc(p, need_heap);

#ifdef DEBUG
                            hp[need_heap-1] = ERTS_HOLE_MARKER;
#endif
                            res = big_mul_add(big_arg1, big_arg2, big_arg3, hp);
                            ASSERT(hp[need_heap-1] == ERTS_HOLE_MARKER);
                            maybe_shrink(p, hp, res, need_heap);

                            /* Conservative estimate of effort,
                             * assuming schoolbook multiplication. */
                            bump_reds_quadratic(p, sz1, sz2);
                            if (is_nil(res)) {
                                p->freason = SYSTEM_LIMIT;
                                return THE_NON_VALUE;
                            }
                            return res;
                        }
                    }
                }
            }
        }
    }

    /* At least one of the arguments is a float or invalid. */
    product = erts_mixed_times(p, arg1, arg2);
    *pp = product;
    if (is_non_value(product)) {
        return product;
    } else {
        return erts_mixed_plus(p, product, arg3);
    }
}

Eterm
erts_mixed_div(Process* p, Eterm arg1, Eterm arg2)
{
    FloatDef f1, f2;
    Eterm* hp;
    Eterm hdr;

    ERTS_FP_CHECK_INIT(p);
    switch (arg1 & _TAG_PRIMARY_MASK) {
    case TAG_PRIMARY_IMMED1:
	switch ((arg1 & _TAG_IMMED1_MASK) >> _TAG_PRIMARY_SIZE) {
	case (_TAG_IMMED1_SMALL >> _TAG_PRIMARY_SIZE):
	    switch (arg2 & _TAG_PRIMARY_MASK) {
	    case TAG_PRIMARY_IMMED1:
		switch ((arg2 & _TAG_IMMED1_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_IMMED1_SMALL >> _TAG_PRIMARY_SIZE):
		    f1.fd = signed_val(arg1);
		    f2.fd = signed_val(arg2);
		    goto do_float;
		default:
		badarith:
		    p->freason = BADARITH;
		    return THE_NON_VALUE;
		}
	    case TAG_PRIMARY_BOXED:
		hdr = *boxed_val(arg2);
		switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
		case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE):
		    f1.fd = signed_val(arg1);
		    if (big_to_double(arg2, &f2.fd) < 0) {
			goto badarith;
		    }
		    goto do_float;
		case (_TAG_HEADER_FLOAT >> _TAG_PRIMARY_SIZE):
		    f1.fd = signed_val(arg1);
		    GET_DOUBLE(arg2, f2);
		    goto do_float;
		default:
		    goto badarith;
		}
	    }
	default:
	    goto badarith;
	}
    case TAG_PRIMARY_BOXED:
	hdr = *boxed_val(arg1);
	switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
	case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
	case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE):
	    switch (arg2 & _TAG_PRIMARY_MASK) {
	    case TAG_PRIMARY_IMMED1:
		switch ((arg2 & _TAG_IMMED1_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_IMMED1_SMALL >> _TAG_PRIMARY_SIZE):
		    if (big_to_double(arg1, &f1.fd) < 0) {
			goto badarith;
		    }
		    f2.fd = signed_val(arg2);
		    goto do_float;
		default:
		    goto badarith;
		}
	    case TAG_PRIMARY_BOXED:
		hdr = *boxed_val(arg2);
		switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
		case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE):
		    if (big_to_double(arg1, &f1.fd) < 0 ||
			big_to_double(arg2, &f2.fd) < 0) {
			goto badarith;
		    }
		    goto do_float;
		case (_TAG_HEADER_FLOAT >> _TAG_PRIMARY_SIZE):
		    if (big_to_double(arg1, &f1.fd) < 0) {
			goto badarith;
		    }
		    GET_DOUBLE(arg2, f2);
		    goto do_float;
		default:
		    goto badarith;
		}
            default:
                goto badarith;
	}
	case (_TAG_HEADER_FLOAT >> _TAG_PRIMARY_SIZE):
	    switch (arg2 & _TAG_PRIMARY_MASK) {
	    case TAG_PRIMARY_IMMED1:
		switch ((arg2 & _TAG_IMMED1_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_IMMED1_SMALL >> _TAG_PRIMARY_SIZE):
		    GET_DOUBLE(arg1, f1);
		    f2.fd = signed_val(arg2);
		    goto do_float;
		default:
		    goto badarith;
		}
	    case TAG_PRIMARY_BOXED:
		hdr = *boxed_val(arg2);
		switch ((hdr & _TAG_HEADER_MASK) >> _TAG_PRIMARY_SIZE) {
		case (_TAG_HEADER_POS_BIG >> _TAG_PRIMARY_SIZE):
		case (_TAG_HEADER_NEG_BIG >> _TAG_PRIMARY_SIZE):
		    GET_DOUBLE(arg1, f1);
		    if (big_to_double(arg2, &f2.fd) < 0) {
			goto badarith;
		    }
		    goto do_float;
		case (_TAG_HEADER_FLOAT >> _TAG_PRIMARY_SIZE):
		    GET_DOUBLE(arg1, f1);
		    GET_DOUBLE(arg2, f2);

		do_float:
		    f1.fd = f1.fd / f2.fd;
		    ERTS_FP_ERROR(p, f1.fd, goto badarith);
		    hp = HeapFragOnlyAlloc(p, FLOAT_SIZE_OBJECT);
		    PUT_DOUBLE(f1, hp);
		    return make_float(hp);
		default:
		    goto badarith;
		}
	    default:
		goto badarith;
	    }
	}
    default:
	goto badarith;
    }
}

static void div_rem_shrink(Process *p,
                           Eterm *left_hp, Eterm left,
                           Eterm *right_hp, Eterm right)
{
    Uint left_size, right_size;

    ASSERT(left_hp < right_hp);
    ASSERT(!(p->heap <= left_hp && left_hp < p->htop));
    ASSERT(!(p->heap <= right_hp && right_hp < p->htop));

    left_size = size_object(left);
    right_size = size_object(right);

    if (right_size == 0) {
        /* The right term's an immediate, so we can shrink the fragment down to
         * the left term. */
        erts_heap_frag_shrink(p, &left_hp[left_size]);
    } else {
        /* The right term's a bignum, so we can't shave more than a few words
         * off the right regardless of how small the left term is. We also need
         * to fill the surplus words in the left with a dummy bignum to prevent
         * holes. */
        erts_heap_frag_shrink(p, &right_hp[right_size]);

        if (&left_hp[left_size] < right_hp) {
            Uint unused = right_hp - &left_hp[left_size] - 1;
            left_hp[left_size] = make_pos_bignum_header(unused);
        }
    }
}

int erts_int_div_rem(Process* p, Eterm arg1, Eterm arg2, Eterm *q, Eterm *r)
{
    Eterm quotient, remainder;
    Eterm lhs, rhs;
    int cmp;
    DECLARE_TMP(tmp_big1,0,p);
    DECLARE_TMP(tmp_big2,1,p);

    lhs = arg1;
    rhs = arg2;

    switch (NUMBER_CODE(lhs, rhs)) {
    case SMALL_SMALL:
        /* This case occurs if the most negative fixnum is divided by -1. */
        ASSERT(rhs == make_small(-1));
        lhs = small_to_big(signed_val(lhs), tmp_big1);

        ERTS_FALLTHROUGH();
    case BIG_SMALL:
        rhs = small_to_big(signed_val(rhs), tmp_big2);
        break;
    case SMALL_BIG:
        if (lhs != make_small(MIN_SMALL)) {
            *q = SMALL_ZERO;
            *r = lhs;
            return 1;
        }

        lhs = small_to_big(signed_val(lhs), tmp_big1);
        break;
    case BIG_BIG:
        break;
    default:
        p->freason = BADARITH;
        return 0;
    }

    cmp = big_ucomp(lhs, rhs);

    if (cmp < 0) {
        quotient = SMALL_ZERO;
        remainder = arg1;
    } else if (cmp == 0) {
        quotient = (big_sign(lhs) == big_sign(rhs)) ?
                    SMALL_ONE : SMALL_MINUS_ONE;
        remainder = SMALL_ZERO;
    } else {
        unsigned lhs_size, rhs_size;
        Uint q_need, r_need;
        Eterm *q_hp, *r_hp;

        lhs_size = big_size(lhs);
        rhs_size = big_size(rhs);

        q_need = BIG_NEED_SIZE(lhs_size - rhs_size + 1);
        r_need = BIG_NEED_SIZE(lhs_size);

        q_hp = HeapFragOnlyAlloc(p, q_need + r_need);
        r_hp = q_hp + q_need;

        /* Conservative estimate of effort, assuming shoolbook long
         * division. */
        ASSERT(lhs_size >= rhs_size);
        bump_reds_quadratic(p, lhs_size - rhs_size + 1, rhs_size);

        if (!big_div_rem(lhs, rhs, q_hp, &quotient, r_hp, &remainder)) {
            erts_heap_frag_shrink(p, q_hp);
            p->freason = SYSTEM_LIMIT;
            return 0;
        }

        ASSERT(q_need + r_need >= size_object(quotient) + size_object(remainder));
        div_rem_shrink(p, q_hp, quotient, r_hp, remainder);
    }

    *q = quotient;
    *r = remainder;

    return 1;
}

Eterm erts_band(Process* p, Eterm arg1, Eterm arg2)
{
    DECLARE_TMP(tmp_big1,0,p);
    DECLARE_TMP(tmp_big2,1,p);
    Eterm* hp;
    int need;

    switch (NUMBER_CODE(arg1, arg2)) {
    case SMALL_BIG:
	arg1 = small_to_big(signed_val(arg1), tmp_big1);
	break;
    case BIG_SMALL:
	arg2 = small_to_big(signed_val(arg2), tmp_big2);
	break;
    case BIG_BIG:
	break;
    default:
	p->freason = BADARITH;
	return THE_NON_VALUE;
    }
    need = BIG_NEED_SIZE(MAX(big_size(arg1), big_size(arg2)) + 1);
    hp = HeapFragOnlyAlloc(p, need);
    arg1 = big_band(arg1, arg2, hp);
    ASSERT(is_not_nil(arg1));
    maybe_shrink(p, hp, arg1, need);
    bump_reds_linear(p, need);
    return arg1;
}

Eterm erts_bor(Process* p, Eterm arg1, Eterm arg2)
{
    DECLARE_TMP(tmp_big1,0,p);
    DECLARE_TMP(tmp_big2,1,p);
    Eterm* hp;
    int need;

    switch (NUMBER_CODE(arg1, arg2)) {
    case SMALL_BIG:
	arg1 = small_to_big(signed_val(arg1), tmp_big1);
	break;
    case BIG_SMALL:
	arg2 = small_to_big(signed_val(arg2), tmp_big2);
	break;
    case BIG_BIG:
	break;
    default:
	p->freason = BADARITH;
	return THE_NON_VALUE;
    }
    need = BIG_NEED_SIZE(MAX(big_size(arg1), big_size(arg2)) + 1);
    hp = HeapFragOnlyAlloc(p, need);
    arg1 = big_bor(arg1, arg2, hp);
    ASSERT(is_not_nil(arg1));
    maybe_shrink(p, hp, arg1, need);
    bump_reds_linear(p, need);
    return arg1;
}

Eterm erts_bxor(Process* p, Eterm arg1, Eterm arg2)
{
    DECLARE_TMP(tmp_big1,0,p);
    DECLARE_TMP(tmp_big2,1,p);
    Eterm* hp;
    int need;

    switch (NUMBER_CODE(arg1, arg2)) {
    case SMALL_BIG:
	arg1 = small_to_big(signed_val(arg1), tmp_big1);
	break;
    case BIG_SMALL:
	arg2 = small_to_big(signed_val(arg2), tmp_big2);
	break;
    case BIG_BIG:
	break;
    default:
	p->freason = BADARITH;
	return THE_NON_VALUE;
    }
    need = BIG_NEED_SIZE(MAX(big_size(arg1), big_size(arg2)) + 1);
    hp = HeapFragOnlyAlloc(p, need);
    arg1 = big_bxor(arg1, arg2, hp);
    maybe_shrink(p, hp, arg1, need);
    bump_reds_linear(p, need);
    if (is_nil(arg1)) {
        p->freason = SYSTEM_LIMIT;
        return THE_NON_VALUE;
    }
    return arg1;
}

Eterm erts_bnot(Process* p, Eterm arg)
{
    Eterm ret;

    if (is_big(arg)) {
	Uint need = BIG_NEED_SIZE(big_size(arg)+1);
	Eterm* bigp = HeapFragOnlyAlloc(p, need);

	ret = big_bnot(arg, bigp);
	maybe_shrink(p, bigp, ret, need);
        bump_reds_linear(p, need);
	if (is_nil(ret)) {
	    p->freason = SYSTEM_LIMIT;
	    return THE_NON_VALUE;
	}
    } else {
	p->freason = BADARITH;
	return THE_NON_VALUE;
    }
    return ret;
} 

/* Needed to remove compiler optimization */
double erts_get_positive_zero_float(void) {
    return 0.0f;
}

/* Bit operations exposed as BIFs: erlang:integer_trailing_zeroes/1, erlang:integer_set_bits/1,
 * erlang:integer_unsigned_width/1, erlang:integer_signed_width/1.
 *
 * For 64-bit inputs (small/immediate integers): deterministic 64-bit semantics.
 * For bignums: operate on the arbitrary-precision bit representation.
 */

BIF_RETTYPE integer_trailing_zeroes_1(BIF_ALIST_1)
{
    Eterm result = erts_ctz(BIF_ARG_1);
    if (!is_value(result)) {
        BIF_ERROR(BIF_P, BADARG);
    }
    BIF_RET(result);
}

BIF_RETTYPE integer_set_bits_1(BIF_ALIST_1)
{
    Eterm result = erts_popcount(BIF_ARG_1);
    if (!is_value(result)) {
        BIF_ERROR(BIF_P, BADARG);
    }
    BIF_RET(result);
}

BIF_RETTYPE integer_unsigned_width_1(BIF_ALIST_1)
{
    Eterm result = erts_unsigned_width(BIF_ARG_1);
    if (!is_value(result)) {
        BIF_ERROR(BIF_P, BADARG);
    }
    BIF_RET(result);
}

BIF_RETTYPE integer_signed_width_1(BIF_ALIST_1)
{
    Eterm result = erts_signed_width(BIF_ARG_1);
    if (!is_value(result)) {
        BIF_ERROR(BIF_P, BADARG);
    }
    BIF_RET(result);
}

/* Helper: count trailing zeros in a big digit (limb) */
static inline unsigned count_trailing_zeros_digit(ErtsDigit d)
{
#if ERTS_AT_LEAST_GCC_VSN__(3, 4, 0) || __has_builtin(__builtin_ctzll)
# if ERTS_SIZEOF_ETERM == SIZEOF_INT
    return __builtin_ctz((unsigned int)d);
# elif ERTS_SIZEOF_ETERM == SIZEOF_LONG
    return __builtin_ctzl((unsigned long)d);
# elif ERTS_SIZEOF_ETERM == SIZEOF_LONG_LONG
    return __builtin_ctzll((unsigned long long)d);
# else
#   error "No builtin_ctz variant found"
# endif
#else
    unsigned res = 0;
    while ((d & 1) == 0) { res++; d >>= 1; }
    return res;
#endif
}

/* ctz/1: count trailing zeros in integer (small integers and bignums) */
Eterm
erts_ctz(Eterm arg)
{
    Uint64 v64;
    unsigned res;

    /* Fast path: smalls. */
    if (is_small(arg)) {
        v64 = (Uint64) signed_val(arg);
        if (v64 == 0) {
            return THE_NON_VALUE;
        }
#if ERTS_AT_LEAST_GCC_VSN__(3, 4, 0) || __has_builtin(__builtin_ctzll)
        res = __builtin_ctzll(v64);
        return make_small((Sint)res);
#else
        res = 0;
        while ((v64 & 1ULL) == 0ULL) { res++; v64 >>= 1; }
        return make_small((Sint)res);
#endif
    }

    /* Slow path: handle bignum */
    if (is_big(arg)) {
        Eterm* big_ptr = big_val(arg);
        dsize_t size = big_size(arg);
        ErtsDigit* digits = BIG_V(big_ptr);
        dsize_t i;
        Sint res = 0;

        /* Scan through digits from least significant to most significant. */
        for (i = 0; i < size; i++) {
            if (digits[i] != 0) {
                /* Found first non-zero digit, count its trailing zeros */
                res = i * D_EXP + count_trailing_zeros_digit(digits[i]);
                return make_small(res);
            }
        }
        ERTS_INTERNAL_ERROR("bignum with all-zero digits");
    }

    return THE_NON_VALUE;
}

/* Helper: count set bits (popcount) in a big digit (limb) */
static inline unsigned popcount_digit_local(ErtsDigit d)
{
#if ERTS_AT_LEAST_GCC_VSN__(3, 4, 0) || __has_builtin(__builtin_popcountll)
# if (ERTS_SIZEOF_ETERM == SIZEOF_INT)
    return __builtin_popcount((unsigned int)d);
# elif (ERTS_SIZEOF_ETERM == SIZEOF_LONG)
    return __builtin_popcountl((unsigned long)d);
# elif (ERTS_SIZEOF_ETERM == SIZEOF_LONG_LONG)
    return __builtin_popcountll((unsigned long long)d);
# else
#   error "No builtin_popcount variant found"
# endif
#else
    unsigned cnt = 0;
    while (d) {
        cnt++;
        d = d & (d - 1);
    }
    return cnt;
#endif
}

/* popcount/1: count set bits in integer (small integers and bignums) */
Eterm
erts_popcount(Eterm arg)
{
    Uint64 v64;

    /* Fast path: try 64-bit decode first (common case for small integers) */
    if (term_to_Uint64(arg, &v64)) {
#if ERTS_AT_LEAST_GCC_VSN__(3, 4, 0) || __has_builtin(__builtin_popcountll)
        unsigned res = __builtin_popcountll(v64);
        return make_small((Sint)res);
#else
        unsigned cnt = 0;
        while (v64) {
            cnt++;
            v64 = v64 & (v64 - 1);
        }
        return make_small((Sint)cnt);
#endif
    }

    /* Slow path: handle bignum */
    if (is_big(arg) && !big_sign(arg)) {
        Eterm* big_ptr = big_val(arg);
        dsize_t size = big_size(arg);
        ErtsDigit* digits = BIG_V(big_ptr);
        Sint total = 0;
        dsize_t i;

        for (i = 0; i < size; i++) {
            total += popcount_digit_local(digits[i]);
        }

        return make_small(total);
    }

    return THE_NON_VALUE;
}

/* Helper: count setleading zeros in a big digit (limb) */
static inline unsigned clz_digit_local(ErtsDigit d)
{
#if ERTS_AT_LEAST_GCC_VSN__(3, 4, 0) || __has_builtin(__builtin_clzll)
# if (ERTS_SIZEOF_ETERM == SIZEOF_INT)
    return __builtin_clz((unsigned int)d);
# elif (ERTS_SIZEOF_ETERM == SIZEOF_LONG)
    return __builtin_clzl((unsigned long)d);
# elif (ERTS_SIZEOF_ETERM == SIZEOF_LONG_LONG)
    return __builtin_clzll((unsigned long long)d);
# else
#   error "No builtin_clz variant found"
# endif
#else
    unsigned res = 0;
    while ((d & ((ErtsDigit)1 << (D_EXP-1))) == 0) { res++; d <<= 1; }
    return res;
#endif
}

Eterm
erts_unsigned_width(Eterm arg)
{
    Uint64 v64;

    if (arg == SMALL_ZERO) {
        return make_small(0);
    }

    /* Fast path: try 64-bit decode first (common case for small integers) */
    if (term_to_Uint64(arg, &v64)) {
#if ERTS_AT_LEAST_GCC_VSN__(3, 4, 0) || __has_builtin(__builtin_clzll)
        unsigned res = __builtin_clzll(v64);
        return make_small(64-(Sint)res);
#else
        unsigned cnt = 0;
        while (v64) { cnt += 1; v64 >>= 1; }
        return make_small((Sint)cnt);
#endif
    }

    /* Slow path: handle bignum */
    if (is_big(arg) && !big_sign(arg)) {
        Eterm* big_ptr = big_val(arg);
        dsize_t size = big_size(arg);
        ErtsDigit* digits = BIG_V(big_ptr);

        return make_small(size * D_EXP - clz_digit_local(digits[size-1]));
    }

    return THE_NON_VALUE;
}

Eterm
erts_signed_width(Eterm arg)
{
    Uint64 v64;
    unsigned res;

    if (arg == SMALL_ZERO) {
        return make_small(1);
    }

    /* Fast path: try 64-bit decode first (common case for small integers) */
    if (is_small(arg)) {
        Uint is_pow2;
        Sint64 val = signed_val(arg);
        v64 = (Uint64) (val < 0 ? -(Sint64)val : (Sint64)val);
        is_pow2 = (v64 & (v64 - 1)) == 0;
#if ERTS_AT_LEAST_GCC_VSN__(3, 4, 0) || __has_builtin(__builtin_clzll)
        res = 64 - __builtin_clzll(v64);
#else
        res = 0;
        while (v64) {
            res += 1;
            v64 >>= 1;
        }
#endif
        if (val > 0) {
            return make_small(res + 1);
        } else {
            return make_small(res + (is_pow2 ? 0 : 1));
        }
    }

    /* Slow path: handle bignum */
    if (is_big(arg)) {
        Eterm* big_ptr = big_val(arg);
        dsize_t size = big_size(arg);
        ErtsDigit* digits = BIG_V(big_ptr);

        res = size * D_EXP - clz_digit_local(digits[size-1]);

        if (!big_sign(arg)) {
            return make_small(res + 1);
        } else {
            Sint total = 0;
            dsize_t i;
            for (i = 0; i < size; i++) {
                total += popcount_digit_local(digits[i]);
            }

            return make_small(res + (total == 1 ? 0 : 1));
        }
    }

    return THE_NON_VALUE;
}
