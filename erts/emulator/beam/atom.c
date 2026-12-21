/*
 * %CopyrightBegin%
 *
 * SPDX-License-Identifier: Apache-2.0
 *
 * Copyright Ericsson AB 1996-2025. All Rights Reserved.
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

#ifdef HAVE_CONFIG_H
#  include "config.h"
#endif

#include "sys.h"
#include "erl_sys_driver.h"
#include "erl_vm.h"
#include "global.h"
#include "hash.h"
#include "atom.h"
#include "erl_global_literals.h"


/*
 * The number of atoms that the hash table has room for at start, unless
 * +zatis asks for more. A started system has about 10,000 atoms.
 */
#define ATOM_SIZE  12288

ErtsAtomTable erts_atom_table;	/* Mapping index -> atom */

static erts_rwmtx_t atom_table_lock;

#define atom_read_lock()	erts_rwmtx_rlock(&atom_table_lock)
#define atom_read_unlock()	erts_rwmtx_runlock(&atom_table_lock)
#define atom_write_lock()	erts_rwmtx_rwlock(&atom_table_lock)
#define atom_write_unlock()	erts_rwmtx_rwunlock(&atom_table_lock)

#if 0
#define ERTS_ATOM_PUT_OPS_STAT
#endif
#ifdef ERTS_ATOM_PUT_OPS_STAT
static erts_atomic_t atom_put_ops;
#endif

static Uint atom_space;		/* Amount of atom text space used */

static void atom_hash_info(fmtfn_t to, void *to_arg);

/*
 * Print info about atom tables
 */
void atom_info(fmtfn_t to, void *to_arg)
{
    int lock = !ERTS_IS_CRASH_DUMPING;
    if (lock)
	atom_read_lock();
    atom_hash_info(to, to_arg);
    erts_print(to, to_arg, "=index_table:atom_tab\n");
    erts_print(to, to_arg, "size: %d\n", erts_atom_table.size);
    erts_print(to, to_arg, "limit: %d\n", erts_atom_table.limit);
    erts_print(to, to_arg, "entries: %d\n", erts_atom_table.entries);
#ifdef ERTS_ATOM_PUT_OPS_STAT
    erts_print(to, to_arg, "atom_put_ops: %ld\n",
	       erts_atomic_read_nob(&atom_put_ops));
#endif

    if (lock)
	atom_read_unlock();
}




/*
 * Calculate atom hash value (using the hash algorithm
 * hashpjw from the Dragon Book).
 */

static HashValue
atom_hash(Atom* obj)
{
    byte* p = obj->u.name;
    int len = obj->len;
    HashValue h = 0, g;
    byte v;

    while(len--) {
	v = *p++;
	/* latin1 clutch for r16 */
	if (len && (v & 0xFE) == 0xC2 && (*p & 0xC0) == 0x80) {
	    v = (v << 6) | (*p & 0x3F);
	    p++; len--;
	}
	/* normal hashpjw follows for v */
	h = (h << 4) + v;
	if ((g = h & 0xf0000000)) {
	    h ^= (g >> 24);
	    h ^= g;
	}
    }
    return h;
}

const byte *erts_atom_get_name(const Atom *atom)
{
    byte *name;
    Uint size;
    Uint offset;
    ERTS_GET_BITSTRING(atom->u.bin, name, offset, size);
    ASSERT(offset == 0 && (size % 8) == 0);
    (void) size;
    (void) offset;
    return name;
}

static int 
atom_cmp(Atom* tmpl, Atom* obj)
{
    if (tmpl->len == obj->len &&
	sys_memcmp(tmpl->u.name, erts_atom_get_name(obj), tmpl->len) == 0)
	return 0;
    return 1;
}

/*
 * The hash table that maps a name to its atom.
 *
 * The atom table owns this table so that existing atoms can be looked up
 * without taking the atom table lock. Otherwise every lookup takes the
 * read side of the rwlock, and each new atom (write side) stalls lookups
 * on all schedulers while it drains and holds the lock.
 *
 * The table uses open addressing. A slot holds a pointer to an Atom, or
 * NULL. Atoms are never removed, so:
 *
 * - An Atom is immutable once a pointer to it has been stored in a slot.
 * - A slot is written once, from NULL to an Atom.
 * - A table never moves or shrinks. When it is full enough, the writer
 *   builds a table of twice the size, holding every atom, and then
 *   publishes it in atom_hash_tab. The old table stays as it was and is
 *   never freed, since a reader may still be probing it.
 *
 * Writers hold the write lock, so there is one writer at a time. The
 * only stores that a reader can race with are the store of a slot and
 * the store of atom_hash_tab. Both are made with a write barrier, after
 * everything they make reachable has been initialised, and both are read
 * with erts_atomic_read_ddrb(). A reader loads atom_hash_tab once and
 * takes the size and the slots from that one table.
 *
 * A lookup that finds the atom is correct, since the atom is immutable.
 * A lookup that reaches an empty slot is as good as one made under the
 * lock: an atom is stored in the first empty slot of its probe sequence,
 * the slots before it are never emptied, and every later table holds
 * it. A reader that starts after an insertion has completed therefore
 * finds the atom, and a reader that overlaps the insertion may see
 * either outcome, as it may when it competes for the lock.
 */
typedef struct atom_hash_table {
    struct atom_hash_table *retired; /* The table this one replaced */
    UWord size;                 /* Number of slots; a power of two */
    int shift;                  /* Word size in bits - log2(size) */
    erts_atomic_t slot[1];      /* Atom*, or NULL */
} AtomHashTable;

/*
 * Readers load atom_hash_tab on every lookup. Keep it apart from the data
 * that writers modify.
 */
static union {
    erts_atomic_t current;      /* AtomHashTable* */
    char align__[ERTS_ALC_CACHE_LINE_ALIGN_SIZE(sizeof(erts_atomic_t))];
} atom_hash_tab erts_align_attribute(ERTS_CACHE_LINE_SIZE);

static Uint atom_hash_retired_bytes;

static Atom *atom_alloc(Atom *tmpl);

static ERTS_INLINE Uint
atom_hash_table_bytes(UWord size)
{
    return offsetof(AtomHashTable, slot) + size * sizeof(erts_atomic_t);
}

static ERTS_INLINE UWord
atom_hash_first_slot(const AtomHashTable *h, HashValue hval)
{
    /* Fibonacci hashing, as in hash_get_slot(). */
    hval ^= hval >> h->shift;
#ifdef ARCH_64
    return (UWORD_CONSTANT(11400714819323198485) * hval) >> h->shift;
#else
    return (UWORD_CONSTANT(2654435769) * hval) >> h->shift;
#endif
}

/*
 * The probe sequence adds 1, 2, 3, ... to the slot number, which visits
 * every slot of a table whose size is a power of two. Unlike linear
 * probing, it keeps names with the same hash value from lengthening the
 * probe sequences of their neighbours.
 */
#define ATOM_HASH_NEXT_SLOT(H, Slot, Step) \
    (((Slot) + ++(Step)) & ((H)->size - 1))

/* The table is grown when more than 3/4 of its slots are in use. */
static ERTS_INLINE int
atom_hash_is_full_size(UWord size, UWord entries)
{
    return entries > size - size / 4;
}

static ERTS_INLINE int
atom_hash_is_full(const AtomHashTable *h, UWord entries)
{
    return atom_hash_is_full_size(h->size, entries);
}

static AtomHashTable *
atom_hash_table_alloc(UWord size)
{
    AtomHashTable *h;
    UWord i;
    int log2 = 0;

    while ((UWORD_CONSTANT(1) << log2) < size) {
        log2++;
    }
    ASSERT(log2 > 0 && size == (UWORD_CONSTANT(1) << log2));

    h = erts_alloc(ERTS_ALC_T_ATOM_TABLE, atom_hash_table_bytes(size));
    h->retired = NULL;
    h->size = size;
    h->shift = 8 * sizeof(UWord) - log2;
    for (i = 0; i < size; i++) {
        erts_atomic_init_nob(&h->slot[i], (erts_aint_t) NULL);
    }
    return h;
}

/*
 * Look up an atom. Returns its index, or -1 if there is no such atom.
 * Called without the lock; see above.
 */
static ERTS_INLINE int
atom_hash_get(Atom *tmpl, HashValue hval)
{
    AtomHashTable *h;
    UWord slot;
    UWord step = 0;

    h = (AtomHashTable *) erts_atomic_read_ddrb(&atom_hash_tab.current);
    slot = atom_hash_first_slot(h, hval);
    for (;;) {
        Atom *a = (Atom *) erts_atomic_read_ddrb(&h->slot[slot]);

        if (a == NULL) {
            return -1;
        }
        if (a->slot.bucket.hvalue == hval && atom_cmp(tmpl, a) == 0) {
            /*
             * The caller may use the index in erts_is_atom_index_ok(),
             * which reads erts_atom_table.entries. That load does not
             * depend on the loads made here, so order it after them.
             */
            ERTS_THR_READ_MEMORY_BARRIER;
            return a->slot.index;
        }
        slot = ATOM_HASH_NEXT_SLOT(h, slot, step);
    }
}

/* Store an atom in a table that no reader can see yet. */
static void
atom_hash_fill(AtomHashTable *h, Atom *a)
{
    UWord slot = atom_hash_first_slot(h, a->slot.bucket.hvalue);
    UWord step = 0;

    while (erts_atomic_read_nob(&h->slot[slot]) != (erts_aint_t) NULL) {
        slot = ATOM_HASH_NEXT_SLOT(h, slot, step);
    }
    erts_atomic_set_nob(&h->slot[slot], (erts_aint_t) a);
}

/*
 * Replace the table with one of twice the size. Every atom, including
 * one that has not been stored in the old table yet, is found through
 * erts_atom_table. The old table is kept, linked from the new one, so
 * that it stays reachable and is counted by atom_table_sz(). The tables
 * double, so the retired ones take less memory than the current one.
 */
static void
atom_hash_grow(AtomHashTable *old)
{
    AtomHashTable *h = atom_hash_table_alloc(2 * old->size);
    int ix;

    for (ix = 0; ix < erts_atom_table.entries; ix++) {
        atom_hash_fill(h, atom_tab(ix));
    }
    h->retired = old;
    atom_hash_retired_bytes += atom_hash_table_bytes(old->size);
    erts_atomic_set_wb(&atom_hash_tab.current, (erts_aint_t) h);
}

/*
 * Find an atom or create it. Returns its index. Called with the write
 * lock held, or during init.
 */
static int
atom_put(Atom *tmpl, HashValue hval)
{
    AtomHashTable *h;
    UWord slot;
    UWord step = 0;
    Atom *a;
    int ix;

    h = (AtomHashTable *) erts_atomic_read_nob(&atom_hash_tab.current);
    slot = atom_hash_first_slot(h, hval);
    while ((a = (Atom *) erts_atomic_read_nob(&h->slot[slot])) != NULL) {
        if (a->slot.bucket.hvalue == hval && atom_cmp(tmpl, a) == 0) {
            return a->slot.index;
        }
        slot = ATOM_HASH_NEXT_SLOT(h, slot, step);
    }

    ix = erts_atom_table.entries;
    if (ix >= erts_atom_table.size) {
        if (ix >= erts_atom_table.limit) {
            /* A core dump is unnecessary */
            erts_exit(ERTS_DUMP_EXIT, "no more index entries in %s (max=%d)\n",
                      "atom_tab", erts_atom_table.limit);
        }
        erts_atom_table.seg_table[ix >> INDEX_PAGE_SHIFT] =
            erts_alloc(ERTS_ALC_T_ATOM_TABLE, INDEX_PAGE_SIZE * sizeof(Atom *));
        erts_atom_table.size += INDEX_PAGE_SIZE;
    }

    a = atom_alloc(tmpl);
    a->slot.bucket.next = NULL;
    a->slot.bucket.hvalue = hval;
    a->slot.index = ix;
    erts_atom_table.seg_table[ix >> INDEX_PAGE_SHIFT][ix & INDEX_PAGE_MASK] = a;

    /*
     * atom_tab(ix) must be readable before any thread can see that
     * index ix is in use, through erts_is_atom_index_ok() or a lookup.
     */
    ERTS_THR_WRITE_MEMORY_BARRIER;
    erts_atom_table.entries = ix + 1;

    if (atom_hash_is_full(h, (UWord) ix + 1)) {
        atom_hash_grow(h);
    }
    else {
        erts_atomic_set_wb(&h->slot[slot], (erts_aint_t) a);
    }
    return ix;
}

static void
atom_hash_info(fmtfn_t to, void *to_arg)
{
    AtomHashTable *h;
    UWord depth = 0;
    int ix;

    h = (AtomHashTable *) erts_atomic_read_nob(&atom_hash_tab.current);

    /* The longest probe sequence, counted as hash_get_info() counts the
     * longest chain. */
    for (ix = 0; ix < erts_atom_table.entries; ix++) {
        Atom *a = atom_tab(ix);
        UWord slot = atom_hash_first_slot(h, a->slot.bucket.hvalue);
        UWord step = 0;

        while ((Atom *) erts_atomic_read_nob(&h->slot[slot]) != a) {
            slot = ATOM_HASH_NEXT_SLOT(h, slot, step);
        }
        if (step + 1 > depth) {
            depth = step + 1;
        }
    }
    erts_print(to, to_arg, "=hash_table:atom_tab\n");
    erts_print(to, to_arg, "size: %bpu\n", h->size);
    erts_print(to, to_arg, "used: %d\n", erts_atom_table.entries);
    erts_print(to, to_arg, "objs: %d\n", erts_atom_table.entries);
    erts_print(to, to_arg, "depth: %bpu\n", depth);
}

static Atom*
atom_alloc(Atom* tmpl)
{
    Atom *obj = (Atom*) erts_alloc(ERTS_ALC_T_ATOM, sizeof(Atom));

    {
        Eterm *hp;
        Uint heap_size = 0;
        ErtsHeapFactory factory;
        ErlOffHeap oh;
        struct erl_off_heap_header **literal_ohp;
        
        if (tmpl->len <= ERL_ONHEAP_BINARY_LIMIT) {
            heap_size = heap_bits_size(NBITS(tmpl->len));
        } else {
            heap_size = ERL_REFC_BITS_SIZE;
        }

        hp = erts_global_literal_allocate(heap_size, &literal_ohp);
        ERTS_INIT_OFF_HEAP(&oh);
        oh.first = *literal_ohp;
        
        erts_factory_static_init(&factory, hp, heap_size, &oh);
        *literal_ohp = oh.first;
        obj->u.bin = erts_hfact_new_binary_from_data(&factory, 
                                                    0, 
                                                    tmpl->len, 
                                                    tmpl->u.name);
        erts_global_literal_register(&obj->u.bin);
    }
    
    obj->len = tmpl->len;
    obj->latin1_chars = tmpl->latin1_chars;
    obj->slot.index = -1;
    atom_space += tmpl->len;
    

    /*
     * Precompute ordinal value of first 3 bytes + 7 bits.
     * This is used by erl_utils.h:erts_cmp_atoms().
     * We cannot use the full 32 bits of the first 4 bytes,
     * since we use the sign of the difference between two
     * ordinal values to represent their relative order.
     */
    {
	unsigned char c[4];
	int i;
	int j;

	j = (tmpl->len < 4) ? tmpl->len : 4;
	for(i = 0; i < j; ++i)
	    c[i] = tmpl->u.name[i];
	for(; i < 4; ++i)
	    c[i] = '\0';
	obj->ord0 = (c[0] << 23) + (c[1] << 15) + (c[2] << 7) + (c[3] >> 1);
    }
    return obj;
}

static void latin1_to_utf8(byte* conv_buf, Uint buf_sz,
                           const byte** srcp, Uint* lenp)
{
    byte* dst;
    const byte* src = *srcp;
    Uint i, len = *lenp;

    ASSERT(len <= MAX_ATOM_CHARACTERS);
    ASSERT(buf_sz >= MAX_ATOM_SZ_FROM_LATIN1);

    for (i=0 ; i < len; ++i) {
	if (src[i] & 0x80) {
	    goto need_convertion;
	}
    }
    return;

need_convertion:
    sys_memcpy(conv_buf, src, i);
    dst = conv_buf + i;
    for ( ; i < len; ++i) {
	unsigned char chr = src[i];
	if (!(chr & 0x80)) {
	    *dst++ = chr;
	}
	else {
	    *dst++ = 0xC0 | (chr >> 6);
	    *dst++ = 0x80 | (chr & 0x3F);
	}
    }
    *srcp = conv_buf;	
    *lenp = dst - conv_buf;
}

/*
 * erts_atom_put_index() may fail. Returns negative indexes for errors.
 */
int
erts_atom_put_index(const byte *name, Sint len, ErtsAtomEncoding enc, int trunc)
{
    byte utf8_copy[MAX_ATOM_SZ_FROM_LATIN1];
    const byte *text = name;
    Uint tlen;
    Sint no_latin1_chars;
    Atom a;
    HashValue hval;
    int aix;

    ERTS_UNDEF(no_latin1_chars, -1);

#ifdef ERTS_ATOM_PUT_OPS_STAT
    erts_atomic_inc_nob(&atom_put_ops);
#endif

    if (len < 0) {
        if (trunc) {
            len = 0;
        } else {
            return ATOM_MAX_CHARS_ERROR;
        }
    }

    tlen = len;

    switch (enc) {
    case ERTS_ATOM_ENC_7BIT_ASCII:
	if (tlen > MAX_ATOM_CHARACTERS) {
	    if (trunc)
		tlen = MAX_ATOM_CHARACTERS;
	    else
		return ATOM_MAX_CHARS_ERROR;
	}
#ifdef DEBUG
	for (aix = 0; aix < len; aix++) {
	    ASSERT((name[aix] & 0x80) == 0);
	}
#endif
	no_latin1_chars = tlen;
	break;
    case ERTS_ATOM_ENC_LATIN1:
	if (tlen > MAX_ATOM_CHARACTERS) {
	    if (trunc)
		tlen = MAX_ATOM_CHARACTERS;
	    else
		return ATOM_MAX_CHARS_ERROR;
	}
	no_latin1_chars = tlen;
	latin1_to_utf8(utf8_copy, sizeof(utf8_copy), &text, &tlen);
	break;
    case ERTS_ATOM_ENC_UTF8:
	/* First sanity check; need to verify later */
	if (tlen > MAX_ATOM_SZ_LIMIT && !trunc)
	    return ATOM_MAX_CHARS_ERROR;
        if (tlen > ERTS_SINT16_MAX)
            return ATOM_MAX_CHARS_ERROR;
	break;
    }

    a.len = tlen;
    a.u.name = (byte *) text;
    hval = atom_hash(&a);
    aix = atom_hash_get(&a, hval);
    if (aix >= 0) {
	/* Already in table no need to verify it */
	return aix;
    }

    if (enc == ERTS_ATOM_ENC_UTF8) {
	/* Need to verify encoding and length */
	const byte *err_pos;
	Uint no_chars;
	switch (erts_analyze_utf8_x((byte *) text,
				    (Uint) tlen,
				    &err_pos,
				    &no_chars, NULL,
				    &no_latin1_chars,
				    MAX_ATOM_CHARACTERS)) {
	case ERTS_UTF8_OK:
	    ASSERT(no_chars <= MAX_ATOM_CHARACTERS);
	    break;
	case ERTS_UTF8_OK_MAX_CHARS:
	    /* Truncated... */
	    if (!trunc)
		return ATOM_MAX_CHARS_ERROR;
	    ASSERT(no_chars == MAX_ATOM_CHARACTERS);
	    tlen = err_pos - text;
	    break;
	default:
	    /* Bad utf8... */
	    return ATOM_BAD_ENCODING_ERROR;
	}
    }

    ASSERT(tlen <= MAX_ATOM_SZ_LIMIT);
    ASSERT(-1 <= no_latin1_chars && no_latin1_chars <= MAX_ATOM_CHARACTERS);

    a.len = tlen;
    a.latin1_chars = (Sint16) no_latin1_chars;
    a.u.name = (byte *) text;
    if (enc == ERTS_ATOM_ENC_UTF8) {
        /* The name may have been truncated above. */
        hval = atom_hash(&a);
    }
    /* atom_put() looks again, since another thread may have created the
     * atom after the lookup above. */
    atom_write_lock();
    aix = atom_put(&a, hval);
    atom_write_unlock();
    return aix;
}

/*
 * erts_atom_put() may fail. If it fails THE_NON_VALUE is returned!
 */
Eterm
erts_atom_put(const byte *name, Sint len, ErtsAtomEncoding enc, int trunc)
{
    Sint aix = erts_atom_put_index(name, len, enc, trunc);
    if (aix >= 0)
	return make_atom(aix);
    else
	return THE_NON_VALUE;
}

Eterm
am_atom_put(const char* name, Sint len)
{
    /* Assumes 7-bit ascii; use erts_atom_put() for other encodings... */
    return erts_atom_put((byte *) name, len, ERTS_ATOM_ENC_7BIT_ASCII, 1);
}

int atom_table_size(void)
{
    int ret;
    int lock = !ERTS_IS_CRASH_DUMPING;
    if (lock)
	atom_read_lock();
    ret = erts_atom_table.entries;
    if (lock)
	atom_read_unlock();
    return ret;
}

Uint atom_table_sz(void)
{
    Uint ret;
    AtomHashTable *h;
    int lock = !ERTS_IS_CRASH_DUMPING;
    if (lock)
	atom_read_lock();
    h = (AtomHashTable *) erts_atomic_read_nob(&atom_hash_tab.current);
    ret = sizeof(ErtsAtomTable)
        + (Uint) erts_atom_table.size * sizeof(Atom *)
        + atom_hash_table_bytes(h->size)
        + atom_hash_retired_bytes;
    if (lock)
	atom_read_unlock();
    return ret;
}

int
erts_atom_get(const char *name, Uint len, Eterm* ap, ErtsAtomEncoding enc)
{
    byte utf8_copy[MAX_ATOM_SZ_FROM_LATIN1];
    Atom a;
    int i;
    int res;

    switch (enc) {
    case ERTS_ATOM_ENC_LATIN1:
        if (len > MAX_ATOM_CHARACTERS) {
            return 0;
        }

        latin1_to_utf8(utf8_copy, sizeof(utf8_copy), (const byte**)&name, &len);

        a.u.name = (byte*)name;
        a.len = (Sint16)len;
        break;
    case ERTS_ATOM_ENC_7BIT_ASCII:
        if (len > MAX_ATOM_CHARACTERS) {
            return 0;
        }

        for (i = 0; i < len; i++) {
            if (name[i] & 0x80) {
                return 0;
            }
        }

        a.len = (Sint16)len;
        a.u.name = (byte*)name;
        break;
    case ERTS_ATOM_ENC_UTF8:
        if (len > MAX_ATOM_SZ_LIMIT) {
            return 0;
        }

        /* We don't need to check whether the encoding is legal as all atom
         * names are stored as UTF-8 and we know a lookup with a badly encoded
         * name will fail. */

        a.len = (Sint16)len;
        a.u.name = (byte*)name;
        break;
    default:
        ERTS_INTERNAL_ERROR("invalid atom encoding");
    }

    i = atom_hash_get(&a, atom_hash(&a));
    res = i < 0 ? 0 : (*ap = make_atom(i), 1);

    return res;
}

void
erts_atom_get_text_space_sizes(Uint *reserved, Uint *used)
{
    int lock = !ERTS_IS_CRASH_DUMPING;
    if (lock)
	atom_read_lock();
    if (reserved)
	*reserved = atom_space;
    if (used)
	*used = atom_space;
    if (lock)
	atom_read_unlock();
}

void
init_atom_table(void)
{
    int i;
    UWord size;
    UWord hash_size;
    Uint pages;
    Uint effective_limit;
    Atom a;
    erts_rwmtx_opt_t rwmtx_opt = ERTS_RWMTX_OPT_DEFAULT_INITER;

    rwmtx_opt.type = ERTS_RWMTX_TYPE_FREQUENT_READ;
    rwmtx_opt.lived = ERTS_RWMTX_LONG_LIVED;

#ifdef ERTS_ATOM_PUT_OPS_STAT
    erts_atomic_init_nob(&atom_put_ops, 0);
#endif

    erts_rwmtx_init_opt(&atom_table_lock, &rwmtx_opt, "atom_tab", NIL,
        ERTS_LOCK_FLAGS_PROPERTY_STATIC | ERTS_LOCK_FLAGS_CATEGORY_GENERIC);

    /* Round the limit up to a whole number of pages; it is only enforced
     * at a page boundary, so this is the effective limit reported to the
     * user. */
    pages = ((Uint) erts_atom_table_size + INDEX_PAGE_SIZE - 1)
        / INDEX_PAGE_SIZE;
    effective_limit = pages * INDEX_PAGE_SIZE;
    erts_atom_table.size = 0;
    erts_atom_table.limit = (effective_limit <= INT_MAX
                             ? (int) effective_limit
                             : erts_atom_table_size);
    erts_atom_table.entries = 0;
    erts_atom_table.seg_table = erts_alloc(ERTS_ALC_T_ATOM_TABLE,
                                           pages * sizeof(Atom **));

    /* Size the hash table for the expected number of atoms (+zatis), so
     * that it does not grow before the table holds that many. Growing
     * rebuilds the hash table with the write lock held. */
    size = ATOM_SIZE;
    if (erts_atom_table_initial_size > size) {
        size = erts_atom_table_initial_size < erts_atom_table_size
            ? erts_atom_table_initial_size
            : erts_atom_table_size;
    }
    hash_size = 2;
    while (atom_hash_is_full_size(hash_size, size)) {
        hash_size *= 2;
    }
    erts_atomic_init_nob(&atom_hash_tab.current,
                         (erts_aint_t) atom_hash_table_alloc(hash_size));

    /* Ordinary atoms. a is a template for creating an entry in the atom table */
    for (i = 0; erl_atom_names[i] != 0; i++) {
	int ix;
	a.len = sys_strlen(erl_atom_names[i]);
	a.latin1_chars = a.len;
	a.u.name = (byte*)erl_atom_names[i];


#ifdef DEBUG
	/* Verify 7-bit ascii */
	for (ix = 0; ix < a.len; ix++) {
	    ASSERT((a.u.name[ix] & 0x80) == 0);
	}
#endif
        ix = atom_put(&a, atom_hash(&a));
        ASSERT(ix == i);
        (void) ix;
        /* Assert that the entry in the atom table is not a template */
        ASSERT(erts_atom_get_name(atom_tab(ix)));
    }

}

void
dump_atoms(fmtfn_t to, void *to_arg)
{
    int i = erts_atom_table.entries;

    /*
     * Print out the atom table starting from the end.
     */
    while (--i >= 0) {
        if (atom_tab(i)) {
	    erts_print(to, to_arg, "%T\n", make_atom(i));
	}
    }
}

Uint
erts_get_atom_limit(void)
{
    return erts_atom_table.limit;
}
