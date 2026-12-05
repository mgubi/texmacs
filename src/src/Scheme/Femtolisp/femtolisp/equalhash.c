#include <stdlib.h>
#include <stdio.h>
#include <string.h>
#include <assert.h>
#include <limits.h>
#include <setjmp.h>

#include "llt.h"
#include "flisp.h"
#include "equalhash.h"

#include "htable.inc"

#define _equal_lispvalue_(x,y) equal_lispvalue((value_t)(x),(value_t)(y))

HTIMPL(equalhash, hash_lispvalue, _equal_lispvalue_)

// TeXmacs: the eq tables (hashq-ref...): conses, vectors, closures and tables
// are keys by identity, hashed by their address (which the collector changes:
// see table.c); the other values (numbers, characters and strings, which are
// boxed in femtolisp, symbols...) are compared with equal?, which is cheap on
// them. Deep keys were hashed and compared whole by the equal tables: a memo
// of the HTML export keyed by the nodes of a deep tree took hours (#921).
extern cvtable_t table_vtable;

static int eqid_key(value_t v)
{
    return iscons(v) || isvector(v) || isclosure(v) ||
        (iscvalue(v) && cv_class((cvalue_t*)ptr(v))->vtable == &table_vtable);
}

static uptrint_t eqid_hash(value_t v)
{
    return eqid_key(v) ? inthash((uptrint_t)v) : hash_lispvalue(v);
}

static int eqid_equal(value_t a, value_t b)
{
    if (a == b) return 1;
    if (eqid_key(a) || eqid_key(b)) return 0;
    return equal_lispvalue(a, b);
}

#define _eqid_hash_(x) eqid_hash((value_t)(x))
#define _eqid_equal_(x,y) eqid_equal((value_t)(x),(value_t)(y))

HTIMPL(eqidhash, _eqid_hash_, _eqid_equal_)
