#ifndef __HTABLE_H_
#define __HTABLE_H_

#define HT_N_INLINE 32

// TeXmacs: kind and epoch are used by the tables of femtolisp (table.c): an
// equal table, or an eq table (hashq-ref...) with the count of collections
// when its keys were hashed; they are before _space, which a table that
// outgrew it does not keep
typedef struct {
    size_t size;
    void **table;
    uint32_t kind;
    uint32_t epoch;
    void *_space[HT_N_INLINE];
} htable_t;

// define this to be an invalid key/value
#define HT_NOTFOUND ((void*)1)

// initialize and free
htable_t *htable_new(htable_t *h, size_t size);
void htable_free(htable_t *h);

// clear and (possibly) change size
void htable_reset(htable_t *h, size_t sz);

#endif
