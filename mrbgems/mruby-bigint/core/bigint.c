/**
** @file mruby/bigint.c - Multi-precision Integer
**
** See Copyright Notice in mruby.h
*/

#include <mruby.h>
#include <mruby/object.h>
#include <mruby/numeric.h>
#include <mruby/array.h>
#include <mruby/string.h>
#include <mruby/error.h>
#include <mruby/internal.h>
#include <mruby/data.h>
#include <string.h>
#include "bigint.h"

#define DIG_SIZE (MPZ_DIG_SIZE)
#define DIG_BASE (1ULL << DIG_SIZE)
#define DIG_MASK (DIG_BASE - 1)
#define HIGH(x) ((x) >> DIG_SIZE)
#define LOW(x)  ((x) & DIG_MASK)

#define iabs(x) (((x)>0)?(x):(-x))
#define imax(x,y) (((x)>(y))?(x):(y))
#define imin(x,y) (((x)<(y))?(x):(y))
#define dg(x,i) (((size_t)i < (x)->sz)?(x)->p[i]:0)

/* Maximum bits for bigint operations (128MB of limb data) */
#ifndef MRB_BIGINT_BIT_LIMIT
#define MRB_BIGINT_BIT_LIMIT (128 * 1024 * 1024 * (size_t)8)
#endif

/* Forward declarations */
static void mpz_mul_2exp(mpz_ctx_t *ctx, mpz_t *z, mpz_t *x, mrb_int e);
static void mpz_div_2exp(mpz_ctx_t *ctx, mpz_t *z, mpz_t *x, size_t e);
static void mpz_set_int(mpz_ctx_t *ctx, mpz_t *y, mrb_int v);
static void mpz_mul(mpz_ctx_t *ctx, mpz_t *ww, mpz_t *u, mpz_t *v);
static size_t mpz_trailing_zeros(mpz_t *x);
static size_t mpz_bits(const mpz_t *x);
static mrb_bool mpz_has_low_bit(const mpz_t *x, size_t e);

#if MRB_BIGINT_POOL_SIZE != 0
static size_t
pool_save(mpz_ctx_t *ctx)
{
  mpz_pool_t *pool = MPZ_POOL(ctx);
  return pool ? pool->used : 0;
}

static void
pool_restore(mpz_ctx_t *ctx, size_t state)
{
  mpz_pool_t *pool = MPZ_POOL(ctx);
  if (pool) {
    pool->used = state;
  }
}

/* Preserve an output mpz_t allocated from the pool at or after *state by
   compacting it down to *state before pool_restore() reclaims temporaries. */
static void
pool_keep(mpz_ctx_t *ctx, size_t *state, mpz_t *z)
{
  mpz_pool_t *pool = MPZ_POOL(ctx);
  if (pool && z && z->p) {
    mp_limb *base = pool->data + *state;
    uintptr_t ptr_addr = (uintptr_t)z->p;
    uintptr_t base_addr = (uintptr_t)base;
    uintptr_t end_addr = (uintptr_t)(pool->data + pool->used);
    if (ptr_addr >= base_addr && ptr_addr < end_addr) {
      if (z->sz == 0) {
        z->p = NULL;
      }
      else {
        if (z->p != base) {
          memmove(base, z->p, z->sz * sizeof(mp_limb));
        }
        z->p = base;
        *state += z->sz;
      }
    }
  }
}

static mp_limb*
pool_alloc(mpz_pool_t *pool, size_t limbs)
{
  if (!pool || limbs > MRB_BIGINT_POOL_SIZE - pool->used) {
    return NULL;  /* Force fallback to heap */
  }

  mp_limb *ptr = &pool->data[pool->used];
  pool->used += limbs;
  return ptr;
}
#else
#define pool_keep(ctx, state, z) ((void)(ctx), (void)(state), (void)(z))
#endif

#ifdef __has_builtin
#define MPZ_HAS_BUILTIN(x) __has_builtin(x)
#else
#define MPZ_HAS_BUILTIN(x) 0
#endif

/* Count trailing zero bits in a non-zero mp_limb */
static inline int
ctz_limb(mp_limb x)
{
  mrb_assert(x != 0);
#if defined(__GNUC__) || MPZ_HAS_BUILTIN(__builtin_ctz)
  if (sizeof(mp_limb) == sizeof(unsigned long long)) {
    return __builtin_ctzll(x);
  }
  else if (sizeof(mp_limb) == sizeof(unsigned long)) {
    return __builtin_ctzl(x);
  }
  else {
    return __builtin_ctz(x);
  }
#else
  int c = 0;
  while ((x & 1) == 0) {
    x >>= 1;
    c++;
  }
  return c;
#endif
}

/* Zero n limbs at p */
static inline void
mpn_zero(mp_limb *p, size_t n)
{
  memset(p, 0, n * sizeof(mp_limb));
}

static void
mpz_init(mpz_ctx_t *ctx, mpz_t *s)
{
  s->p = NULL;
  s->sn = 0;
  s->sz = 0;
}

/*
 * Heap temporaries
 *
 * An operation that allocates limbs on the heap and then allocates again
 * can be abandoned by a raise in between (NoMemoryError above all), and
 * nothing would free what it held.  So every heap buffer an operation
 * allocates for an mpz_t is listed, from the start, in a Data object: the
 * listing ends when the buffer is freed or handed to an RBigint, and the GC
 * frees whatever an abandoned operation left listed.
 *
 * An operation that ends normally has emptied its list, so the list stays
 * in mrb->bint_temps for the next one.  An operation that finds that list
 * not empty cannot tell a live caller's buffers from an abandoned
 * operation's, and starts a list of its own in its place; the old list is
 * then kept alive by the arena of the operation that holds it, if one does,
 * and otherwise goes to the GC with what it holds.  An operation whose limbs
 * all fit in the pool touches no list.
 */
struct bint_temps {
  size_t len;
  size_t capa;
  mp_limb **ptr;
};

static void
bint_temps_free(mrb_state *mrb, void *p)
{
  struct bint_temps *t = (struct bint_temps*)p;

  if (!t) return;
  for (size_t i = 0; i < t->len; i++) {
    mrb_free(mrb, t->ptr[i]);
  }
  mrb_free(mrb, t->ptr);
  mrb_free(mrb, t);
}

static const struct mrb_data_type bint_temps_type = {
  "bigint temporaries", bint_temps_free
};

/* The list of ctx with room for one more entry: made before the allocation
   it will record, so that its own allocations cannot strand a buffer */
static struct bint_temps*
temps_reserve(mpz_ctx_t *ctx)
{
  mrb_state *mrb = MPZ_MRB(ctx);
  struct bint_temps *t;

  if (!ctx->temps) {
    struct RData *d = mrb->bint_temps;
    if (d && ((struct bint_temps*)d->data)->len == 0) {
      mrb_gc_protect(mrb, mrb_obj_value(d));   /* this operation holds it */
    }
    else {
      d = mrb_data_object_alloc(mrb, NULL, NULL, &bint_temps_type);
      t = (struct bint_temps*)mrb_malloc(mrb, sizeof(struct bint_temps));
      t->len = t->capa = 0;
      t->ptr = NULL;
      d->data = t;
      mrb->bint_temps = d;
    }
    ctx->temps = d;
  }
  t = (struct bint_temps*)ctx->temps->data;
  if (t->len == t->capa) {
    size_t capa = t->capa ? t->capa * 2 : 8;
    t->ptr = (mp_limb**)mrb_realloc(mrb, t->ptr, capa * sizeof(mp_limb*));
    t->capa = capa;
  }
  return t;
}

/* the index of p in the list of ctx, or -1 when it is not listed (it
   belongs to an RBigint, or ctx has no list) */
static mrb_int
temps_index(mpz_ctx_t *ctx, mp_limb *p)
{
  if (!ctx->temps || !p) return -1;
  struct bint_temps *t = (struct bint_temps*)ctx->temps->data;
  for (size_t i = t->len; i > 0; i--) {   /* the latest are the likeliest */
    if (t->ptr[i-1] == p) return (mrb_int)(i-1);
  }
  return -1;
}

/* p resized to n limbs (allocated and listed when p is NULL), keeping its
   listing: a buffer that is not listed stays so */
static mp_limb*
temp_alloc(mpz_ctx_t *ctx, mp_limb *p, size_t n)
{
  mrb_state *mrb = MPZ_MRB(ctx);

  if (p) {
    mrb_int i = temps_index(ctx, p);
    p = (mp_limb*)mrb_realloc(mrb, p, n * sizeof(mp_limb));
    if (i >= 0) {
      ((struct bint_temps*)ctx->temps->data)->ptr[i] = p;
    }
    return p;
  }

  struct bint_temps *t = temps_reserve(ctx);
  p = (mp_limb*)mrb_malloc(mrb, n * sizeof(mp_limb));
  t->ptr[t->len++] = p;
  return p;
}

/* p taken off the list: freed, or now owned by an RBigint */
static void
temp_forget(mpz_ctx_t *ctx, mp_limb *p)
{
  mrb_int i = temps_index(ctx, p);

  if (i >= 0) {
    struct bint_temps *t = (struct bint_temps*)ctx->temps->data;
    t->ptr[i] = t->ptr[--t->len];
  }
}

static void
temp_free(mpz_ctx_t *ctx, mp_limb *p)
{
  temp_forget(ctx, p);
  mrb_free(MPZ_MRB(ctx), p);
}

/* Allocate n limbs: use the stack pool when the result fits in an embedded
   RBigint (so bint_set copies it without any heap allocation), else heap. */
static mp_limb*
bint_alloc_limbs(mpz_ctx_t *ctx, size_t n)
{
  if (n > SIZE_MAX / sizeof(mp_limb)) {
    mrb_state *mrb = MPZ_MRB(ctx);
    mrb_raise(mrb, E_RUNTIME_ERROR, "bigint size too large");
  }
#if MRB_BIGINT_POOL_SIZE > 0
  if (n > 0 && n <= RBIGINT_EMBED_SIZE_MAX && MPZ_HAS_POOL(ctx)) {
    mp_limb *p = pool_alloc(MPZ_POOL(ctx), n);
    if (p) return p;
  }
#endif
  return temp_alloc(ctx, NULL, n);
}

/* Shared with bigint_bytes.c; see bigint.h. */
mp_limb*
mrb_bint_limbs_new(mpz_ctx_t *ctx, size_t n)
{
  mp_limb *p = bint_alloc_limbs(ctx, n);
  mpn_zero(p, n);
  return p;
}

/* Allocate uninitialized buffer of n limbs (caller overwrites all n limbs) */
static void
mpz_alloc_heap_uninit(mpz_ctx_t *ctx, mpz_t *s, size_t n)
{
  s->p = bint_alloc_limbs(ctx, n);
  s->sz = n;
  s->sn = 0;
}

/* Heap-preferred allocation (pool-backed when <= RBIGINT_EMBED_SIZE_MAX) */
static void
mpz_init_heap(mpz_ctx_t *ctx, mpz_t *s, size_t hint)
{
  s->sn = 0;
  if (hint > 0) {
    s->p = bint_alloc_limbs(ctx, hint);
    mpn_zero(s->p, hint);
    s->sz = hint;
  }
  else {
    s->p = NULL;  /* Lazy allocation via mpz_realloc later */
    s->sz = 0;
  }
}

#if MRB_BIGINT_POOL_SIZE > 0
/* Pool-preferred allocation (future: mpz_init_temp) */
static void
mpz_init_temp(mpz_ctx_t *ctx, mpz_t *s, size_t hint)
{
  s->sn = 0;

  if (hint > 0 && MPZ_HAS_POOL(ctx)) {
    mp_limb *pool_ptr = pool_alloc(MPZ_POOL(ctx), hint);
    if (pool_ptr) {
      mpn_zero(pool_ptr, hint);
      s->p = pool_ptr;
      s->sz = hint;
      return;
    }
  }
  /* Fallback to heap allocation */
  mpz_init_heap(ctx, s, hint);
}
#else
#define mpz_init_temp(ctx, s, hint) mpz_init_heap(ctx, s, hint)
#endif

/* Check if mpz_t uses pool memory */
#if MRB_BIGINT_POOL_SIZE > 0
static int
is_pool_memory(mpz_t *z, mpz_pool_t *pool)
{
  if (!pool || !z->p) return 0;
  uintptr_t ptr_addr = (uintptr_t)z->p;
  uintptr_t pool_start = (uintptr_t)pool->data;
  uintptr_t pool_end = pool_start + sizeof(pool->data);
  return ptr_addr >= pool_start && ptr_addr < pool_end;
}
#endif

static void
mpz_realloc(mpz_ctx_t *ctx, mpz_t *x, size_t size)
{
  if (x->sz < size) {
    size_t old_sz = x->sz;

    if (!x->p) {
      x->p = bint_alloc_limbs(ctx, size);
    }
    else {
      /* Check for overflow in size calculation */
      if (size > SIZE_MAX / sizeof(mp_limb)) {
        mrb_state *mrb = MPZ_MRB(ctx);
        mrb_raise(mrb, E_RUNTIME_ERROR, "bigint size too large");
      }
#if MRB_BIGINT_POOL_SIZE > 0
      /* Pool memory cannot be reallocated - must use heap */
      if (MPZ_HAS_POOL(ctx) && is_pool_memory(x, MPZ_POOL(ctx))) {
        /* Allocate new heap memory and copy from pool */
        mp_limb *new_p = temp_alloc(ctx, NULL, size);
        memcpy(new_p, x->p, old_sz * sizeof(mp_limb));
        x->p = new_p;
      }
      else {
#endif
        /* Regular heap reallocation */
        x->p = temp_alloc(ctx, x->p, size);
#if MRB_BIGINT_POOL_SIZE > 0
      }
#endif
    }

    /* Zero-initialize new limbs */
    mpn_zero(x->p + old_sz, size - old_sz);
    x->sz = size;
  }
}

static void
mpz_set(mpz_ctx_t *ctx, mpz_t *y, mpz_t *x)
{
  size_t i, k = x->sz;

  mpz_realloc(ctx, y, k);
  for (i=0;i < k; i++)
    y->p[i] = x->p[i];

  y->sz = k;
  y->sn = x->sn;
}

static void
mpz_init_set(mpz_ctx_t *ctx, mpz_t *s, mpz_t *t)
{
  mpz_init(ctx, s);
  mpz_set(ctx, s, t);
}

static void
mpz_set_uint64(mpz_ctx_t *ctx, mpz_t *y, uint64_t u)
{
  size_t len = 0;

  for (uint64_t u0=u; u0; u0>>=DIG_SIZE,len++)
    ;
  y->sn = (u != 0);
  mpz_realloc(ctx, y, len);
  y->sz = len;
  for (size_t i=0; i<len; i++) {
    y->p[i] = (mp_limb)LOW(u);
    u >>= DIG_SIZE;
  }
}

static void
mpz_set_int(mpz_ctx_t *ctx, mpz_t *y, mrb_int v)
{
  mrb_uint u;

  if (v == 0) {
    y->sn = 0;
    y->sz = 0;
    return;
  }
  else if (v > 0) {
    y->sn = 1;
    u = v;
  }
  else /* if (v < 0) */ {
    y->sn = -1;
    u = -(mrb_uint)v;
  }
  /* every caller sets a small constant or a value that fits a limb (see
     mpz_sub_int()); a wider one goes through mpz_from_int() */
  mrb_assert((u & ~(mrb_uint)DIG_MASK) == 0);
  mpz_realloc(ctx, y, 1);
  y->p[0] = (mp_limb)u;
  y->sz = 1;
}

#define MPZ_INT_LIMBS (sizeof(uint64_t) / sizeof(mp_limb))

static void
mpz_from_uint64(mpz_t *z, mp_limb buf[MPZ_INT_LIMBS], uint64_t u, short sn)
{
  size_t len = 0;

  z->p = buf;
  while (u != 0) {
    buf[len++] = (mp_limb)LOW(u);
    u >>= DIG_SIZE;
  }
  z->sn = len ? sn : 0;
  z->sz = len;
}

static void
mpz_from_int(mpz_t *z, mp_limb buf[MPZ_INT_LIMBS], mrb_int v)
{
  uint64_t u = (v < 0) ? (uint64_t)((mrb_uint)0 - (mrb_uint)v)
                       : (uint64_t)(mrb_uint)v;
  mpz_from_uint64(z, buf, u, v < 0 ? -1 : 1);
}

static void
mpz_init_set_int(mpz_ctx_t *ctx, mpz_t *y, mrb_int v)
{
  mpz_init(ctx, y);
  mpz_set_int(ctx, y, v);
}

static void
mpz_clear(mpz_ctx_t *ctx, mpz_t *s)
{
  if (s->p) {
#if MRB_BIGINT_POOL_SIZE > 0
    if (MPZ_HAS_POOL(ctx) && is_pool_memory(s, MPZ_POOL(ctx))) {
      /* Pool memory - don't free, just mark as unused */
    }
    else {
      temp_free(ctx, s->p);
    }
#else
    temp_free(ctx, s->p);
#endif
    s->p = NULL;
  }
  s->sn = 0;
  s->sz = 0;
}

static void
mpz_move(mpz_ctx_t *ctx, mpz_t *y, mpz_t *x)
{
#if MRB_BIGINT_POOL_SIZE > 0
  if (MPZ_HAS_POOL(ctx) && is_pool_memory(x, MPZ_POOL(ctx)) &&
      x->sz > RBIGINT_EMBED_SIZE_MAX) {
    /* Large pool temporary: copy to heap so RBigint / caller can own it */
    mpz_set(ctx, y, x);
    mpz_clear(ctx, x);
    return;
  }
#endif
  /* Normal move: transfer ownership */
  mpz_clear(ctx, y);
  y->sn = x->sn;
  y->sz = x->sz;
  y->p = x->p;
  x->p = NULL;
  x->sn = 0;
  x->sz = 0;
}

static inline void
mpz_swap(mpz_t *a, mpz_t *b)
{
  mpz_t tmp = *a;
  *a = *b;
  *b = tmp;
}

static size_t
digits(mpz_t *x)
{
  size_t i;

  if (x->sz == 0) return 0;
  for (i = x->sz - 1; x->p[i] == 0 && i > 0; i--)
    ;
  return i+1;
}

static void
trim(mpz_t *x)
{
  while (x->sz && x->p[x->sz-1] == 0) {
    x->sz--;
  }
  /* Maintain invariant: sz == 0 implies sn == 0 (zero is canonical). */
  if (x->sz == 0) x->sn = 0;
}

/* z = x + y, without regard for sign */
/* Core addition algorithm for unsigned operands */
/* Note: mpn_add/mpn_sub/mpn_copyi are defined later in the file, forward declare here */
static inline mp_limb mpn_add_n(mp_limb*, const mp_limb*, const mp_limb*, size_t);
static mp_limb mpn_add(mp_limb*, const mp_limb*, size_t, const mp_limb*, size_t);
static inline mp_limb mpn_sub_n(mp_limb*, const mp_limb*, const mp_limb*, size_t);
static mp_limb mpn_sub(mp_limb*, const mp_limb*, size_t, const mp_limb*, size_t);
static void mpn_copyi(mp_limb*, const mp_limb*, size_t);

static void
uadd(mpz_t *z, mpz_t *x, mpz_t *y)
{
  mp_limb carry;
  size_t max_sz = (x->sz > y->sz) ? x->sz : y->sz;

  /* Ensure larger array is first argument to mpn_add */
  if (x->sz >= y->sz) {
    carry = mpn_add(z->p, x->p, x->sz, y->p, y->sz);
  }
  else {
    carry = mpn_add(z->p, y->p, y->sz, x->p, x->sz);
  }

  /* Store final carry */
  z->p[max_sz] = carry;
}

/* z = y - x, ignoring sign */
/* precondition: abs(y) >= abs(x) */
/* Core subtraction algorithm for unsigned operands */
static void
usub(mpz_t *z, mpz_t *y, mpz_t *x)
{
  /* y->sz >= x->sz is guaranteed by precondition */
  mpn_sub(z->p, y->p, y->sz, x->p, x->sz);

  /* Normalize result size */
  z->sz = digits(z);
}

/* Compare two same-length limb arrays: returns <0, 0, or >0 */
static inline int
mpn_cmp(const mp_limb *ap, const mp_limb *bp, size_t n)
{
  while (n-- > 0) {
    if (ap[n] != bp[n]) {
      return (ap[n] > bp[n]) ? 1 : -1;
    }
  }
  return 0;
}

/* compare abs(x) and abs(y) */
static int
ucmp(mpz_t *y, mpz_t *x)
{
  if (y->sz < x->sz) return -1;
  if (y->sz > x->sz) return 1;
  if (x->sz == 0) return 0;
  return mpn_cmp(y->p, x->p, x->sz);
}

#define zero_p(x) ((x)->sn == 0)

/* check if all digits are zero */
static int
uzero_p(mpz_t *x)
{
  if (x->sz == 0) return 1;
  for (size_t i=x->sz-1;; i--) {
    if (x->p[i] != 0)
      return 0;
    if (i == 0) break;
  }
  return 1;
}

static void
zero(mpz_t *x)
{
  x->sn=0;
  if (x->p) {
    x->sz=1;
    x->p[0]=0;
  }
  else {
    x->sz=0;
  }
}

/* z = x + y */
static void
mpz_add(mpz_ctx_t *ctx, mpz_t *zz, mpz_t *x, mpz_t *y)
{
  if (zero_p(x)) {
    if (zz != y) mpz_set(ctx, zz, y);
    trim(zz);
    return;
  }
  if (zero_p(y)) {
    if (zz != x) mpz_set(ctx, zz, x);
    trim(zz);
    return;
  }

  /* Canonicalize aliasing: if zz aliases y, swap x and y so zz == x */
  if (zz == y) {
    mpz_t *tmp = x;
    x = y;
    y = tmp;
  }

  mrb_bool same_sign = (x->sn > 0 && y->sn > 0) || (x->sn < 0 && y->sn < 0);

  /* In-place fast path when zz == x */
  if (zz == x) {
    if (same_sign) {
      if (x->sz >= y->sz) {
        mp_limb carry = mpn_add(x->p, x->p, x->sz, y->p, y->sz);
        if (carry != 0) {
          mpz_realloc(ctx, x, x->sz + 1);
          x->p[x->sz - 1] = carry;
        }
        trim(x);
        return;
      }
    }
    else {
      int mg = ucmp(x, y);
      if (mg == 0) {
        mpz_clear(ctx, x);
        return;
      }
      if (mg > 0) {
        mpn_sub(x->p, x->p, x->sz, y->p, y->sz);
        trim(x);
        return;
      }
    }
  }

  /* Fast path: single-limb + multi-limb (out-of-place) */
  if (x->sz == 1 && y->sz > 1) {
    mpz_t *tmp = x;
    x = y;
    y = tmp;
  }
  if (y->sz == 1 && x->sz > 1) {
    mp_limb y_limb = y->p[0];
    mpz_t z;

    if (same_sign) {
      /* Same signs: addition */
      mpz_alloc_heap_uninit(ctx, &z, x->sz + 1);
      mp_dbl_limb carry = (mp_dbl_limb)x->p[0] + y_limb;
      z.p[0] = LOW(carry);
      carry = HIGH(carry);

      /* Propagate carry while non-zero, then copy tail */
      size_t i = 1;
      for (; i < x->sz && carry; i++) {
        carry += (mp_dbl_limb)x->p[i];
        z.p[i] = LOW(carry);
        carry = HIGH(carry);
      }
      if (i < x->sz) {
        mpn_copyi(z.p + i, x->p + i, x->sz - i);
      }
      z.p[x->sz] = (mp_limb)carry;
      z.sn = x->sn > 0 ? 1 : -1;
    }
    else {
      /* Different signs: |x| > |y| since x->sz > 1 == y->sz */
      mpz_alloc_heap_uninit(ctx, &z, x->sz);
      mp_dbl_limb diff = (mp_dbl_limb)x->p[0] - y_limb;
      z.p[0] = (mp_limb)diff;
      mp_limb borrow = (mp_limb)(diff >> (sizeof(mp_dbl_limb) * 8 - 1));

      /* Propagate borrow while non-zero, then copy tail */
      size_t i = 1;
      for (; i < x->sz && borrow; i++) {
        diff = (mp_dbl_limb)x->p[i] - borrow;
        z.p[i] = (mp_limb)diff;
        borrow = (mp_limb)(diff >> (sizeof(mp_dbl_limb) * 8 - 1));
      }
      if (i < x->sz) {
        mpn_copyi(z.p + i, x->p + i, x->sz - i);
      }
      z.sn = x->sn > 0 ? 1 : -1;
    }
    trim(&z);
    mpz_move(ctx, zz, &z);
    return;
  }

  /* General out-of-place path */
  mpz_t z;
  if (same_sign) {
    size_t max_sz = (x->sz > y->sz) ? x->sz : y->sz;
    mpz_alloc_heap_uninit(ctx, &z, max_sz + 1);
    uadd(&z, x, y);
    z.sn = x->sn > 0 ? 1 : -1;
  }
  else {
    int mg = ucmp(x, y);
    if (mg == 0) {
      mpz_clear(ctx, zz);
      return;
    }
    else if (mg > 0) {  /* abs(y) < abs(x) */
      mpz_alloc_heap_uninit(ctx, &z, x->sz);
      usub(&z, x, y);
      z.sn = x->sn > 0 ? 1 : -1;
    }
    else { /* abs(y) > abs(x) */
      mpz_alloc_heap_uninit(ctx, &z, y->sz);
      usub(&z, y, x);
      z.sn = y->sn > 0 ? 1 : -1;
    }
  }
  trim(&z);
  mpz_move(ctx, zz, &z);
}

/* x += n                                              */
/*   ignores sign of x                                 */
/*   assumes n is positive and small (fits in mp_limb) */
static void
mpz_add_int(mpz_ctx_t *ctx, mpz_t *x, mrb_int n)
{
  // If n is zero, no operation is needed
  if (n == 0) return;

  // Assume x is positive and n is a small positive integer
  mp_dbl_limb carry = n; // Initialize carry with n
  for (size_t i = 0; i < x->sz && carry; i++) {
    carry += (mp_dbl_limb)x->p[i]; // Add current limb and carry
    x->p[i] = LOW(carry);          // Store lower 32 bits in current limb
    carry = HIGH(carry);           // Update carry with higher bits
  }

  if (carry != 0) {
    mpz_realloc(ctx, x, x->sz + 1);
    x->p[x->sz-1] = (mp_limb)carry;
    /* the magnitude grew; keep the sign the caller set (the routine "ignores
       sign of x"). Forcing it positive here turned a magnitude-growing step on
       a negative value positive, so mrb_bint_sub_n()/add_n() gave the wrong
       sign whenever the carry crossed a limb, e.g. -(2**64-1) - 1. */
    if (x->sn == 0) x->sn = 1;
  }
  trim(x);
}

/* z = x - y */
static void
mpz_sub(mpz_ctx_t *ctx, mpz_t *z, mpz_t *x, mpz_t *y)
{
  /* In-place optimization: z == x, both positive, x >= y */
  if (z == x && x->sn > 0 && y->sn > 0 && ucmp(x, y) >= 0) {
    mpn_sub(x->p, x->p, x->sz, y->p, y->sz);
    trim(x);
    return;
  }

  /* General case: create view of y with negated sign and use mpz_add */
  mpz_t u;
  u.p = y->p;
  u.sz = y->sz;
  u.sn = -(y->sn);
  mpz_add(ctx, z, x, &u);
}

/* x -= n                                              */
/*   ignores sign of x                                 */
/*   assumes n is positive and small (fits in mp_limb) */
static void
mpz_sub_int(mpz_ctx_t *ctx, mpz_t *x, mrb_int n)
{
  // If n is zero, no operation is needed
  if (n == 0) return;

  // If x is zero, set x to n
  if (zero_p(x) || x->sz == 0) {
    mpz_set_int(ctx, x, n);
    return;
  }

  // Initialize borrow and start decrement
  mp_dbl_limb_signed borrow = (mp_limb)n;
  size_t i = 0;

  // Subtract 1 from the least significant limb and propagate if necessary
  borrow = (mp_dbl_limb_signed)x->p[i] - borrow;
  x->p[i] = LOW(borrow);
  borrow = (borrow < 0) ? 1 : 0;

  // Continue through limbs while there is a borrow
  for (i = 1; i < x->sz && borrow; i++) {
    borrow = (mp_dbl_limb_signed)x->p[i] - borrow;
    x->p[i] = LOW(borrow);
    borrow = (borrow < 0) ? 1 : 0;
  }

  // Trim any unnecessary leading zeros
  trim(x);
}

/* Multiply: rp[0..n-1] = s1p[0..n-1] * limb; return carry (high limb) */
static inline mp_limb
mpn_mul_1(mp_limb *rp, const mp_limb *s1p, size_t n, mp_limb limb)
{
  mp_dbl_limb acc = 0;
  size_t i;

  for (i = 0; i + 4 <= n; i += 4) {
    acc += (mp_dbl_limb)s1p[i] * limb;
    rp[i] = (mp_limb)acc;
    acc >>= DIG_SIZE;

    acc += (mp_dbl_limb)s1p[i+1] * limb;
    rp[i+1] = (mp_limb)acc;
    acc >>= DIG_SIZE;

    acc += (mp_dbl_limb)s1p[i+2] * limb;
    rp[i+2] = (mp_limb)acc;
    acc >>= DIG_SIZE;

    acc += (mp_dbl_limb)s1p[i+3] * limb;
    rp[i+3] = (mp_limb)acc;
    acc >>= DIG_SIZE;
  }

  for (; i < n; i++) {
    acc += (mp_dbl_limb)s1p[i] * limb;
    rp[i] = (mp_limb)acc;
    acc >>= DIG_SIZE;
  }

  return (mp_limb)acc;
}

/* Multiply-and-add: rp[0..n-1] += s1p[0..n-1] * limb; return carry (high limb) */
static inline mp_limb
mpn_addmul_1(mp_limb *rp, const mp_limb *s1p, size_t n, mp_limb limb)
{
  /* Max sum per step: (B-1) + (B-1) + (B-1)^2 = B^2-1, which fits in mp_dbl_limb */
  mp_dbl_limb acc = 0;
  size_t i;

  for (i = 0; i + 4 <= n; i += 4) {
    acc += (mp_dbl_limb)rp[i] + (mp_dbl_limb)s1p[i] * limb;
    rp[i] = (mp_limb)acc;
    acc >>= DIG_SIZE;

    acc += (mp_dbl_limb)rp[i+1] + (mp_dbl_limb)s1p[i+1] * limb;
    rp[i+1] = (mp_limb)acc;
    acc >>= DIG_SIZE;

    acc += (mp_dbl_limb)rp[i+2] + (mp_dbl_limb)s1p[i+2] * limb;
    rp[i+2] = (mp_limb)acc;
    acc >>= DIG_SIZE;

    acc += (mp_dbl_limb)rp[i+3] + (mp_dbl_limb)s1p[i+3] * limb;
    rp[i+3] = (mp_limb)acc;
    acc >>= DIG_SIZE;
  }

  for (; i < n; i++) {
    acc += (mp_dbl_limb)rp[i] + (mp_dbl_limb)s1p[i] * limb;
    rp[i] = (mp_limb)acc;
    acc >>= DIG_SIZE;
  }

  return (mp_limb)acc;
}

/* Allocation-free multiplication helper functions */

/* Copy limbs forward: dest[0..n-1] = src[0..n-1] */
static void
mpn_copyi(mp_limb *dest, const mp_limb *src, size_t n)
{
  if (n > 0) {
    memcpy(dest, src, n * sizeof(mp_limb));
  }
}

/* Add limbs at offset: dest[offset..offset+n-1] += src[0..n-1] */
static void
limb_add_at(mp_limb *dest, size_t dest_len, const mp_limb *src, size_t n, size_t offset)
{
  mp_limb carry = 0;
  size_t i = 0;
  for (i = 0; i < n; i++) {
    mp_dbl_limb sum = (mp_dbl_limb)dest[offset + i] + (mp_dbl_limb)src[i] + carry;
    dest[offset + i] = LOW(sum);
    carry = HIGH(sum);
  }
  /* Propagate final carry */
  i = offset + n;
  while (carry && i < dest_len) {
    mp_dbl_limb sum = (mp_dbl_limb)dest[i] + carry;
    dest[i] = LOW(sum);
    carry = HIGH(sum);
    i++;
  }
}

/* Basic multiplication for small operands */
static void
mpz_mul_basic_limbs(mp_limb *result, const mp_limb *x, size_t x_len,
                    const mp_limb *y, size_t y_len)
{
  if (x_len == 0 || y_len == 0) {
    mpn_zero(result, x_len + y_len);
    return;
  }

  /* Ensure outer loop iterates over the shorter operand y */
  if (y_len > x_len) {
    const mp_limb *tp = x; x = y; y = tp;
    size_t tl = x_len; x_len = y_len; y_len = tl;
  }

  if (y[0] != 0) {
    result[x_len] = mpn_mul_1(result, x, x_len, y[0]);
  }
  else {
    mpn_zero(result, x_len + 1);
  }

  for (size_t j = 1; j < y_len; j++) {
    mp_limb y_limb = y[j];
    if (y_limb == 0) {
      result[j + x_len] = 0;
      continue;
    }
    result[j + x_len] = mpn_addmul_1(result + j, x, x_len, y_limb);
  }
}

/* w = u * v (optimized schoolbook using mpn_mul_1 / mpn_addmul_1, reusing ww) */
static void
mpz_mul_basic(mpz_ctx_t *ctx, mpz_t *ww, mpz_t *u, mpz_t *v)
{
  if (zero_p(u) || zero_p(v) || u->sz == 0 || v->sz == 0) {
    zero(ww);
    return;
  }

  mrb_assert(ww != u && ww != v && ww->p != u->p && ww->p != v->p);
  size_t w_sz = u->sz + v->sz;
  if (!ww->p) {
    mpz_alloc_heap_uninit(ctx, ww, w_sz);
  }
  else {
    mpz_realloc(ctx, ww, w_sz);
  }
  mpz_mul_basic_limbs(ww->p, u->p, u->sz, v->p, v->sz);
  ww->sz = w_sz;
  ww->sn = u->sn * v->sn;
  trim(ww);
}

/*
 * Schoolbook squaring - exploits symmetry for ~1.5x speedup.
 *
 * For x = [x0, x1, x2, ...], x^2 has terms:
 *   - Diagonal: xi^2 (computed once)
 *   - Off-diagonal: 2*xi*xj for i<j (computed once, doubled)
 *
 * This reduces multiplications from n^2 to n(n+1)/2.
 *
 * Algorithm:
 *   1. Compute off-diagonal products xi*xj for i<j
 *   2. Double the off-diagonal sum
 *   3. Add diagonal terms xi^2
 */
static void
mpz_sqr_basic_limbs(mp_limb *result, const mp_limb *x, size_t n)
{
  size_t result_len = 2 * n;
  mpn_zero(result, result_len);

  /* Step 1: Compute off-diagonal terms xi * xj for i < j */
  for (size_t i = 0; i + 1 < n; i++) {
    mp_limb xi = x[i];
    if (xi == 0) continue;

    /* Compute xi * x[i+1..n-1] and add at position 2*i+1;
       result[n + i] was never written by earlier iterations. */
    mp_limb carry = mpn_addmul_1(result + 2*i + 1, x + i + 1, n - i - 1, xi);
    result[n + i] = carry;
  }

  /* Step 2+3: Double off-diagonal sum and add diagonal terms xi^2 in one pass */
  mp_dbl_limb carry = 0;
  for (size_t i = 0; i < n; i++) {
    mp_dbl_limb xi = x[i];
    mp_dbl_limb sq = xi * xi;

    carry += ((mp_dbl_limb)result[2*i] << 1) + LOW(sq);
    result[2*i] = LOW(carry);
    carry = HIGH(carry);

    carry += ((mp_dbl_limb)result[2*i + 1] << 1) + HIGH(sq);
    result[2*i + 1] = LOW(carry);
    carry = HIGH(carry);
  }
}

/*
 * Karatsuba Multiplication
 *
 * Splits inputs into 2 parts: A = A1*B^half + A0, B = B1*B^half + B0
 * Computes: z0 = A0*B0, z2 = A1*B1, z1 = (A0+A1)*(B0+B1) - z0 - z2
 * Result: z2*B^(2*half) + z1*B^half + z0
 *
 * Complexity: O(n^1.585) - trades 4 multiplications for 3 plus additions
 */

#define KARATSUBA_THRESHOLD 32

static inline mrb_bool
should_use_karatsuba(size_t n)
{
  return n >= KARATSUBA_THRESHOLD;
}

/* Calculate scratch space needed for Karatsuba */
static size_t
karatsuba_scratch_size(size_t n)
{
  if (n < KARATSUBA_THRESHOLD) {
    return 0;
  }

  size_t half = (n + 1) / 2;

  /*
   * Per level storage (z0 and z2 are computed in place in result):
   * - 2 evaluation results: (A0+A1), (B0+B1), each up to (half+1) limbs
   * - 1 middle product: z1, up to 2*(half+1) limbs
   */
  size_t eval_len = half + 1;
  size_t prod_len = 2 * eval_len;
  size_t current_level = 2 * eval_len + prod_len;

  /* Recursive scratch - sequential calls reuse same buffer */
  size_t sub_scratch = karatsuba_scratch_size(eval_len);

  return current_level + sub_scratch + 8;  /* +8 safety margin */
}

/* Forward declaration for recursive calls */
static void
mpz_mul_karatsuba_limbs(mp_limb *result,
                        const mp_limb *x, size_t x_len,
                        const mp_limb *y, size_t y_len,
                        mp_limb *scratch);

/*
 * Karatsuba multiplication on raw limb arrays.
 *
 * result must have space for x_len + y_len limbs.
 * scratch must have karatsuba_scratch_size(max(x_len, y_len)) limbs.
 */
static void
mpz_mul_karatsuba_limbs(mp_limb *result,
                        const mp_limb *x, size_t x_len,
                        const mp_limb *y, size_t y_len,
                        mp_limb *scratch)
{
  size_t min_len = (x_len < y_len) ? x_len : y_len;
  size_t max_len = (x_len > y_len) ? x_len : y_len;

  /* Base case - use schoolbook */
  if (!should_use_karatsuba(min_len)) {
    mpz_mul_basic_limbs(result, x, x_len, y, y_len);
    return;
  }

  /*
   * Split: x = x1*B^half + x0, y = y1*B^half + y0
   * where B = base^half
   */
  size_t half = (max_len + 1) / 2;
  size_t result_len = x_len + y_len;

  /* Determine actual lengths of each part */
  size_t x0_len = (x_len > half) ? half : x_len;
  size_t x1_len = (x_len > half) ? x_len - half : 0;
  size_t y0_len = (y_len > half) ? half : y_len;
  size_t y1_len = (y_len > half) ? y_len - half : 0;

  const mp_limb *x0 = x;
  const mp_limb *x1 = x + half;
  const mp_limb *y0 = y;
  const mp_limb *y1 = y + half;

  /* Allocate scratch space: sum_x, sum_y, and z1 (z0 and z2 are in place) */
  size_t eval_len = half + 1;
  size_t prod_len = 2 * eval_len;

  mp_limb *sum_x = scratch;
  mp_limb *sum_y = sum_x + eval_len;
  mp_limb *z1 = sum_y + eval_len;
  mp_limb *recursive_scratch = z1 + prod_len;

  /* Unbalanced fallback (defense-in-depth): 2-mul split when one high half is empty */
  if (x1_len == 0 || y1_len == 0) {
    size_t lo_len = x0_len + y0_len;
    mpn_zero(result + lo_len, result_len - lo_len);
    mpz_mul_karatsuba_limbs(result, x0, x0_len, y0, y0_len, recursive_scratch);

    size_t hi_len;
    if (x1_len > 0) {
      hi_len = x1_len + y_len;
      mpz_mul_karatsuba_limbs(z1, x1, x1_len, y, y_len, recursive_scratch);
    }
    else {
      hi_len = x_len + y1_len;
      mpz_mul_karatsuba_limbs(z1, x, x_len, y1, y1_len, recursive_scratch);
    }
    while (hi_len > 0 && z1[hi_len - 1] == 0) hi_len--;
    if (hi_len > 0) {
      limb_add_at(result, result_len, z1, hi_len, half);
    }
    return;
  }

  /* Both x1_len > 0 and y1_len > 0, so x0_len == half and y0_len == half.
   * result[0 .. 2*half - 1] holds z0 = x0 * y0, and
   * result[2*half .. result_len - 1] holds z2 = x1 * y1 (disjoint exact partition). */
  size_t z0_len = 2 * half;
  size_t z2_len = x1_len + y1_len;

  /* z0 = x0 * y0 directly into result[0 .. 2*half - 1] */
  mpz_mul_karatsuba_limbs(result, x0, x0_len, y0, y0_len, recursive_scratch);

  /* z2 = x1 * y1 directly into result[2*half .. result_len - 1] */
  mpz_mul_karatsuba_limbs(result + z0_len, x1, x1_len, y1, y1_len, recursive_scratch);

  /* Single-pass sum_x = x0 + x1 (x0_len == half >= x1_len) */
  mp_limb cx = mpn_add(sum_x, x0, x0_len, x1, x1_len);
  sum_x[half] = cx;
  size_t sum_x_len = cx ? eval_len : half;
  while (sum_x_len > 1 && sum_x[sum_x_len - 1] == 0) sum_x_len--;

  /* Single-pass sum_y = y0 + y1 (y0_len == half >= y1_len) */
  mp_limb cy = mpn_add(sum_y, y0, y0_len, y1, y1_len);
  sum_y[half] = cy;
  size_t sum_y_len = cy ? eval_len : half;
  while (sum_y_len > 1 && sum_y[sum_y_len - 1] == 0) sum_y_len--;

  /* z1 = (x0 + x1) * (y0 + y1) */
  size_t z1_len = sum_x_len + sum_y_len;
  mpz_mul_karatsuba_limbs(z1, sum_x, sum_x_len, sum_y, sum_y_len, recursive_scratch);

  /* z1 = z1 - z0 - z2 (trim z0/z2 so mpn_sub precondition z1_len >= bn always holds) */
  size_t z0_eff = z0_len;
  while (z0_eff > 0 && result[z0_eff - 1] == 0) z0_eff--;
  if (z0_eff > 0) {
    mpn_sub(z1, z1, z1_len, result, z0_eff);
  }

  size_t z2_eff = z2_len;
  while (z2_eff > 0 && result[z0_len + z2_eff - 1] == 0) z2_eff--;
  if (z2_eff > 0) {
    mpn_sub(z1, z1, z1_len, result + z0_len, z2_eff);
  }

  /* Add z1 at position half */
  while (z1_len > 0 && z1[z1_len - 1] == 0) z1_len--;
  if (z1_len > 0) {
    limb_add_at(result, result_len, z1, z1_len, half);
  }
}

/*
 * Toom-3 (Toom-Cook 3-way) Multiplication
 *
 * Splits inputs into 3 parts and evaluates at 5 points: 0, 1, -1, 2, ∞
 * Complexity: O(n^1.465) vs Karatsuba's O(n^1.585)
 *
 * For A = a2*B^2 + a1*B + a0 and similarly B:
 *   - Evaluate polynomials at 5 points
 *   - Multiply at each point (5 recursive calls)
 *   - Interpolate to recover result coefficients
 */

#define TOOM3_THRESHOLD 100

static inline mrb_bool
should_use_toom3(size_t n)
{
  return n >= TOOM3_THRESHOLD;
}

/* Calculate scratch space needed for Toom-3 (including Karatsuba at base) */
static size_t
toom3_scratch_size(size_t n)
{
  if (!should_use_toom3(n)) {
    /* For Karatsuba range, return Karatsuba scratch size */
    if (should_use_karatsuba(n)) {
      return karatsuba_scratch_size(n);
    }
    return 0;
  }

  size_t third = n / 3;

  /*
   * Per level storage:
   * - 6 evaluation results: v1_x, v1_y, vm1_x, vm1_y, v2_x, v2_y
   *   Each up to (third + 3) limbs for carries
   * - 5 product results: w0, w1, wm1, w2, winf
   *   Each up to 2*(third + 3) + 16 limbs (recursive Toom-3 needs extra margin)
   * - 4 interpolation temps: t4, t5, t6, r2_tmp
   *   Each up to 2*(third + 3) + 16 limbs (in recursive_scratch area)
   */
  size_t eval_len = third + 3;
  size_t prod_len = 2 * eval_len + 16;

  size_t eval_size = 6 * eval_len;           /* 6 evaluation temps */
  size_t prod_size = 5 * prod_len;           /* 5 products */
  size_t interp_size = 4 * prod_len;         /* 4 interpolation temps */
  size_t current_level = eval_size + prod_size;

  /* Recursive scratch (sequential calls, reuse same buffer) */
  /* Must be at least interp_size for interpolation temps */
  size_t sub_n = eval_len;  /* largest sub-multiplication size */
  size_t sub_scratch = toom3_scratch_size(sub_n);
  if (sub_scratch < interp_size) {
    sub_scratch = interp_size;
  }

  return current_level + sub_scratch + 8;  /* +8 safety margin */
}

/*
 * Divide limb array by 2 (right shift by 1 bit).
 * Returns the shifted-out bit (0 or 1).
 */
static mp_limb
mpn_rshift1(mp_limb *rp, const mp_limb *ap, size_t n)
{
  mp_limb carry = 0;
  for (size_t i = n; i > 0; i--) {
    mp_limb a = ap[i-1];
    rp[i-1] = (a >> 1) | (carry << (DIG_SIZE - 1));
    carry = a & 1;
  }
  return carry;
}

/*
 * Divide limb array by 3 (exact division).
 * Precondition: the value is divisible by 3.
 */
static void
mpn_divexact_3(mp_limb *rp, const mp_limb *ap, size_t n)
{
  /*
   * Division by 3 using multiplicative inverse.
   * For mod 2^32: inverse of 3 is 0xAAAAAAAB
   * For mod 2^64: inverse of 3 is 0xAAAAAAAAAAAAAAAB
   * For mod 2^16: inverse of 3 is 0xAAAB (the 64-bit value truncated)
   * x / 3 = x * inverse (mod 2^bits), with borrow propagation
   */
#if DIG_SIZE == 32
  const mp_limb inv3 = 0xAAAAAAABUL;
#else
  const mp_limb inv3 = (mp_limb)0xAAAAAAAAAAAAAAABULL;
#endif

  mp_limb borrow = 0;
  for (size_t i = 0; i < n; i++) {
    mp_limb old_a = ap[i];  /* save before potential in-place overwrite */
    mp_limb a = old_a - borrow;
    /* a 16-bit mp_limb promotes to int, where the product can overflow */
    mp_limb q = (mp_limb)((mp_dbl_limb)a * inv3);
    rp[i] = q;
    /* borrow = (q * 3 > a) ? ceil((q*3 - a) / 2^DIG_SIZE) : 0 */
    /* Simplified: borrow for next iteration */
    mp_dbl_limb prod = (mp_dbl_limb)q * 3;
    borrow = (mp_limb)(prod >> DIG_SIZE);
    if ((mp_limb)prod > old_a) borrow++;  /* use saved value for in-place safety */
  }
}

/*
 * Negate a limb array (two's complement).
 * rp[0..n-1] = -ap[0..n-1]
 */
static void
mpn_neg(mp_limb *rp, const mp_limb *ap, size_t n)
{
  mp_limb carry = 1;
  for (size_t i = 0; i < n; i++) {
    /* ~ promotes a limb narrower than int, and the complement of the
       promoted value carries ones above the limb into the sum */
    mp_dbl_limb sum = (mp_dbl_limb)(mp_limb)~ap[i] + carry;
    rp[i] = LOW(sum);
    carry = HIGH(sum);
  }
}

static size_t
mpn_trim_len(const mp_limb *p, size_t n)
{
  while (n > 0 && p[n - 1] == 0) n--;
  return n ? n : 1;
}

/* Evaluate polynomial x0 + x1*t + x2*t^2 at t = 1, -1, 2 into v1, vm1, v2
   (each of size eval_len). Returns 1 if vm1 = x0 - x1 + x2 is negative. */
static mp_limb
mpn_toom3_eval(mp_limb *v1, size_t *v1_len,
               mp_limb *vm1, size_t *vm1_len,
               mp_limb *v2, size_t *v2_len,
               size_t eval_len,
               const mp_limb *x0, size_t x0_len,
               const mp_limb *x1, size_t x1_len,
               const mp_limb *x2, size_t x2_len)
{
  /* p = x0 + x2 into vm1, then v1 = p + x1 and vm1 = |p - x1| */
  mpn_zero(vm1, eval_len);
  mpn_copyi(vm1, x0, x0_len);
  if (x2_len > 0) mpn_add(vm1, vm1, eval_len, x2, x2_len);

  mpn_copyi(v1, vm1, eval_len);
  if (x1_len > 0) mpn_add(v1, v1, eval_len, x1, x1_len);
  *v1_len = mpn_trim_len(v1, eval_len);

  mp_limb vm1_neg = 0;
  if (x1_len > 0) {
    vm1_neg = mpn_sub(vm1, vm1, eval_len, x1, x1_len);
    if (vm1_neg) mpn_neg(vm1, vm1, eval_len);
  }
  *vm1_len = mpn_trim_len(vm1, eval_len);

  /* v2 = x0 + 2*x1 + 4*x2 */
  mpn_zero(v2, eval_len);
  mpn_copyi(v2, x0, x0_len);
  if (x1_len > 0) {
    mp_limb carry = 0;
    for (size_t i = 0; i < x1_len; i++) {
      mp_dbl_limb val = (mp_dbl_limb)v2[i] + ((mp_dbl_limb)x1[i] << 1) + carry;
      v2[i] = LOW(val);
      carry = HIGH(val);
    }
    for (size_t i = x1_len; carry && i < eval_len; i++) {
      mp_dbl_limb val = (mp_dbl_limb)v2[i] + carry;
      v2[i] = LOW(val);
      carry = HIGH(val);
    }
  }
  if (x2_len > 0) {
    mp_limb carry = 0;
    for (size_t i = 0; i < x2_len; i++) {
      mp_dbl_limb val = (mp_dbl_limb)v2[i] + ((mp_dbl_limb)x2[i] << 2) + carry;
      v2[i] = LOW(val);
      carry = HIGH(val);
    }
    for (size_t i = x2_len; carry && i < eval_len; i++) {
      mp_dbl_limb val = (mp_dbl_limb)v2[i] + carry;
      v2[i] = LOW(val);
      carry = HIGH(val);
    }
  }
  *v2_len = mpn_trim_len(v2, eval_len);

  return vm1_neg;
}

/*
 * Toom-3 interpolation and final assembly shared by mpz_mul_toom3 and mpz_sqr_toom3.
 * Recovers r0..r4 from (w0, w1, wm1, w2, winf) and assembles
 * result = r0 + r1*B + r2*B^2 + r3*B^3 + r4*B^4 where B = base^third.
 * Reuses w1, wm1, w2 in-place and 4*w_len limbs of scratch.
 */
static void
mpn_toom3_interp(mp_limb *result, size_t n, size_t third, size_t w_len,
                 mp_limb *w0, mp_limb *w1, mp_limb *wm1, mp_limb *w2,
                 mp_limb *winf, mp_limb wm1_neg, mp_limb *scratch)
{
  mp_limb *t1 = w1;
  mp_limb *t2 = wm1;
  mp_limb *t3 = w2;
  mp_limb *t4 = scratch;
  mp_limb *t5 = scratch + w_len;
  mp_limb *t6 = scratch + 2 * w_len;
  mp_limb *r2_tmp = scratch + 3 * w_len;

  /* t1 = w1 - w0 - winf */
  mpn_sub_n(t1, t1, w0, w_len);
  mpn_sub_n(t1, t1, winf, w_len);

  /* t2 = wm1 - w0 - winf (with sign handling) */
  if (wm1_neg) {
    mpn_add_n(t2, t2, w0, w_len);
    mpn_add_n(t2, t2, winf, w_len);
    mpn_neg(t2, t2, w_len);
  }
  else {
    mpn_sub_n(t2, t2, w0, w_len);
    mpn_sub_n(t2, t2, winf, w_len);
  }

  /* r2 = (t1 + t2) / 2 */
  mpn_add_n(r2_tmp, t1, t2, w_len);
  mpn_rshift1(r2_tmp, r2_tmp, w_len);

  /* t3 = w2 - w0 - 16*winf */
  mpn_sub_n(t3, t3, w0, w_len);
  {
    mp_limb borrow = 0;
    for (size_t i = 0; i < w_len; i++) {
      mp_dbl_limb_signed diff = (mp_dbl_limb_signed)t3[i]
                               - ((mp_dbl_limb_signed)winf[i] << 4) - borrow;
      t3[i] = LOW(diff);
      borrow = (diff < 0) ? (mp_limb)(-(diff >> DIG_SIZE)) : 0;
    }
  }

  /* t4 = t3 / 2 */
  mpn_rshift1(t4, t3, w_len);

  /* t5 = (t1 - t2) / 2 */
  mpn_sub_n(t5, t1, t2, w_len);
  mpn_rshift1(t5, t5, w_len);

  /* t6 = t4 - 2*r2 */
  {
    mp_limb borrow = 0;
    for (size_t i = 0; i < w_len; i++) {
      mp_dbl_limb_signed diff = (mp_dbl_limb_signed)t4[i]
                               - ((mp_dbl_limb_signed)r2_tmp[i] << 1) - borrow;
      t6[i] = LOW(diff);
      borrow = (diff < 0) ? (mp_limb)(-(diff >> DIG_SIZE)) : 0;
    }
  }

  /* r3 = (t6 - t5) / 3 */
  mp_limb *r3 = t4;
  mpn_sub_n(r3, t6, t5, w_len);
  mpn_divexact_3(r3, r3, w_len);

  /* r1 = t5 - r3 */
  mp_limb *r1 = t5;
  mpn_sub_n(r1, t5, r3, w_len);

  /*
   * Final assembly: result = r0 + r1*B + r2*B^2 + r3*B^3 + r4*B^4
   * Maximum write position is 4*third + w_len <= 2*n + 22.
   */
  size_t result_len = 2 * n + 24;
  mpn_zero(result, result_len);

  mpn_copyi(result, w0, (2 * third < result_len) ? 2 * third : result_len);
  limb_add_at(result, result_len, r1, w_len, third);
  limb_add_at(result, result_len, r2_tmp, w_len, 2 * third);
  limb_add_at(result, result_len, r3, w_len, 3 * third);
  limb_add_at(result, result_len, winf, w_len, 4 * third);
}

/* Pool-aware Toom-3 multiplication */
static void
mpz_mul_toom3(mpz_ctx_t *ctx, mp_limb *result,
              const mp_limb *x, size_t x_len,
              const mp_limb *y, size_t y_len,
              mp_limb *scratch)
{
  /*
   * Base case - use Karatsuba or schoolbook.
   * Toom-3 requires both operands to be large enough to avoid
   * buffer overflow when writing at offset 4*third.
   */
  size_t min_len = (x_len < y_len) ? x_len : y_len;
  size_t n = (x_len > y_len) ? x_len : y_len;
  if (!should_use_toom3(min_len)) {
    if (should_use_karatsuba(min_len)) {
      mpz_mul_karatsuba_limbs(result, x, x_len, y, y_len, scratch);
    }
    else {
      mpz_mul_basic_limbs(result, x, x_len, y, y_len);
    }
    return;
  }

  /*
   * Split: x = x2*B^2 + x1*B + x0, y = y2*B^2 + y1*B + y0
   * where B = base^third
   */
  size_t third = n / 3;
  size_t x0_len = (x_len > third) ? third : x_len;
  size_t x1_len = (x_len > 2*third) ? third : ((x_len > third) ? x_len - third : 0);
  size_t x2_len = (x_len > 2*third) ? x_len - 2*third : 0;
  size_t y0_len = (y_len > third) ? third : y_len;
  size_t y1_len = (y_len > 2*third) ? third : ((y_len > third) ? y_len - third : 0);
  size_t y2_len = (y_len > 2*third) ? y_len - 2*third : 0;

  const mp_limb *x0 = x;
  const mp_limb *x1 = x + third;
  const mp_limb *x2 = x + 2*third;
  const mp_limb *y0 = y;
  const mp_limb *y1 = y + third;
  const mp_limb *y2 = y + 2*third;

  /* Allocate scratch space */
  size_t eval_len = third + 3;  /* max size after evaluation with carries */
  size_t prod_len = 2 * eval_len + 16;

  size_t offset = 0;
  mp_limb *v1_x = scratch + offset; offset += eval_len;
  mp_limb *v1_y = scratch + offset; offset += eval_len;
  mp_limb *vm1_x = scratch + offset; offset += eval_len;
  mp_limb *vm1_y = scratch + offset; offset += eval_len;
  mp_limb *v2_x = scratch + offset; offset += eval_len;
  mp_limb *v2_y = scratch + offset; offset += eval_len;

  mp_limb *w0 = scratch + offset; offset += prod_len;
  mp_limb *w1 = scratch + offset; offset += prod_len;
  mp_limb *wm1 = scratch + offset; offset += prod_len;
  mp_limb *w2 = scratch + offset; offset += prod_len;
  mp_limb *winf = scratch + offset; offset += prod_len;

  mp_limb *recursive_scratch = scratch + offset;

  /* Evaluation at 5 points */
  size_t v1_x_len, vm1_x_len, v2_x_len;
  size_t v1_y_len, vm1_y_len, v2_y_len;
  mp_limb vm1_x_neg = mpn_toom3_eval(v1_x, &v1_x_len, vm1_x, &vm1_x_len,
                                     v2_x, &v2_x_len, eval_len,
                                     x0, x0_len, x1, x1_len, x2, x2_len);
  mp_limb vm1_y_neg = mpn_toom3_eval(v1_y, &v1_y_len, vm1_y, &vm1_y_len,
                                     v2_y, &v2_y_len, eval_len,
                                     y0, y0_len, y1, y1_len, y2, y2_len);

  /* Pointwise multiplication (5 recursive calls) */
  mpn_zero(w0, 5 * prod_len);

  mpz_mul_toom3(ctx, w0, x0, x0_len, y0, y0_len, recursive_scratch);
  mpz_mul_toom3(ctx, w1, v1_x, v1_x_len, v1_y, v1_y_len, recursive_scratch);
  mpz_mul_toom3(ctx, wm1, vm1_x, vm1_x_len, vm1_y, vm1_y_len, recursive_scratch);
  mpz_mul_toom3(ctx, w2, v2_x, v2_x_len, v2_y, v2_y_len, recursive_scratch);
  if (x2_len > 0 && y2_len > 0) {
    mpz_mul_toom3(ctx, winf, x2, x2_len, y2, y2_len, recursive_scratch);
  }

  mpn_toom3_interp(result, n, third, prod_len, w0, w1, wm1, w2, winf,
                   vm1_x_neg ^ vm1_y_neg, recursive_scratch);
}

/*
 * Toom-3 squaring scratch size (smaller than multiplication since no y evaluation).
 */
static size_t
toom3_sqr_scratch_size(size_t n)
{
  if (!should_use_toom3(n)) {
    return 0;
  }

  size_t third = n / 3;
  size_t eval_len = third + 3;
  size_t prod_len = 2 * eval_len + 16;
  size_t current_level = 3 * eval_len + 5 * prod_len;
  size_t interp_size = 4 * prod_len;

  size_t sub_scratch = toom3_sqr_scratch_size(eval_len);
  if (sub_scratch < interp_size) {
    sub_scratch = interp_size;
  }

  return current_level + sub_scratch + 8;
}

/* Toom-3 squaring: optimized squaring for large numbers */
static void
mpz_sqr_toom3(mpz_ctx_t *ctx, mp_limb *result,
              const mp_limb *x, size_t x_len,
              mp_limb *scratch)
{
  if (!should_use_toom3(x_len)) {
    mpz_sqr_basic_limbs(result, x, x_len);
    return;
  }

  size_t n = x_len;
  size_t third = n / 3;
  size_t x0_len = (x_len > third) ? third : x_len;
  size_t x1_len = (x_len > 2*third) ? third : ((x_len > third) ? x_len - third : 0);
  size_t x2_len = (x_len > 2*third) ? x_len - 2*third : 0;

  const mp_limb *x0 = x;
  const mp_limb *x1 = x + third;
  const mp_limb *x2 = x + 2*third;

  size_t eval_len = third + 3;
  size_t prod_len = 2 * eval_len + 16;

  size_t offset = 0;
  mp_limb *v1_x = scratch + offset; offset += eval_len;
  mp_limb *vm1_x = scratch + offset; offset += eval_len;
  mp_limb *v2_x = scratch + offset; offset += eval_len;

  mp_limb *w0 = scratch + offset; offset += prod_len;
  mp_limb *w1 = scratch + offset; offset += prod_len;
  mp_limb *wm1 = scratch + offset; offset += prod_len;
  mp_limb *w2 = scratch + offset; offset += prod_len;
  mp_limb *winf = scratch + offset; offset += prod_len;

  mp_limb *recursive_scratch = scratch + offset;

  size_t v1_x_len, vm1_x_len, v2_x_len;
  (void)mpn_toom3_eval(v1_x, &v1_x_len, vm1_x, &vm1_x_len,
                       v2_x, &v2_x_len, eval_len,
                       x0, x0_len, x1, x1_len, x2, x2_len);

  /* Pointwise squaring (5 recursive calls) */
  mpn_zero(w0, 5 * prod_len);

  mpz_sqr_toom3(ctx, w0, x0, x0_len, recursive_scratch);
  mpz_sqr_toom3(ctx, w1, v1_x, v1_x_len, recursive_scratch);
  mpz_sqr_toom3(ctx, wm1, vm1_x, vm1_x_len, recursive_scratch);
  mpz_sqr_toom3(ctx, w2, v2_x, v2_x_len, recursive_scratch);
  if (x2_len > 0) {
    mpz_sqr_toom3(ctx, winf, x2, x2_len, recursive_scratch);
  }

  mpn_toom3_interp(result, n, third, prod_len, w0, w1, wm1, w2, winf,
                   0, recursive_scratch);
}

/*
 * Check if mpz is "all ones" pattern (2^n - 1).
 * For such a number:
 *   - All limbs except possibly the top one equal DIG_MASK
 *   - The top limb equals (1 << k) - 1 for some k in 1..DIG_SIZE
 * Returns the bit count n if all-ones, 0 otherwise.
 */
static size_t
mpz_all_ones_p(mpz_t *x)
{
  if (x->sn <= 0 || x->sz == 0) return 0;

  /* Check all but top limb */
  for (size_t i = 0; i + 1 < x->sz; i++) {
    if (x->p[i] != DIG_MASK) return 0;
  }

  /* Check top limb: must be (1 << k) - 1 for some k */
  mp_limb top = x->p[x->sz - 1];
  if (top == 0) return 0;

  /* Check if top is all-ones pattern: (top & (top + 1)) == 0 */
  if ((top & (top + 1)) != 0) return 0;

  /* Count bits in top limb */
  size_t top_bits = 0;
  while (top) { top_bits++; top >>= 1; }

  return (x->sz - 1) * DIG_SIZE + top_bits;
}

/*
 * Check if x is a power of 2 (2^n).
 * Returns n if x = 2^n, or 0 otherwise.
 * This is the "mostly-zero" pattern common in fuzzing tests.
 */
static size_t
mpz_power_of_2_exp(mpz_t *x)
{
  if (x->sn <= 0 || x->sz == 0) return 0;

  /* Top limb must be a power of 2: (v & (v - 1)) == 0 (check first for O(1) reject) */
  mp_limb top = x->p[x->sz - 1];
  if (top == 0 || (top & (top - 1)) != 0) return 0;

  /* All limbs except top must be zero */
  for (size_t i = 0; i + 1 < x->sz; i++) {
    if (x->p[i] != 0) return 0;
  }

  return (x->sz - 1) * DIG_SIZE + (size_t)ctz_limb(top);
}

/* Count set bits in a limb */
static inline int
limb_popcount(mp_limb x)
{
#if defined(__GNUC__) || __has_builtin(__builtin_popcount)
  if (sizeof(mp_limb) == sizeof(unsigned long long))
    return __builtin_popcountll(x);
  else
    return __builtin_popcount(x);
#else
  int count = 0;
  while (x) {
    count++;
    x &= x - 1;  /* Clear lowest set bit */
  }
  return count;
#endif
}

/*
 * Count total set bits in mpz.
 * Returns popcount, or max_count+1 if exceeded (for early exit).
 */
static size_t
mpz_popcount(mpz_t *x, size_t max_count)
{
  if (x->sn <= 0 || x->sz == 0) return 0;

  size_t count = 0;
  for (size_t i = 0; i < x->sz && count <= max_count; i++) {
    count += limb_popcount(x->p[i]);
  }
  return count;
}

/* Maximum bits for sparse multiplication optimization */
#define SPARSE_MAX_BITS 8

/*
 * Check if x is sparse (few bits set) and worth optimizing.
 * Only worthwhile for large numbers where Karatsuba would be used.
 * Returns popcount if sparse and optimizable, 0 otherwise.
 */
static size_t
mpz_sparse_p(mpz_t *x)
{
  if (x->sn <= 0 || x->sz < TOOM3_THRESHOLD) return 0;

  size_t popcount = mpz_popcount(x, SPARSE_MAX_BITS);
  if (popcount > SPARSE_MAX_BITS) return 0;

  return popcount;
}

/*
 * Multiply sparse number by dense number using shift-add.
 * sparse * dense = sum of (dense << bit_position) for each set bit
 *
 * O(k * n) where k = popcount, much faster than Karatsuba when k is small.
 */
struct mpz_mul_sparse_data {
  mpz_ctx_t *ctx;
  mpz_t *w;
  mpz_t *sparse;
  mpz_t *dense;
  mpz_t shifted, temp;  /* cleanup targets */
};

static mrb_value
mpz_mul_sparse_body(mrb_state *mrb, void *userdata)
{
  struct mpz_mul_sparse_data *d = (struct mpz_mul_sparse_data *)userdata;
  mpz_ctx_t *ctx = d->ctx;
  mpz_t *w = d->w;
  mpz_t *sparse = d->sparse;
  mpz_t *dense = d->dense;

  mpz_init(ctx, &d->shifted);
  mpz_init(ctx, &d->temp);
  zero(w);

  for (size_t i = 0; i < sparse->sz; i++) {
    mp_limb limb = sparse->p[i];
    size_t base_bit = i * DIG_SIZE;

    while (limb) {
      /* Find position of lowest set bit */
      int bit = ctz_limb(limb);

      /* Add dense << (base_bit + bit) to result */
      mpz_mul_2exp(ctx, &d->shifted, dense, base_bit + bit);
      mpz_add(ctx, &d->temp, w, &d->shifted);
      mpz_set(ctx, w, &d->temp);

      /* Clear this bit */
      limb &= limb - 1;
    }
  }

  /* Handle sign */
  if (sparse->sn < 0) w->sn = -w->sn;

  return mrb_nil_value();
}

static void
mpz_mul_sparse(mpz_ctx_t *ctx, mpz_t *w, mpz_t *sparse, mpz_t *dense)
{
  if (zero_p(sparse) || uzero_p(sparse) || zero_p(dense) || uzero_p(dense)) {
    zero(w);
    return;
  }
  /* Validate the largest shift (highest set bit of sparse) before allocating
     scratch or result limbs, matching mpz_mul_2exp's limit check. */
  size_t top_shift = mpz_bits(sparse) - 1;
  size_t dense_bits = mpz_bits(dense);
  if ((uint64_t)top_shift > MRB_BIGINT_BIT_LIMIT ||
      (uint64_t)dense_bits > (uint64_t)MRB_BIGINT_BIT_LIMIT - (uint64_t)top_shift) {
    mrb_state *mrb = MPZ_MRB(ctx);
    mrb_raise(mrb, E_RANGE_ERROR, "shift width too large");
  }
  struct mpz_mul_sparse_data d = {ctx, w, sparse, dense, {0,0,0}, {0,0,0}};
  mrb_value exc;
  MRB_ENSURE(MPZ_MRB(ctx), exc, mpz_mul_sparse_body, &d) {
    /* Cleanup always runs (mpz_clear is safe on zero-initialized mpz_t) */
    mpz_clear(ctx, &d.shifted);
    mpz_clear(ctx, &d.temp);
  }
}

/*
 * Multiply two "all ones" numbers using algebraic identity:
 * (2^n - 1) * (2^m - 1) = 2^(n+m) - 2^n - 2^m + 1
 *
 * For squaring (n == m):
 * (2^n - 1)^2 = 2^(2n) - 2^(n+1) + 1
 *
 * This is O(n) instead of O(n^1.585) for Karatsuba.
 */
struct mpz_mul_all_ones_data {
  mpz_ctx_t *ctx;
  mpz_t *w;
  size_t n, m;
  mpz_t a, b;  /* cleanup targets */
};

static mrb_value
mpz_mul_all_ones_body(mrb_state *mrb, void *userdata)
{
  struct mpz_mul_all_ones_data *d = (struct mpz_mul_all_ones_data *)userdata;
  mpz_ctx_t *ctx = d->ctx;
  mpz_t *w = d->w;
  size_t n = d->n, m = d->m;

  /* General: (2^n - 1) * (2^m - 1) = 2^(n+m) - 2^n - 2^m + 1 */
  mpz_init(ctx, &d->a);
  mpz_init(ctx, &d->b);

  /* Start with 2^(n+m) */
  mpz_set_int(ctx, &d->a, 1);
  mpz_mul_2exp(ctx, w, &d->a, n+m);

  /* Subtract 2^n */
  mpz_set_int(ctx, &d->a, 1);
  mpz_mul_2exp(ctx, &d->a, &d->a, n);
  mpz_sub(ctx, w, w, &d->a);

  /* Subtract 2^m */
  mpz_set_int(ctx, &d->b, 1);
  mpz_mul_2exp(ctx, &d->b, &d->b, m);
  mpz_sub(ctx, w, w, &d->b);

  /* Add 1 */
  mpz_add_int(ctx, w, 1);

  return mrb_nil_value();
}

static void
mpz_mul_all_ones(mpz_ctx_t *ctx, mpz_t *w, size_t n, size_t m)
{
  if (n == m && n >= 2 && n <= (SIZE_MAX - DIG_SIZE) / 2) {
    /* Squaring: (2^n - 1)^2 = 2^(2n) - 2^(n+1) + 1.
       Bit 0 is 1, bits 1..n are 0, bits (n+1)..(2n-1) are 1.
       Construct directly so near-limit inputs never allocate 2^(2n). */
    size_t total_bits = 2 * n;
    size_t nlimbs = (total_bits + DIG_SIZE - 1) / DIG_SIZE;
    mpz_t y;
    mpz_init_heap(ctx, &y, nlimbs);
    y.p[0] = 1;
    size_t lo_limb = (n + 1) / DIG_SIZE;
    size_t lo_bit = (n + 1) % DIG_SIZE;
    size_t hi_limb = (total_bits - 1) / DIG_SIZE;
    size_t hi_bit = (total_bits - 1) % DIG_SIZE;
    mp_limb lo_mask = (mp_limb)(DIG_MASK << lo_bit);
    mp_limb hi_mask = (mp_limb)(DIG_MASK >> (DIG_SIZE - 1 - hi_bit));
    if (lo_limb == hi_limb) {
      y.p[lo_limb] |= lo_mask & hi_mask;
    }
    else {
      y.p[lo_limb] |= lo_mask;
      for (size_t i = lo_limb + 1; i < hi_limb; i++) {
        y.p[i] = DIG_MASK;
      }
      y.p[hi_limb] = hi_mask;
    }
    y.sn = 1;
    mpz_move(ctx, w, &y);
    return;
  }
  struct mpz_mul_all_ones_data d = {ctx, w, n, m, {0,0,0}, {0,0,0}};
  mrb_value exc;
  MRB_ENSURE(MPZ_MRB(ctx), exc, mpz_mul_all_ones_body, &d) {
    /* Cleanup always runs (mpz_clear is safe on zero-initialized mpz_t) */
    mpz_clear(ctx, &d.a);
    mpz_clear(ctx, &d.b);
  }
}

/* w = u^2 (squaring - faster than general multiplication) */
static void
mpz_sqr(mpz_ctx_t *ctx, mpz_t *ww, mpz_t *u)
{
  if (zero_p(u)) {
    zero(ww);
    return;
  }

  if (u->sz >= KARATSUBA_THRESHOLD) {
    /* Fast path for power of 2: (2^n)^2 = 2^(2n).
       Set the single bit directly so near-limit powers of 2 (such as
       mpz_sqrt's final check) do not hit mpz_mul_2exp's shift-width limit. */
    size_t u_pow2 = mpz_power_of_2_exp(u);
    if (u_pow2 && u_pow2 <= (SIZE_MAX - DIG_SIZE) / 2) {
      size_t bit = 2 * u_pow2;
      size_t digs = bit / DIG_SIZE;
      size_t bs = bit % DIG_SIZE;
      mpz_t y;
      mpz_init_heap(ctx, &y, digs + 1);
      y.p[digs] = (mp_limb)1 << bs;
      y.sn = 1;
      mpz_move(ctx, ww, &y);
      return;
    }

    /* Fast path for all-ones: (2^n - 1)^2 = 2^(2n) - 2^(n+1) + 1 */
    size_t u_ones = mpz_all_ones_p(u);
    if (u_ones) {
      mpz_mul_all_ones(ctx, ww, u_ones, u_ones);
      return;
    }
  }

  /* Use schoolbook squaring for small numbers (reuse ww, skip redundant zeroing) */
  if (!should_use_toom3(u->sz)) {
    mrb_assert(ww != u && ww->p != u->p);
    size_t w_sz = 2 * u->sz;
    if (!ww->p) {
      mpz_alloc_heap_uninit(ctx, ww, w_sz);
    }
    else {
      mpz_realloc(ctx, ww, w_sz);
    }
    mpz_sqr_basic_limbs(ww->p, u->p, u->sz);
    ww->sz = w_sz;
    ww->sn = 1;  /* Square is always positive */
    trim(ww);
    return;
  }

  /*
   * Toom-3 squaring: use optimized squaring for large numbers.
   * Toom-3 writes at offset 4*third with products up to 2*(third+3)+16 limbs.
   * Maximum write position: 4*n/3 + 2*n/3 + 22 = 2*n + 22.
   * Add extra space to prevent buffer overflow.
   */
  size_t result_size = 2 * u->sz + 24;
  mpz_realloc(ctx, ww, result_size);

  size_t scratch_size = toom3_sqr_scratch_size(u->sz);
  scratch_size += (scratch_size >> 3) + 16;
  size_t pool_state = pool_save(ctx);
  mp_limb *scratch = NULL;

  if (MPZ_HAS_POOL(ctx)) {
    scratch = pool_alloc(MPZ_POOL(ctx), scratch_size);
  }

  if (scratch) {
    mpz_sqr_toom3(ctx, ww->p, u->p, u->sz, scratch);
    pool_restore(ctx, pool_state);
  }
  else {
    scratch = temp_alloc(ctx, NULL, scratch_size);
    mpz_sqr_toom3(ctx, ww->p, u->p, u->sz, scratch);
    temp_free(ctx, scratch);
  }

  ww->sz = result_size;
  ww->sn = 1;  /* Square is always positive */
  trim(ww);
}

/*
 * Balance multiplication for asymmetric operands.
 * When one operand is much larger than the other (max >= 2*min),
 * split the larger into chunks of size equal to the smaller,
 * multiply each chunk, and combine with shifts.
 */
static void
mpz_mul_balance(mpz_ctx_t *ctx, mpz_t *ww, mpz_t *a, mpz_t *b)
{
  /* Ensure 'a' is the larger operand */
  if (a->sz < b->sz) {
    mpz_t *t = a; a = b; b = t;
  }

  size_t bsize = b->sz;             /* chunk size = smaller operand size */
  size_t result_len = a->sz + b->sz;

  size_t pool_state = pool_save(ctx);
  mpz_t tmp, result;
  mpz_init_heap(ctx, &result, result_len);
  mpz_init(ctx, &tmp);

  /* View b with positive sign so partial products are always non-negative */
  mpz_t b_pos = { b->p, 1, b->sz };

  for (size_t j = 0; j < a->sz; j += bsize) {
    size_t chunk_len = (a->sz - j < bsize) ? (a->sz - j) : bsize;
    mpz_t chunk = { a->p + j, 1, chunk_len };
    trim(&chunk);

    if (!zero_p(&chunk)) {
      /* Multiply chunk * |b| and accumulate directly at offset j */
      mpz_mul(ctx, &tmp, &chunk, &b_pos);
      if (!zero_p(&tmp)) {
        limb_add_at(result.p, result_len, tmp.p, tmp.sz, j);
      }
    }
  }

  /* Apply sign: result sign = a->sn * b->sn */
  result.sz = result_len;
  result.sn = a->sn * b->sn;
  trim(&result);

  mpz_move(ctx, ww, &result);
  mpz_clear(ctx, &tmp);
  pool_restore(ctx, pool_state);
}

/* w = u * v */
static void
mpz_mul(mpz_ctx_t *ctx, mpz_t *ww, mpz_t *u, mpz_t *v)
{
  if (zero_p(u) || zero_p(v)) {
    zero(ww);
    return;
  }

  /* Fast path for squaring: u * u uses optimized squaring algorithm */
  if (u == v || (u->p == v->p && u->sz == v->sz && u->sn == v->sn)) {
    mpz_sqr(ctx, ww, u);
    return;
  }

  size_t min_sz = (u->sz < v->sz) ? u->sz : v->sz;
  size_t max_sz = (u->sz > v->sz) ? u->sz : v->sz;

  /* Skip special-case scans when both operands are small (schoolbook is faster),
     while keeping them for unbalanced pairs like large * 2^k. */
  if (max_sz >= KARATSUBA_THRESHOLD) {
    /* Fast path for "all ones" numbers (2^n - 1) */
    size_t u_ones = mpz_all_ones_p(u);
    size_t v_ones = mpz_all_ones_p(v);
    if (u_ones && v_ones) {
      mpz_mul_all_ones(ctx, ww, u_ones, v_ones);
      return;
    }

    /* Fast path: (2^n - 1) * y = (y << n) - y */
    if (u_ones && u_ones >= TOOM3_THRESHOLD * DIG_SIZE) {
      mpz_t shifted;
      mpz_init(ctx, &shifted);
      mpz_mul_2exp(ctx, &shifted, v, u_ones);
      mpz_sub(ctx, ww, &shifted, v);
      mpz_clear(ctx, &shifted);
      return;
    }
    if (v_ones && v_ones >= TOOM3_THRESHOLD * DIG_SIZE) {
      mpz_t shifted;
      mpz_init(ctx, &shifted);
      mpz_mul_2exp(ctx, &shifted, u, v_ones);
      mpz_sub(ctx, ww, &shifted, u);
      mpz_clear(ctx, &shifted);
      return;
    }

    /* Fast path for power of 2: x * 2^n = x << n */
    size_t u_pow2 = mpz_power_of_2_exp(u);
    if (u_pow2) {
      mpz_mul_2exp(ctx, ww, v, u_pow2);
      return;
    }
    size_t v_pow2 = mpz_power_of_2_exp(v);
    if (v_pow2) {
      mpz_mul_2exp(ctx, ww, u, v_pow2);
      return;
    }

    /* Fast path for sparse numbers (few bits set): use shift-add */
    size_t u_sparse = mpz_sparse_p(u);
    if (u_sparse) {
      mpz_mul_sparse(ctx, ww, u, v);
      return;
    }
    size_t v_sparse = mpz_sparse_p(v);
    if (v_sparse) {
      mpz_mul_sparse(ctx, ww, v, u);
      return;
    }
  }

  /*
   * Balance multiplication for highly asymmetric operands.
   * When max >= 2*min and the smaller is above Karatsuba threshold,
   * split the larger operand into chunks for better efficiency.
   */
  if (max_sz >= 2 * min_sz && should_use_karatsuba(min_sz)) {
    mpz_mul_balance(ctx, ww, u, v);
    return;
  }

  /*
   * Use schoolbook for small operands below Karatsuba threshold.
   */
  if (!should_use_karatsuba(min_sz)) {
    mpz_mul_basic(ctx, ww, u, v);
    return;
  }

  /*
   * Karatsuba for medium-sized operands (KARATSUBA_THRESHOLD <= min_sz < TOOM3_THRESHOLD).
   */
  if (!should_use_toom3(min_sz)) {
    size_t result_size = u->sz + v->sz;
    mpz_realloc(ctx, ww, result_size);

    size_t scratch_size = karatsuba_scratch_size(max_sz);
    scratch_size += (scratch_size >> 3) + 16;  /* safety margin */
    size_t pool_state = pool_save(ctx);
    mp_limb *scratch = NULL;

    if (MPZ_HAS_POOL(ctx)) {
      scratch = pool_alloc(MPZ_POOL(ctx), scratch_size);
    }

    if (scratch) {
      mpz_mul_karatsuba_limbs(ww->p, u->p, u->sz, v->p, v->sz, scratch);
      pool_restore(ctx, pool_state);
    }
    else {
      scratch = temp_alloc(ctx, NULL, scratch_size);
      mpz_mul_karatsuba_limbs(ww->p, u->p, u->sz, v->p, v->sz, scratch);
      temp_free(ctx, scratch);
    }

    ww->sz = result_size;
    ww->sn = u->sn * v->sn;
    trim(ww);
    return;
  }

  /*
   * Toom-3 writes at offset 4*third with products up to 2*(third+3)+16 limbs.
   * Maximum write position: 4*n/3 + 2*n/3 + 22 = 2*n + 22, where n = max size.
   * Use 2*max_sz (not u->sz + v->sz) because third is based on max.
   */
  size_t result_size = 2 * max_sz + 24;
  mpz_realloc(ctx, ww, result_size);

  size_t scratch_size = toom3_scratch_size(max_sz);
  /* Add safety margin proportional to scratch size. */
  scratch_size += (scratch_size >> 3) + 16;
  size_t pool_state = pool_save(ctx);
  mp_limb *scratch = NULL;

  if (MPZ_HAS_POOL(ctx)) {
    scratch = pool_alloc(MPZ_POOL(ctx), scratch_size);
  }

  if (scratch) {
    mpz_mul_toom3(ctx, ww->p, u->p, u->sz, v->p, v->sz, scratch);
    pool_restore(ctx, pool_state);
  }
  else {
    /* Fallback to heap allocation for scratch space if pool fails */
    scratch = temp_alloc(ctx, NULL, scratch_size);
    mpz_mul_toom3(ctx, ww->p, u->p, u->sz, v->p, v->sz, scratch);
    temp_free(ctx, scratch);
  }

  ww->sz = result_size;
  ww->sn = u->sn * v->sn;
  trim(ww);
}

/* number of leading zero bits in digit */
static int
lzb(mp_limb x)
{
  if (x == 0) return 0;
#if (defined(__GNUC__) || __has_builtin(__builtin_clz))
  if (sizeof(mp_limb) == sizeof(int64_t))
    return __builtin_clzll(x);
  else if (sizeof(mp_limb) == sizeof(int32_t))
    return __builtin_clz(x);
#endif

  int j=0;

  for (mp_limb i = ((mp_limb)1 << (DIG_SIZE-1)); i && !(x&i); j++,i>>=1)
    ;
  return j;
}

/*
 * mpn-style low-level shift functions.
 * These operate directly on limb arrays without mpz_t overhead.
 */

/*
 * Right shift limb array by cnt bits (0 < cnt < DIG_SIZE).
 * rp[0..n-1] = ap[0..n-1] >> cnt
 * Returns the bits shifted out from the low end.
 * Supports in-place operation (rp == ap).
 *
 * Processing order: LOW to HIGH
 * - rp[i] depends on ap[i] and ap[i+1]
 * - Writing rp[i] doesn't affect ap[i+1], so in-place is safe
 */
static mp_limb
mpn_rshift(mp_limb *rp, const mp_limb *ap, size_t n, unsigned int cnt)
{
  mp_limb shifted_out;
  size_t i;

  mrb_assert(cnt > 0 && cnt < DIG_SIZE);

  shifted_out = (ap[0] << (DIG_SIZE - cnt)) & DIG_MASK;

  for (i = 0; i < n - 1; i++) {
    rp[i] = ((ap[i] >> cnt) | (ap[i + 1] << (DIG_SIZE - cnt))) & DIG_MASK;
  }
  rp[n - 1] = (ap[n - 1] >> cnt) & DIG_MASK;

  return shifted_out;
}

/*
 * Left shift limb array by cnt bits (0 < cnt < DIG_SIZE).
 * rp[0..n-1] = ap[0..n-1] << cnt (lower n limbs)
 * Returns the bits shifted out from the high end (carry).
 * Supports in-place operation (rp == ap).
 *
 * Processing order: HIGH to LOW
 * - rp[i] depends on ap[i] and ap[i-1]
 * - Writing rp[i] doesn't affect ap[i-1], so in-place is safe
 */
static mp_limb
mpn_lshift(mp_limb *rp, const mp_limb *ap, size_t n, unsigned int cnt)
{
  mp_limb carry;
  size_t i;

  mrb_assert(cnt > 0 && cnt < DIG_SIZE);

  carry = (ap[n - 1] >> (DIG_SIZE - cnt)) & DIG_MASK;

  for (i = n - 1; i > 0; i--) {
    rp[i] = ((ap[i] << cnt) | (ap[i - 1] >> (DIG_SIZE - cnt))) & DIG_MASK;
  }
  rp[0] = (ap[0] << cnt) & DIG_MASK;

  return carry;
}

/*
 * Add two limb arrays of the same size.
 * rp[0..n-1] = ap[0..n-1] + bp[0..n-1]
 * Returns carry (0 or 1).
 * Supports in-place operation (rp == ap or rp == bp).
 */
static inline mp_limb
mpn_add_n(mp_limb *rp, const mp_limb *ap, const mp_limb *bp, size_t n)
{
  mp_dbl_limb carry = 0;

  for (size_t i = 0; i < n; i++) {
    carry += (mp_dbl_limb)ap[i] + (mp_dbl_limb)bp[i];
    rp[i] = LOW(carry);
    carry = HIGH(carry);
  }
  return (mp_limb)carry;
}

/*
 * Add two limb arrays of different sizes.
 * rp[0..an-1] = ap[0..an-1] + bp[0..bn-1]
 * Precondition: an >= bn
 * Returns carry (0 or 1).
 * Supports in-place operation (rp == ap).
 */
static mp_limb
mpn_add(mp_limb *rp, const mp_limb *ap, size_t an, const mp_limb *bp, size_t bn)
{
  mp_limb carry;
  size_t i;

  mrb_assert(an >= bn);

  /* Add overlapping part */
  carry = mpn_add_n(rp, ap, bp, bn);

  /* Propagate carry only while non-zero */
  for (i = bn; i < an && carry; i++) {
    mp_dbl_limb sum = (mp_dbl_limb)ap[i] + carry;
    rp[i] = LOW(sum);
    carry = (mp_limb)HIGH(sum);
  }
  if (i < an && rp != ap) {
    mpn_copyi(rp + i, ap + i, an - i);
  }
  return carry;
}

/*
 * Subtract two limb arrays of the same size.
 * rp[0..n-1] = ap[0..n-1] - bp[0..n-1]
 * Returns borrow (0 or 1).
 * Supports in-place operation (rp == ap).
 */
static inline mp_limb
mpn_sub_n(mp_limb *rp, const mp_limb *ap, const mp_limb *bp, size_t n)
{
  mp_limb borrow = 0;

  for (size_t i = 0; i < n; i++) {
    mp_dbl_limb diff = (mp_dbl_limb)ap[i] - (mp_dbl_limb)bp[i] - borrow;
    rp[i] = (mp_limb)diff;
    borrow = (mp_limb)(diff >> (sizeof(mp_dbl_limb) * 8 - 1));
  }
  return borrow;
}

/*
 * Subtract two limb arrays of different sizes.
 * rp[0..an-1] = ap[0..an-1] - bp[0..bn-1]
 * Precondition: an >= bn and ap >= bp (result is non-negative)
 * Returns borrow (0 or 1, should be 0 if precondition met).
 * Supports in-place operation (rp == ap).
 */
static mp_limb
mpn_sub(mp_limb *rp, const mp_limb *ap, size_t an, const mp_limb *bp, size_t bn)
{
  mp_limb borrow;
  size_t i;

  mrb_assert(an >= bn);

  /* Subtract overlapping part */
  borrow = mpn_sub_n(rp, ap, bp, bn);

  /* Propagate borrow only while non-zero */
  for (i = bn; i < an && borrow; i++) {
    mp_dbl_limb diff = (mp_dbl_limb)ap[i] - borrow;
    rp[i] = (mp_limb)diff;
    borrow = (mp_limb)(diff >> (sizeof(mp_dbl_limb) * 8 - 1));
  }
  if (i < an && rp != ap) {
    mpn_copyi(rp + i, ap + i, an - i);
  }
  return borrow;
}

/* c1 = a>>n */
/* n must be < DIG_SIZE */
static void
urshift(mpz_ctx_t *ctx, mpz_t *c1, mpz_t *a, size_t n)
{
  mrb_assert(n < DIG_SIZE);

  if (n == 0) {
    mpz_set(ctx, c1, a);
    trim(c1);
  }
  else if (uzero_p(a)) {
    zero(c1);
  }
  else {
    mpz_realloc(ctx, c1, a->sz);
    mpn_rshift(c1->p, a->p, a->sz, (unsigned int)n);
    c1->sz = a->sz;
    trim(c1);
  }
}

/* Subtract-multiply: rp[0..n-1] -= s1p[0..n-1] * limb; return borrow (0..B-1) */
static inline mp_limb
mpn_submul_1(mp_limb *rp, const mp_limb *s1p, size_t n, mp_limb limb)
{
  mp_limb borrow = 0;

  for (size_t i = 0; i < n; i++) {
    mp_dbl_limb prod = (mp_dbl_limb)s1p[i] * limb + borrow;
    mp_limb low = (mp_limb)prod;
    mp_limb hi = (mp_limb)(prod >> DIG_SIZE);
    mp_limb r = rp[i];
    rp[i] = r - low;
    borrow = hi + (r < low);
  }

  return borrow;
}

/* Fast division by single limb; q and/or r may be NULL. Returns 1 if remainder != 0. */
static int
div_limb(mpz_ctx_t *ctx, mpz_t *q, mpz_t *r, mpz_t *x, mp_limb d)
{
  mrb_state *mrb = MPZ_MRB(ctx);

  if (d == 0) {
    mrb_raise(mrb, E_ZERODIV_ERROR, "divided by 0");
  }

  if (zero_p(x) || x->sz == 0) {
    if (q) zero(q);
    if (r) zero(r);
    return 0;
  }

  /* Power-of-2 divisor optimization */
  if ((d & (d - 1)) == 0) {
    int shift = ctz_limb(d);

    mp_limb rem = x->p[0] & (d - 1);

    if (q) {
      if (shift == 0) {
        mpz_set(ctx, q, x);
        trim(q);
        q->sn = (q->sz == 0) ? 0 : 1;
      }
      else {
        size_t xsz = x->sz;
        mpz_realloc(ctx, q, xsz);
        mpn_rshift(q->p, x->p, xsz, (unsigned int)shift);
        q->sz = xsz;
        trim(q);
        q->sn = (q->sz == 0) ? 0 : 1;
      }
    }

    if (r) {
      if (rem == 0) {
        zero(r);
      }
      else {
        mpz_realloc(ctx, r, 1);
        r->p[0] = rem;
        r->sz = 1;
        r->sn = 1;
      }
    }
    return rem != 0;
  }

  /* Single-limb dividend, single-limb divisor */
  if (x->sz == 1) {
    mp_limb xv = x->p[0];
    mp_limb qv = xv / d;
    mp_limb rv = xv % d;

    if (q) {
      if (qv == 0) {
        zero(q);
      }
      else {
        mpz_realloc(ctx, q, 1);
        q->p[0] = qv;
        q->sz = 1;
        q->sn = 1;
      }
    }
    if (r) {
      if (rv == 0) {
        zero(r);
      }
      else {
        mpz_realloc(ctx, r, 1);
        r->p[0] = rv;
        r->sz = 1;
        r->sn = 1;
      }
    }
    return rv != 0;
  }

  /* Multi-limb dividend, single-limb divisor */
  size_t n = x->sz;
  mp_dbl_limb remainder = 0;

  if (q) {
    mpz_realloc(ctx, q, n);
    for (size_t i = n; i > 0; i--) {
      remainder = (remainder << DIG_SIZE) + x->p[i - 1];
      q->p[i - 1] = (mp_limb)(remainder / d);
      remainder %= d;
    }
    q->sz = n;
    trim(q);
    q->sn = (q->sz == 0) ? 0 : 1;
  }
  else {
    for (size_t i = n; i > 0; i--) {
      remainder = (remainder << DIG_SIZE) + x->p[i - 1];
      remainder %= d;
    }
  }

  if (r) {
    if (remainder == 0) {
      zero(r);
    }
    else {
      mpz_realloc(ctx, r, 1);
      r->p[0] = (mp_limb)remainder;
      r->sz = 1;
      r->sn = 1;
    }
  }
  return remainder != 0;
}

/* Unsigned division: qq = floor(|xx| / |yy|), rr = |xx| mod |yy|.
 * Either qq or rr may be NULL when only one output is needed.
 * Returns 1 if the remainder is non-zero, 0 otherwise. */
static int
udiv(mpz_ctx_t *ctx, mpz_t *qq, mpz_t *rr, mpz_t *xx, mpz_t *yy)
{
  /* Handle simple cases */
  int cmp = ucmp(xx, yy);
  if (cmp == 0) {
    if (qq) mpz_set_int(ctx, qq, 1);
    if (rr) zero(rr);
    return 0;
  }
  else if (cmp < 0) {
    int nonzero = !uzero_p(xx);
    if (rr && rr != xx) mpz_set(ctx, rr, xx);
    if (qq) zero(qq);
    return nonzero;
  }

  mrb_assert(yy->sn != 0);      /* divided by zero */
  mrb_assert(yy->sz > 0);       /* divided by zero */
  mrb_assert(!uzero_p(yy));     /* divided by zero */

  size_t yd = digits(yy);
  /* Fast path for single-limb divisor */
  if (yd == 1) {
    return div_limb(ctx, qq, rr, xx, yy->p[0]);
  }

  size_t xd = digits(xx);
  mrb_assert(xd >= yd);

  size_t max_mpz_size = SIZE_MAX / sizeof(mp_limb);
  if (xd + 1 > max_mpz_size) {
    mrb_state *mrb = MPZ_MRB(ctx);
    mrb_raise(mrb, E_RUNTIME_ERROR, "bigint size too large");
  }

  /* Allocate normalized buffers in pool (falling back to heap if needed) */
  size_t pool_state = pool_save(ctx);
  mpz_t q, x, y;
  if (qq) {
    mpz_init_temp(ctx, &q, xd - yd + 1);
  }
  mpz_init_temp(ctx, &x, xd + 1);
  mpz_init_temp(ctx, &y, yd);

  size_t ns = lzb(yy->p[yd - 1]);
  if (ns > 0) {
    x.p[xd] = mpn_lshift(x.p, xx->p, xd, (unsigned int)ns);
    mpn_lshift(y.p, yy->p, yd, (unsigned int)ns);
  }
  else {
    mpn_copyi(x.p, xx->p, xd);
    x.p[xd] = 0;
    mpn_copyi(y.p, yy->p, yd);
  }
  x.sz = xd + 1;
  y.sz = yd;

  /* Core Knuth Algorithm D division loop */
  mp_dbl_limb z = y.p[yd - 1];
  mp_dbl_limb y_second = y.p[yd - 2];
  mrb_assert(z != 0);

  for (size_t j = xd - yd;; j--) {
    mp_dbl_limb qhat;
    mp_dbl_limb rhat;

    if (x.p[j + yd] >= z) {
      qhat = (mp_dbl_limb)DIG_MASK;
      rhat = (mp_dbl_limb)x.p[j + yd - 1] + z;
    }
    else {
      mp_dbl_limb dividend_val = ((mp_dbl_limb)x.p[j + yd] << DIG_SIZE) + x.p[j + yd - 1];
      qhat = dividend_val / z;
      rhat = dividend_val % z;
    }

    /* Knuth Algorithm D qhat refinement (2-limb check) */
    mp_limb x_third = x.p[j + yd - 2];
    while (rhat < DIG_BASE && qhat * y_second > (rhat << DIG_SIZE) + x_third) {
      qhat--;
      rhat += z;
    }

    if (qhat > 0) {
      mp_limb borrow = mpn_submul_1(x.p + j, y.p, yd, (mp_limb)qhat);
      if (borrow > x.p[j + yd]) {
        /* qhat was 1 too large: add back y */
        x.p[j + yd] -= borrow;
        qhat--;
        mp_limb carry = mpn_add_n(x.p + j, x.p + j, y.p, yd);
        x.p[j + yd] += carry;
      }
      else {
        x.p[j + yd] -= borrow;
      }
    }

    if (qq) {
      q.p[j] = (mp_limb)qhat;
    }
    if (j == 0) break;
  }

  x.sz = yd;
  int rem_nonzero = !uzero_p(&x);
  if (rr) {
    if (rem_nonzero) {
      x.sn = 1;
      urshift(ctx, rr, &x, ns);
      rr->sn = (rr->sz == 0) ? 0 : 1;
    }
    else {
      zero(rr);
    }
  }
  if (qq) {
    q.sz = xd - yd + 1;
    q.sn = 1;
    trim(&q);
    mpz_move(ctx, qq, &q);
    mpz_clear(ctx, &q);
  }
  mpz_clear(ctx, &x);
  mpz_clear(ctx, &y);
  pool_keep(ctx, &pool_state, qq);
  pool_keep(ctx, &pool_state, rr);
  pool_restore(ctx, pool_state);
  return rem_nonzero;
}

static void
mpz_mdiv(mpz_ctx_t *ctx, mpz_t *q, mpz_t *x, mpz_t *y)
{
  short sn1 = x->sn, sn2 = y->sn, qsign;

  if (zero_p(x)) {
    mpz_set_int(ctx, q, 0);
    return;
  }
  int rem_nonzero = udiv(ctx, q, NULL, x, y);
  qsign = q->sn = sn1 * sn2;
  if (uzero_p(q))
    q->sn = 0;
  /* now if r != 0 and q < 0 we need to round q towards -inf */
  if (rem_nonzero && qsign < 0) {
    /* add 1 to magnitude */
    mpz_add_int(ctx, q, 1);
    /* force negative sign in case the value of q was zero before rounding */
    q->sn = -1;
  }
}

static void
mpz_mmod(mpz_ctx_t *ctx, mpz_t *r, mpz_t *x, mpz_t *y)
{
  short sn1 = x->sn, sn2 = y->sn, sn3;

  if (sn1 == 0) {
    zero(r);
    return;
  }
  udiv(ctx, NULL, r, x, y);
  if (uzero_p(r)) {
    r->sn = 0;
    return;
  }
  sn3 = sn1 * sn2;
  if (sn3 > 0)
    r->sn = sn1;
  else if (sn1 < 0 && sn2 > 0) {
    r->sn = 1;
    mpz_sub(ctx, r, y, r);
  }
  else {
    r->sn = 1;
    mpz_add(ctx, r, y, r);
  }
}

static void
mpz_mdivmod(mpz_ctx_t *ctx, mpz_t *q, mpz_t *r, mpz_t *x, mpz_t *y)
{
  short sn1 = x->sn, sn2 = y->sn, qsign;

  if (sn1 == 0) {
    zero(q);
    zero(r);
    return;
  }
  udiv(ctx, q, r, x, y);
  qsign = q->sn = sn1 * sn2;
  if (uzero_p(r)) {
    /* q != 0, since q=r=0 would mean x=0, which was tested above */
    r->sn = 0;
    return;
  }
  if (q->sn > 0)
    r->sn = sn1;
  else if (sn1 < 0 && sn2 > 0) {
    r->sn = 1;
    mpz_sub(ctx, r, y, r);
  }
  else {
    r->sn = 1;
    mpz_add(ctx, r, y, r);
  }
  if (uzero_p(q))
    q->sn = 0;
  /* now if r != 0 and q < 0 we need to round q towards -inf */
  if (!uzero_p(r) && qsign < 0) {
    /* add 1 to magnitude */
    mpz_add_int(ctx, q, 1);
    /* force negative sign in case the value of q was zero before rounding */
    q->sn = -1;
  }
}

/* Forward declarations for Barrett reduction functions */
static void mpz_barrett_mu(mpz_ctx_t *ctx, mpz_t *mu, mpz_t *m);
static void mpz_barrett_reduce(mpz_ctx_t *ctx, mpz_t *r, mpz_t *x, mpz_t *m, mpz_t *mu);

static void
mpz_mod(mpz_ctx_t *ctx, mpz_t *r, mpz_t *x, mpz_t *y)
{
  short sn = x->sn;

  if (zero_p(x)) {
    zero(r);
    return;
  }

  udiv(ctx, NULL, r, x, y);
  r->sn = sn;
  if (uzero_p(r))
    r->sn = 0;
}

static mrb_int
mpz_cmp(mpz_t *x, mpz_t *y)
{
  if (x->sn < 0 && y->sn > 0)
    return (-1);
  if (x->sn > 0 && y->sn < 0)
    return 1;
  int abscmp=ucmp(x, y);
  if (x->sn >=0 && y->sn >=0)
    return abscmp;
  return (-abscmp);          // if (x->sn <=0 && y->sn <=0)
}

/* 2<=base<=36 - this overestimates the optimal value, which is OK */
static size_t
mpz_sizeinbase(mpz_t *x, mrb_int base)
{
  size_t i, j;

  size_t bits = digits(x) * DIG_SIZE;
  mrb_assert(2 <= base && base <= 36);

  if (zero_p(x) || x->sz == 0) return 0;
  for (j=0,i=1; i<=(size_t)base; i*=2,j++)
    ;
  return bits/(j-1)+1;
}

/* x = x * mult + add (only called from mpz_init_set_str) */
/*   assumes x is non-negative and mult > 0               */
static void
mpz_mul_add_limb(mpz_ctx_t *ctx, mpz_t *x, mp_limb mult, mp_limb add)
{
  if (zero_p(x) || x->sz == 0) {
    if (add != 0) {
      mpz_realloc(ctx, x, 1);
      x->p[0] = add;
      x->sz = 1;
      x->sn = 1;
    }
    return;
  }

  size_t x_sz = x->sz;
  mp_dbl_limb cc = add;

  for (size_t i = 0; i < x_sz; i++) {
    cc += (mp_dbl_limb)x->p[i] * mult;
    x->p[i] = (mp_limb)cc;
    cc >>= DIG_SIZE;
  }

  if (cc) {
    mpz_realloc(ctx, x, x_sz + 1);
    x->p[x_sz] = (mp_limb)cc;
    x->sz = x_sz + 1;
  }

  x->sn = 1;
}

/* Decode ASCII digit character for given base, or return -1 if invalid */
static inline int
char_to_digit(char c, mrb_int base)
{
  int k;
  if (c >= '0' && c <= '9')
    k = c - '0';
  else if (c >= 'A' && c <= 'Z')
    k = c - 'A' + 10;
  else if (c >= 'a' && c <= 'z')
    k = c - 'a' + 10;
  else
    return -1;
  return (k < base) ? k : -1;
}

/* Forward declarations and constants for decimal base conversion */
#ifdef MRB_NO_MPZ64BIT
#define DECIMAL_BASE_CONV 10000UL      /* 10^4 for 16-bit limbs */
#define DECIMAL_DIGITS_CONV 4
#else
#define DECIMAL_BASE_CONV 1000000000UL /* 10^9 for 32-bit limbs */
#define DECIMAL_DIGITS_CONV 9
#endif

#define DC_SET_STR_THRESHOLD 128

static size_t mpz_str_to_decimal(const char *s, mrb_int len, mp_limb *decimal_out);
static size_t mpz_decimal_to_binary(const mp_limb *decimal, size_t decimal_size, mp_limb *limbs_out);
static void mpz_decimal_to_binary_dc(mpz_ctx_t *ctx, mpz_t *out, const mp_limb *decimal, size_t n);

static int
mpz_init_set_str(mpz_ctx_t *ctx, mpz_t *x, const char *s, mrb_int len, mrb_int base)
{
  int retval = 0;
  short sn;

  mpz_init(ctx, x);
  if (len > 0 && *s == '-') {
    sn = -1; s++; len--;
  }
  else if (len > 0 && *s == '+') {
    sn = 1; s++; len--;
  }
  else
    sn = 1;

  if (base == 10) {
    /* Use optimized decimal parsing: parse 9 digits at a time */
    /* First validate that all characters are valid decimal digits */
    for (mrb_int i = 0; i < len; i++) {
      if (s[i] == '_') continue;
      if (s[i] < '0' || s[i] > '9') {
        retval = (-1);
        break;
      }
    }

    if (retval == 0) {
      /* Estimate size: ceil(len / DECIMAL_DIGITS_CONV) decimal chunks */
      size_t decimal_alloc = (size_t)((len + DECIMAL_DIGITS_CONV - 1) / DECIMAL_DIGITS_CONV) + 1;

      /* Try pool first (no Karatsuba in this path), fall back to malloc */
      size_t pool_state = pool_save(ctx);
      mp_limb *decimal = pool_alloc(MPZ_POOL(ctx), decimal_alloc);
      mrb_bool use_heap = (decimal == NULL);
      if (use_heap) {
        decimal = temp_alloc(ctx, NULL, decimal_alloc);
      }

      size_t decimal_size = mpz_str_to_decimal(s, len, decimal);

      /* Trim leading zero chunks (decimal[] is LSB-first) */
      while (decimal_size > 0 && decimal[decimal_size - 1] == 0) {
        decimal_size--;
      }

      if (decimal_size > 0) {
        if (decimal_size > DC_SET_STR_THRESHOLD) {
          mpz_decimal_to_binary_dc(ctx, x, decimal, decimal_size);
          x->sn = zero_p(x) ? 0 : sn;
        }
        else {
          /* Each decimal chunk < DECIMAL_BASE_CONV < DIG_BASE, so decimal_size limbs suffice */
          size_t limb_alloc = decimal_size;
          x->p = bint_alloc_limbs(ctx, limb_alloc);
          mpn_zero(x->p, limb_alloc);

          size_t limb_size = mpz_decimal_to_binary(decimal, decimal_size, x->p);

          x->sz = limb_size;
          x->sn = limb_size == 0 ? 0 : sn;
        }
      }

      if (use_heap) {
        temp_free(ctx, decimal);
      }
      else {
        pool_keep(ctx, &pool_state, x);
        pool_restore(ctx, pool_state);
      }
    }
  }
  else if ((base & (base - 1)) == 0) {
    /* O(n) right-to-left bit packing for power-of-2 bases (2, 4, 8, 16, 32) */
    unsigned int bits_per_digit = 0;
    for (mrb_int b = base; b > 1; b >>= 1) {
      bits_per_digit++;
    }

    /* Validate all characters upfront and count significant digits */
    mrb_int first_nz = len;
    size_t eff_digits = 0;
    for (mrb_int i = 0; i < len; i++) {
      if (s[i] == '_') continue;
      int k = char_to_digit(s[i], base);
      if (k < 0) {
        return -1;
      }
      if (first_nz == len) {
        if (k != 0) {
          first_nz = i;
          eff_digits = 1;
        }
      }
      else {
        eff_digits++;
      }
    }

    if (eff_digits > 0) {
      if (eff_digits > (SIZE_MAX - (DIG_SIZE - 1)) / bits_per_digit) {
        mrb_state *mrb = MPZ_MRB(ctx);
        mrb_raise(mrb, E_RUNTIME_ERROR, "bigint size too large");
      }
      size_t total_bits = eff_digits * bits_per_digit;
      size_t nlimbs = (total_bits + DIG_SIZE - 1) / DIG_SIZE;
      mpz_realloc(ctx, x, nlimbs);

      size_t limb_idx = 0;
      mp_dbl_limb acc = 0;
      unsigned int acc_bits = 0;

      for (mrb_int i = len; i > first_nz; i--) {
        char c = s[i - 1];
        if (c == '_') continue;
        mp_limb digit = (mp_limb)char_to_digit(c, base);
        acc |= (mp_dbl_limb)digit << acc_bits;
        acc_bits += bits_per_digit;
        if (acc_bits >= DIG_SIZE) {
          x->p[limb_idx++] = (mp_limb)acc;
          acc >>= DIG_SIZE;
          acc_bits -= DIG_SIZE;
        }
      }
      if (acc_bits > 0 && acc != 0) {
        x->p[limb_idx++] = (mp_limb)acc;
      }
      x->sz = limb_idx;
      x->sn = (limb_idx == 0) ? 0 : sn;
      trim(x);
    }
  }
  else {
    /* Validate all characters upfront (matching base-10 and pow2 paths) */
    for (mrb_int i = 0; i < len; i++) {
      if (s[i] == '_') continue;
      if (char_to_digit(s[i], base) < 0) {
        return -1;
      }
    }

    /* Batched conversion for other bases (3..36, non-10, non-pow2) */
    mp_dbl_limb batch = 0;
    mp_dbl_limb mult = 1;
    mp_dbl_limb max_mult = (DIG_BASE - 1) / (mp_dbl_limb)base;

    for (mrb_int i = 0; i < len; i++) {
      if (s[i] == '_') continue;
      int k = char_to_digit(s[i], base);
      batch = batch * (mp_dbl_limb)base + (mp_dbl_limb)k;
      mult *= (mp_dbl_limb)base;
      if (mult > max_mult) {
        mpz_mul_add_limb(ctx, x, (mp_limb)mult, (mp_limb)batch);
        batch = 0;
        mult = 1;
      }
    }
    if (mult > 1) {
      mpz_mul_add_limb(ctx, x, (mp_limb)mult, (mp_limb)batch);
    }
    x->sn = x->sz == 0 ? 0 : sn;
  }

  return retval;
}

/* power of base no bigger than DIG_BASE */
/* power of 2 is handled differently */
static const mp_limb base_limit[34] = {
#ifdef MRB_NO_MPZ64BIT
  59049,        // 3^10
  0,            // 4^8 (skip)
  15625,        // 5^6
  46656,        // 6^6
  16807,        // 7^5
  0,            // 8^5 (skip)
  59049,        // 9^5
  10000,        // 10^4
  14641,        // 11^4
  20736,        // 12^4
  28561,        // 13^4
  38416,        // 14^4
  50625,        // 15^4
  0,            // 16^4 (skip)
  4913,         // 17^3
  5832,         // 18^3
  6859,         // 19^3
  8000,         // 20^3
  9261,         // 21^3
  10648,        // 22^3
  12167,        // 23^3
  13824,        // 24^3
  15625,        // 25^3
  17576,        // 26^3
  19683,        // 27^3
  21952,        // 28^3
  24389,        // 29^3
  27000,        // 30^3
  29791,        // 31^3
  0,            // 32^3 (skip)
  35937,        // 33^3
  39304,        // 34^3
  42875,        // 35^3
  46656,        // 36^3
#else
  3486784401UL, // 3^20
  0,            // 4^16 (skip)
  1220703125UL, // 5^13
  2176782336UL, // 6^12
  1977326743UL, // 7^11
  0,            // 8^10 (skip)
  3486784401UL, // 9^10
  1000000000UL, // 10^9
  2357947691UL, // 11^9
  429981696UL,  // 12^8
  815730721UL,  // 13^8
  1475789056UL, // 14^8
  2562890625UL, // 15^8
  0,            // 16^8 (skip)
  410338673UL,  // 17^7
  612220032UL,  // 18^7
  893871739UL,  // 19^7
  1280000000UL, // 20^7
  1801088541UL, // 21^7
  2494357888UL, // 22^7
  3404825447UL, // 23^7
  191102976UL,  // 24^6
  244140625UL,  // 25^6
  308915776UL,  // 26^6
  387420489UL,  // 27^6
  481890304UL,  // 28^6
  594823321UL,  // 29^6
  729000000UL,  // 30^6
  887503681UL,  // 31^6
  0,            // 32^6 (skip)
  1291467969UL, // 33^6
  1544804416UL, // 34^6
  1838265625UL, // 35^6
  2176782336UL, // 36^6
#endif
};

/*
 * Divide-and-conquer decimal string conversion.
 * For numbers with > DC_GET_STR_THRESHOLD digits, this is O(n log^2 n)
 * instead of O(n^2) for the simple algorithm.
 */
#define DC_GET_STR_THRESHOLD 700

/*
 * Scratch buffer for D&C get_str to avoid repeated allocations.
 * Contains preallocated work areas that are resized as needed.
 *
 * The lo_stack provides a separate buffer for each recursion depth,
 * preventing overwrites between parent and child calls. Each entry
 * is allocated on first use with appropriate size for that depth.
 */
#define DC_MAX_DEPTH 32  /* Covers up to 2^32 * 1000 digits */

typedef struct {
  mpz_t lo_stack[DC_MAX_DEPTH]; /* Depth-indexed lo buffers */
  mrb_bool lo_init[DC_MAX_DEPTH]; /* Initialized flags per depth */
  mpz_t q5;       /* Quotient from shift + division by 5^k */
  mpz_t r5;       /* Remainder from division by 5^k */
  mpz_t tmp;      /* Temporary for base case (in-place division) */
  mrb_bool initialized;
} dc_get_str_scratch_t;

static void
dc_scratch_init(mpz_ctx_t *ctx, dc_get_str_scratch_t *scratch, size_t max_limbs, size_t max_rem_limbs)
{
  if (scratch->initialized) return;

  /* lo_stack entries are initialized on demand per depth, not here */
  for (size_t i = 0; i < DC_MAX_DEPTH; i++) {
    scratch->lo_init[i] = FALSE;
  }

  /* Preallocate scratch buffers with tight sizes */
  size_t base_limbs = (DC_GET_STR_THRESHOLD * 4 / DIG_SIZE) + 4;
  mpz_init_heap(ctx, &scratch->q5, max_limbs);
  mpz_init_heap(ctx, &scratch->r5, max_rem_limbs);
  mpz_init_heap(ctx, &scratch->tmp, base_limbs);
  scratch->initialized = TRUE;
}

static void
dc_scratch_clear(mpz_ctx_t *ctx, dc_get_str_scratch_t *scratch)
{
  if (!scratch->initialized) return;

  /* Clear lo_stack entries that were initialized */
  for (size_t i = 0; i < DC_MAX_DEPTH; i++) {
    if (scratch->lo_init[i]) {
      mpz_clear(ctx, &scratch->lo_stack[i]);
    }
  }

  mpz_clear(ctx, &scratch->q5);
  mpz_clear(ctx, &scratch->r5);
  mpz_clear(ctx, &scratch->tmp);
  scratch->initialized = FALSE;
}

/*
 * Recursive D&C conversion helper.
 * Converts x to decimal string, writing exactly num_digits characters.
 * The caller must ensure num_digits >= actual digits in x.
 * Leading zeros are added if x has fewer digits than num_digits.
 */
/* Batch divisor for extracting multiple digits at once */
#ifdef MRB_NO_MPZ64BIT
/* 16-bit limbs: 10^4 fits in 16 bits */
#define BATCH_DIVISOR 10000UL
#define BATCH_DIGITS 4
#else
/* 32-bit limbs: 10^9 fits in 32 bits */
#define BATCH_DIVISOR 1000000000UL
#define BATCH_DIGITS 9
#endif

/*
 * Divide limb array by BATCH_DIVISOR in place, returning remainder.
 * Used for extracting BATCH_DIGITS decimal digits at a time.
 * Compilers optimize constant division to multiplication+shift.
 */
static inline mp_limb
mpn_div_batch(mp_limb *p, size_t sz)
{
  mp_dbl_limb rem = 0;
  for (size_t i = sz; i > 0; i--) {
    mp_dbl_limb n = (rem << DIG_SIZE) | p[i-1];
    mp_dbl_limb q = n / BATCH_DIVISOR;
    rem = n - q * BATCH_DIVISOR;
    p[i-1] = (mp_limb)q;
  }
  return (mp_limb)rem;
}

/* Lookup table for fast 2-digit conversion (Lemire's small table technique) */
static const char digit_pairs[] =
  "00010203040506070809"
  "10111213141516171819"
  "20212223242526272829"
  "30313233343536373839"
  "40414243444546474849"
  "50515253545556575859"
  "60616263646566676869"
  "70717273747576777879"
  "80818283848586878889"
  "90919293949596979899";

static void
mpz_get_str_dc_recur(mpz_ctx_t *ctx, char *s, mpz_t *x, size_t num_digits,
                  mpz_t *pow5, size_t num_powers, size_t depth,
                  dc_get_str_scratch_t *scratch)
{
  /* Short-circuit zero subtrees */
  if (zero_p(x)) {
    memset(s, '0', num_digits);
    return;
  }

  /* Base case: use simple conversion for small numbers */
  if (num_digits <= DC_GET_STR_THRESHOLD || num_powers == 0) {
    /* Convert to string in reverse order using batch extraction */
    size_t pos = num_digits;

    /* Use scratch buffer for working copy */
    mpz_t *tmp = &scratch->tmp;
    mpz_set(ctx, tmp, x);

    while (pos > 0 && !zero_p(tmp)) {
      /* Divide by BATCH_DIVISOR in place, get remainder as BATCH_DIGITS digits */
      mp_limb batch = mpn_div_batch(tmp->p, tmp->sz);
      trim(tmp);

      /* Convert remainder to BATCH_DIGITS digits using table lookup */
#if (BATCH_DIGITS % 2) == 1
      /* Extract last digit separately since BATCH_DIGITS is odd */
      if (pos > 0) {
        s[--pos] = '0' + (char)(batch % 10);
        batch /= 10;
      }
#endif
      /* Extract remaining digits as pairs using lookup table */
      for (int d = 0; d < BATCH_DIGITS / 2 && pos >= 2; d++) {
        mp_limb pair = batch % 100;
        batch /= 100;
        s[--pos] = digit_pairs[pair * 2 + 1];
        s[--pos] = digit_pairs[pair * 2];
      }
      /* Extract any remaining single digit when pos == 1 */
      if (pos > 0 && batch > 0) {
        s[--pos] = '0' + (char)(batch % 10);
      }
    }

    /* Fill remaining positions with zeros */
    while (pos > 0) {
      s[--pos] = '0';
    }

    return;
  }

  /* Find appropriate power of 10 to split on */
  /* We want the largest power that gives roughly half the digits */
  size_t split_idx = 0;
  size_t split_digits = 1;
  for (size_t i = 0; i < num_powers; i++) {
    size_t d = (size_t)1 << i;  /* digits for this power */
    if (d * 2 <= num_digits) {
      split_idx = i;
      split_digits = d;
    }
  }

  /*
   * Optimization: Use the factorization 10^k = 2^k * 5^k
   *
   * Shift by 2^k BEFORE dividing by 5^k:
   *   x  = q2 * 2^k + x_low,   where q2 = x >> k, x_low = x & (2^k - 1)
   *   q2 = hi * 5^k + rem,     where 0 <= rem < 5^k
   * Then:
   *   x  = hi * 10^k + ((rem << k) | x_low)
   * So hi is already floor(x / 10^k) and lo needs no multiply or add.
   */
  size_t hi_digits = num_digits - split_digits;
  size_t digs = split_digits / DIG_SIZE;
  size_t bs = split_digits % DIG_SIZE;

  /* If x < 2^k (< 10^k), high digits are all zero; recurse directly on x */
  if (digs >= x->sz || (digs == x->sz - 1 && bs > 0 && (x->p[digs] >> bs) == 0)) {
    memset(s, '0', hi_digits);
    mpz_get_str_dc_recur(ctx, s + hi_digits, x, split_digits, pow5, split_idx, depth + 1, scratch);
    return;
  }

  mrb_assert(depth < DC_MAX_DEPTH);
  mpz_t *lo = &scratch->lo_stack[depth];
  size_t lo_cap = pow5[split_idx].sz + digs + (bs ? 1 : 0);
  if (!scratch->lo_init[depth]) {
    mpz_init_heap(ctx, lo, lo_cap);
    scratch->lo_init[depth] = TRUE;
  }
  else {
    mpz_realloc(ctx, lo, lo_cap);
  }

  /* Save low k bits of x into lo before q5 (which may alias x) is modified */
  if (digs > 0) {
    mpn_copyi(lo->p, x->p, digs);
  }
  mp_limb lo_mid = bs ? (x->p[digs] & (((mp_limb)1 << bs) - 1)) : 0;

  mpz_t *q5 = &scratch->q5;
  mpz_t *r5 = &scratch->r5;

  /* Step 1: q2 = x >> k */
  mpz_div_2exp(ctx, q5, x, split_digits);

  /* Step 2: (hi, rem) = udiv(q2, 5^k) */
  udiv(ctx, q5, r5, q5, &pow5[split_idx]);

  /* Step 3: lo = (rem << k) | (x & (2^k - 1)) */
  if (zero_p(r5)) {
    if (bs > 0) {
      lo->p[digs] = lo_mid;
      lo->sz = digs + 1;
    }
    else {
      lo->sz = digs;
    }
  }
  else if (bs > 0) {
    lo->p[digs + r5->sz] = mpn_lshift(lo->p + digs, r5->p, r5->sz, (unsigned int)bs);
    lo->p[digs] |= lo_mid;
    lo->sz = digs + r5->sz + 1;
  }
  else {
    mpn_copyi(lo->p + digs, r5->p, r5->sz);
    lo->sz = digs + r5->sz;
  }
  lo->sn = 1;
  trim(lo);

  /* Recursively convert high part (q5 holds hi) and low part */
  mpz_get_str_dc_recur(ctx, s, q5, hi_digits, pow5, split_idx, depth + 1, scratch);
  mpz_get_str_dc_recur(ctx, s + hi_digits, lo, split_digits, pow5, split_idx, depth + 1, scratch);
}

/*
 * D&C decimal string conversion entry point.
 * Returns pointer to start of string (after optional sign).
 *
 * Optimization: Uses 10^k = 2^k * 5^k factorization.
 * Shifting out 2^k before dividing by 5^k shrinks the dividend and
 * avoids reconstructing lo with a multiply and add.
 */
#define MAX_POWERS 32

struct mpz_get_str_dc_data {
  mpz_ctx_t *ctx;
  char *s;          /* output buffer (after sign) */
  mpz_t *x;
  size_t num_digits;
  mpz_t pow5[MAX_POWERS];
  dc_get_str_scratch_t scratch;
  size_t num_powers; /* cleanup target count */
};

static mrb_value
mpz_get_str_dc_body(mrb_state *mrb, void *userdata)
{
  struct mpz_get_str_dc_data *d = (struct mpz_get_str_dc_data *)userdata;
  mpz_ctx_t *ctx = d->ctx;
  char *s = d->s;
  mpz_t *x = d->x;
  size_t num_digits = d->num_digits;

  /* 5^1 */
  mpz_init(ctx, &d->pow5[0]);
  mpz_set_int(ctx, &d->pow5[0], 5);
  d->num_powers = 1;

  /* Build powers by squaring: 5^(2^k) = (5^(2^(k-1)))^2.
     mpz_get_str_dc_recur only uses powers with 2 * 2^k <= num_digits. */
  while (d->num_powers < MAX_POWERS) {
    size_t power_digits = (size_t)1 << d->num_powers;
    if (power_digits > num_digits / 2) break;

    mpz_init(ctx, &d->pow5[d->num_powers]);
    mpz_sqr(ctx, &d->pow5[d->num_powers], &d->pow5[d->num_powers - 1]);
    d->num_powers++;
  }

  /* Shallow positive view of x (mpz_get_str_dc_recur does not mutate x) */
  mpz_t abs_x = *x;
  abs_x.sn = 1;
  trim(&abs_x);

  /* Initialize scratch buffers for D&C and base case */
  dc_scratch_init(ctx, &d->scratch, abs_x.sz, d->pow5[d->num_powers - 1].sz + 1);

  /* Do the recursive conversion (starting at depth 0) */
  mpz_get_str_dc_recur(ctx, s, &abs_x, num_digits, d->pow5, d->num_powers, 0, &d->scratch);

  /* Null-terminate the string */
  s[num_digits] = '\0';

  return mrb_nil_value();
}

static char*
mpz_get_str_dc(mpz_ctx_t *ctx, char *s, mpz_t *x)
{
  /* Handle sign */
  char *result = s;
  if (x->sn < 0) {
    *s++ = '-';
  }

  /* Calculate number of decimal digits needed.
     Use log10(2) ≈ 0.30103 with uint64_t to avoid 32-bit unsigned long overflow. */
  size_t bits = mpz_bits(x);
  size_t num_digits = (size_t)((uint64_t)bits * 30103ULL / 100000ULL) + 2;

  struct mpz_get_str_dc_data d;
  memset(&d, 0, sizeof(d));
  d.ctx = ctx;
  d.s = s;
  d.x = x;
  d.num_digits = num_digits;
  d.num_powers = 0;

  mrb_value exc;
  MRB_ENSURE(MPZ_MRB(ctx), exc, mpz_get_str_dc_body, &d) {
    /* Cleanup always runs (mpz_clear is safe on zero-initialized mpz_t) */
    for (size_t i = 0; i < d.num_powers; i++) {
      mpz_clear(ctx, &d.pow5[i]);
    }
    dc_scratch_clear(ctx, &d.scratch);
  }

  /* Remove leading zeros (but keep at least one digit) */
  char *p = s;
  while (*p == '0' && *(p+1) != '\0') p++;
  if (p > s) {
    memmove(s, p, strlen(p) + 1);
  }

  return result;
}

/*
 * CPython-style base conversion for decimal strings.
 *
 * Converts from base 2^DIG_SIZE to base 10^k (DECIMAL_BASE_CONV).
 * This is faster than repeated division because:
 * - Each input limb is processed only once (MSB to LSB)
 * - The inner loop multiplies/divides by constants (compiler optimizes)
 * - Fewer total operations than dividing entire number repeatedly
 *
 * Returns number of decimal base digits written to decimal_out.
 */
static size_t
mpz_base_convert_decimal(const mp_limb *limbs, size_t size, mp_limb *decimal_out)
{
  size_t decimal_size = 0;

  /* Process input limbs from MSB to LSB */
  for (size_t i = size; i > 0; i--) {
    mp_limb hi = limbs[i - 1];

    /* Multiply existing decimal digits by 2^DIG_SIZE and add hi */
    for (size_t j = 0; j < decimal_size; j++) {
      mp_dbl_limb z = ((mp_dbl_limb)decimal_out[j] << DIG_SIZE) | hi;
      hi = (mp_limb)(z / DECIMAL_BASE_CONV);
      decimal_out[j] = (mp_limb)(z - (mp_dbl_limb)hi * DECIMAL_BASE_CONV);
    }

    /* Handle remaining carries into new decimal digits */
    while (hi) {
      decimal_out[decimal_size++] = hi % DECIMAL_BASE_CONV;
      hi /= DECIMAL_BASE_CONV;
    }
  }

  return decimal_size;
}

/*
 * Parse decimal string into decimal-base array.
 * Parses in chunks of DECIMAL_DIGITS_CONV digits from right to left.
 * Returns number of decimal base digits written to decimal_out.
 */
static size_t
mpz_str_to_decimal(const char *s, mrb_int len, mp_limb *decimal_out)
{
  /* Parse from right to left in chunks of DECIMAL_DIGITS_CONV digits */
  size_t decimal_size = 0;
  mrb_int pos = len - 1;
  mrb_int digits_in_chunk = 0;
  mp_limb chunk = 0;
  mp_limb multiplier = 1;

  while (pos >= 0) {
    char c = s[pos--];
    if (c == '_') continue;

    /* Accumulate digit into chunk */
    mp_limb digit = (mp_limb)(c - '0');
    chunk += digit * multiplier;
    multiplier *= 10;
    digits_in_chunk++;

    if (digits_in_chunk == DECIMAL_DIGITS_CONV) {
      decimal_out[decimal_size++] = chunk;
      chunk = 0;
      multiplier = 1;
      digits_in_chunk = 0;
    }
  }

  /* Handle remaining partial chunk (MSB group) */
  if (digits_in_chunk > 0) {
    decimal_out[decimal_size++] = chunk;
  }

  return decimal_size;
}

/*
 * Convert decimal-base representation to binary limbs.
 * decimal[]: array of values < DECIMAL_BASE_CONV, LSB first
 * This is the reverse of mpz_base_convert_decimal.
 * Returns number of binary limbs written to limbs_out.
 */
static size_t
mpz_decimal_to_binary(const mp_limb *decimal, size_t decimal_size, mp_limb *limbs_out)
{
  if (decimal_size == 0) return 0;

  size_t limb_size = 0;

  /* Process decimal digits from MSB to LSB */
  for (size_t i = decimal_size; i > 0; i--) {
    mp_limb d = decimal[i - 1];

    /* Multiply existing binary limbs by DECIMAL_BASE_CONV and add d */
    mp_dbl_limb carry = d;
    for (size_t j = 0; j < limb_size; j++) {
      mp_dbl_limb z = (mp_dbl_limb)limbs_out[j] * DECIMAL_BASE_CONV + carry;
      limbs_out[j] = (mp_limb)z;
      carry = z >> DIG_SIZE;
    }

    /* Handle remaining carry into new limbs */
    while (carry) {
      limbs_out[limb_size++] = (mp_limb)carry;
      carry >>= DIG_SIZE;
    }
  }

  return limb_size;
}

/*
 * Recursive divide-and-conquer decimal-chunk to binary conversion.
 * Splits at the largest power of 2 < n, converting lo and hi recursively
 * and combining via lo + hi * pow10[k] where pow10[k] = DECIMAL_BASE_CONV^(2^k).
 */
static void
mpz_decimal_to_binary_dc_recur(mpz_ctx_t *ctx, mpz_t *out,
                               const mp_limb *decimal, size_t n,
                               mpz_t *pow10)
{
  while (n > 0 && decimal[n - 1] == 0) {
    n--;
  }
  if (n == 0) {
    zero(out);
    return;
  }

  if (n <= DC_SET_STR_THRESHOLD) {
    mpz_realloc(ctx, out, n);
    size_t sz = mpz_decimal_to_binary(decimal, n, out->p);
    out->sz = sz;
    out->sn = (sz > 0) ? 1 : 0;
    return;
  }

  /* Find largest split = 2^k <= n / 2 for balanced operands and smaller pow10 */
  size_t k = 0;
  size_t split = 1;
  size_t quarter = n / 4;
  while (split <= quarter) {
    split <<= 1;
    k++;
  }

  mpz_t lo, hi;
  mpz_init(ctx, &lo);
  mpz_init(ctx, &hi);

  mpz_decimal_to_binary_dc_recur(ctx, &lo, decimal, split, pow10);
  mpz_decimal_to_binary_dc_recur(ctx, &hi, decimal + split, n - split, pow10);

  if (zero_p(&hi)) {
    mpz_move(ctx, out, &lo);
  }
  else {
    mpz_mul(ctx, out, &hi, &pow10[k]);
    if (!zero_p(&lo)) {
      mpz_add(ctx, out, out, &lo);
    }
    mpz_clear(ctx, &lo);
  }
  mpz_clear(ctx, &hi);
}

static void
mpz_decimal_to_binary_dc(mpz_ctx_t *ctx, mpz_t *out,
                         const mp_limb *decimal, size_t n)
{
  size_t max_k = 0;
  size_t split = 1;
  size_t quarter = n / 4;
  while (split <= quarter) {
    split <<= 1;
    max_k++;
  }

  /* Precompute pow10[k] = DECIMAL_BASE_CONV^(2^k) via repeated squaring.
     All heap allocations are tracked in ctx->temps for OOM safety. */
  mpz_t pow10[MAX_POWERS];
  mpz_init(ctx, &pow10[0]);
  mpz_realloc(ctx, &pow10[0], 1);
  pow10[0].p[0] = (mp_limb)DECIMAL_BASE_CONV;
  pow10[0].sz = 1;
  pow10[0].sn = 1;

  for (size_t k = 1; k <= max_k; k++) {
    mpz_init(ctx, &pow10[k]);
    mpz_sqr(ctx, &pow10[k], &pow10[k - 1]);
  }

  mpz_decimal_to_binary_dc_recur(ctx, out, decimal, n, pow10);

  for (size_t k = 0; k <= max_k; k++) {
    mpz_clear(ctx, &pow10[k]);
  }
}

/*
 * Convert decimal base representation to string.
 * decimal[]: array of values < DECIMAL_BASE_CONV, LSB first
 * Returns pointer past last character written.
 */
static char*
mpz_decimal_to_str(const mp_limb *decimal, size_t decimal_size, char *str)
{
  if (decimal_size == 0) {
    *str++ = '0';
    return str;
  }

  char *s = str;

  /* Output all but MSB group with exactly DECIMAL_DIGITS_CONV digits each */
  /* Use digit_pairs for 2 digits at a time (Lemire's small table technique) */
  for (size_t i = 0; i < decimal_size - 1; i++) {
    mp_limb d = decimal[i];
    for (int j = 0; j < DECIMAL_DIGITS_CONV / 2; j++) {
      mp_limb pair = d % 100;
      d /= 100;
      *s++ = digit_pairs[pair * 2 + 1];
      *s++ = digit_pairs[pair * 2];
    }
#if (DECIMAL_DIGITS_CONV & 1)
    /* Handle odd digit (9th digit for 32-bit limbs) */
    *s++ = '0' + (char)d;
#endif
  }

  /* Output MSB group without leading zeros, 2 digits at a time */
  mp_limb d = decimal[decimal_size - 1];
  do {
    if (d >= 10) {
      mp_limb pair = d % 100;
      d /= 100;
      *s++ = digit_pairs[pair * 2 + 1];
      *s++ = digit_pairs[pair * 2];
    }
    else {
      *s++ = '0' + (char)d;
      break;
    }
  } while (d > 0);

  return s;
}

static char*
mpz_get_str(mpz_ctx_t *ctx, char *s, mrb_int sz, mrb_int base, mpz_t *x)
{
  mrb_state *mrb = MPZ_MRB(ctx);

  mrb_assert(2 <= base && base <= 36);
  if (zero_p(x)) {
    *s='0';
    *(s+1)='\0';
    return s;
  }

  char *ps = s;
  char *se = s+sz;
  int xlen = (int)digits(x);

  if ((base & (base - 1)) == 0) {  // base is a power of 2
    int shift = 0;
    while (((uint64_t)1 << shift) < (uint64_t)base) shift++;
    mp_limb mask = (mp_limb)base - 1;
    mp_dbl_limb value = 0;
    int bits = 0;

    /* Process all limbs */
    for (int i = 0; i < xlen; i++) {
      value |= (mp_dbl_limb)x->p[i] << bits;
      bits += DIG_SIZE;
      while (bits >= shift) {
        mp_limb digit = value & mask;
        value >>= shift;
        bits -= shift;

        if (digit < 10) *s++ = '0' + digit;
        else *s++ = 'a' + digit - 10;
      }
    }

    /* Handle any remaining bits */
    while (bits > 0) {
      mp_limb digit = value & mask;
      value >>= shift;
      bits -= shift;

      if (digit < 10) *s++ = '0' + digit;
      else *s++ = 'a' + digit - 10;
    }
  }
  else {
    /* Check for overflow in size calculation */
    if ((size_t)xlen > SIZE_MAX / sizeof(mp_limb)) {
      mrb_raise(mrb, E_RUNTIME_ERROR, "bigint size too large for string conversion");
    }

    /* Use D&C algorithm for large base-10 numbers */
    size_t est_digits = (size_t)(xlen * DIG_SIZE * 30103UL / 100000UL) + 2;
    if (base == 10 && est_digits > DC_GET_STR_THRESHOLD) {
      return mpz_get_str_dc(ctx, s, x);
    }

    if (base == 10) {
      /* Use CPython-style base conversion for decimal (faster) */
      size_t decimal_alloc = (size_t)xlen * 2 + 2;
      size_t pool_state = pool_save(ctx);
      mp_limb *decimal = NULL;
      if (MPZ_HAS_POOL(ctx)) {
        decimal = pool_alloc(MPZ_POOL(ctx), decimal_alloc);
      }
      mrb_bool use_heap = (decimal == NULL);
      if (use_heap) {
        decimal = temp_alloc(ctx, NULL, decimal_alloc);
      }

      size_t dsz = mpz_base_convert_decimal(x->p, (size_t)xlen, decimal);
      s = mpz_decimal_to_str(decimal, dsz, s);

      if (use_heap) {
        temp_free(ctx, decimal);
      }
      else {
        pool_restore(ctx, pool_state);
      }
    }
    else {
      /* Use division-style for other bases */
      size_t pool_state = pool_save(ctx);
      mp_limb *t = NULL;
      if (MPZ_HAS_POOL(ctx)) {
        t = pool_alloc(MPZ_POOL(ctx), (size_t)xlen);
      }
      mrb_bool use_heap = (t == NULL);
      if (use_heap) {
        t = temp_alloc(ctx, NULL, (size_t)xlen);
      }

      mp_limb *tend = t + xlen;
      memcpy(t, x->p, (size_t)xlen * sizeof(mp_limb));
      mp_limb b2 = base_limit[base-3];

      for (;;) {
        mp_limb *d = tend;
        mp_dbl_limb a = 0;
        while (--d >= t) {
          mp_limb d0 = *d;
          a = (a<<DIG_SIZE) | d0;
          *d = (mp_limb)(a / b2);
          a %= b2;
        }

        // convert to character
        for (mp_limb b=b2; b>=(mp_limb)base; b/=(mp_limb)base) {
          char a0 = (char)(a % base);
          if (a0 < 10) a0 += '0';
          else a0 += 'a' - 10;
          if (s == se) break;
          *s++ = a0;
          a /= base;
        }

        // shrink active limb range and stop when quotient reaches zero
        while (tend > t && tend[-1] == 0) {
          tend--;
        }
        if (tend == t) break;
      }
      if (use_heap) {
        temp_free(ctx, t);
      }
      else {
        pool_restore(ctx, pool_state);
      }
    }
  }

  while (ps<s && s[-1]=='0') s--;
  if (x->sn < 0) {
    *s++ = '-';
  }

  /* reverse string */
  for (char *u = ps,*v=s-1; u < v; u++,v--) {
    char temp = *u;
    *u = *v;
    *v = temp;
  }
  *s = '\0'; /* null termination */
  return ps;
}

static int
mpz_get_int(mpz_t *y, mrb_int *v)
{
  if (zero_p(y) || y->sz == 0) {
    *v = 0;
    return TRUE;
  }

  /* The negative range is one wider than the positive one, so MRB_INT_MIN
     fits as an absolute value of MRB_INT_MAX + 1. */
  mrb_uint limit = (mrb_uint)MRB_INT_MAX + (y->sn < 0 ? 1 : 0);

#ifdef MRB_NO_MPZ64BIT
  /* When using 16-bit limbs, we need to handle larger accumulation */
  mrb_uint i = 0;
  mp_limb *d = y->p + y->sz;

  while (d-- > y->p) {
    /* Check for overflow before shifting */
    if (i > (limit >> DIG_SIZE)) {
      return FALSE;
    }
    i = (i << DIG_SIZE) | *d;
  }

  if (i > limit) {
    return FALSE;
  }
#else
  /* Original logic for 32-bit limbs */
  mp_dbl_limb i = 0;
  mp_limb *d = y->p + y->sz;

  while (d-- > y->p) {
    if (HIGH(i) != 0) {
      /* will overflow */
      return FALSE;
    }
    i = (i << DIG_SIZE) | *d;
  }
  if (i > limit) {
    /* overflow */
    return FALSE;
  }
#endif

  if (y->sn < 0) {
    /* On this branch `limit` is the absolute value of MRB_INT_MIN, which has
       no positive counterpart to negate, so it is spelled out instead. */
    *v = (i == limit) ? MRB_INT_MIN : -(mrb_int)i;
  }
  else {
    *v = (mrb_int)i;
  }
  return TRUE;
}

static void
mpz_mul_2exp(mpz_ctx_t *ctx, mpz_t *z, mpz_t *x, mrb_int e)
{
  if (e == 0 || zero_p(x) || uzero_p(x)) {
    if (z != x) {
      mpz_set(ctx, z, x);
    }
    trim(z);
  }
  else {
    /* Check shift width before narrowing to size_t or computing result bits */
    if (e < 0 ||
#if MRB_INT_MAX > SIZE_MAX
        (uint64_t)e > (uint64_t)SIZE_MAX ||
#endif
        (uint64_t)e > MRB_BIGINT_BIT_LIMIT ||
        mpz_bits(x) > (uint64_t)MRB_BIGINT_BIT_LIMIT - (uint64_t)e) {
      mrb_state *mrb = MPZ_MRB(ctx);
      mrb_raise(mrb, E_RANGE_ERROR, "shift width too large");
    }
    short sn = x->sn;
    size_t xd = digits(x);
    size_t digs = (size_t)e / DIG_SIZE;
    size_t bs = (size_t)e % DIG_SIZE;
    size_t y_sz = xd + digs + (bs ? 1 : 0);
    mpz_t y;

    /* Allocate ONE buffer and shift only xd limbs (not the low zero limbs). */
    y.p = bint_alloc_limbs(ctx, y_sz);
    y.sz = y_sz;
    y.sn = sn;
    if (digs > 0) {
      mpn_zero(y.p, digs);
    }
    if (bs) {
      y.p[digs + xd] = mpn_lshift(y.p + digs, x->p, xd, (unsigned int)bs);
    }
    else {
      mpn_copyi(y.p + digs, x->p, xd);
    }
    trim(&y);
    mpz_move(ctx, z, &y);
  }
}

static void
mpz_div_2exp(mpz_ctx_t *ctx, mpz_t *z, mpz_t *x, size_t e)
{
  short sn = x->sn;
  if (e == 0) {
    if (z != x) {
      mpz_set(ctx, z, x);
      trim(z);
    }
    /* else: z == x, nothing to do */
  }
  else {
    size_t digs = e / DIG_SIZE;
    size_t bs = e % DIG_SIZE;

    /* If shifting by more limbs than we have, result is zero */
    if (digs >= x->sz) {
      zero(z);
      return;
    }

    size_t new_size = x->sz - digs;

    /* In-place optimization: when z == x, no allocation needed */
    if (z == x) {
      /* Shift by whole limbs: memmove in place */
      if (digs > 0) {
        memmove(z->p, z->p + digs, new_size * sizeof(mp_limb));
      }
      z->sz = new_size;
      /* Shift by remaining bits: mpn_rshift supports in-place */
      if (bs) {
        mpn_rshift(z->p, z->p, new_size, (unsigned int)bs);
      }
      trim(z);
      if (uzero_p(z))
        z->sn = 0;
      else
        z->sn = sn;
      return;
    }

    /* General case: z != x, write directly into z without temporary */
    mpz_realloc(ctx, z, new_size);
    if (bs) {
      mpn_rshift(z->p, x->p + digs, new_size, (unsigned int)bs);
    }
    else {
      mpn_copyi(z->p, x->p + digs, new_size);
    }
    z->sz = new_size;
    z->sn = sn;
    trim(z);
  }
}

static void
mpz_neg(mpz_ctx_t *ctx, mpz_t *x, mpz_t *y)
{
  /* In-place optimization: just flip the sign */
  if (x == y) {
    x->sn = -(y->sn);
    return;
  }
  mpz_init_heap(ctx, x, y->sz);
  mpz_set(ctx, x, y);
  trim(x);
  x->sn = -(y->sn);
}

#define make_2comp(v,c) do { v=~(v)+(c); c=((v)==0 && (c));} while (0)

enum mpz_bitop { MPZ_BIT_AND, MPZ_BIT_OR, MPZ_BIT_XOR };

static void
mpz_bitwise_neg(mpz_ctx_t *ctx, mpz_t *z, mpz_t *x, mpz_t *y, enum mpz_bitop op)
{
  size_t max_sz = (x->sz > y->sz) ? x->sz : y->sz;
  mpz_alloc_heap_uninit(ctx, z, max_sz);
  if (op == MPZ_BIT_AND) {
    z->sn = (x->sn < 0 && y->sn < 0) ? -1 : 1;
  }
  else if (op == MPZ_BIT_OR) {
    z->sn = -1;
  }
  else {
    z->sn = (x->sn == y->sn) ? 1 : -1;
  }

  char c1 = 1, c2 = 1, c3 = 1;
  for (size_t i = 0; i < max_sz; i++) {
    mp_limb xv = (i < x->sz) ? x->p[i] : 0;
    mp_limb yv = (i < y->sz) ? y->p[i] : 0;

    if (x->sn < 0) make_2comp(xv, c1);
    if (y->sn < 0) make_2comp(yv, c2);
    mp_limb zv = (op == MPZ_BIT_AND) ? (xv & yv) :
                 (op == MPZ_BIT_OR)  ? (xv | yv) : (xv ^ yv);
    if (z->sn < 0) make_2comp(zv, c3);
    z->p[i] = zv;
  }
  /* a carry that ran through every limb takes one more from the sign bits
     above: the result is -(DIG_BASE**max_sz) */
  if (z->sn < 0 && c3) {
    mpz_realloc(ctx, z, max_sz + 1);
    z->p[max_sz] = 1;
  }
  trim(z);
}

static void
mpz_and(mpz_ctx_t *ctx, mpz_t *z, mpz_t *x, mpz_t *y)
{
  if (zero_p(x) || zero_p(y)) {
    mpz_init(ctx, z);
    zero(z);
    return;
  }
  mrb_assert(x->sz > 0 || y->sz > 0);

  /* Fast path: both positive - just AND the limbs */
  if (x->sn > 0 && y->sn > 0) {
    size_t min_sz = (x->sz < y->sz) ? x->sz : y->sz;
    if (min_sz == 0) {
      zero(z);
      return;
    }
    mpz_alloc_heap_uninit(ctx, z, min_sz);
    for (size_t i = 0; i < min_sz; i++) {
      z->p[i] = x->p[i] & y->p[i];
    }
    z->sn = 1;
    trim(z);
    return;
  }

  /* Slow path: at least one negative operand */
  mpz_bitwise_neg(ctx, z, x, y, MPZ_BIT_AND);
}

static void
mpz_or(mpz_ctx_t *ctx, mpz_t *z, mpz_t *x, mpz_t *y)
{
  if (zero_p(x)) {
    mpz_init_set(ctx, z, y);
    trim(z);
    return;
  }
  if (zero_p(y)) {
    mpz_init_set(ctx, z, x);
    trim(z);
    return;
  }
  mrb_assert(x->sz > 0 || y->sz > 0);

  /* Fast path: both positive - just OR the limbs */
  if (x->sn > 0 && y->sn > 0) {
    size_t max_sz = (x->sz > y->sz) ? x->sz : y->sz;
    size_t min_sz = (x->sz < y->sz) ? x->sz : y->sz;
    mpz_alloc_heap_uninit(ctx, z, max_sz);
    for (size_t i = 0; i < min_sz; i++) {
      z->p[i] = x->p[i] | y->p[i];
    }
    /* Copy remaining limbs from the longer operand */
    const mp_limb *tail = (x->sz > y->sz) ? x->p : y->p;
    mpn_copyi(z->p + min_sz, tail + min_sz, max_sz - min_sz);
    z->sn = 1;
    trim(z);
    return;
  }

  /* Slow path: at least one negative operand */
  mpz_bitwise_neg(ctx, z, x, y, MPZ_BIT_OR);
}

static void
mpz_xor(mpz_ctx_t *ctx, mpz_t *z, mpz_t *x, mpz_t *y)
{
  if (zero_p(x)) {
    mpz_init_set(ctx, z, y);
    trim(z);
    return;
  }
  if (zero_p(y)) {
    mpz_init_set(ctx, z, x);
    trim(z);
    return;
  }
  mrb_assert(x->sz > 0 || y->sz > 0);

  /* Fast path: both positive - just XOR the limbs */
  if (x->sn > 0 && y->sn > 0) {
    size_t max_sz = (x->sz > y->sz) ? x->sz : y->sz;
    size_t min_sz = (x->sz < y->sz) ? x->sz : y->sz;
    mpz_alloc_heap_uninit(ctx, z, max_sz);
    for (size_t i = 0; i < min_sz; i++) {
      z->p[i] = x->p[i] ^ y->p[i];
    }
    /* Copy remaining limbs from the longer operand (XOR with 0) */
    const mp_limb *tail = (x->sz > y->sz) ? x->p : y->p;
    mpn_copyi(z->p + min_sz, tail + min_sz, max_sz - min_sz);
    z->sn = 1;
    trim(z);
    return;
  }

  /* Slow path: at least one negative operand */
  mpz_bitwise_neg(ctx, z, x, y, MPZ_BIT_XOR);
}

static void
mpz_pow(mpz_ctx_t *ctx, mpz_t *zz, mpz_t *x, mrb_int e)
{
  if (e == 0) {
    mpz_init_set_int(ctx, zz, 1L);
    return;
  }
  if (zero_p(x)) {
    mpz_init(ctx, zz);
    return;
  }
  if (e == 1) {
    mpz_init_set(ctx, zz, x);
    return;
  }

  /* Final sign depends only on base sign and exponent parity */
  short sn = (x->sn < 0 && (e & 1)) ? -1 : 1;

  /* Fast path for |x| == 1 */
  if (x->sz == 1 && x->p[0] == 1) {
    mpz_init_set_int(ctx, zz, sn);
    return;
  }

  /* Factor out trailing zero bits: |x| = odd_x * 2^tz */
  size_t tz = mpz_trailing_zeros(x);
  size_t shift_bits = 0;
  mpz_t odd_x;
  int has_odd_buf = 0;

  if (tz > 0) {
    if ((uint64_t)e > MRB_BIGINT_BIT_LIMIT / tz) {
      mrb_state *mrb = MPZ_MRB(ctx);
      mrb_raise(mrb, E_RANGE_ERROR, "exponent too large");
    }
    shift_bits = tz * (size_t)e;

    /* Power-of-2 base (|x| == 2^tz): set single bit directly, zero muls */
    if (tz + 1 == mpz_bits(x)) {
      size_t digs = shift_bits / DIG_SIZE;
      size_t bs = shift_bits % DIG_SIZE;
      mpz_init_heap(ctx, zz, digs + 1);
      zz->p[digs] = (mp_limb)1 << bs;
      zz->sn = sn;
      return;
    }

    mpz_init(ctx, &odd_x);
    mpz_div_2exp(ctx, &odd_x, x, tz);
    odd_x.sn = 1;
    has_odd_buf = 1;
  }
  else {
    odd_x = *x;
    odd_x.sn = 1;
  }

  mrb_uint ue = (mrb_uint)e;
  mrb_uint mask = (mrb_uint)1 << (sizeof(mrb_int) * 8 - 1);
  while (!(mask & ue)) {
    mask >>= 1;
  }
  mask >>= 1;

  /* Set initial value to odd_x for MSB-to-LSB binary exponentiation */
  mpz_init_set(ctx, zz, &odd_x);

  mpz_t temp;
  mpz_init(ctx, &temp);

  int single_limb = (odd_x.sz == 1);
  mp_limb odd_limb = single_limb ? odd_x.p[0] : 0;

  for (; mask != 0; mask >>= 1) {
    /* squaring: temp = zz * zz */
    mpz_sqr(ctx, &temp, zz);

    if (ue & mask) {
      if (single_limb) {
        /* in-place single-limb multiply: temp *= odd_limb */
        mpz_mul_add_limb(ctx, &temp, odd_limb, 0);
        mpz_swap(zz, &temp);
      }
      else {
        /* multiplication: zz = temp * odd_x */
        mpz_mul(ctx, zz, &temp, &odd_x);
      }
    }
    else {
      /* O(1) swap instead of mpz_move */
      mpz_swap(zz, &temp);
    }
  }
  mpz_clear(ctx, &temp);
  if (has_odd_buf) {
    mpz_clear(ctx, &odd_x);
  }

  if (shift_bits > 0) {
    mpz_mul_2exp(ctx, zz, zz, (mrb_int)shift_bits);
  }
  zz->sn = sn;
}

/* Forward declaration for Montgomery modular exponentiation */
static void mpz_powm_montgomery(mpz_ctx_t *ctx, mpz_t *result,
                                const mpz_t *base, const mpz_t *exp, const mpz_t *n);

static void
mpz_powm(mpz_ctx_t *ctx, mpz_t *zz, mpz_t *x, mpz_t *ex, mpz_t *n)
{
  /* Handle special cases */
  if (zero_p(ex) || uzero_p(ex)) {
    if (digits(n) == 1 && n->p[0] == 1) {
      zero(zz);
    }
    else {
      mpz_set_int(ctx, zz, 1);
    }
    return;
  }

  if (ex->sn < 0) {
    return;
  }

  /* Check modulus size before allocating large temporaries. */
  {
    size_t mod_bits = (size_t)n->sz * DIG_SIZE;
    if (mod_bits > MRB_BIGINT_BIT_LIMIT / 2) {
      mrb_state *mrb = MPZ_MRB(ctx);
      mrb_raise(mrb, E_RANGE_ERROR, "modulus too large");
    }
  }

  /*
   * Use Montgomery reduction for odd moduli >= 4 limbs.
   * Montgomery is faster because it replaces division with multiplication.
   * For smaller moduli, Barrett has less setup overhead.
   */
  if (n->sz >= 4 && (n->p[0] & 1) == 1) {
    mpz_powm_montgomery(ctx, zz, x, ex, n);
    return;
  }

  /*
   * Fall back to Barrett reduction for even moduli or small moduli.
   * Barrett works for any modulus and is faster than division.
   */
  size_t pool_state = pool_save(ctx);
  mpz_t t, b;
  mpz_init_set_int(ctx, &t, 1);
  mpz_init_set(ctx, &b, x);

  /*
   * Use Barrett reduction for moduli >= 4 limbs.
   * For smaller moduli (2-3 limbs), simple division is faster because
   * Barrett's 2 multiplications + overhead exceed 1 division cost.
   */
  mpz_t mu, temp;
  int use_barrett = (n->sz >= 4);
  size_t temp_cap = n->sz * 2;
  mpz_init_temp(ctx, &temp, temp_cap);  /* For intermediate calculations */
#if MRB_BIGINT_POOL_SIZE > 0
  mp_limb *temp_buf = (MPZ_HAS_POOL(ctx) && is_pool_memory(&temp, MPZ_POOL(ctx)))
                    ? temp.p : NULL;
#else
  mp_limb *temp_buf = NULL;
#endif
  if (use_barrett) {
    mpz_init_temp(ctx, &mu, n->sz + 1);  /* Barrett parameter */
    mpz_barrett_mu(ctx, &mu, n);
  }

  size_t len = digits(ex);
  for (size_t i = 0; i < len; i++) {
    mp_limb e = ex->p[i];
    for (size_t j = 0; j < sizeof(mp_limb) * 8; j++) {
      if ((e & 1) == 1) {
        if (temp_buf && temp.p == temp_buf) temp.sz = temp_cap;
        mpz_mul(ctx, &temp, &t, &b);
        if (use_barrett) {
          mpz_barrett_reduce(ctx, &t, &temp, n, &mu);
        }
        else {
          mpz_mod(ctx, &t, &temp, n);
        }
      }
      e >>= 1;
      if (i == len - 1 && e == 0) break;
      if (temp_buf && temp.p == temp_buf) temp.sz = temp_cap;
      mpz_mul(ctx, &temp, &b, &b);
      if (use_barrett) {
        mpz_barrett_reduce(ctx, &b, &temp, n, &mu);
      }
      else {
        mpz_mod(ctx, &b, &temp, n);
      }
    }
  }

  mpz_move(ctx, zz, &t);
  mpz_clear(ctx, &t);
  mpz_clear(ctx, &b);
  mpz_clear(ctx, &temp);
  if (use_barrett) {
    mpz_clear(ctx, &mu);
  }
  pool_keep(ctx, &pool_state, zz);
  pool_restore(ctx, pool_state);
}

/* Helper functions for pool-based GCD operations */
static int
mpz_abs_copy(mpz_ctx_t *ctx, mpz_t *result, mpz_t *operand) {
  if (!operand || operand->sz == 0) {
    result->sz = 0;
    result->sn = 0;
    return 1;
  }

  /* Copy limbs */
  for (size_t i = 0; i < operand->sz && i < result->sz; i++) {
    result->p[i] = operand->p[i];
  }
  result->sz = (operand->sz < result->sz) ? operand->sz : result->sz;
  result->sn = (operand->sn < 0) ? -operand->sn : operand->sn; /* Always positive */

  return 1;
}

static void
mpz_abs(mpz_ctx_t *ctx, mpz_t *x, mpz_t *y)
{
  /* In-place optimization: just make sign positive */
  if (x == y) {
    if (x->sn < 0) x->sn = -x->sn;
    return;
  }
  mpz_init_heap(ctx, x, y->sz);
  mpz_abs_copy(ctx, x, y);
}

/* Count trailing zero bits in a non-zero uint64_t */
static inline int
ctz64(uint64_t x)
{
  mrb_assert(x != 0);
#if defined(__GNUC__) || MPZ_HAS_BUILTIN(__builtin_ctzll)
  return __builtin_ctzll((unsigned long long)x);
#else
  int c = 0;
  while ((x & 1) == 0) {
    x >>= 1;
    c++;
  }
  return c;
#endif
}

/* Fast GCD for single limbs using binary algorithm */
static mp_limb
limb_gcd(mp_limb a, mp_limb b)
{
  if (a == 0) return b;
  if (b == 0) return a;

  int shift = ctz_limb(a | b);
  a >>= ctz_limb(a);
  do {
    b >>= ctz_limb(b);
    if (a > b) {
      mp_limb temp = a;
      a = b;
      b = temp;
    }
    b -= a;
  } while (b != 0);

  return (mp_limb)(a << shift);
}

/* Fast GCD for 64-bit unsigned integers using binary algorithm */
static uint64_t
gcd64(uint64_t a, uint64_t b)
{
  if (a == 0) return b;
  if (b == 0) return a;

  int shift = ctz64(a | b);
  a >>= ctz64(a);
  do {
    b >>= ctz64(b);
    if (a > b) {
      uint64_t temp = a;
      a = b;
      b = temp;
    }
    b -= a;
  } while (b != 0);

  return a << shift;
}

#define LIMBS_PER_U64 (64 / DIG_SIZE)

static uint64_t
mpz_to_u64(const mpz_t *x)
{
  uint64_t v = 0;
  for (size_t i = x->sz; i > 0; i--) {
    v = (v << DIG_SIZE) | (uint64_t)x->p[i - 1];
  }
  return v;
}

/* Compute dst[0..n-1] = (cx * x - cy * y) mod 2^(n * DIG_SIZE),
   returning the trimmed limb count.  Used by Lehmer's GCD step where
   0 < cx * X - cy * Y <= B < 2^(n * DIG_SIZE), so the low n limbs hold
   the exact result without needing limbs above n - 1. */
static size_t
mpn_submul_pair(mp_limb *dst,
                const mp_limb *x, mp_limb cx,
                const mp_limb *y, mp_limb cy,
                size_t n)
{
  mp_limb c1 = 0, c2 = 0, borrow = 0;
  for (size_t i = 0; i < n; i++) {
    mp_dbl_limb p1 = (mp_dbl_limb)cx * x[i] + c1;
    mp_dbl_limb p2 = (mp_dbl_limb)cy * y[i] + c2;
    mp_limb d1 = (mp_limb)LOW(p1);
    mp_limb d2 = (mp_limb)LOW(p2);
    c1 = (mp_limb)HIGH(p1);
    c2 = (mp_limb)HIGH(p2);
    mp_dbl_limb_signed diff = (mp_dbl_limb_signed)d1 - (mp_dbl_limb_signed)d2 - (mp_dbl_limb_signed)borrow;
    if (diff < 0) {
      dst[i] = (mp_limb)(diff + (mp_dbl_limb_signed)DIG_BASE);
      borrow = 1;
    }
    else {
      dst[i] = (mp_limb)diff;
      borrow = 0;
    }
  }
  while (n > 0 && dst[n - 1] == 0) n--;
  return n;
}

/* Count trailing zero bits in a multi-precision integer */
static size_t
mpz_trailing_zeros(mpz_t *x)
{
  if (zero_p(x) || x->sz == 0) return 0;

  size_t zeros = 0;

  /* Count complete zero limbs */
  size_t i = 0;
  while (i < x->sz && x->p[i] == 0) {
    zeros += DIG_SIZE;
    i++;
  }

  /* Count trailing zeros in first non-zero limb */
  if (i < x->sz) {
    zeros += (size_t)ctz_limb(x->p[i]);
  }

  return zeros;
}

/* Check if a number is a power of 2 */
static int
mpz_power_of_2_p(mpz_t *x)
{
  if (zero_p(x) || x->sz == 0) return 0;

  /* Check top non-zero limb first for O(1) rejection on general inputs */
  size_t i = x->sz - 1;
  while (i > 0 && x->p[i] == 0) i--;
  mp_limb top = x->p[i];
  if (top == 0 || (top & (top - 1)) != 0) return 0;

  while (i > 0) {
    if (x->p[--i] != 0) return 0;
  }
  return 1;
}

/* Lehmer's GCD algorithm with 64-bit fast path and pool-backed temps:
   - Single-limb and <= 64-bit inputs finish immediately via limb_gcd/gcd64.
   - Powers of 2 finish in O(n) via trailing zero count.
   - Multi-limb loop runs register-only Euclidean steps on aligned 2*DIG_SIZE-bit
     prefixes accumulating unsigned mp_limb cofactors until Lehmer's exact
     termination condition, then applies one multi-limb linear combination.
   - Unbalanced pairs (a.sz > b.sz + 1) or oversized quotients (u1 == 0) fall
     back to one Euclidean mpz_mod step with pool_save/pool_restore.
   - Finishes via gcd64 once both operands fit in uint64_t. */
static void
mpz_gcd(mpz_ctx_t *ctx, mpz_t *gg, mpz_t *aa, mpz_t *bb)
{
  size_t pool_state = pool_save(ctx);
  mpz_t a, b, t1, t2;
  size_t shift;
  size_t a_zeros;
  size_t b_zeros;

  /* Handle special cases */
  if (zero_p(aa)) {
    mpz_abs(ctx, gg, bb);
    goto cleanup;
  }
  if (zero_p(bb)) {
    mpz_abs(ctx, gg, aa);
    goto cleanup;
  }

  /* Fast path when at least one operand is a single limb */
  if (aa->sz <= 1 || bb->sz <= 1) {
    mpz_t *small_z = (aa->sz <= 1) ? aa : bb;
    mpz_t *big = (aa->sz <= 1) ? bb : aa;
    mp_limb s = (small_z->sz == 0) ? 0 : small_z->p[0];
    if (s == 0) {
      mpz_abs(ctx, gg, big);
      goto cleanup;
    }
    mp_limb result;
    if ((s & (s - 1)) == 0) {
      /* Power of 2 (including 1): O(1) without scanning all limbs of big */
      mp_limb lo = (big->sz == 0) ? 0 : big->p[0];
      result = (lo & (s - 1)) ? (lo & (mp_limb)(0u - (unsigned)lo)) : s;
    }
    else {
      mp_limb rem;
      if (big->sz <= 1) {
        rem = (big->sz == 0) ? 0 : big->p[0];
      }
      else {
        mp_dbl_limb r = 0;
        for (size_t i = big->sz; i > 0; i--) {
          r = ((r << DIG_SIZE) | big->p[i - 1]) % s;
        }
        rem = (mp_limb)r;
      }
      result = limb_gcd(s, rem);
    }

    mpz_init(ctx, gg);
    if (result == 0) {
      gg->sn = 0;
      gg->sz = 0;
    }
    else {
      mpz_realloc(ctx, gg, 1);
      gg->p[0] = result;
      gg->sn = 1;
    }
    goto cleanup;
  }

  /* Fast path for <= 64-bit numbers */
  if (aa->sz <= LIMBS_PER_U64 && bb->sz <= LIMBS_PER_U64) {
    uint64_t result = gcd64(mpz_to_u64(aa), mpz_to_u64(bb));
    mpz_init(ctx, gg);
    mpz_set_uint64(ctx, gg, result);
    goto cleanup;
  }

  /* Fast path for powers of 2 */
  if (mpz_power_of_2_p(aa) || mpz_power_of_2_p(bb)) {
    a_zeros = mpz_trailing_zeros(aa);
    b_zeros = mpz_trailing_zeros(bb);
    size_t min_zeros = (a_zeros < b_zeros) ? a_zeros : b_zeros;

    mpz_init_set_int(ctx, gg, 1);
    mpz_mul_2exp(ctx, gg, gg, (mrb_int)min_zeros);
    goto cleanup;
  }

  mpz_init_temp(ctx, &a, aa->sz);
  mpz_abs_copy(ctx, &a, aa);
  mpz_init_temp(ctx, &b, bb->sz);
  mpz_abs_copy(ctx, &b, bb);

  a_zeros = mpz_trailing_zeros(&a);
  b_zeros = mpz_trailing_zeros(&b);
  shift = (a_zeros < b_zeros) ? a_zeros : b_zeros;

  if (a_zeros > 0) {
    mpz_div_2exp(ctx, &a, &a, a_zeros);
  }
  else {
    trim(&a);
  }
  if (b_zeros > 0) {
    mpz_div_2exp(ctx, &b, &b, b_zeros);
  }
  else {
    trim(&b);
  }

  if (mpz_cmp(&a, &b) < 0) {
    mpz_swap(&a, &b);
  }

  mpz_init(ctx, &t1);
  mpz_init(ctx, &t2);

  /* Lehmer main loop. Invariant: a >= b > 0, both trimmed. */
  while (a.sz > LIMBS_PER_U64 && !zero_p(&b)) {
    mp_limb u0 = 1, v0 = 0, u1 = 0, v1 = 1;
    int even = 1;

    if (a.sz <= b.sz + 1) {
      /* Extract top 2*DIG_SIZE-bit prefixes aligned to a's MSB.
         Since a.sz > LIMBS_PER_U64 >= 2, a.sz >= 3 always holds. */
      size_t n = a.sz;
      int s = lzb(a.p[n - 1]);
      mp_dbl_limb ah, bh;
      if (s == 0) {
        ah = ((mp_dbl_limb)a.p[n - 1] << DIG_SIZE) | a.p[n - 2];
        bh = ((mp_dbl_limb)dg(&b, n - 1) << DIG_SIZE) | dg(&b, n - 2);
      }
      else {
        ah = ((mp_dbl_limb)a.p[n - 1] << (DIG_SIZE + s)) |
             ((mp_dbl_limb)a.p[n - 2] << s) |
             ((mp_dbl_limb)a.p[n - 3] >> (DIG_SIZE - s));
        bh = ((mp_dbl_limb)dg(&b, n - 1) << (DIG_SIZE + s)) |
             ((mp_dbl_limb)dg(&b, n - 2) << s) |
             ((mp_dbl_limb)dg(&b, n - 3) >> (DIG_SIZE - s));
      }

      /* Unsigned Lehmer cofactor loop:
         Even step k: r_k = u0*A - v0*B, r_{k+1} = v1*B - u1*A
         Odd  step k: r_k = v0*B - u0*A, r_{k+1} = u1*A - v1*B
         Accept quotient q only when exactness guarantees both
         r_{k+2} > 0 and r_{k+1} > r_{k+2} with cofactors fitting mp_limb. */
      while (bh > 0) {
        mp_dbl_limb q = ah / bh;
        if (q > DIG_MASK) break;
        mp_dbl_limb r = ah - q * bh;
        mp_dbl_limb nu = (mp_dbl_limb)u0 + q * (mp_dbl_limb)u1;
        mp_dbl_limb nv = (mp_dbl_limb)v0 + q * (mp_dbl_limb)v1;
        if (nu > DIG_MASK || nv > DIG_MASK) break;

        if (even) {
          if (r < nv || bh - r < (mp_dbl_limb)u1 + nu) break;
        }
        else {
          if (r < nu || bh - r < (mp_dbl_limb)v1 + nv) break;
        }

        u0 = u1; v0 = v1;
        u1 = (mp_limb)nu; v1 = (mp_limb)nv;
        ah = bh; bh = r;
        even = !even;
      }
    }

    if (u1 == 0) {
      /* Unbalanced pair (a.sz > b.sz + 1), large quotient, or close prefixes:
         perform one Euclidean step and reclaim temporary pool space. */
      size_t step_pool = pool_save(ctx);
      mpz_t rem;
      mpz_init_temp(ctx, &rem, b.sz);
      mpz_mod(ctx, &rem, &a, &b);
      if (zero_p(&rem)) {
        mpz_clear(ctx, &rem);
        pool_restore(ctx, step_pool);
        mpz_swap(&a, &b);
        zero(&b);
        break;
      }
      memcpy(a.p, rem.p, rem.sz * sizeof(mp_limb));
      a.sz = rem.sz;
      a.sn = 1;
      mpz_clear(ctx, &rem);
      pool_restore(ctx, step_pool);
      mpz_swap(&a, &b);
    }
    else {
      /* Apply one multi-limb linear combination. Both new values are <= b,
         so m = b.sz limbs suffice for exact results. */
      size_t m = b.sz;
      if (!t1.p) {
        mpz_init_temp(ctx, &t1, m);
        mpz_init_temp(ctx, &t2, m);
      }
      if (even) {
        t1.sz = mpn_submul_pair(t1.p, a.p, u0, b.p, v0, m);
        t1.sn = (t1.sz > 0) ? 1 : 0;
        t2.sz = mpn_submul_pair(t2.p, b.p, v1, a.p, u1, m);
        t2.sn = (t2.sz > 0) ? 1 : 0;
        mpz_swap(&a, &t1);
        mpz_swap(&b, &t2);
      }
      else if (u0 == 0) {
        /* Single step (k == 1): v0 == 1, so a' = b and b' = u1*a - v1*b. */
        t2.sz = mpn_submul_pair(t2.p, a.p, u1, b.p, v1, m);
        t2.sn = (t2.sz > 0) ? 1 : 0;
        mpz_swap(&a, &b);
        mpz_swap(&b, &t2);
      }
      else {
        t1.sz = mpn_submul_pair(t1.p, b.p, v0, a.p, u0, m);
        t1.sn = (t1.sz > 0) ? 1 : 0;
        t2.sz = mpn_submul_pair(t2.p, a.p, u1, b.p, v1, m);
        t2.sn = (t2.sz > 0) ? 1 : 0;
        mpz_swap(&a, &t1);
        mpz_swap(&b, &t2);
      }
    }
  }

  if (zero_p(&b)) {
    if (shift > 0) {
      mpz_mul_2exp(ctx, gg, &a, (mrb_int)shift);
    }
    else {
      mpz_set(ctx, gg, &a);
    }
  }
  else {
    /* Both a and b now fit in uint64_t */
    uint64_t g = gcd64(mpz_to_u64(&a), mpz_to_u64(&b));
    if (shift > 0) {
      mpz_t g_tmp;
      mp_limb g_limbs[LIMBS_PER_U64];
      size_t g_sz = 0;
      while (g > 0) {
        g_limbs[g_sz++] = (mp_limb)LOW(g);
        g >>= DIG_SIZE;
      }
      g_tmp.p = g_limbs;
      g_tmp.sz = g_sz;
      g_tmp.sn = (g_sz > 0) ? 1 : 0;
      mpz_mul_2exp(ctx, gg, &g_tmp, (mrb_int)shift);
    }
    else {
      mpz_set_uint64(ctx, gg, g);
    }
  }

  mpz_clear(ctx, &t1);
  mpz_clear(ctx, &t2);
  mpz_clear(ctx, &a);
  mpz_clear(ctx, &b);
cleanup:
  pool_keep(ctx, &pool_state, gg);
  pool_restore(ctx, pool_state);
}


static size_t
mpz_bits(const mpz_t *x)
{
  if (x->sz == 0 || x->sn == 0) return 0;

  size_t limb_bits = sizeof(mp_limb) * 8;

  /* Get the most significant non-zero limb */
  size_t i = x->sz - 1;
  while (i > 0 && x->p[i] == 0) {
    i--;
  }
  mp_limb high = x->p[i];
  if (high == 0) return 0;

  /* Number of bits = total full limbs + significant bits in top limb */
  return i * limb_bits + (limb_bits - lzb(high));
}

/* Compute Barrett parameter mu = floor(2^(2k) / m) where k ~ log2(m) */
static void
mpz_barrett_mu(mpz_ctx_t *ctx, mpz_t *mu, mpz_t *m)
{
  size_t k = mpz_bits(m);
  mpz_t temp;

  mpz_init_set_int(ctx, &temp, 1);
  mpz_mul_2exp(ctx, &temp, &temp, 2 * k);  /* temp = 2^(2k) */
  mpz_mdiv(ctx, mu, &temp, m);             /* mu = floor(2^(2k) / m) */
  mpz_clear(ctx, &temp);
}

/* Barrett reduction: r = x mod m using precomputed mu */
static void
mpz_barrett_reduce(mpz_ctx_t *ctx, mpz_t *r, mpz_t *x, mpz_t *m, mpz_t *mu)
{
  size_t k = mpz_bits(m);

  /* If x < m, then x mod m = x */
  if (mpz_cmp(x, m) < 0) {
    mpz_set(ctx, r, x);
    return;
  }

  /* Save pool state for proper cleanup of temporary allocations */
  size_t pool_state = pool_save(ctx);

  /* Tighten buffer capacities and drop q3 (shift q2 in-place) so even
     2048-bit moduli stay inside the 512-limb stack pool. */
  size_t digs = (k > 1) ? (k - 1) / DIG_SIZE : 0;
  size_t q1_sz = (x->sz > digs) ? (x->sz - digs) : 1;
  size_t q2_sz = q1_sz + mu->sz;

  mpz_t q1, q2, qm;
  mpz_init_temp(ctx, &q2, q2_sz);

  size_t q1_pool = pool_save(ctx);
  mpz_init_temp(ctx, &q1, q1_sz);

  /* Step 1: q1 = floor(x / 2^(k-1)) */
  if (k > 1) {
    mpz_div_2exp(ctx, &q1, x, k - 1);
  }
  else {
    mpz_set(ctx, &q1, x);
  }

  /* Step 2: q2 = q1 * mu */
  mpz_mul(ctx, &q2, &q1, mu);
  mpz_clear(ctx, &q1);
  pool_keep(ctx, &q1_pool, &q2);
  pool_restore(ctx, q1_pool);

  /* Step 3: q2 = floor(q2 / 2^(k+1)) in-place */
  mpz_div_2exp(ctx, &q2, &q2, k + 1);

  /* Step 4: r = x - q2 * m (q2 <= floor(x / m), so q2 * m <= x always) */
  mpz_init_temp(ctx, &qm, q2.sz + m->sz);
  mpz_mul(ctx, &qm, &q2, m);
  mpz_sub(ctx, r, x, &qm);

  /* Step 5: Final correction - ensure 0 <= r < m */
  while (mpz_cmp(r, m) >= 0) {
    mpz_sub(ctx, r, r, m);
  }

  /* Cleanup temporaries */
  mpz_clear(ctx, &qm);
  mpz_clear(ctx, &q2);

  /* Restore pool state to free any temporary pool allocations */
  pool_keep(ctx, &pool_state, r);
  pool_restore(ctx, pool_state);
}

/* Exact floor integer square root for all uint64_t (pure integer, works with MRB_NO_FLOAT). */
static uint64_t
isqrt64(uint64_t n)
{
  if (n < 2) return n;

  unsigned int bits = 64u;
  while (bits > (unsigned int)DIG_SIZE && (n >> (bits - (unsigned int)DIG_SIZE)) == 0) {
    bits -= (unsigned int)DIG_SIZE;
  }
  bits -= (unsigned int)lzb((mp_limb)(n >> (bits - (unsigned int)DIG_SIZE)));
  uint64_t x = (uint64_t)1 << ((bits + 1u) >> 1);
  for (;;) {
    uint64_t y = (x + n / x) >> 1;
    if (y >= x) return x;
    x = y;
  }
}

/* Extract floor(x / 2^drop_bits) into uint64_t; requires mpz_bits(x) - drop_bits <= 64. */
static uint64_t
mpz_extract_top64(const mpz_t *x, size_t drop_bits)
{
  size_t limb_idx = drop_bits / DIG_SIZE;
  unsigned int bit_off = (unsigned int)(drop_bits % DIG_SIZE);
  uint64_t top = 0;

  if (limb_idx >= x->sz) return 0;

  if (bit_off == 0) {
    for (size_t i = x->sz; i > limb_idx; i--) {
      top = (top << DIG_SIZE) | x->p[i - 1];
    }
  }
  else {
    for (size_t i = x->sz; i > limb_idx + 1; i--) {
      top = (top << DIG_SIZE) | x->p[i - 1];
    }
    top = (top << (DIG_SIZE - bit_off)) | (uint64_t)(x->p[limb_idx] >> bit_off);
  }
  return top;
}

static void
mpz_sqrt(mpz_ctx_t *ctx, mpz_t *z, mpz_t *x)
{
  mrb_assert(x->sn >= 0);

  size_t xbits = mpz_bits(x);
  if (xbits == 0) {
    zero(z);
    trim(z);
    return;
  }

  if (xbits <= 64) {
    uint64_t r = isqrt64(mpz_extract_top64(x, 0));
    mpz_set_uint64(ctx, z, r);
    return;
  }

  /* Precision-doubling Newton integer square root (Mark Dickinson / CPython):
     Let c = (xbits - 1) / 2 so 2^(2c) <= x < 2^(2c+2). Starting from
     d = c >> shifts with 16 <= d <= 31 (top <= 64 bits), each step doubles
     precision from d to d_next = c >> shifts while maintaining
     (s - 1)^2 < floor(x / 2^(2*(c - d))) < (s + 1)^2. */
  size_t c = (xbits - 1) / 2;
  unsigned int shifts = 0;
  size_t d = c;
  while (d >= 32) {
    d >>= 1;
    shifts++;
  }

  mpz_t s, t;
  mpz_init(ctx, &s);
  mpz_set_uint64(ctx, &s, isqrt64(mpz_extract_top64(x, 2 * (c - d))));
  mpz_init(ctx, &t);

  while (shifts-- > 0) {
    size_t d_next = c >> shifts;
    size_t e = d_next - d;
    mpz_div_2exp(ctx, &t, x, 2 * c - d - d_next + 1);
    udiv(ctx, &t, NULL, &t, &s);
    mpz_mul_2exp(ctx, &s, &s, (mrb_int)(e - 1));
    mpz_add(ctx, &s, &s, &t);
    d = d_next;
  }

  /* At d == c, s is either floor(sqrt(x)) or floor(sqrt(x)) + 1. */
  mpz_sqr(ctx, &t, &s);
  if (ucmp(&t, x) > 0) {
    mpz_sub_int(ctx, &s, 1);
  }

  mpz_move(ctx, z, &s);
  mpz_clear(ctx, &t);
}


/* Barrett reduction for efficient modular arithmetic with repeated operations */

/*
 * Montgomery Reduction
 *
 * Montgomery reduction computes x * R^(-1) mod n without division, where
 * R = 2^(k*64) for a k-limb modulus. This is faster than Barrett for
 * repeated modular operations with the same modulus (e.g., modular exponentiation).
 *
 * Requirements:
 * - n must be ODD (n[0] & 1 == 1)
 * - R > n (automatically satisfied since R = 2^(k*64) >= 2^64 > any k-limb number)
 *
 * Key insight: Instead of computing x mod n directly, we work in "Montgomery form"
 * where a' = a * R mod n. Multiplication in Montgomery form:
 *   a' * b' = (aR)(bR) * R^(-1) mod n = abR mod n = (ab)'
 */

/*
 * Compute rho = -n[0]^(-1) mod 2^DIG_SIZE using Newton's method.
 * This is the Montgomery constant needed for reduction.
 */
static mp_limb
montgomery_setup(mp_limb n0)
{
  /* n must be odd for this to work */
  mrb_assert((n0 & 1) == 1);

  /*
   * Newton's method for modular inverse:
   * x_{i+1} = x_i * (2 - n0 * x_i) mod 2^k
   *
   * Starting with x = 1 (which satisfies x * n0 ≡ 1 mod 2),
   * each iteration doubles the number of correct bits.
   */
  mp_limb x = 1;

  /* 6 iterations: 1 -> 2 -> 4 -> 8 -> 16 -> 32 -> 64 bits,
     enough for any DIG_SIZE */
  for (int i = 0; i < 6; i++) {
    /* mod 2^DIG_SIZE by truncation; mp_dbl_limb keeps a 16-bit mp_limb
       from promoting to int, where the products can overflow */
    x = (mp_limb)(x * (2 - (mp_dbl_limb)n0 * x));
  }

  /* Return -x mod 2^DIG_SIZE = negation of modular inverse */
  return (mp_limb)0 - x;
}

/*
 * Limb-level in-place Montgomery reduction (REDC): rp = T * R^(-1) mod n
 *
 * Input:  work[0..2k] holds T < R * n (with work[2k] == 0).
 *         np[0..k-1] is the odd modulus n, rho = -n[0]^(-1) mod 2^DIG_SIZE.
 * Output: rp[0..k-1] receives T * R^(-1) mod n in [0, n-1].
 *         Returns trimmed limb length (0..k).
 */
static size_t
mpn_montgomery_reduce_inplace(mp_limb *rp, mp_limb *work,
                              const mp_limb *np, size_t k, mp_limb rho)
{
  /* Main Montgomery reduction loop:
   * For i = 0 to k-1:
   *   m = work[i] * rho mod 2^DIG_SIZE
   *   work[i..i+k] += m * n
   * Since T < R*n and sum(m_i * B^i * n) < R*n, the total stays < 2*R*n < 2*B^(2k),
   * so carries never exceed work[2k] (at most 1). */
  for (size_t i = 0; i < k; i++) {
    mp_limb m = (mp_limb)((mp_dbl_limb)work[i] * rho);
    mp_limb carry = mpn_addmul_1(work + i, np, k, m);

    for (size_t j = i + k; carry && j <= 2 * k; j++) {
      mp_dbl_limb sum = (mp_dbl_limb)work[j] + carry;
      work[j] = (mp_limb)sum;
      carry = (mp_limb)(sum >> DIG_SIZE);
    }
  }

  /* Upper limbs work[k..2k] hold u = (T + m*n) / R < 2*n.
   * Subtract n once if u >= n (i.e. work[2k] != 0 or work[k..2k-1] >= n). */
  const mp_limb *u = work + k;
  if (work[2 * k] != 0 || mpn_cmp(u, np, k) >= 0) {
    mpn_sub_n(rp, u, np, k);
  }
  else if (rp != u) {
    mpn_copyi(rp, u, k);
  }

  size_t len = k;
  while (len > 0 && rp[len - 1] == 0) len--;
  return len;
}

/*
 * Compute R^2 mod n, needed for converting to Montgomery form.
 * a' = REDC(a * R^2) = a * R mod n
 */
static void
mpz_montgomery_calc_R2(mpz_ctx_t *ctx, mpz_t *R2, const mpz_t *n)
{
  size_t k = digits((mpz_t*)n);

  /* R = 2^(k*DIG_SIZE), so R^2 = 2^(2*k*DIG_SIZE) */
  mpz_init_set_int(ctx, R2, 1);
  mpz_mul_2exp(ctx, R2, R2, 2 * k * DIG_SIZE);

  /* R2 = R^2 mod n */
  mpz_mod(ctx, R2, R2, (mpz_t*)n);
}

/*
 * Montgomery modular exponentiation: result = base^exp mod n
 * Requires n to be odd.
 */
static void
mpz_powm_montgomery(mpz_ctx_t *ctx, mpz_t *result,
                    const mpz_t *base, const mpz_t *exp, const mpz_t *n)
{
  size_t pool_state = pool_save(ctx);
  size_t k = digits((mpz_t*)n);
  mrb_assert(k > 0 && (n->p[0] & 1) == 1);

  /* Setup Montgomery parameters */
  mp_limb rho = montgomery_setup(n->p[0]);

  /* Compute R^2 mod n for conversion to Montgomery form */
  mpz_t R2;
  mpz_montgomery_calc_R2(ctx, &R2, n);

  /* Hoist workspace and accumulator buffers once outside the loop.
   * For moduli at or above KARATSUBA_THRESHOLD, allocate these long-lived
   * buffers on the heap so the pool stays free for repeated Karatsuba /
   * Toom-3 scratch inside the exponentiation loop. */
  mrb_bool need_temp = (k >= KARATSUBA_THRESHOLD);
  size_t work_size = 2 * k + 2;
  mp_limb *work = NULL;
  if (!need_temp && MPZ_HAS_POOL(ctx)) {
    work = pool_alloc(MPZ_POOL(ctx), work_size);
  }
  mrb_bool work_heap = (work == NULL);
  if (work_heap) {
    work = temp_alloc(ctx, NULL, work_size);
  }

  /* Allocate fixed-capacity k-limb buffers for acc and base_mont */
  mpz_t acc, base_mont, temp;
  if (need_temp) {
    mpz_init_heap(ctx, &acc, k);
    mpz_init_heap(ctx, &base_mont, k);
    mpz_init_heap(ctx, &temp, 2 * k + 2);
  }
  else {
    mpz_init_temp(ctx, &acc, k);
    mpz_init_temp(ctx, &base_mont, k);
  }

  /* Initialize accumulator to 1 in Montgomery form: acc = REDC(R^2) = R mod n */
  mpn_copyi(work, R2.p, R2.sz);
  mpn_zero(work + R2.sz, 2 * k + 1 - R2.sz);
  acc.sz = mpn_montgomery_reduce_inplace(acc.p, work, n->p, k, rho);
  acc.sn = (acc.sz == 0) ? 0 : 1;

  /* Convert base to Montgomery form: base_mont = REDC(base_reduced * R^2).
   * Skip mpz_mmod when 0 <= base < n already holds. */
  mpz_t base_reduced;
  const mpz_t *base_src = base;
  mrb_bool reduced_alloc = FALSE;
  if (base->sn < 0 || ucmp((mpz_t*)base, (mpz_t*)n) >= 0) {
    mpz_init(ctx, &base_reduced);
    mpz_mmod(ctx, &base_reduced, (mpz_t*)base, (mpz_t*)n);
    base_src = &base_reduced;
    reduced_alloc = TRUE;
  }

  size_t base_len = digits((mpz_t*)base_src);
  if (zero_p(base_src) || base_len == 0 || zero_p(&R2) || R2.sz == 0) {
    base_mont.sz = 0;
    base_mont.sn = 0;
  }
  else {
    if (!need_temp) {
      size_t prod_len = base_len + R2.sz;
      mpz_mul_basic_limbs(work, base_src->p, base_len, R2.p, R2.sz);
      mpn_zero(work + prod_len, 2 * k + 1 - prod_len);
    }
    else {
      mpz_mul(ctx, &temp, (mpz_t*)base_src, &R2);
      mpn_copyi(work, temp.p, temp.sz);
      mpn_zero(work + temp.sz, 2 * k + 1 - temp.sz);
    }
    base_mont.sz = mpn_montgomery_reduce_inplace(base_mont.p, work, n->p, k, rho);
    base_mont.sn = (base_mont.sz == 0) ? 0 : 1;
  }

  if (reduced_alloc) {
    mpz_clear(ctx, &base_reduced);
  }
  mpz_clear(ctx, &R2);

  /* Binary exponentiation in Montgomery form */
  size_t exp_len = digits((mpz_t*)exp);
  for (size_t i = 0; i < exp_len; i++) {
    mp_limb e = exp->p[i];
    for (size_t j = 0; j < sizeof(mp_limb) * 8; j++) {
      if ((e & 1) == 1) {
        /* acc = REDC(acc * base_mont) */
        if (acc.sz == 0 || base_mont.sz == 0) {
          acc.sz = 0;
          acc.sn = 0;
        }
        else {
          if (!need_temp) {
            size_t prod_len = acc.sz + base_mont.sz;
            mpz_mul_basic_limbs(work, acc.p, acc.sz, base_mont.p, base_mont.sz);
            mpn_zero(work + prod_len, 2 * k + 1 - prod_len);
          }
          else {
            mpz_mul(ctx, &temp, &acc, &base_mont);
            mpn_copyi(work, temp.p, temp.sz);
            mpn_zero(work + temp.sz, 2 * k + 1 - temp.sz);
          }
          acc.sz = mpn_montgomery_reduce_inplace(acc.p, work, n->p, k, rho);
          acc.sn = (acc.sz == 0) ? 0 : 1;
        }
      }
      e >>= 1;
      if (i == exp_len - 1 && e == 0) break;

      /* base_mont = REDC(base_mont^2) */
      if (base_mont.sz > 0) {
        if (!should_use_toom3(base_mont.sz)) {
          size_t prod_len = 2 * base_mont.sz;
          mpz_sqr_basic_limbs(work, base_mont.p, base_mont.sz);
          mpn_zero(work + prod_len, 2 * k + 1 - prod_len);
        }
        else {
          mpz_sqr(ctx, &temp, &base_mont);
          mpn_copyi(work, temp.p, temp.sz);
          mpn_zero(work + temp.sz, 2 * k + 1 - temp.sz);
        }
        base_mont.sz = mpn_montgomery_reduce_inplace(base_mont.p, work, n->p, k, rho);
        base_mont.sn = (base_mont.sz == 0) ? 0 : 1;
      }
    }
  }

  /* Convert result back from Montgomery form: result = REDC(acc) */
  mpn_copyi(work, acc.p, acc.sz);
  mpn_zero(work + acc.sz, 2 * k + 1 - acc.sz);
  mpz_realloc(ctx, result, k);
  result->sz = mpn_montgomery_reduce_inplace(result->p, work, n->p, k, rho);
  result->sn = (result->sz == 0) ? 0 : 1;

  /* Cleanup */
  if (need_temp) {
    mpz_clear(ctx, &temp);
  }
  mpz_clear(ctx, &base_mont);
  mpz_clear(ctx, &acc);
  if (work_heap) {
    temp_free(ctx, work);
  }
  pool_keep(ctx, &pool_state, result);
  pool_restore(ctx, pool_state);
}

/* --- mruby functions --- */
/* initialize mpz_t from RBigint (not need to clear) */
static void
bint_as_mpz(struct RBigint *b, mpz_t *x)
{
  x->p = RBIGINT_ARY(b);
  x->sz = RBIGINT_SIZE(b);
  x->sn = RBIGINT_SIGN(b);
}

/* Transfer mpz_t data to RBigint structure */
static void
bint_set(mpz_ctx_t *ctx, struct RBigint *b, mpz_t *x)
{
  if (x->sz <= RBIGINT_EMBED_SIZE_MAX) {
    RBIGINT_SET_EMBED_SIZE(b, x->sz);
    RBIGINT_SET_EMBED_SIGN(b, x->sn);
    if (x->p) {
      memcpy(RBIGINT_EMBED_ARY(b), x->p, x->sz*sizeof(mp_limb));
    }
    else {
      /* Initialize embedded array to zero when x->p is NULL */
      memset(RBIGINT_EMBED_ARY(b), 0, x->sz*sizeof(mp_limb));
    }
    mpz_clear(ctx, x);
  }
  else {
    RBIGINT_SET_HEAP(b);
    mpz_init(ctx, &b->as.heap);  /* Initialize before mpz_move */
    mpz_move(ctx, &b->as.heap, x);
    temp_forget(ctx, b->as.heap.p);  /* the RBigint owns it now */
  }
}

static struct RBigint*
bint_new(mpz_ctx_t *ctx, mpz_t *x)
{
  struct RBigint *b = MRB_OBJ_ALLOC(MPZ_MRB(ctx), MRB_TT_BIGINT, MPZ_MRB(ctx)->integer_class);
  bint_set(ctx, b, x);
  return b;
}

static mrb_value
bint_new_uint64(mrb_state *mrb, uint64_t u, short sn)
{
  mp_limb buf[MPZ_INT_LIMBS];
  mpz_t z;

  mpz_from_uint64(&z, buf, u, sn);
  if (MPZ_INT_LIMBS <= RBIGINT_EMBED_SIZE_MAX ||
      z.sz <= RBIGINT_EMBED_SIZE_MAX) {
    struct RBigint *b = MRB_OBJ_ALLOC(mrb, MRB_TT_BIGINT, mrb->integer_class);
    RBIGINT_SET_EMBED_SIZE(b, z.sz);
    RBIGINT_SET_EMBED_SIGN(b, z.sn);
    if (z.sz > 0) {
      memcpy(RBIGINT_EMBED_ARY(b), buf, z.sz * sizeof(mp_limb));
    }
    return mrb_obj_value(b);
  }
  MPZ_CTX_INIT(mrb, ctx, pool);
  mpz_t heap_z;
  mpz_init_set(ctx, &heap_z, &z);
  return mrb_obj_value(bint_new(ctx, &heap_z));
}

mrb_value
mrb_bint_new_int(mrb_state *mrb, mrb_int x)
{
  uint64_t u = (x < 0) ? (uint64_t)((mrb_uint)0 - (mrb_uint)x)
                       : (uint64_t)(mrb_uint)x;
  return bint_new_uint64(mrb, u, x < 0 ? -1 : 1);
}

#ifdef MRB_INT32
mrb_value
mrb_bint_new_int64(mrb_state *mrb, int64_t n)
{
  uint64_t u = (n < 0) ? (uint64_t)0 - (uint64_t)n : (uint64_t)n;
  return bint_new_uint64(mrb, u, n < 0 ? -1 : 1);
}
#endif

mrb_value
mrb_bint_new_uint64(mrb_state *mrb, uint64_t x)
{
  return bint_new_uint64(mrb, x, 1);
}

/* the value of `b` as Ruby holds it: itself, or a fixnum when it fits one.
   `b` may be an object Ruby already has. */
static mrb_value
bint_norm_value(mrb_state *mrb, struct RBigint *b)
{
  mrb_int i;
  mpz_t a;

  bint_as_mpz(b, &a);
  if (mpz_get_int(&a, &i)) {
    return mrb_int_value(mrb, i);
  }
  return mrb_obj_value(b);
}

/* Shared with bigint_bytes.c; see bigint.h. */
mrb_value
mrb_bint_new_mpz(mpz_ctx_t *ctx, mpz_t *z)
{
  mrb_int i;
  if (mpz_get_int(z, &i)) {
    mpz_clear(ctx, z);
    return mrb_int_value(MPZ_MRB(ctx), i);
  }
  return mrb_obj_value(bint_new(ctx, z));
}

mrb_value
mrb_bint_new_str(mrb_state *mrb, const char *x, mrb_int len, mrb_int base)
{
  mpz_t z;
  int sn = 1;

  if (base < 0) {
    base = -base;
    sn = -1;
  }
  mrb_assert(2 <= base && base <= 36);

  MPZ_CTX_INIT(mrb, ctx, pool);
  mpz_init_set_str(ctx, &z, x, len, base);
  if (sn < 0) {
    z.sn = sn;
  }
  return mrb_bint_new_mpz(ctx, &z);
}

void
mrb_gc_free_bint(mrb_state *mrb, struct RBasic *x)
{
  struct RBigint *b = (struct RBigint*)x;

  if (!RBIGINT_EMBED_P(b) && b->as.heap.p) {
    mrb_free(mrb, b->as.heap.p);
    b->as.heap.p = NULL;
  }
}

#ifndef MRB_NO_FLOAT
mrb_value
mrb_bint_new_float(mrb_state *mrb, mrb_float x)
{
  /* x should not be NaN nor Infinity */
  mrb_assert(!isnan(x) && !isinf(x));

  if (FIXABLE_FLOAT(x)) {
    return mrb_int_value(mrb, (mrb_int)x);
  }

  short sn = 1;
  if (x < 0.0) {
    x = -x;
    sn = -1;
  }

  int exp;
#ifdef MRB_USE_FLOAT32
  mrb_float fm = frexpf(x, &exp);
#else
  mrb_float fm = frexp(x, &exp);
#endif
  uint64_t mant = (uint64_t)(fm * (mrb_float)((uint64_t)1 << MRB_FLT_MANT_DIG));

  size_t shift;
#if MRB_INT_BIT <= MRB_FLT_MANT_DIG
  if (exp <= MRB_FLT_MANT_DIG) {
    mant >>= (MRB_FLT_MANT_DIG - exp);
    if (sn < 0 && mant == (uint64_t)MRB_INT_MAX + 1) {
      return mrb_int_value(mrb, MRB_INT_MIN);
    }
    shift = 0;
  }
  else {
    shift = (size_t)(exp - MRB_FLT_MANT_DIG);
  }
#else
  shift = (size_t)(exp - MRB_FLT_MANT_DIG);
#endif

  size_t sz = ((size_t)exp + DIG_SIZE - 1) / DIG_SIZE;
  size_t digs = shift / DIG_SIZE;
  unsigned int bs = (unsigned int)(shift % DIG_SIZE);

  struct RBigint *b = MRB_OBJ_ALLOC(mrb, MRB_TT_BIGINT, mrb->integer_class);
  mp_limb *p;
  if (sz <= RBIGINT_EMBED_SIZE_MAX) {
    RBIGINT_SET_EMBED_SIZE(b, sz);
    RBIGINT_SET_EMBED_SIGN(b, sn);
    p = RBIGINT_EMBED_ARY(b);
  }
  else {
    RBIGINT_SET_HEAP(b);
    b->as.heap.p = NULL;
    b->as.heap.sz = 0;
    b->as.heap.sn = 0;
    p = (mp_limb*)mrb_malloc(mrb, sz * sizeof(mp_limb));
    b->as.heap.p = p;
    b->as.heap.sz = sz;
    b->as.heap.sn = sn;
  }

  mpn_zero(p, digs);
  size_t i = digs;
  if (bs > 0) {
    p[i++] = LOW((mp_limb)(mant << bs));
    mant >>= (DIG_SIZE - bs);
  }
  while (i < sz) {
    p[i++] = LOW((mp_limb)mant);
    mant >>= DIG_SIZE;
  }
  return mrb_obj_value(b);
}

mrb_float
mrb_bint_as_float(mrb_state *mrb, mrb_value self)
{
  mpz_t m;
  bint_as_mpz(RBIGINT(self), &m);

  /* Adding the digits into a Float rounds each partial sum, so a number
     longer than a mantissa could round the wrong way. Keep instead the top
     bits of the magnitude, a mantissa and two more, and fold every bit below
     them into the lowest one: converting those bits rounds to nearest, ties
     to even, as the whole number would. They fit in an int64_t and in a
     double exactly, so no conversion on the way rounds them first. */
  size_t bits = mpz_bits(&m);
  if (bits == 0) return 0.0;
  if (bits > (size_t)MRB_FLT_MAX_EXP) {
    return m.sn < 0 ? -(mrb_float)INFINITY : (mrb_float)INFINITY;
  }

  enum { KEEP_BITS = MRB_FLT_MANT_DIG + 2 };
  size_t shift = bits > KEEP_BITS ? bits - KEEP_BITS : 0;
  size_t start = shift / DIG_SIZE;
  size_t rem = shift % DIG_SIZE;
  size_t top_idx = (bits - 1) / DIG_SIZE;
  uint64_t top = (uint64_t)(m.p[start] >> rem);

  for (size_t i = start + 1; i <= top_idx; i++) {
    top |= (uint64_t)m.p[i] << ((i - start) * DIG_SIZE - rem);
  }

  if ((top & 1) == 0 && shift > 0) {
    if (rem > 0 && (m.p[start] & (((mp_limb)1 << rem) - 1)) != 0) {
      top |= 1;
    }
    else {
      for (size_t i = start; i > 0; i--) {
        if (m.p[i - 1] != 0) {
          top |= 1;
          break;
        }
      }
    }
  }

#ifdef MRB_USE_FLOAT32
  mrb_float val = ldexpf((float)(int64_t)top, (int)shift);
#else
  mrb_float val = ldexp((double)(int64_t)top, (int)shift);
#endif

  if (m.sn < 0) {
    val = -val;
  }
  return val;
}
#endif

mrb_value
mrb_as_bint(mrb_state *mrb, mrb_value x)
{
  if (mrb_bigint_p(x)) return x;
  return mrb_bint_new_int(mrb, mrb_as_int(mrb, x));
}

/* a stack view for an Integer; see bint_operand() */
static void
bint_int_operand(mrb_state *mrb, mrb_value *v, mpz_t *m, mp_limb buf[MPZ_INT_LIMBS])
{
  mrb_int n;
  if (mrb_integer_p(*v)) {
    n = mrb_integer(*v);
  }
  else {
    n = mrb_as_int(mrb, *v);
    *v = mrb_int_value(mrb, n);
  }
  mpz_from_int(m, buf, n);
}

/* the Bigint itself, or a stack view for an Integer; the Bigint case is
   tested here so the common Bigint operand costs no call */
#define bint_operand(mrb, v, m, buf) do {\
  if (mrb_bigint_p(*(v))) bint_as_mpz(RBIGINT(*(v)), (m));\
  else bint_int_operand((mrb), (v), (m), (buf));\
} while (0)

mrb_int
mrb_bint_as_int(mrb_state *mrb, mrb_value x)
{
  mpz_t m;
  mrb_int i;

  bint_as_mpz(RBIGINT(x), &m);
  if (!mpz_get_int(&m, &i)) {
    mrb_raise(mrb, E_RANGE_ERROR, "integer out of range");
  }
  return i;
}

#ifdef MRB_INT32
int64_t
mrb_bint_as_int64(mrb_state *mrb, mrb_value x)
{
  mpz_t m;
  bint_as_mpz(RBIGINT(x), &m);

  uint64_t u = 0;
  size_t len = digits(&m);

  if (len*sizeof(mp_limb) > sizeof(uint64_t)) {
  out_of_range:
    mrb_raise(mrb, E_RANGE_ERROR, "integer out of range");
  }
  for (size_t i=len; i>0; i--) {
    u <<= DIG_SIZE;
    u |= m.p[i-1];
  }
  if (m.sn < 0) {
    /* The negative range reaches one further than the positive one, so the
       magnitude is compared against |INT64_MIN| here.  That boundary is
       returned as the constant because negating it as an int64_t overflows. */
    if (u > (uint64_t)INT64_MAX + 1) goto out_of_range;
    if (u == (uint64_t)INT64_MAX + 1) return INT64_MIN;
    return -(int64_t)u;
  }
  if (u > INT64_MAX) goto out_of_range;
  return (int64_t)u;
}
#endif

uint64_t
mrb_bint_as_uint64(mrb_state *mrb, mrb_value x)
{
  mpz_t m;
  bint_as_mpz(RBIGINT(x), &m);

  uint64_t u = 0;
  size_t len = digits(&m);

  if (m.sn < 0 || len*sizeof(mp_limb) > sizeof(uint64_t)) {
    mrb_raise(mrb, E_RANGE_ERROR, "integer out of range");
  }
  for (size_t i=len; i>0; i--) {
    u <<= DIG_SIZE;
    u |= m.p[i-1];
  }
  return u;
}

static mrb_bool
int_fit_limb_p(mrb_int i)
{
#if DIG_SIZE == 32
# ifdef MRB_INT64
  // if mp_limb is int32_t
  return (i > INT32_MIN && i <= INT32_MAX);
# else
  // every mrb_int fits but INT32_MIN, which callers negate as an mrb_int
  return i > INT32_MIN;
# endif
#else /* if DIG_SIZE == 16 */
  // if mp_limb is int16_t
  return (i > INT16_MIN && i <= INT16_MAX);
#endif
}

static mrb_value
bint_add(mrb_state *mrb, mrb_value x, mrb_value y, mrb_bool norm)
{
  mpz_t a, b, z;
  mp_limb bbuf[MPZ_INT_LIMBS];

  bint_as_mpz(RBIGINT(x), &a);

  MPZ_CTX_INIT(mrb, ctx, pool);

  if (mrb_integer_p(y)) {
    mrb_int n = mrb_integer(y);
    if (int_fit_limb_p(n)) {
      mpz_init_set(ctx, &z, &a);
      if ((n > 0) ^ (z.sn > 0)) {
        mpz_sub_int(ctx, &z, n<0 ? -n : n);
      }
      else {
        mpz_add_int(ctx, &z, n<0 ? -n : n);
      }
      return norm ? mrb_bint_new_mpz(ctx, &z) : mrb_obj_value(bint_new(ctx, &z));
    }
  }
  bint_operand(mrb, &y, &b, bbuf);
  mpz_init(ctx, &z);
  mpz_add(ctx, &z, &a, &b);
  return norm ? mrb_bint_new_mpz(ctx, &z) : mrb_obj_value(bint_new(ctx, &z));
}

/* unnormalize version of mrb_bint_add */
mrb_value
mrb_bint_add_n(mrb_state *mrb, mrb_value x, mrb_value y)
{
  return bint_add(mrb, x, y, FALSE);
}

mrb_value
mrb_bint_add(mrb_state *mrb, mrb_value x, mrb_value y)
{
#ifndef MRB_NO_FLOAT
  if (mrb_float_p(y)) {
    mrb_float v1 = mrb_bint_as_float(mrb, x);
    mrb_float v2 = mrb_float(y);
    return mrb_float_value(mrb,v1+v2);
  }
#endif
  /* bint_operand() takes `y` as an Integer, which would cut a Rational */
#ifdef MRB_USE_RATIONAL
  if (mrb_type(y) == MRB_TT_RATIONAL) {
    return mrb_rational_add(mrb, y, x);
  }
#endif
#ifdef MRB_USE_COMPLEX
  if (mrb_type(y) == MRB_TT_COMPLEX) {
    return mrb_complex_add(mrb, y, x);
  }
#endif
  return bint_add(mrb, x, y, TRUE);
}

static mrb_value
bint_sub(mrb_state *mrb, mrb_value x, mrb_value y, mrb_bool norm)
{
  mpz_t a, b, z;
  mp_limb abuf[MPZ_INT_LIMBS], bbuf[MPZ_INT_LIMBS];
  MPZ_CTX_INIT(mrb, ctx, pool);

  bint_operand(mrb, &x, &a, abuf);
  if (mrb_integer_p(y) && a.sz > 1 && a.p[a.sz - 1] != 0) {
    mrb_int n = mrb_integer(y);
    if (int_fit_limb_p(n)) {
      mpz_init_set(ctx, &z, &a);
      if ((n > 0) ^ (z.sn > 0)) {
        mpz_add_int(ctx, &z, n<0 ? -n : n);
      }
      else {
        mpz_sub_int(ctx, &z, n<0 ? -n : n);
      }
      return norm ? mrb_bint_new_mpz(ctx, &z) : mrb_obj_value(bint_new(ctx, &z));
    }
  }
  bint_operand(mrb, &y, &b, bbuf);
  mpz_init(ctx, &z);
  mpz_sub(ctx, &z, &a, &b);
  return norm ? mrb_bint_new_mpz(ctx, &z) : mrb_obj_value(bint_new(ctx, &z));
}

/* unnormalize version of mrb_bint_sub */
mrb_value
mrb_bint_sub_n(mrb_state *mrb, mrb_value x, mrb_value y)
{
  return bint_sub(mrb, x, y, FALSE);
}

mrb_value
mrb_bint_sub(mrb_state *mrb, mrb_value x, mrb_value y)
{
#ifndef MRB_NO_FLOAT
  if (mrb_float_p(y)) {
    mrb_float v1 = mrb_bigint_p(x) ? mrb_bint_as_float(mrb, x) : (mrb_float)mrb_as_int(mrb, x);
    mrb_float v2 = mrb_float(y);
    return mrb_float_value(mrb,v1-v2);
  }
#endif
#ifdef MRB_USE_RATIONAL
  if (mrb_type(y) == MRB_TT_RATIONAL) {
    return mrb_rational_sub(mrb, mrb_as_rational(mrb, x), y);
  }
#endif
#ifdef MRB_USE_COMPLEX
  if (mrb_type(y) == MRB_TT_COMPLEX) {
#ifdef MRB_COMPLEX_FLOAT_ONLY
    return mrb_complex_sub(mrb, mrb_complex_new(mrb, mrb_as_float(mrb, x), 0), y);
#else
    return mrb_complex_sub(mrb, mrb_complex_new_value(mrb, x, mrb_fixnum_value(0)), y);
#endif
  }
#endif
  return bint_sub(mrb, x, y, TRUE);
}

static mrb_value
bint_mul(mrb_state *mrb, mrb_value x, mrb_value y, mrb_bool norm)
{
  mpz_t a, b, z;
  mp_limb bbuf[MPZ_INT_LIMBS];

  bint_operand(mrb, &y, &b, bbuf);
  bint_as_mpz(RBIGINT(x), &a);

  MPZ_CTX_INIT(mrb, ctx, pool);
  mpz_init(ctx, &z);
  mpz_mul(ctx, &z, &a, &b);   /* a raise leaves z to the GC (temp_alloc) */
  return norm ? mrb_bint_new_mpz(ctx, &z) : mrb_obj_value(bint_new(ctx, &z));
}

mrb_value
mrb_bint_mul(mrb_state *mrb, mrb_value x, mrb_value y)
{
  if (mrb_integer_p(y)) {
    if (mrb_integer(y) == 0) return mrb_fixnum_value(0);
    if (mrb_integer(y) == 1) return bint_norm_value(mrb, RBIGINT(x));
  }
#ifndef MRB_NO_FLOAT
  if (mrb_float_p(y)) {
    mrb_float v1 = mrb_bint_as_float(mrb, x);
    mrb_float v2 = mrb_float(y);
    return mrb_float_value(mrb,v1*v2);
  }
#endif
#ifdef MRB_USE_RATIONAL
  if (mrb_type(y) == MRB_TT_RATIONAL) {
    return mrb_rational_mul(mrb, y, x);
  }
#endif
#ifdef MRB_USE_COMPLEX
  if (mrb_type(y) == MRB_TT_COMPLEX) {
    return mrb_complex_mul(mrb, y, x);
  }
#endif
  return bint_mul(mrb, x, y, TRUE);
}

/* unnormalize version of mrb_bint_mul; `x` may be an Integer too: the
   product is the same either way round, so a Bigint `y` takes its place */
mrb_value
mrb_bint_mul_n(mrb_state *mrb, mrb_value x, mrb_value y)
{
  if (!mrb_bigint_p(x)) {
    if (mrb_bigint_p(y)) {
      mrb_value t = x; x = y; y = t;
    }
    else {
      x = mrb_as_bint(mrb, x);
    }
  }
  return bint_mul(mrb, x, y, FALSE);
}

mrb_value
mrb_bint_div(mrb_state *mrb, mrb_value x, mrb_value y)
{
  /* callers answer a Float `y` themselves */
  if (mrb_integer_p(y) && mrb_integer(y) == 1) {
    return mrb_bigint_p(x) ? bint_norm_value(mrb, RBIGINT(x))
                           : mrb_int_value(mrb, mrb_as_int(mrb, x));
  }
  mpz_t a, b, z;
  mp_limb abuf[MPZ_INT_LIMBS], bbuf[MPZ_INT_LIMBS];

  bint_operand(mrb, &y, &b, bbuf);
  if (zero_p(&b) || uzero_p(&b)) {
    mrb_int_zerodiv(mrb);
  }
  bint_operand(mrb, &x, &a, abuf);

  MPZ_CTX_INIT(mrb, ctx, pool);
  mpz_init(ctx, &z);
  mpz_mdiv(ctx, &z, &a, &b);
  return mrb_bint_new_mpz(ctx, &z);
}

/* x op y for two mrb_int that overflowed it: op is '+', '-' or '*' */
static mrb_value
bint_ii(mrb_state *mrb, mrb_int x, mrb_int y, char op)
{
  mpz_t a, b, z;
  mp_limb abuf[MPZ_INT_LIMBS], bbuf[MPZ_INT_LIMBS];
  MPZ_CTX_INIT(mrb, ctx, pool);

  mpz_init(ctx, &z);
  mpz_from_int(&a, abuf, x);
  mpz_from_int(&b, bbuf, y);
  switch (op) {
  case '+': mpz_add(ctx, &z, &a, &b); break;
  case '-': mpz_sub(ctx, &z, &a, &b); break;
  default:  mpz_mul(ctx, &z, &a, &b); break;
  }
  return mrb_bint_new_mpz(ctx, &z);
}

mrb_value
mrb_bint_add_ii(mrb_state *mrb, mrb_int x, mrb_int y)
{
  return bint_ii(mrb, x, y, '+');
}

mrb_value
mrb_bint_sub_ii(mrb_state *mrb, mrb_int x, mrb_int y)
{
  return bint_ii(mrb, x, y, '-');
}

mrb_value
mrb_bint_mul_ii(mrb_state *mrb, mrb_int x, mrb_int y)
{
  return bint_ii(mrb, x, y, '*');
}

mrb_value
mrb_bint_mod(mrb_state *mrb, mrb_value x, mrb_value y)
{
  /* callers answer a Float `y` themselves */
  mpz_t a, b, z;
  mp_limb abuf[MPZ_INT_LIMBS], bbuf[MPZ_INT_LIMBS];
  bint_operand(mrb, &x, &a, abuf);
  bint_operand(mrb, &y, &b, bbuf);
  if (zero_p(&b) || uzero_p(&b)) {
    mrb_int_zerodiv(mrb);
  }

  MPZ_CTX_INIT(mrb, ctx, pool);
  mpz_init(ctx, &z);
  mpz_mmod(ctx, &z, &a, &b);
  return mrb_bint_new_mpz(ctx, &z);
}

mrb_value
mrb_bint_rem(mrb_state *mrb, mrb_value x, mrb_value y)
{
  /* called from mrbgems/mruby-numeric-ext/src/numeric_ext.c */
  /* y should not be float */
  mpz_t a, b, z;
  mp_limb abuf[MPZ_INT_LIMBS], bbuf[MPZ_INT_LIMBS];
  bint_operand(mrb, &x, &a, abuf);
  bint_operand(mrb, &y, &b, bbuf);
  if (zero_p(&b) || uzero_p(&b)) {
    mrb_int_zerodiv(mrb);
  }

  MPZ_CTX_INIT(mrb, ctx, pool);
  mpz_init(ctx, &z);
  mpz_mod(ctx, &z, &a, &b);
  return mrb_bint_new_mpz(ctx, &z);
}

mrb_value
mrb_bint_divmod(mrb_state *mrb, mrb_value x, mrb_value y)
{
  /* called from src/numeric.c */
  /* y should not be float */
  mpz_t a, b, c, d;
  mp_limb abuf[MPZ_INT_LIMBS], bbuf[MPZ_INT_LIMBS];
  bint_operand(mrb, &y, &b, bbuf);
  if (zero_p(&b) || uzero_p(&b)) {
    mrb_int_zerodiv(mrb);
  }
  bint_operand(mrb, &x, &a, abuf);

  MPZ_CTX_INIT(mrb, ctx, pool);
  mpz_init(ctx, &c);
  mpz_init(ctx, &d);
  mpz_mdivmod(ctx, &c, &d, &a, &b);
  mrb_value q = mrb_bint_new_mpz(ctx, &c);
  mrb_value r = mrb_bint_new_mpz(ctx, &d);
  return mrb_assoc_new(mrb, q, r);
}

mrb_int
mrb_bint_cmp(mrb_state *mrb, mrb_value x, mrb_value y)
{
  (void)mrb;
  mpz_t a;
  bint_as_mpz(RBIGINT(x), &a);

#ifndef MRB_NO_FLOAT
  if (mrb_float_p(y)) {
    mrb_float f = mrb_float(y);
    if (isnan(f)) return -2;
    if (isinf(f)) return f < 0 ? 1 : -1;

    size_t abits = mpz_bits(&a);
    int asn = abits ? (a.sn > 0 ? 1 : -1) : 0;

    if (f == 0.0) return asn;
    int fsn = f > 0.0 ? 1 : -1;
    if (asn != fsn) return asn > fsn ? 1 : -1;

    mrb_float af = f < 0.0 ? -f : f;
    if (af < 1.0) return asn;
    int fexp;
#ifdef MRB_USE_FLOAT32
    mrb_float fm = frexpf(af, &fexp);
#else
    mrb_float fm = frexp(af, &fexp);
#endif
    if (abits != (size_t)fexp) {
      return abits > (size_t)fexp ? asn : -asn;
    }

    uint64_t fmant = (uint64_t)(fm * (mrb_float)((uint64_t)1 << MRB_FLT_MANT_DIG));
    size_t shift = abits > (size_t)MRB_FLT_MANT_DIG
                   ? abits - (size_t)MRB_FLT_MANT_DIG : 0;
    uint64_t amant = mpz_extract_top64(&a, shift);
    if (shift == 0) {
      amant <<= (size_t)MRB_FLT_MANT_DIG - abits;
    }
    int cmp;
    if (amant != fmant) {
      cmp = amant > fmant ? 1 : -1;
    }
    else {
      cmp = (shift > 0 && mpz_has_low_bit(&a, shift)) ? 1 : 0;
    }
    return asn > 0 ? cmp : -cmp;
  }
#endif
  if (!mrb_bigint_p(y)) {
    if (!mrb_integer_p(y)) return -2; /* type mismatch */

    mrb_int i1, i2 = mrb_integer(y);
    if (mpz_get_int(&a, &i1)) {
      if (i1 == i2) return 0;
      if (i1 > i2) return 1;
      return -1;
    }
    if (a.sn > 0) return 1;
    return -1;
  }
  mpz_t b;
  bint_as_mpz(RBIGINT(y), &b);
  return mpz_cmp(&a, &b);
}

/* Maximum bits for power result to prevent resource exhaustion */
/* 1 million bits = ~125KB per bigint, ~300,000 decimal digits */
#define MRB_BIGINT_POW_MAX_BITS 1000000

mrb_value
mrb_bint_pow(mrb_state *mrb, mrb_value x, mrb_value y)
{
  mpz_t a;
  mp_limb abuf[MPZ_INT_LIMBS];

  bint_operand(mrb, &x, &a, abuf);
  switch (mrb_type(y)) {
  case MRB_TT_INTEGER:
    break;
  case MRB_TT_BIGINT:
    mrb_raise(mrb, E_TYPE_ERROR, "too big power");
  default:
    mrb_raisef(mrb, E_TYPE_ERROR, "%Y cannot be convert to integer", y);
  }

  mrb_int exp = mrb_integer(y);
  if (exp < 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "negative exponent");
  }

  /* Check if result would be too large */
  /* result_bits ≈ base_bits * exp */
  size_t base_bits = mpz_bits(&a);
  if (base_bits == 0) base_bits = 1;  /* handle 0 and 1 */
  if (exp > 0 && (size_t)exp > MRB_BIGINT_POW_MAX_BITS / base_bits) {
    mrb_raise(mrb, E_RANGE_ERROR, "exponent too large");
  }

  mpz_t z;
  MPZ_CTX_INIT(mrb, ctx, pool);
  mpz_pow(ctx, &z, &a, exp);

  return mrb_bint_new_mpz(ctx, &z);
}

mrb_value
mrb_bint_powm(mrb_state *mrb, mrb_value x, mrb_value exp, mrb_value mod)
{
  mpz_t a, b, c, z;
  mp_limb abuf[MPZ_INT_LIMBS], ebuf[MPZ_INT_LIMBS], cbuf[MPZ_INT_LIMBS];
  mrb_bool neg_mod = FALSE;
  MPZ_CTX_INIT(mrb, ctx, pool);

  bint_operand(mrb, &x, &a, abuf);
  bint_operand(mrb, &mod, &c, cbuf);
  if (zero_p(&c) || uzero_p(&c)) {
    mrb_int_zerodiv(mrb);
  }
  /* The limit mpz_powm() enforces, checked before the base is reduced
     into a temporary as wide as the modulus: raised from in there, that
     temporary was never freed. */
  if ((size_t)c.sz * DIG_SIZE > MRB_BIGINT_BIT_LIMIT / 2) {
    mrb_raise(mrb, E_RANGE_ERROR, "modulus too large");
  }
  bint_operand(mrb, &exp, &b, ebuf);
  if (b.sn < 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "int.pow(n,m): n must be positive");
  }
  if (c.sn < 0) {
    neg_mod = TRUE;
    c.sn = 1;  /* use absolute value */
  }

  /* Take the base modulo |m|, into [0, |m|): the reductions below expect
     that, and one that is negative or at least m**2 gave a wrong result. */
  mpz_t r;
  mpz_init(ctx, &r);
  mpz_mod(ctx, &r, &a, &c);
  if (r.sn < 0 && !uzero_p(&r)) {
    mpz_add(ctx, &r, &r, &c);
  }

  /* Check for zero base case: 0^n = 0 for n > 0 */
  if ((zero_p(&r) || uzero_p(&r)) && b.sn > 0 && !uzero_p(&b)) {
    mpz_clear(ctx, &r);
    return mrb_fixnum_value(0);
  }

  mpz_init(ctx, &z);
  mpz_powm(ctx, &z, &r, &b, &c);
  mpz_clear(ctx, &r);

  /* Apply signed modulo adjustment for negative modulus */
  /* Ruby: result + m for non-zero result when m is negative */
  if (neg_mod && !zero_p(&z) && !uzero_p(&z)) {
    mpz_sub(ctx, &z, &z, &c);  /* z = z - |m| = z + m (since m is negative) */
  }

  return mrb_bint_new_mpz(ctx, &z);
}

mrb_value
mrb_bint_to_s(mrb_state *mrb, mrb_value x, mrb_int base)
{
  mpz_t a;

  bint_as_mpz(RBIGINT(x), &a);
  if (zero_p(&a) || uzero_p(&a)) {
    return mrb_str_new_lit(mrb, "0");
  }
  size_t len = mpz_sizeinbase(&a, (int)base);
  if (sizeof(size_t) >= sizeof(mrb_int) && MRB_INT_MAX-2 < len) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "too long string from Integer");
  }
  mrb_value str = mrb_str_new(mrb, NULL, len+2);
  MPZ_CTX_INIT(mrb, ctx, pool);
  mpz_get_str(ctx, RSTRING_PTR(str), len, base, &a);
  RSTR_SET_LEN(RSTRING(str), strlen(RSTRING_PTR(str)));
  RSTR_CODERANGE_SET(RSTRING(str), MRB_STR_CODERANGE_7BIT);
  return str;
}

mrb_value
mrb_bint_digits(mrb_state *mrb, mrb_value x, mrb_int base)
{
  mpz_t a;
  bint_as_mpz(RBIGINT(x), &a);
  mrb_assert(a.sn >= 0);
  mrb_assert(base >= 2);

  size_t len = a.sz;
  while (len > 0 && a.p[len - 1] == 0) {
    len--;
  }
  if (len == 0 || a.sn == 0) {
    mrb_value digits = mrb_ary_new_capa(mrb, 1);
    mrb_ary_push(mrb, digits, mrb_fixnum_value(0));
    return digits;
  }

  mrb_uint ubase = (mrb_uint)base;

  /* Power-of-2 base <= DIG_BASE: direct linear bit extraction from limbs */
  if ((uint64_t)ubase <= (uint64_t)DIG_BASE && (ubase & (ubase - 1)) == 0) {
    unsigned int k = 0;
    for (uint64_t t = (uint64_t)ubase; t > 1; t >>= 1) {
      k++;
    }
    size_t total_bits = (len - 1) * DIG_SIZE + (DIG_SIZE - lzb(a.p[len - 1]));
    size_t ndigits = (total_bits + k - 1) / k;
    if (ndigits > (size_t)MRB_INT_MAX) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "too many digits");
    }
    mrb_value digits = mrb_ary_new_capa(mrb, (mrb_int)ndigits);
    int ai = mrb_gc_arena_save(mrb);

    if (k == DIG_SIZE) {
      for (size_t i = 0; i < len; i++) {
        mrb_value v = mrb_int_value(mrb, (mrb_int)a.p[i]);
        mrb_ary_push(mrb, digits, v);
        if (!mrb_fixnum_p(v)) mrb_gc_arena_restore(mrb, ai);
      }
    }
    else {
      mp_limb mask = (mp_limb)(ubase - 1);
      mp_dbl_limb acc = 0;
      unsigned int acc_bits = 0;
      size_t limb_idx = 0;
      for (size_t d = 0; d < ndigits; d++) {
        if (acc_bits < k && limb_idx < len) {
          acc |= (mp_dbl_limb)a.p[limb_idx++] << acc_bits;
          acc_bits += DIG_SIZE;
        }
        mp_limb digit = (mp_limb)acc & mask;
        acc >>= k;
        acc_bits = acc_bits >= k ? acc_bits - k : 0;
        mrb_value v = mrb_int_value(mrb, (mrb_int)digit);
        mrb_ary_push(mrb, digits, v);
        if (!mrb_fixnum_p(v)) mrb_gc_arena_restore(mrb, ai);
      }
    }
    return digits;
  }

  /* General base <= DIG_MASK: batched in-place limb division by base^batch */
  if ((uint64_t)ubase <= (uint64_t)DIG_MASK) {
    mp_limb b = (mp_limb)ubase;
    mp_limb mult = b;
    size_t batch = 1;
    mp_limb max_mult = (mp_limb)(DIG_MASK / b);
    while (mult <= max_mult) {
      mult *= b;
      batch++;
    }

    size_t total_bits = (len - 1) * DIG_SIZE + (DIG_SIZE - lzb(a.p[len - 1]));
    unsigned int b_bits = (unsigned int)(DIG_SIZE - 1 - lzb(b));
    /* Lower bound on digit count: a >= 2^(total_bits-1) and b < 2^(b_bits+1),
       so est <= actual_digits. Round down to a power of two matching
       ary_expand_capa()'s doubling sequence so growth cannot overshoot
       MRB_ARY_LENGTH_MAX and bypass its length check. */
    size_t est = (total_bits - 1) / (b_bits + 1) + 1;
    mrb_int capa = 4;
    while ((size_t)capa <= est / 2 && capa <= MRB_INT_MAX / 2) {
      capa *= 2;
    }

    mrb_value digits = mrb_ary_new_capa(mrb, capa);
    MPZ_CTX_INIT(mrb, ctx, pool);
    mpz_t work;
    mpz_init_temp(ctx, &work, len);
    memcpy(work.p, a.p, len * sizeof(mp_limb));

    int ai = mrb_gc_arena_save(mrb);
    mp_limb *wp = work.p;
    size_t work_len = len;

    while (work_len > 0) {
      mp_dbl_limb rem = 0;
      for (size_t i = work_len; i > 0; i--) {
        mp_dbl_limb cur = (rem << DIG_SIZE) | wp[i - 1];
        wp[i - 1] = (mp_limb)(cur / mult);
        rem = cur % mult;
      }
      while (work_len > 0 && wp[work_len - 1] == 0) {
        work_len--;
      }
      mp_limb chunk = (mp_limb)rem;
      if (work_len > 0) {
        for (size_t j = 0; j < batch; j++) {
          mp_limb digit = chunk % b;
          chunk /= b;
          mrb_value v = mrb_int_value(mrb, (mrb_int)digit);
          mrb_ary_push(mrb, digits, v);
          if (!mrb_fixnum_p(v)) mrb_gc_arena_restore(mrb, ai);
        }
      }
      else {
        while (chunk > 0) {
          mp_limb digit = chunk % b;
          chunk /= b;
          mrb_value v = mrb_int_value(mrb, (mrb_int)digit);
          mrb_ary_push(mrb, digits, v);
          if (!mrb_fixnum_p(v)) mrb_gc_arena_restore(mrb, ai);
        }
      }
    }
    mpz_clear(ctx, &work);
    return digits;
  }

  /* Fallback for base > DIG_MASK: single mrb_bint_divmod per digit */
  mrb_value digits = mrb_ary_new(mrb);
  mrb_value bv = mrb_int_value(mrb, base);
  int ai = mrb_gc_arena_save(mrb);

  for (;;) {
    mrb_value dm = mrb_bint_divmod(mrb, x, bv);
    mrb_value q = RARRAY_PTR(dm)[0];
    mrb_value r = RARRAY_PTR(dm)[1];
    mrb_ary_push(mrb, digits, r);
    x = q;
    mrb_gc_arena_restore(mrb, ai);
    if (!mrb_bigint_p(x)) {
      mrb_int n = mrb_integer(x);
      while (n > 0) {
        mrb_int rem = n % base;
        mrb_value v = mrb_int_value(mrb, rem);
        mrb_ary_push(mrb, digits, v);
        if (!mrb_fixnum_p(v)) mrb_gc_arena_restore(mrb, ai);
        n /= base;
      }
      break;
    }
    if (mrb_bint_sign(mrb, x) == 0) {
      break;
    }
    mrb_gc_protect(mrb, x);
  }
  return digits;
}

mrb_value
mrb_bint_and(mrb_state *mrb, mrb_value x, mrb_value y)
{
  mpz_t a, b, c;
  mp_limb bbuf[MPZ_INT_LIMBS];

  bint_as_mpz(RBIGINT(x), &a);
  if (mrb_integer_p(y)) {
    mrb_int z = mrb_integer(y);
    if (z == 0) return mrb_fixnum_value(0);
    if (z > 0 && (mrb_uint)z <= DIG_MASK) {
      if (zero_p(&a) || a.sz == 0) return mrb_fixnum_value(0);
      mp_limb v = a.p[0];
      /* a negative value meets the mask as its two's complement; only the
         lowest limb can reach z, and its complement is ~p[0]+1 with nothing
         below to carry in */
      if (a.sn < 0) v = ~v + 1;
      z &= v;
      return mrb_int_value(mrb, z);
    }
    if (z == -1) return x;
  }

  bint_operand(mrb, &y, &b, bbuf);
  if (zero_p(&a) || zero_p(&b)) return mrb_fixnum_value(0);

  MPZ_CTX_INIT(mrb, ctx, pool);
  mpz_init(ctx, &c);
  mpz_and(ctx, &c, &a, &b);
  return mrb_bint_new_mpz(ctx, &c);
}

mrb_value
mrb_bint_or(mrb_state *mrb, mrb_value x, mrb_value y)
{
  mpz_t a, b, c;
  mp_limb bbuf[MPZ_INT_LIMBS];

  bint_as_mpz(RBIGINT(x), &a);
  if (mrb_integer_p(y)) {
    mrb_int z = mrb_integer(y);
    if (z == 0) return x;
    if (z == -1) return y;
  }

  bint_operand(mrb, &y, &b, bbuf);
  if (zero_p(&a)) return y;
  if (zero_p(&b)) return x;
  MPZ_CTX_INIT(mrb, ctx, pool);
  mpz_init(ctx, &c);
  mpz_or(ctx, &c, &b, &a);
  return mrb_bint_new_mpz(ctx, &c);
}

mrb_value
mrb_bint_xor(mrb_state *mrb, mrb_value x, mrb_value y)
{
  mpz_t a, b, c;
  mp_limb bbuf[MPZ_INT_LIMBS];
  MPZ_CTX_INIT(mrb, ctx, pool);

  bint_as_mpz(RBIGINT(x), &a);
  if (mrb_integer_p(y) && a.sn > 0) {
    mrb_int z = mrb_integer(y);
    if (z == 0) return x;
    if (0 < z && (mrb_uint)z <= DIG_MASK) {
      mpz_init_set(ctx, &c, &a);
      if (a.sz == 0) {
        mpz_realloc(ctx, &c, 1);
        c.p[0] = (mp_limb)z;
      }
      else {
        c.p[0] ^= (mp_limb)z;
      }
      return mrb_bint_new_mpz(ctx, &c);
    }
  }
  bint_operand(mrb, &y, &b, bbuf);
  if (zero_p(&a)) return y;
  if (zero_p(&b)) return x;
  mpz_init(ctx, &c);
  mpz_xor(ctx, &c, &a, &b);
  return mrb_bint_new_mpz(ctx, &c);
}

mrb_value
mrb_bint_neg(mrb_state *mrb, mrb_value x)
{
  mpz_t a, b;
  MPZ_CTX_INIT(mrb, ctx, pool);

  bint_as_mpz(RBIGINT(x), &a);
  mpz_init(ctx, &b);
  mpz_neg(ctx, &b, &a);
  struct RBigint *b2 = bint_new(ctx, &b);
  /* no normalization */
  return mrb_obj_value(b2);
}

mrb_value
mrb_bint_rev(mrb_state *mrb, mrb_value x)
{
  mpz_t a, b;
  MPZ_CTX_INIT(mrb, ctx, pool);

  bint_as_mpz(RBIGINT(x), &a);
  mpz_init(ctx, &b);
  mpz_neg(ctx, &b, &a);
  /* ~a is -a - 1. mpz_sub_int() and mpz_add_int() work on the magnitude,
     so take 1 from it when -a is positive, and add 1 to it otherwise. */
  if (b.sn > 0) {
    mpz_sub_int(ctx, &b, 1);
  }
  else {
    mpz_add_int(ctx, &b, 1);
  }
  return mrb_bint_new_mpz(ctx, &b);
}

/* Return TRUE if any of the lowest e bits of |x| is non-zero */
static mrb_bool
mpz_has_low_bit(const mpz_t *x, size_t e)
{
  if (e == 0 || x->sz == 0 || x->sn == 0) return FALSE;

  size_t full_limbs = e / DIG_SIZE;
  size_t limit = full_limbs < x->sz ? full_limbs : x->sz;
  for (size_t i = 0; i < limit; i++) {
    if (x->p[i] != 0) return TRUE;
  }

  size_t rem_bits = e % DIG_SIZE;
  if (rem_bits != 0 && full_limbs < x->sz) {
    mp_limb mask = (mp_limb)(((mp_limb)1 << rem_bits) - 1);
    if ((x->p[full_limbs] & mask) != 0) return TRUE;
  }
  return FALSE;
}

/* z = floor(x / 2^e), where mpz_div_2exp() truncates toward zero */
static void
mpz_fdiv_q_2exp(mpz_ctx_t *ctx, mpz_t *z, mpz_t *x, mrb_uint e)
{
  mrb_bool down;

#if MRB_INT_MAX > SIZE_MAX
  if (e > (mrb_uint)SIZE_MAX) {
    /* wider than any Bigint, and than a size_t: only the sign is left */
    mpz_set_int(ctx, z, x->sn < 0 ? -1 : 0);
    return;
  }
#endif
  /* a negative x that loses a set bit rounds one further down */
  down = x->sn < 0 && mpz_has_low_bit(x, (size_t)e);

  mpz_div_2exp(ctx, z, x, (size_t)e);
  if (down) {
    if (zero_p(z)) {
      mpz_set_int(ctx, z, -1);
    }
    else {
      mpz_add_int(ctx, z, 1);   /* on the magnitude of a negative z */
    }
  }
}

/* x shifted `e` bits to the left, or to the right (rounding toward negative
   infinity) unless `left` */
static mrb_value
bint_shift(mrb_state *mrb, mrb_value x, mrb_bool left, mrb_uint e)
{
  mpz_t a, z;
  mp_limb abuf[MPZ_INT_LIMBS];

  bint_operand(mrb, &x, &a, abuf);
  if (zero_p(&a)) {
    return mrb_fixnum_value(0);
  }
  if (!left && e / DIG_SIZE >= a.sz) {
    return mrb_fixnum_value(a.sn < 0 && !uzero_p(&a) ? -1 : 0);
  }
  if (left && e > MRB_BIGINT_BIT_LIMIT) {
    mrb_raise(mrb, E_RANGE_ERROR, "shift width too large");
  }
  MPZ_CTX_INIT(mrb, ctx, pool);
  mpz_init(ctx, &z);
  if (left) mpz_mul_2exp(ctx, &z, &a, (mrb_int)e);
  else mpz_fdiv_q_2exp(ctx, &z, &a, e);
  return mrb_bint_new_mpz(ctx, &z);
}

mrb_value
mrb_bint_lshift(mrb_state *mrb, mrb_value x, mrb_int width)
{
  if (width < 0) return bint_shift(mrb, x, FALSE, (mrb_uint)0 - (mrb_uint)width);
  return bint_shift(mrb, x, TRUE, (mrb_uint)width);
}

mrb_value
mrb_bint_rshift(mrb_state *mrb, mrb_value x, mrb_int width)
{
  if (width < 0) return bint_shift(mrb, x, TRUE, (mrb_uint)0 - (mrb_uint)width);
  return bint_shift(mrb, x, FALSE, (mrb_uint)width);
}

void
mrb_bint_copy(mrb_state *mrb, mrb_value x, mrb_value y)
{
  mpz_t b, temp;
  MPZ_CTX_INIT(mrb, ctx, pool);

  bint_as_mpz(RBIGINT(y), &b);
  mpz_init_set(ctx, &temp, &b);
  bint_set(ctx, RBIGINT(x), &temp);
}

size_t
mrb_bint_memsize(mrb_value x)
{
  mpz_t z;

  bint_as_mpz(RBIGINT(x), &z);
  return z.sz * sizeof(mp_limb);
}

mrb_value
mrb_bint_sqrt(mrb_state *mrb, mrb_value x)
{
  mpz_t a;

  bint_as_mpz(RBIGINT(x), &a);
  if (a.sn < 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "square root of negative number");
  }
  size_t abits = mpz_bits(&a);
  if (abits <= 64) {
    uint64_t r = abits == 0 ? 0 : isqrt64(mpz_extract_top64(&a, 0));
    if (r <= (uint64_t)MRB_INT_MAX) {
      return mrb_int_value(mrb, (mrb_int)r);
    }
    return mrb_bint_new_uint64(mrb, r);
  }

  MPZ_CTX_INIT(mrb, ctx, pool);

  mpz_t z;
  mpz_init(ctx, &z);
  mpz_sqrt(ctx, &z, &a);

  return mrb_bint_new_mpz(ctx, &z);
}

mrb_int
mrb_bint_sign(mrb_state *mrb, mrb_value bint)
{
  return RBIGINT_SIGN(RBIGINT(bint));
}

static size_t
bint_abs_bit_length(const mpz_t *z, size_t *sig_limbs)
{
  if (z->sn == 0) {
    *sig_limbs = 0;
    return 0;
  }
  size_t n = z->sz;
  while (n > 0 && z->p[n - 1] == 0) n--;
  *sig_limbs = n;
  if (n == 0) return 0;
  return (n - 1) * DIG_SIZE + (size_t)(DIG_SIZE - lzb(z->p[n - 1]));
}

/* The number of bits in the magnitude of a Bignum. */
size_t
mrb_bint_abs_bit_length(mrb_value x)
{
  mpz_t z;
  size_t n;
  bint_as_mpz(RBIGINT(x), &z);
  return bint_abs_bit_length(&z, &n);
}

/* The bytes of the magnitude, which is what CRuby's Integer#size answers
   for a Bignum: -(2**64) takes 9, where its two's-complement bit length
   (64) would make it 8. */
size_t
mrb_bint_abs_bytes(mrb_value x)
{
  return (mrb_bint_abs_bit_length(x) + 7) / 8;
}

/* The number of bits in the two's-complement representation excluding the
   sign bit (Ruby's Integer#bit_length): the magnitude's bit count for a
   non-negative value, and (|x| - 1)'s bit count for a negative one. */
size_t
mrb_bint_bit_length(mrb_value x)
{
  mpz_t z;
  size_t n;
  bint_as_mpz(RBIGINT(x), &z);
  size_t bits = bint_abs_bit_length(&z, &n);
  if (n == 0) return 0;

  mp_limb top = z.p[n - 1];
  if (z.sn < 0 && (top & (top - 1)) == 0) {
    /* Subtracting 1 from |x| shortens the bit length iff |x| is an exact
       power of two (top is a power of two and all lower limbs are zero). */
    mrb_bool pow2 = TRUE;
    for (size_t i = 0; i + 1 < n; i++) {
      if (z.p[i] != 0) {
        pow2 = FALSE;
        break;
      }
    }
    if (pow2) bits--;
  }
  return bits;
}

/* The bit at position `pos` of a Bignum read as a two's complement of
   unlimited width (Ruby's Integer#[]): 0 or 1. `pos` is 64 bits wide for
   every mrb_int, since a Bignum can have more bits than a 32-bit mrb_int
   counts. It reads the limb in place and allocates nothing. */
int
mrb_bint_bit_at(mrb_value x, uint64_t pos)
{
  mpz_t z;
  size_t n;

  bint_as_mpz(RBIGINT(x), &z);
  bint_abs_bit_length(&z, &n);
  if (n == 0) return 0;

  /* above the magnitude: the sign */
  if (pos / DIG_SIZE >= n) return z.sn < 0;

  size_t idx = (size_t)(pos / DIG_SIZE);
  mp_limb limb = z.p[idx];
  if (z.sn < 0) {
    /* -|x| is ~(|x| - 1). The 1 borrows from this limb only when every
       limb below it is zero; a zero limb then wraps and borrows on. */
    mrb_bool borrow = TRUE;
    for (size_t i = 0; i < idx; i++) {
      if (z.p[i] != 0) {
        borrow = FALSE;
        break;
      }
    }
    if (borrow) limb--;
    limb = (mp_limb)~limb;
  }
  return (int)((limb >> (pos % DIG_SIZE)) & 1);
}

mrb_int
mrb_bint_bytes_size(mrb_state *mrb, mrb_value bint)
{
  mpz_t z;
  bint_as_mpz(RBIGINT(bint), &z);
  return z.sz * sizeof(mp_limb);
}

mrb_value
mrb_bint_new_bytes(mrb_state *mrb, const uint8_t *bytes, mrb_int len)
{
  mpz_t z;
  size_t limb_len = (len + sizeof(mp_limb) - 1) / sizeof(mp_limb);
  MPZ_CTX_INIT(mrb, ctx, pool);

  mpz_init_heap(ctx, &z, limb_len);
  memcpy(z.p, bytes, len);
  z.sn = (len > 0) ? 1 : 0;
  z.sz = limb_len;
  trim(&z);
  return mrb_bint_new_mpz(ctx, &z);
}

mrb_value
mrb_bint_hash(mrb_state *mrb, mrb_value x)
{
  mpz_t z;

  bint_as_mpz(RBIGINT(x), &z);
  uint32_t hash = mrb_byte_hash((uint8_t*)z.p, z.sz*sizeof(mp_limb));
  hash = mrb_byte_hash_step((uint8_t*)&z.sn, sizeof(z.sn), hash);
  return mrb_int_value(mrb, hash);
}

/* to be used only from mruby-sprintf */
mrb_value
mrb_bint_2comp(mrb_state *mrb, mrb_value x)
{
  mpz_t a, z;
  MPZ_CTX_INIT(mrb, ctx, pool);

  bint_as_mpz(RBIGINT(x), &a);
  mpz_init(ctx, &z);
  mrb_assert(a.sn < 0);
  size_t size = a.sz;
  mpz_realloc(ctx, &z, size+1);
  mp_limb *ds = a.p;
  mp_limb *dd = z.p;
  char carry = 1;
  for (size_t i=0; i<size; i++) {
    mp_limb xv = ds[i];
    make_2comp(xv, carry);
    dd[i] = xv;
  }
  /* a limb of sign bits keeps the leading zeros of the complement */
  dd[size] = ~(mp_limb)0;
  z.sn = 1;

  struct RBigint *b2 = bint_new(ctx, &z);
  return mrb_obj_value(b2);
}

#ifdef MRB_USE_RATIONAL
/* Reduce the fraction *xp / *yp (Integers or Bigints) to lowest terms
   with a positive denominator, both halves normalized; FALSE, leaving them
   as they are, when the denominator is zero. */
mrb_bool
mrb_bint_reduce(mrb_state *mrb, mrb_value *xp, mrb_value *yp)
{
  mpz_t r, x, y, a, b;
  mp_limb xbuf[MPZ_INT_LIMBS], ybuf[MPZ_INT_LIMBS];

  bint_operand(mrb, xp, &x, xbuf);
  bint_operand(mrb, yp, &y, ybuf);
  if (zero_p(&y) || uzero_p(&y)) return FALSE;

  MPZ_CTX_INIT(mrb, ctx, pool);
  mpz_init(ctx, &r);
  mpz_gcd(ctx, &r, &x, &y);
  mrb_bool coprime = (r.sz == 1 && r.p[0] == 1);
  if (coprime && y.sn > 0) {
    /* already in lowest terms: only demote what fits */
    mpz_clear(ctx, &r);
    if (mrb_bigint_p(*xp)) *xp = bint_norm_value(mrb, RBIGINT(*xp));
    if (mrb_bigint_p(*yp)) *yp = bint_norm_value(mrb, RBIGINT(*yp));
    return TRUE;
  }
  mpz_init(ctx, &a); mpz_init(ctx, &b);
  if (coprime) {
    mpz_set(ctx, &a, &x);
    mpz_set(ctx, &b, &y);
  }
  else {
    mpz_mdiv(ctx, &a, &x, &r);
    mpz_mdiv(ctx, &b, &y, &r);
  }
  mpz_clear(ctx, &r);
  if (b.sn < 0) {
    a.sn = -a.sn;
    b.sn = -b.sn;
  }
  *xp = mrb_bint_new_mpz(ctx, &a);
  *yp = mrb_bint_new_mpz(ctx, &b);
  return TRUE;
}
#endif

mrb_value
mrb_bint_gcd(mrb_state *mrb, mrb_value x, mrb_value y)
{
  mpz_t r, a, b;
  mp_limb abuf[MPZ_INT_LIMBS], bbuf[MPZ_INT_LIMBS];
  MPZ_CTX_INIT(mrb, ctx, pool);

  mpz_init(ctx, &r);
  bint_operand(mrb, &x, &a, abuf);
  bint_operand(mrb, &y, &b, bbuf);

  mpz_gcd(ctx, &r, &a, &b);

  return mrb_bint_new_mpz(ctx, &r);
}

mrb_value
mrb_bint_lcm(mrb_state *mrb, mrb_value x, mrb_value y)
{
  mpz_t gcd_val, x_mpz, y_mpz, abs_x, abs_y, quotient, result_mpz;
  mp_limb xbuf[MPZ_INT_LIMBS], ybuf[MPZ_INT_LIMBS];

  bint_operand(mrb, &x, &x_mpz, xbuf);
  bint_operand(mrb, &y, &y_mpz, ybuf);

  if (zero_p(&x_mpz) || zero_p(&y_mpz)) {
    return mrb_fixnum_value(0);
  }

  MPZ_CTX_INIT(mrb, ctx, pool);

  abs_x = x_mpz;
  abs_x.sn = 1;
  abs_y = y_mpz;
  abs_y.sn = 1;

  if (ucmp(&abs_x, &abs_y) > 0) {
    mpz_swap(&abs_x, &abs_y);
  }

  mpz_init(ctx, &gcd_val);
  mpz_gcd(ctx, &gcd_val, &abs_x, &abs_y);

  /* LCM = (abs_x / gcd) * abs_y — divide smaller operand first */
  mpz_init(ctx, &result_mpz);
  if (gcd_val.sz == 1 && gcd_val.p[0] == 1) {
    mpz_mul(ctx, &result_mpz, &abs_x, &abs_y);
  }
  else {
    mpz_init(ctx, &quotient);
    mpz_mdiv(ctx, &quotient, &abs_x, &gcd_val);
    mpz_mul(ctx, &result_mpz, &quotient, &abs_y);
    mpz_clear(ctx, &quotient);
  }

  mpz_clear(ctx, &gcd_val);

  return mrb_bint_new_mpz(ctx, &result_mpz);
}

mrb_value
mrb_bint_abs(mrb_state *mrb, mrb_value x)
{
  mpz_t a, result_mpz;
  MPZ_CTX_INIT(mrb, ctx, pool);

  mpz_init(ctx, &result_mpz);
  bint_as_mpz(RBIGINT(x), &a);
  mpz_abs(ctx, &result_mpz, &a);

  struct RBigint *result = bint_new(ctx, &result_mpz);
  return mrb_obj_value(result);
}
