/*
** random.c - Random module
**
** See Copyright Notice in mruby.h
*/

#include <mruby.h>
#include <mruby/variable.h>
#include <mruby/class.h>
#include <mruby/internal.h>
#include <mruby/data.h>
#include <mruby/error.h>
#include <mruby/array.h>
#include <mruby/istruct.h>
#include <mruby/range.h>
#include <mruby/string.h>
#include <mruby/internal.h>

#include <errno.h>
#include <math.h>
#include <time.h>

/*  PCG Random Number Generation
    Based on the PCG family by Melissa O'Neill <oneill@pcg-random.org>

    This implements PCG-XSH-RR with 64-bit state and 32-bit output.
    On 32-bit platforms, uses an optimized 32-bit multiplier for better
    performance. On 64-bit platforms, uses the standard 64-bit multiplier
    for maximum statistical quality.

    See <https://www.pcg-random.org/> for details. */

/* Platform-adaptive multiplier selection:
   - 32-bit platforms: 0xf13283ad requires only 2 multiplies instead of 3
   - 64-bit platforms: standard multiplier for best statistical quality */
#ifdef MRB_32BIT
# define PCG_MULTIPLIER 0xf13283adULL
#else
# define PCG_MULTIPLIER 6364136223846793005ULL
#endif
#define PCG_INCREMENT 1442695040888963407ULL

typedef struct rand_state {
#ifdef MRB_32BIT
  /* On 32-bit platforms, split state to avoid alignment padding */
  uint32_t state_lo;
  uint32_t state_hi;
#else
  uint64_t state;
#endif
  uint32_t seed_value;  /* Track last seed for srand compatibility */
} rand_state;

/* Helper macros for 64-bit state access */
#ifdef MRB_32BIT
# define GET_STATE(t) (((uint64_t)(t)->state_hi << 32) | (t)->state_lo)
# define SET_STATE(t, val) do { \
    uint64_t v_ = (val); \
    (t)->state_lo = (uint32_t)v_; \
    (t)->state_hi = (uint32_t)(v_ >> 32); \
  } while (0)
#else
# define GET_STATE(t) ((t)->state)
# define SET_STATE(t, val) ((t)->state = (val))
#endif

static uint32_t rand_uint32(rand_state *state);

static uint32_t
rand_seed(rand_state *t, uint64_t seed)
{
  uint32_t old_seed = t->seed_value;

  /* PCG initialization: state=0, step, add seed, step, then mix */
  SET_STATE(t, 0);
  rand_uint32(t);
  SET_STATE(t, GET_STATE(t) + seed);
  for (int i = 0; i < 10; i++) {
    rand_uint32(t);
  }

  t->seed_value = (uint32_t)seed;
  return old_seed;
}

static uint32_t
rand_uint32(rand_state *rng)
{
  /* PCG-XSH-RR: XorShift High (xorshift), then Random Rotate */
  uint64_t oldstate = GET_STATE(rng);

  /* LCG step: advance internal state */
  SET_STATE(rng, oldstate * PCG_MULTIPLIER + PCG_INCREMENT);

  /* Output function: xorshift, then rotate by top bits */
  uint32_t xorshifted = (uint32_t)(((oldstate >> 18u) ^ oldstate) >> 27u);
  uint32_t rot = (uint32_t)(oldstate >> 59u);

  /* Rotate right by rot bits (handles rot=0 case correctly) */
  return (xorshifted >> rot) | (xorshifted << ((32 - rot) & 31));
}

#ifndef MRB_NO_FLOAT
static double
rand_real(rand_state *t)
{
  uint32_t x = rand_uint32(t);
  return x*(1.0/4294967296.0);
}
#endif

#ifndef MRB_NO_FLOAT
/* a Float in [0, max), or in [0, 1) when max is zero */
static mrb_value
rand_float(mrb_state *mrb, rand_state *t, mrb_float max)
{
  mrb_float f;

  if (max == 0) max = 1;
  do {
    /* the product can round up to max, which is not in the range */
    f = (mrb_float)(rand_real(t) * max);
  } while (f >= max);
  return mrb_float_value(mrb, f);
}
#endif

static mrb_uint rand_u(rand_state *t, mrb_uint span);

static mrb_value
random_rand(mrb_state *mrb, rand_state *t, mrb_int max)
{
  if (max == 0) {
#ifndef MRB_NO_FLOAT
    return mrb_float_value(mrb, rand_real(t));
#else
    max = 100;
#endif
  }
  /* a negative limit reaches here only from Kernel#rand, which draws from
     its magnitude; the unsigned modulus keeps that defined on any mrb_int */
  uint64_t lim = max < 0 ? 0 - (uint64_t)max : (uint64_t)max;
  if (lim > UINT32_MAX) {
    /* a 32-bit draw cannot reach the upper part of a larger limit */
    return mrb_int_value(mrb, (mrb_int)rand_u(t, (mrb_uint)lim));
  }
  return mrb_int_value(mrb, (mrb_int)(rand_uint32(t) % lim));
}

static mrb_int
rand_i(rand_state *t, mrb_int max)
{
  /* return uniform integer in [0, max) without modulo bias */
  if (max <= 0) return 0;

#ifdef MRB_INT64
  /* For large ranges that exceed 32-bit, use 64-bit random */
  if (max > (mrb_int)UINT32_MAX) {
    uint64_t umax = (uint64_t)max;
    uint64_t threshold = (uint64_t)(-(int64_t)umax) % umax;
    uint64_t r;
    do {
      /* combine two 32-bit randoms into one 64-bit */
      r = ((uint64_t)rand_uint32(t) << 32) | rand_uint32(t);
    } while (r < threshold);
    return (mrb_int)(r % umax);
  }
#endif

  uint32_t threshold = (uint32_t)(-max) % (uint32_t)max; /* power-of-two fast path => 0 */
  uint32_t r;
  do {
    r = rand_uint32(t);
  } while (r < threshold);
  return (mrb_int)(r % (uint32_t)max);
}

/* Full-width unsigned random value in [0, 2**MRB_INT_BIT). */
static mrb_uint
rand_uint(rand_state *t)
{
#ifdef MRB_INT64
  return ((mrb_uint)rand_uint32(t) << 32) | rand_uint32(t);
#else
  return (mrb_uint)rand_uint32(t);
#endif
}

/* Uniform unsigned value in [0, span) without modulo bias.
   span == 0 selects the entire domain [0, 2**MRB_INT_BIT). */
static mrb_uint
rand_u(rand_state *t, mrb_uint span)
{
  if (span == 0) return rand_uint(t);
  mrb_uint threshold = (mrb_uint)(-span) % span; /* == 2**MRB_INT_BIT % span */
  mrb_uint r;
  do {
    r = rand_uint(t);
  } while (r < threshold);
  return r % span;
}

static mrb_value
rand_range_int(mrb_state *mrb, rand_state *t, mrb_int begin,
               mrb_int end, mrb_bool excl) {
  /* Reversed or empty range -> nil. Compare before
     subtracting so extreme bounds cannot overflow mrb_int. */
  if (begin > end || (excl && begin == end))
    return mrb_nil_value();

  /* Candidate count in unsigned arithmetic to avoid signed overflow.
     An inclusive full-width range wraps to 0, which rand_u reads as
     "the entire domain". */
  mrb_uint span = (mrb_uint)end - (mrb_uint)begin + (excl ? 0 : 1);
  mrb_uint r = rand_u(t, span);
  return mrb_int_value(mrb, (mrb_int)((mrb_uint)begin + r));
}

#ifdef MRB_USE_BIGINT
/* Uniform value in [0, max) without modulo bias, for a positive max. */
static mrb_value
random_bigint_below(mrb_state *mrb, rand_state *t, mrb_value max)
{
  if (mrb_integer_p(max)) {
    return mrb_int_value(mrb, (mrb_int)rand_u(t, (mrb_uint)mrb_integer(max)));
  }

  mrb_int size = mrb_bint_bytes_size(mrb, max);
  mrb_int excess = size * 8 - (mrb_int)mrb_bint_abs_bit_length(max);
  mrb_value bytes = mrb_str_new(mrb, NULL, size);
  uint8_t *p = (uint8_t*)RSTRING_PTR(bytes);
  int ai = mrb_gc_arena_save(mrb);
  for (;;) {
    for (mrb_int i = 0; i < size; i++) {
      p[i] = (uint8_t)rand_uint32(t);
    }
    /* as many bits as max has, so that at least half of the draws are kept */
    mrb_value v = mrb_as_bint(mrb, mrb_bint_new_bytes(mrb, p, size));
    v = mrb_bint_rshift(mrb, v, excess);
    if (mrb_bint_cmp(mrb, max, v) > 0) return v;
    mrb_gc_arena_restore(mrb, ai);
  }
}

static mrb_value
rand_range_bigint(mrb_state *mrb, rand_state *t, mrb_value begin,
                  mrb_value end, mrb_bool excl)
{
  int ai = mrb_gc_arena_save(mrb);
  begin = mrb_as_bint(mrb, begin);
  mrb_gc_protect(mrb, begin);
  end = mrb_as_bint(mrb, end);
  mrb_gc_protect(mrb, end);
  mrb_int cmp = mrb_bint_cmp(mrb, begin, end);
  if (cmp > 0 || (excl && cmp == 0)) {
    mrb_gc_arena_restore(mrb, ai);
    return mrb_nil_value();
  }

  mrb_value span = mrb_bint_sub(mrb, end, begin);
  if (!excl) span = mrb_bint_add(mrb, mrb_as_bint(mrb, span), mrb_fixnum_value(1));
  mrb_gc_protect(mrb, span);
  mrb_value offset = random_bigint_below(mrb, t, span);
  mrb_value result = mrb_bint_add(mrb, begin, offset);
  mrb_gc_arena_restore(mrb, ai);
  return result;
}
#endif

static mrb_noreturn void
domain_error(mrb_state *mrb)
{
  errno = EDOM;
  mrb_sys_fail(mrb, NULL);
}

#ifndef MRB_NO_FLOAT
static mrb_value
rand_range_float(mrb_state *mrb, rand_state *t,
                 mrb_float begin, mrb_float end,
                 mrb_bool excl) {
  mrb_float span = end - begin;
  if (!isfinite(begin) || !isfinite(end)) domain_error(mrb);
  /* an inclusive range of one value has that value in it */
  if (span < 0.0 || (span == 0.0 && excl))
    return mrb_nil_value();

  volatile mrb_float f;  /* compared as stored, without the excess precision of x87 */
  do {
    double x = rand_real(t);
    if (isfinite(span)) {
      f = (mrb_float)(x * span + begin);
    }
    else {
      /* the width of the range is beyond a Float, though both ends are not */
      f = (mrb_float)(begin * (1 - x) + end * x);
    }
    /* the sum can round up to end, which an exclusive range does not have */
  } while (excl && f >= end);
  return mrb_float_value(mrb, f);
}
#endif

static mrb_noreturn void
range_error(mrb_state *mrb, mrb_value v)
{
  mrb_raisef(mrb, E_TYPE_ERROR, "no implicit conversion of %Y into Integer", v);
}

#ifndef MRB_NO_FLOAT
static mrb_float
range_end_float(mrb_state *mrb, mrb_value v)
{
  if (mrb_float_p(v)) return mrb_float(v);
  if (mrb_integer_p(v)) return (mrb_float)mrb_integer(v);
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(v)) return mrb_bint_as_float(mrb, v);
#endif
  range_error(mrb, v);
}
#endif

static mrb_value
random_range(mrb_state *mrb, rand_state *t, mrb_value rv)
{
  struct RRange *r = mrb_range_ptr(mrb, rv);
  if (mrb_nil_p(RANGE_BEG(r)) || mrb_nil_p(RANGE_END(r))) domain_error(mrb);
  if (mrb_integer_p(RANGE_BEG(r)) && mrb_integer_p(RANGE_END(r))) {
    return rand_range_int(mrb, t, mrb_integer(RANGE_BEG(r)),
                          mrb_integer(RANGE_END(r)), RANGE_EXCL(r));
  }

#ifdef MRB_USE_BIGINT
  if ((mrb_integer_p(RANGE_BEG(r)) || mrb_bigint_p(RANGE_BEG(r))) &&
      (mrb_integer_p(RANGE_END(r)) || mrb_bigint_p(RANGE_END(r)))) {
    return rand_range_bigint(mrb, t, RANGE_BEG(r), RANGE_END(r), RANGE_EXCL(r));
  }
#endif

#ifdef MRB_NO_FLOAT
  /* Without float support only integer ranges are meaningful. */
  range_error(mrb, RANGE_BEG(r));
  return mrb_nil_value();
#else
  return rand_range_float(mrb, t, range_end_float(mrb, RANGE_BEG(r)),
                          range_end_float(mrb, RANGE_END(r)), RANGE_EXCL(r));
#endif
}

static mrb_noreturn void
invalid_argument(mrb_state *mrb, mrb_value v)
{
  mrb_raisef(mrb, E_ARGUMENT_ERROR, "invalid argument - %v", v);
}

/*
 * Random.rand and Random#rand reject a negative limit, an Integer limit of
 * zero and an empty range, and draw a Float below a Float limit, as CRuby
 * does; Kernel#rand (kernel == TRUE) uses the absolute value of a limit,
 * truncates a Float to an Integer, takes zero as no limit, and answers nil
 * for an empty range.
 */
static mrb_value
random_rand_impl(mrb_state *mrb, rand_state *t, mrb_bool kernel)
{
  mrb_value arg;
  if (mrb_get_args(mrb, "|o", &arg) == 0) {
    return random_rand(mrb, t, 0);
  }
  mrb_value orig = arg;

  if (mrb_nil_p(arg)) {
    /* Kernel#rand takes nil as no limit */
    if (!kernel) invalid_argument(mrb, orig);
    return random_rand(mrb, t, 0);
  }

#ifndef MRB_NO_FLOAT
  if (mrb_float_p(arg)) {
    if (!kernel) {
      mrb_float max = mrb_float(arg);
      if (!isfinite(max)) domain_error(mrb);
      if (max < 0) invalid_argument(mrb, orig);
      return rand_float(mrb, t, max);
    }
    /* The limit is truncated through the checked conversion: a Float that
       stands for no Integer, Infinity and NaN among them, is out of range
       rather than whatever the cast makes of it, and one wider than mrb_int
       reaches the big integer limit below the way 10**30 does. */
    arg = mrb_ensure_integer_type(mrb, arg);
  }
#endif

  if (mrb_integer_p(arg)) {
    mrb_int max = mrb_integer(arg);
    if (max <= 0 && !kernel) {
      invalid_argument(mrb, orig);
    }
    return random_rand(mrb, t, max);
  }

  if (mrb_range_p(arg)) {
    mrb_value v = random_range(mrb, t, arg);
    if (mrb_nil_p(v) && !kernel) {
      invalid_argument(mrb, orig);
    }
    return v;
  }

#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(arg)) {
    if (mrb_bint_sign(mrb, arg) < 0) {
      if (!kernel) {
        invalid_argument(mrb, orig);
      }
      arg = mrb_bint_abs(mrb, arg);
    }
    mrb_int size = mrb_bint_bytes_size(mrb, arg);
    mrb_value bytes = mrb_str_new(mrb, NULL, size);
    uint8_t *p = (uint8_t*)RSTRING_PTR(bytes);
    for (mrb_int i = 0; i < size; i++) {
      p[i] = (uint8_t)rand_uint32(t);
    }
    mrb_value rand_bint = mrb_bint_new_bytes(mrb, p, size);
    return mrb_bint_mod(mrb, rand_bint, arg);
  }
#endif

  range_error(mrb, arg);
}

#define ID_RANDOM MRB_SYM(mruby_Random)

static mrb_value
random_default(mrb_state *mrb)
{
  struct RClass *c = mrb_class_get_id(mrb, ID_RANDOM);
  mrb_value d = mrb_iv_get(mrb, mrb_obj_value(c), ID_RANDOM);
  if (!mrb_obj_is_kind_of(mrb, d, c)) {
    mrb_raise(mrb, E_RUNTIME_ERROR, "[BUG] default Random replaced");
  }
  return d;
}

#define random_ptr(v) (rand_state*)mrb_istruct_ptr(v)
#define random_default_state(mrb) random_ptr(random_default(mrb))

/* The state to start from. A seed of 32 bits gives what it always has. */
static uint64_t
random_seed_value(mrb_state *mrb, mrb_value seed)
{
  seed = mrb_ensure_integer_type(mrb, seed);
  if (mrb_integer_p(seed)) {
    mrb_int i = mrb_integer(seed);
#if defined(MRB_INT64)
    if ((i < 0 && i >= INT32_MIN) ||
        (i >= 0 && (mrb_uint)i <= UINT32_MAX)) {
      return (uint32_t)i;
    }
#endif
    return (uint64_t)(mrb_uint)i;
  }
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(seed)) {
    int ai = mrb_gc_arena_save(mrb);
    mrb_value magnitude = mrb_bint_abs(mrb, seed);
    mrb_gc_protect(mrb, magnitude);
    uint64_t value = (uint32_t)mrb_integer(mrb_bint_hash(mrb, magnitude));
    value ^= mrb_bint_abs_bit_length(magnitude) * 0x9e3779b97f4a7c15ULL;
    if (mrb_bint_sign(mrb, seed) < 0) value = ~value;
    mrb_gc_arena_restore(mrb, ai);
    return value;
  }
#endif
  return 0;                     /* not reached */
}

/* A seed for a generator that is given none; the counter tells apart those
   made at one address within a second. */
static uint32_t
random_system_seed(rand_state *t)
{
  static uint32_t counter;
  return (uint32_t)time(NULL) ^ (uint32_t)(uintptr_t)t ^ (++counter * 0x9e3779b9U);
}

/*
 * call-seq:
 *   Random.new(seed = nil) -> random
 *
 * Creates a new random number generator. If seed is omitted or nil,
 * the generator is initialized with a system-generated seed. Otherwise,
 * the generator is initialized with the given seed.
 *
 *   Random.new        #=> #<Random:0x...>
 *   Random.new(1234)  #=> #<Random:0x...>
 */
static mrb_value
random_m_init(mrb_state *mrb, mrb_value self)
{
  mrb_value seed;
  rand_state *t = random_ptr(self);

  mrb_check_frozen_value(mrb, self);
  if (mrb_get_args(mrb, "|o", &seed) == 0) {
    rand_seed(t, random_system_seed(t));
  }
  else {
    rand_seed(t, random_seed_value(mrb, seed));
  }

  return self;
}

/*
 * call-seq:
 *   random.rand -> float
 *   random.rand(max) -> number
 *   random.rand(range) -> number
 *
 * Returns a random number. When called without arguments, returns a
 * random float between 0.0 and 1.0. When called with a positive integer,
 * returns a random integer between 0 and max-1. When called with a positive
 * float, returns a random float between 0.0 and max, max excluded. When
 * called with a range, returns a random number within that range. An integer
 * max that is not positive and an empty range raise ArgumentError.
 *
 *   prng = Random.new
 *   prng.rand         #=> 0.2725926052826416
 *   prng.rand(10)     #=> 7
 *   prng.rand(1.5)    #=> 1.4600282860034115
 *   prng.rand(1..6)   #=> 4
 */
static mrb_value
random_m_rand(mrb_state *mrb, mrb_value self)
{
  rand_state *t = random_ptr(self);
  return random_rand_impl(mrb, t, FALSE);
}

/*
 * call-seq:
 *   random.srand(seed = nil) -> old_seed
 *
 * Seeds the random number generator with the given seed. If seed is
 * omitted or nil, uses a combination of current time and internal state.
 * Returns the previous seed value.
 *
 *   prng = Random.new
 *   prng.srand(1234)  #=> (previous seed)
 *   prng.srand        #=> 1234
 */
static mrb_value
random_m_srand(mrb_state *mrb, mrb_value self)
{
  mrb_value arg;
  rand_state *t = random_ptr(self);
  uint64_t seed;

  if (mrb_get_args(mrb, "|o", &arg) == 0) {
    seed = (uint32_t)time(NULL) ^ rand_uint32(t) ^ (uint32_t)(uintptr_t)t;
  }
  else {
    seed = random_seed_value(mrb, arg);
  }

  uint32_t old_seed = rand_seed(t, seed);
  return mrb_int_value(mrb, (mrb_int)old_seed);
}

/*
 * call-seq:
 *   random.bytes(size) -> string
 *
 * Returns a string of random bytes of the specified size.
 *
 *   prng = Random.new
 *   prng.bytes(4)     #=> "\x8F\x12\xA3\x7C"
 *   prng.bytes(10).length  #=> 10
 */
static mrb_value
random_m_bytes(mrb_state *mrb, mrb_value self)
{
  rand_state *t = random_ptr(self);
  mrb_int i = mrb_as_int(mrb, mrb_get_arg1(mrb));
  if (i < 0) mrb_raise(mrb, E_ARGUMENT_ERROR, "negative string size");
  mrb_value bytes = mrb_str_new(mrb, NULL, i);
  /* bytes, not the UTF-8 characters they might form */
  RSTR_ENCODING_SET(mrb_str_ptr(bytes), MRB_STR_ENCODING_BINARY);
  uint8_t *p = (uint8_t*)RSTRING_PTR(bytes);

  /* write 4 bytes per PRNG call */
  while (i >= 4) {
    uint32_t x = rand_uint32(t);
    p[0] = (uint8_t)(x);
    p[1] = (uint8_t)(x >> 8);
    p[2] = (uint8_t)(x >> 16);
    p[3] = (uint8_t)(x >> 24);
    p += 4;
    i -= 4;
  }
  if (i > 0) {
    uint32_t x = rand_uint32(t);
    while (i-- > 0) {
      *p++ = (uint8_t)x;
      x >>= 8;
    }
  }

  return bytes;
}

static rand_state*
check_random_arg(mrb_state *mrb, mrb_value r)
{
  struct RClass *c = mrb_class_get_id(mrb, ID_RANDOM);
  rand_state *random;

  if (mrb_undef_p(r)) {
    random = random_default_state(mrb);
  }
  else if (mrb_istruct_p(r) && mrb_obj_is_kind_of(mrb, r, c)){
    random = (rand_state*)mrb_istruct_ptr(r);
  }
  else {
    mrb_raise(mrb, E_TYPE_ERROR, "Random object required");
  }
  return random;
}
/*
 *  call-seq:
 *     ary.shuffle!   ->   ary
 *
 *  Shuffles elements in self in place.
 */

static mrb_value
mrb_ary_shuffle_bang(mrb_state *mrb, mrb_value ary)
{
  mrb_check_frozen(mrb, mrb_ary_ptr(ary));
  if (RARRAY_LEN(ary) > 1) {
    mrb_sym kname = MRB_SYM(random);
    mrb_value r;
    const mrb_kwargs kw = {1, 0, &kname, &r, NULL};

    mrb_get_args(mrb, ":", &kw);
    rand_state *random = check_random_arg(mrb, r);
    mrb_ary_modify(mrb, mrb_ary_ptr(ary));
    mrb_int len = RARRAY_LEN(ary);
    mrb_value *ptr = RARRAY_PTR(ary);
    for (mrb_int i = len - 1; i > 0; i--)  {
      mrb_int j = rand_i(random, i + 1);
      mrb_value tmp = ptr[i];
      ptr[i] = ptr[j];
      ptr[j] = tmp;
    }
  }

  return ary;
}

/*
 *  call-seq:
 *     ary.shuffle   ->   new_ary
 *
 *  Returns a new array with elements of self shuffled.
 */

static mrb_value
mrb_ary_shuffle(mrb_state *mrb, mrb_value ary)
{
  mrb_value new_ary = mrb_ary_dup(mrb, ary);
  mrb_ary_shuffle_bang(mrb, new_ary);

  return new_ary;
}

/*
 *  call-seq:
 *     ary.sample      ->   obj
 *     ary.sample(n)   ->   new_ary
 *
 *  Choose a random element or `n` random elements from the array.
 *
 *  The elements are chosen by using random and unique indices into the array
 *  in order to ensure that an element doesn't repeat itself unless the array
 *  already contained duplicate elements.
 *
 *  If the array is empty the first form returns `nil` and the second form
 *  returns an empty array.
 */

static mrb_value
mrb_ary_sample(mrb_state *mrb, mrb_value ary)
{
  mrb_int n = 0;
  mrb_bool given;
  mrb_sym kname = MRB_SYM(random);
  mrb_value r;
  const mrb_kwargs kw = {1, 0, &kname, &r, NULL};

  mrb_get_args(mrb, "|i?:", &n, &given, &kw);
  rand_state *random = check_random_arg(mrb, r);
  mrb_int len = RARRAY_LEN(ary);
  if (!given) {                 /* pick one element */
    switch (len) {
    case 0:
      return mrb_nil_value();
    case 1:
      return RARRAY_PTR(ary)[0];
    default:
      return RARRAY_PTR(ary)[rand_i(random, len)];
    }
  }
  else {
    if (n < 0) mrb_raise(mrb, E_ARGUMENT_ERROR, "negative sample number");
    if (n > len) n = len;
    mrb_value result = mrb_ary_new_capa(mrb, n);
    if (n > 1 && n >= len / n) {
      /* Below, an index is compared with all that were picked before it, n * n
         / 2 in total. Here that is more work than to copy the elements and to
         take each pick out of the copy. */
      mrb_value *rest = (mrb_value*)mrb_malloc(mrb, sizeof(mrb_value) * len);
      memcpy(rest, RARRAY_PTR(ary), sizeof(mrb_value) * len);
      for (mrb_int i = 0; i < n; i++) {
        mrb_int j = i + rand_i(random, len - i);
        mrb_ary_push(mrb, result, rest[j]);
        rest[j] = rest[i];
      }
      mrb_free(mrb, rest);
      return result;
    }
    /* collect unique indices without allocating Ruby Integers */
    mrb_int *idx = (mrb_int*)mrb_alloca(mrb, sizeof(mrb_int) * (n > 0 ? n : 1));
    for (mrb_int i = 0; i < n; i++) {
      mrb_int v;
      for (;;) {
      retry:
        v = rand_i(random, len);
        for (mrb_int j = 0; j < i; j++) {
          if (idx[j] == v) goto retry; /* retry if duplicate */
        }
        break;
      }
      idx[i] = v;
    }
    for (mrb_int i = 0; i < n; i++) {
      mrb_ary_push(mrb, result, RARRAY_PTR(ary)[idx[i]]);
    }

    return result;
  }
}

/*
 * call-seq:
 *   Random.rand -> float
 *   Random.rand(max) -> number
 *   Random.rand(range) -> number
 *   rand -> float
 *   rand(max) -> number
 *   rand(range) -> number
 *
 * Returns a random number using the default random number generator.
 * Equivalent to Random.new.rand. When called without arguments, returns
 * a random float between 0.0 and 1.0. When called with a positive integer,
 * returns a random integer between 0 and max-1. When called with a range,
 * returns a random number within that range. A negative max, an integer max
 * of 0 and an empty range raise ArgumentError for Random.rand; Kernel#rand
 * uses the absolute value, takes 0 as no max, and returns nil.
 *
 *   Random.rand       #=> 0.8444218515250481
 *   Random.rand(10)   #=> 5
 *   rand(1..6)        #=> 3
 */
static mrb_value
random_f_rand(mrb_state *mrb, mrb_value self)
{
  rand_state *t = random_default_state(mrb);
  return random_rand_impl(mrb, t, FALSE);
}

static mrb_value
random_k_rand(mrb_state *mrb, mrb_value self)
{
  rand_state *t = random_default_state(mrb);
  return random_rand_impl(mrb, t, TRUE);
}

/*
 * call-seq:
 *   Random.srand(seed = nil) -> old_seed
 *   srand(seed = nil) -> old_seed
 *
 * Seeds the default random number generator with the given seed.
 * If seed is omitted or nil, uses current time and internal state.
 * Returns the previous seed value.
 *
 *   Random.srand(1234)  #=> (previous seed)
 *   srand               #=> 1234
 */
static mrb_value
random_f_srand(mrb_state *mrb, mrb_value self)
{
  mrb_value random = random_default(mrb);
  return random_m_srand(mrb, random);
}

/*
 * call-seq:
 *   Random.bytes(size) -> string
 *
 * Returns a string of random bytes of the specified size using
 * the default random number generator.
 *
 *   Random.bytes(4)     #=> "\x8F\x12\xA3\x7C"
 *   Random.bytes(10).length  #=> 10
 */
static mrb_value
random_f_bytes(mrb_state *mrb, mrb_value self)
{
  mrb_value random = random_default(mrb);
  return random_m_bytes(mrb, random);
}


static const mrb_mt_entry random_rom_entries[] = {
  MRB_MT_ENTRY(random_m_init,  MRB_SYM(initialize), MRB_ARGS_OPT(1)),
  MRB_MT_ENTRY(random_m_rand,  MRB_SYM(rand), MRB_ARGS_OPT(1)),
  MRB_MT_ENTRY(random_m_srand, MRB_SYM(srand), MRB_ARGS_OPT(1)),
  MRB_MT_ENTRY(random_m_bytes, MRB_SYM(bytes), MRB_ARGS_REQ(1)),
};

void mrb_mruby_random_gem_init(mrb_state *mrb)
{
  struct RClass *array = mrb->array_class;

  mrb_static_assert(sizeof(rand_state) <= ISTRUCT_DATA_SIZE);

  struct RClass *random = mrb_define_class_id(mrb, MRB_SYM(Random), mrb->object_class);
  mrb_const_set(mrb, mrb_obj_value(mrb->object_class), ID_RANDOM, mrb_obj_value(random));
  MRB_SET_INSTANCE_TT(random, MRB_TT_ISTRUCT);
  mrb_define_class_method_id(mrb, random, MRB_SYM(rand), random_f_rand, MRB_ARGS_OPT(1));
  mrb_define_class_method_id(mrb, random, MRB_SYM(srand), random_f_srand, MRB_ARGS_OPT(1));
  mrb_define_class_method_id(mrb, random, MRB_SYM(bytes), random_f_bytes, MRB_ARGS_REQ(1));

  mrb_define_module_function_id(mrb, mrb->kernel_module, MRB_SYM(rand), random_k_rand, MRB_ARGS_OPT(1));
  mrb_define_module_function_id(mrb, mrb->kernel_module, MRB_SYM(srand), random_f_srand, MRB_ARGS_OPT(1));
  MRB_MT_INIT_ROM(mrb, random, random_rom_entries);
  mrb_define_method_id(mrb, array, MRB_SYM(shuffle), mrb_ary_shuffle, MRB_ARGS_OPT(1));
  mrb_define_method_id(mrb, array, MRB_SYM_B(shuffle), mrb_ary_shuffle_bang, MRB_ARGS_OPT(1));
  mrb_define_method_id(mrb, array, MRB_SYM(sample), mrb_ary_sample, MRB_ARGS_OPT(2));

  mrb_value d = mrb_obj_new(mrb, random, 0, NULL);
  rand_state *t = random_ptr(d);
  mrb_iv_set(mrb, mrb_obj_value(random), ID_RANDOM, d);

  uint32_t seed = (uint32_t)time(NULL);
  rand_seed(t, seed ^ (uint32_t)(uintptr_t)t);
}

void mrb_mruby_random_gem_final(mrb_state *mrb)
{
}
