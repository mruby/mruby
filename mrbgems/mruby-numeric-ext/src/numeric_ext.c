#include <mruby.h>
#include <mruby/numeric.h>
#include <mruby/array.h>
#include <mruby/string.h>
#include <mruby/class.h>
#include <mruby/range.h>
#include <mruby/internal.h>

#ifndef MRB_NO_FLOAT
static mrb_value flo_remainder(mrb_state *mrb, mrb_value self);
#endif

/*
 *  call-seq:
 *     int.bit_length -> integer
 *
 *  Returns the number of bits of the absolute value of self in binary representation.
 *  For zero, returns 0. For negative integers, behaves as (~self).bit_length
 *  (e.g., (-1).bit_length => 0, (-2).bit_length => 1).
 */
static mrb_value
int_bit_length(mrb_state *mrb, mrb_value self)
{
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(self)) {
    size_t bits = mrb_bint_bit_length(self);
    if ((uint64_t)bits > (uint64_t)MRB_INT_MAX) {
      return mrb_bint_new_uint64(mrb, (uint64_t)bits);
    }
    return mrb_int_value(mrb, (mrb_int)bits);
  }
#endif
  mrb_int x = mrb_integer(self);
  if (x == 0) return mrb_fixnum_value(0);

  /* for negative fixnums, use ~x */
  mrb_uint ux = (mrb_uint)(x < 0 ? ~x : x);
  mrb_int bits = 0;
  while (ux) {
    bits++;
    ux >>= 1;
  }
  return mrb_int_value(mrb, bits);
}

/* The bit of self at position `pos`. */
static mrb_value
int_bit_at(mrb_state *mrb, mrb_value self, mrb_value pos)
{
  pos = mrb_ensure_integer_type(mrb, pos);

  /* 64 bits for every mrb_int: a bigint can have more bits than a
     32-bit mrb_int counts */
  uint64_t n;

#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(pos)) {
    size_t bits = mrb_bint_bit_length(pos);

    if (mrb_bint_sign(mrb, pos) < 0) return mrb_fixnum_value(0);
    if (bits > 64) {
      /* past uint64_t, so above every bit that an integer can have:
         the sign of the receiver */
      if (mrb_bigint_p(self)) {
        return mrb_fixnum_value(mrb_bint_sign(mrb, self) < 0);
      }
      return mrb_fixnum_value(mrb_integer(self) < 0);
    }
    /* C code can make a bigint of a value that mrb_int holds */
    n = mrb_bint_as_uint64(mrb, pos);
  }
  else
#endif
  {
    mrb_int i = mrb_integer(pos);

    if (i < 0) return mrb_fixnum_value(0);
    n = (uint64_t)i;
  }

#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(self)) {
    return mrb_fixnum_value(mrb_bint_bit_at(self, n));
  }
#endif
  mrb_int x = mrb_integer(self);
  if (n >= MRB_INT_BIT) return mrb_fixnum_value(x < 0);
  return mrb_fixnum_value((mrb_int)(((mrb_uint)x >> n) & 1));
}

static mrb_bool
int_negative_p(mrb_state *mrb, mrb_value x)
{
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) return mrb_bint_sign(mrb, x) < 0;
#endif
  return mrb_integer(x) < 0;
}

static mrb_bool
int_zero_p(mrb_state *mrb, mrb_value x)
{
#ifdef MRB_USE_BIGINT
  /* C code can make a bigint of 0 */
  if (mrb_bigint_p(x)) return mrb_bint_sign(mrb, x) == 0;
#endif
  return mrb_integer(x) == 0;
}

/* The number of bits to take: -1 stands for no limit, and MRB_INT_MAX for
   any number from there up. */
#define BITS_NO_LIMIT (-1)
#define BITS_MAX      MRB_INT_MAX

static mrb_noinline mrb_int
int_to_bits(mrb_state *mrb, mrb_value len)
{
  if (int_negative_p(mrb, len)) return BITS_NO_LIMIT;
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(len)) {
    if (mrb_bint_bit_length(len) >= MRB_INT_BIT) return BITS_MAX;
    return (mrb_int)mrb_bint_as_uint64(mrb, len);
  }
#endif
  return mrb_integer(len);
}

/* The number of bits from `beg` to `end`, neither of them nil. */
static mrb_noinline mrb_int
int_range_to_bits(mrb_state *mrb, mrb_value beg, mrb_value end, mrb_bool excl)
{
#ifdef MRB_USE_BIGINT
  mrb_int bits = int_to_bits(mrb, mrb_num_sub(mrb, end, beg));
#else
  mrb_int b = mrb_integer(beg), e = mrb_integer(end);
  mrb_int bits = BITS_NO_LIMIT;
  if (b <= e && mrb_int_sub_overflow(e, b, &bits)) bits = BITS_MAX;
#endif
  return excl || bits == BITS_NO_LIMIT || bits == BITS_MAX ? bits : bits + 1;
}

static mrb_value
int_low_bits(mrb_state *mrb, mrb_value x, mrb_int bits)
{
  if (bits == BITS_NO_LIMIT) return x;
  if (mrb_integer_p(x)) {
    if (bits < MRB_INT_BIT) {
      mrb_uint mask = ((mrb_uint)1 << bits) - 1;
      return mrb_int_value(mrb, (mrb_int)((mrb_uint)mrb_integer(x) & mask));
    }
    if (mrb_integer(x) >= 0) return x;
  }
#ifdef MRB_USE_BIGINT
  else if (!int_negative_p(mrb, x) &&
           (uint64_t)bits >= (uint64_t)mrb_bint_bit_length(x)) {
    return x;
  }
#endif
  /* a negative x has no end of 1s, so this can be as long as `bits` */
  mrb_value len = mrb_int_value(mrb, bits);
  mrb_value mask = mrb_funcall_argv(mrb, mrb_fixnum_value(1), MRB_OPSYM(lshift), 1, &len);
  mask = mrb_num_sub(mrb, mask, mrb_fixnum_value(1));
  return mrb_funcall_argv(mrb, x, MRB_OPSYM(and), 1, &mask);
}

/* Whether the lowest bits of x are all 0 */
static mrb_bool
int_low_bits_zero_p(mrb_state *mrb, mrb_value x, mrb_int bits)
{
  if (mrb_integer_p(x)) {
    if (bits >= MRB_INT_BIT) bits = BITS_NO_LIMIT;
  }
#ifdef MRB_USE_BIGINT
  else if (int_negative_p(mrb, x)) {
    /* -x has as many 0s there, but no end of 1s above, which could be large
       for nothing */
    x = mrb_bint_neg(mrb, x);
  }
#endif
  return int_zero_p(mrb, int_low_bits(mrb, x, bits));
}

/*
 *  call-seq:
 *     int[n]           -> 0 or 1
 *     int[offset, len] -> integer
 *     int[range]       -> integer
 *
 *  With one integer, returns the bit of self at position `n`; position 0 is
 *  the least significant bit. A negative integer is read as a two's complement
 *  of unlimited width, so its bits at position bit_length and up are all 1.
 *  Returns 0 for a negative `n`.
 *
 *     0b1010[0]    # => 0
 *     0b1010[1]    # => 1
 *     0b1010[100]  # => 0
 *     (-1)[100]    # => 1
 *     0b1010[-1]   # => 0
 *
 *  With an offset and a length, or a range of positions, returns the integer
 *  that those bits make: `int[offset, len]` is
 *  `(int >> offset) & ((1 << len) - 1)`.
 *
 *     0b11010010[4, 3]   # => 0b101
 *     0b11010010[4..6]   # => 0b101
 *     0b11010010[4..]    # => 0b1101
 */
static mrb_value
int_aref(mrb_state *mrb, mrb_value self)
{
  mrb_value beg, len;
  mrb_value end = mrb_nil_value();
  mrb_bool excl = TRUE;
  mrb_int bits = BITS_NO_LIMIT;

  if (mrb_get_args(mrb, "o|o", &beg, &len) == 2) {
    beg = mrb_ensure_integer_type(mrb, beg);
    len = mrb_ensure_integer_type(mrb, len);
    bits = int_to_bits(mrb, len);
    /* of opposite signs, so this cannot overflow */
    if (bits != BITS_NO_LIMIT && int_negative_p(mrb, beg)) end = mrb_num_add(mrb, beg, len);
  }
  else if (mrb_range_p(beg)) {
    mrb_value range = beg;
    beg = mrb_range_beg(mrb, range);
    end = mrb_range_end(mrb, range);
    excl = mrb_range_excl_p(mrb, range);
    if (!mrb_nil_p(beg)) beg = mrb_ensure_integer_type(mrb, beg);
    if (!mrb_nil_p(end)) {
      end = mrb_ensure_integer_type(mrb, end);
      if (!mrb_nil_p(beg)) bits = int_range_to_bits(mrb, beg, end, excl);
    }
  }
  else {
    return int_bit_at(mrb, self, beg);
  }

  if (mrb_nil_p(beg) || (bits != BITS_NO_LIMIT && int_negative_p(mrb, beg))) {
    /* the number of bits from position 0 up */
    mrb_int top = BITS_NO_LIMIT;
    if (!mrb_nil_p(end)) {
      top = int_negative_p(mrb, end) ? 0 : int_range_to_bits(mrb, mrb_fixnum_value(0), end, excl);
    }
    if (mrb_nil_p(beg)) {
      /* the bits start infinitely far below position 0 */
      if (int_low_bits_zero_p(mrb, self, top)) return mrb_fixnum_value(0);
      mrb_raise(mrb, E_ARGUMENT_ERROR, "The beginless range for Integer#[] results in infinity");
    }
    /* drop the high bits before the shift to the left, as they may not fit */
    self = int_low_bits(mrb, self, top);
    bits = BITS_NO_LIMIT;
  }
  if (int_zero_p(mrb, self)) return mrb_fixnum_value(0);
  return int_low_bits(mrb, mrb_funcall_argv(mrb, self, MRB_OPSYM(rshift), 1, &beg), bits);
}

/*
 *  call-seq:
 *     num.remainder(numeric)  ->  real
 *
 *  `x.remainder(y)` means `x-y*(x/y).truncate`.
 *
 *  See Numeric#divmod.
 */
static mrb_value
int_remainder(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  mrb_int a, b;

#ifdef MRB_USE_RATIONAL
  if (mrb_type(y) == MRB_TT_RATIONAL) {
    return mrb_funcall_argv(mrb, mrb_as_rational(mrb, x), MRB_SYM(remainder), 1, &y);
  }
#endif
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    if (mrb_integer_p(y) || mrb_bigint_p(y)) {
      return mrb_bint_rem(mrb, x, y);
    }
#ifdef MRB_NO_FLOAT
    mrb_raise(mrb, E_TYPE_ERROR, "non integer remainder");
#else
    return flo_remainder(mrb, mrb_float_value(mrb, mrb_as_float(mrb, x)));
#endif
  }
  if (mrb_bigint_p(y)) {
    return mrb_bint_rem(mrb, x, y);
  }
#endif
  a = mrb_integer(x);
  if (mrb_integer_p(y)) {
    b = mrb_integer(y);
    if (b == 0) mrb_int_zerodiv(mrb);
    if (a == MRB_INT_MIN && b == -1) return mrb_fixnum_value(0);
    return mrb_int_value(mrb, a % b);
  }
#ifdef MRB_NO_FLOAT
  mrb_raise(mrb, E_TYPE_ERROR, "non integer remainder");
#else
  return flo_remainder(mrb, mrb_float_value(mrb, mrb_as_float(mrb, x)));
#endif
}

mrb_value mrb_int_pow(mrb_state *mrb, mrb_value x, mrb_value y);

static mrb_int
mrb_int_gcd(mrb_int x, mrb_int y)
{
  /* Negate via unsigned so MRB_INT_MIN doesn't overflow.
     The cast back at the end produces MRB_INT_MIN only when the
     true result is 2^63 (gcd of MRB_INT_MIN with itself or 0);
     callers detect that case from the negative return value. */
  mrb_uint ux = (x < 0) ? -(mrb_uint)x : (mrb_uint)x;
  mrb_uint uy = (y < 0) ? -(mrb_uint)y : (mrb_uint)y;

  while (uy != 0) {
    mrb_uint temp = uy;
    uy = ux % uy;
    ux = temp;
  }

  return (mrb_int)ux;
}

/*
 * call-seq:
 *     int.gcd(other_int)  ->  integer
 *
 * Returns the greatest common divisor of the two integers.
 * The result is always positive.
 */
static mrb_value
int_gcd(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);

#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x) || mrb_bigint_p(y)) {
    if (!mrb_integer_p(y) && !mrb_bigint_p(y)) {
      mrb_raisef(mrb, E_TYPE_ERROR, "can't convert %Y into Integer", y);
    }
    return mrb_bint_gcd(mrb, x, y);
  }
#endif

  if (!mrb_integer_p(y)) {
    mrb_raisef(mrb, E_TYPE_ERROR, "can't convert %Y into Integer", y);
  }
  mrb_int g = mrb_int_gcd(mrb_integer(x), mrb_integer(y));
  /* g < 0 only when the mathematical result is |MRB_INT_MIN|, which does not
     fit in mrb_int; promote directly via uint64 without allocating inputs. */
  if (g < 0) {
#ifdef MRB_USE_BIGINT
    return mrb_bint_new_uint64(mrb, (uint64_t)(mrb_uint)g);
#else
    mrb_int_overflow(mrb, "gcd");
#endif
  }
  return mrb_int_value(mrb, g);
}

/*
 * call-seq:
 *     int.lcm(other_int)  ->  integer
 *
 * Returns the least common multiple of the two integers.
 * The result is always positive.
 */
static mrb_value
int_lcm(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  mrb_int a, b, gcd_val;

#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x) || mrb_bigint_p(y)) {
    if (!mrb_integer_p(y) && !mrb_bigint_p(y)) {
      mrb_raisef(mrb, E_TYPE_ERROR, "can't convert %Y into Integer", y);
    }
    return mrb_bint_lcm(mrb, x, y);
  }
#endif

  if (!mrb_integer_p(y)) {
    mrb_raisef(mrb, E_TYPE_ERROR, "can't convert %Y into Integer", y);
  }

  a = mrb_integer(x);
  b = mrb_integer(y);

  if (a == 0 || b == 0) return mrb_int_value(mrb, 0);

  /* MRB_INT_MIN cannot be negated in mrb_int, and a product past MRB_INT_MAX
     overflows: both are the lcm spilling out of the type, a bigint and not an
     error, so fall through to the bigint path the branch above takes for a
     bigint operand. */
  if (a != MRB_INT_MIN && b != MRB_INT_MIN) {
    mrb_int lcm_val;
    gcd_val = mrb_int_gcd(a, b);
    if (a < 0) a = -a;
    if (b < 0) b = -b;
    if (!mrb_int_mul_overflow(a / gcd_val, b, &lcm_val)) {
      return mrb_int_value(mrb, lcm_val);
    }
  }

#ifdef MRB_USE_BIGINT
  return mrb_bint_lcm(mrb, x, y);
#else
  mrb_int_overflow(mrb, "lcm");
#endif
}

/*
 * call-seq:
 *    integer.pow(numeric)           ->  numeric
 *    integer.pow(integer, integer)  ->  integer
 *
 * Returns (modular) exponentiation as:
 *
 *   a.pow(b)     #=> same as a**b
 *   a.pow(b, m)  #=> same as (a**b) % m, but avoids huge temporary values
 */
static mrb_value
int_powm(mrb_state *mrb, mrb_value x)
{
  mrb_value m, e;
  mrb_int exp, mod, result = 1;
  mrb_bool neg_mod = FALSE;

  if (mrb_get_argc(mrb) == 1) {
    return mrb_int_pow(mrb, x, mrb_get_arg1(mrb));
  }
  mrb_get_args(mrb, "oo", &e, &m);
  if (!mrb_integer_p(e) && !mrb_bigint_p(e)) {
    mrb_raise(mrb, E_TYPE_ERROR, "int.pow(n,m): 2nd argument not allowed unless 1st argument is an integer");
  }
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x) || mrb_bigint_p(e) || mrb_bigint_p(m)) {
    return mrb_bint_powm(mrb, x, e, m);
  }
#endif
  exp = mrb_integer(e);
  if (exp < 0) mrb_raise(mrb, E_RANGE_ERROR, "int.pow(n,m): n must be positive");
  if (!mrb_integer_p(m)) mrb_raise(mrb, E_TYPE_ERROR, "int.pow(n,m): m must be integer");
  mod = mrb_integer(m);
  if (mod == 0) mrb_int_zerodiv(mrb);
  if (mod == MRB_INT_MIN) {
    /* -mod does not fit in mrb_int */
#ifdef MRB_USE_BIGINT
    return mrb_bint_powm(mrb, x, e, m);
#else
    mrb_int_overflow(mrb, "pow");
#endif
  }
  if (mod < 0) {
    neg_mod = TRUE;
    mod = -mod;
  }
  if (mod == 1) return mrb_fixnum_value(0);

  /* Early return for zero base with positive exponent */
  mrb_int base = mrb_integer(x);
  if (base == 0 && exp > 0) {
    return mrb_fixnum_value(0);
  }

  for (;;) {
    mrb_int tmp;
    if (exp & 1) {
      if (mrb_int_mul_overflow(result, base, &tmp)) {
        result %= mod; base %= mod;
        if (mrb_int_mul_overflow(result, base, &tmp)) {
#ifdef MRB_USE_BIGINT
          return mrb_bint_powm(mrb, x, e, m);
#else
          mrb_int_overflow(mrb, "pow");
#endif
        }
      }
      result = tmp % mod;
    }
    exp >>= 1;
    if (exp == 0) break;
    if (mrb_int_mul_overflow(base, base, &tmp)) {
      base %= mod;
      if (mrb_int_mul_overflow(base, base, &tmp)) {
#ifdef MRB_USE_BIGINT
        return mrb_bint_powm(mrb, x, e, m);
#else
        mrb_int_overflow(mrb, "pow");
#endif
      }
    }
    base = tmp % mod;
  }

  /* A negative base leaves a negative result (C's % keeps the sign of the
     dividend): bring it into [0, mod) */
  if (result < 0) result += mod;

  /* Apply signed modulo adjustment for negative modulus */
  /* Ruby: result + m for non-zero result when m is negative */
  if (neg_mod && result != 0) {
    result = result - mod;  /* result - |m| = result + m (since m is negative) */
  }
  return mrb_int_value(mrb, result);
}

#ifdef MRB_USE_BIGINT
/* digits with a base that mrb_int may not hold */
static mrb_value
int_digits_big_base(mrb_state *mrb, mrb_value self, mrb_value base)
{
  if (mrb_bint_sign(mrb, base) < 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "negative radix");
  }
  if (mrb_bint_cmp(mrb, base, mrb_fixnum_value(2)) < 0) {
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "invalid radix %v", base);
  }
  if (int_negative_p(mrb, self)) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "number should be positive");
  }

  mrb_value digits = mrb_ary_new(mrb);
  int ai = mrb_gc_arena_save(mrb);

  while (mrb_bint_cmp(mrb, base, self) <= 0) {
    mrb_value qr = mrb_bint_divmod(mrb, self, base);
    mrb_ary_push(mrb, digits, RARRAY_PTR(qr)[1]);
    self = RARRAY_PTR(qr)[0];
    mrb_gc_arena_restore(mrb, ai);
    mrb_gc_protect(mrb, self);
  }
  mrb_ary_push(mrb, digits, self);
  return digits;
}
#endif

/*
 *  call-seq:
 *    digits(base = 10) -> array_of_integers
 *
 *  Returns an array of integers representing the `base`-radix
 *  digits of `self`;
 *  the first element of the array represents the least significant digit:
 *
 *    12345.digits      # => [5, 4, 3, 2, 1]
 *    12345.digits(7)   # => [4, 6, 6, 0, 5]
 *    12345.digits(100) # => [45, 23, 1]
 *
 *  Raises an exception if `self` is negative or `base` is less than 2.
 *
 */

static mrb_value
int_digits(mrb_state *mrb, mrb_value self)
{
  mrb_value b = mrb_fixnum_value(10);

  mrb_get_args(mrb, "|o", &b);
  b = mrb_ensure_integer_type(mrb, b);
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(b)) return int_digits_big_base(mrb, self, b);
#endif
  mrb_int base = mrb_integer(b);
  if (base < 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "negative radix");
  }
  else if (base < 2) {
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "invalid radix %i", base);
  }
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(self)) {
    if (mrb_bint_sign(mrb, self) < 0) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "number should be positive");
    }
    return mrb_bint_digits(mrb, self, base);
  }
#endif
  mrb_int n = mrb_integer(self);
  if (n < 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "number should be positive");
  }

  mrb_value digits = mrb_ary_new(mrb);

  if (n == 0) {
    mrb_ary_push(mrb, digits, mrb_fixnum_value(0));
    return digits;
  }

  while (n > 0) {
    mrb_int q = n % base;
    mrb_ary_push(mrb, digits, mrb_int_value(mrb, q));
    n /= base;
  }
  return digits;
}

/*
 *  call-seq:
 *     int.size -> int
 *
 * Returns the number of bytes in the machine representation of int: a
 * fixnum's size, or the bytes of a big integer's magnitude
 * (machine dependent).
 *
 *   1.size               #=> 8
 *   -1.size              #=> 8
 *   2147483647.size      #=> 8
 *   (256**10 - 1).size   #=> 10
 *   (256**20 - 1).size   #=> 20
 *   (256**40 - 1).size   #=> 40
 */

static mrb_value
int_size(mrb_state *mrb, mrb_value self)
{
  size_t size = sizeof(mrb_int);
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(self)) {
    /* the magnitude's bytes, never less than a fixnum's, as CRuby answers */
    size_t bytes = mrb_bint_abs_bytes(self);
    if (bytes > size) size = bytes;
  }
#endif
  return mrb_fixnum_value((mrb_int)size);
}

/*
 *  call-seq:
 *    int.even? -> true or false
 *
 *  Returns `true` if `int` is an even number.
 */
static mrb_value
int_even(mrb_state *mrb, mrb_value self)
{
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(self)) {
    mrb_value and1 = mrb_bint_and(mrb, self, mrb_fixnum_value(1));
    if (mrb_integer(and1) == 0) return mrb_true_value();
    return mrb_false_value();
  }
#endif
  return mrb_bool_value(mrb_integer(self) % 2 == 0);
}

/*
 *  call-seq:
 *    int.odd? -> true or false
 *
 *  Returns `true` if `int` is an odd number.
 */
static mrb_value
int_odd(mrb_state *mrb, mrb_value self)
{
  mrb_value even = int_even(mrb, self);
  mrb_bool odd = !mrb_test(even);
  return mrb_bool_value(odd);
}

#ifndef MRB_NO_FLOAT
/*
 *  call-seq:
 *     num.remainder(numeric)  ->  real
 *
 *  `x.remainder(y)` means `x-y*(x/y).truncate`.
 *
 *  See Numeric#divmod.
 */
static mrb_value
flo_remainder(mrb_state *mrb, mrb_value self)
{
  mrb_float a, b;

  a = mrb_float(self);
  mrb_get_args(mrb, "f", &b);
  if (b == 0) mrb_int_zerodiv(mrb);
  if (isinf(b)) return mrb_float_value(mrb, a);
  return mrb_float_value(mrb, fmod(a, b));
}

#ifdef MRB_USE_FLOAT32
# define flo_nextafter(x, y) nextafterf(x, y)
#else
# define flo_nextafter(x, y) nextafter(x, y)
#endif

/*
 *  call-seq:
 *     float.next_float  ->  float
 *
 *  Returns the least Float greater than `self`.
 *
 *     1.0.next_float              # => 1.0000000000000002
 *     Float::MAX.next_float       # => Infinity
 *     Float::INFINITY.next_float  # => Infinity
 */
static mrb_value
flo_next_float(mrb_state *mrb, mrb_value self)
{
  return mrb_float_value(mrb, flo_nextafter(mrb_float(self), INFINITY));
}

/*
 *  call-seq:
 *     float.prev_float  ->  float
 *
 *  Returns the greatest Float less than `self`.
 *
 *     1.0.prev_float               # => 0.9999999999999999
 *     Float::INFINITY.prev_float   # => 1.7976931348623157e+308
 *     (-Float::MAX).prev_float     # => -Infinity
 */
static mrb_value
flo_prev_float(mrb_state *mrb, mrb_value self)
{
  return mrb_float_value(mrb, flo_nextafter(mrb_float(self), -INFINITY));
}
#endif

/*
 * Integer square root implementation using the Babylonian method.
 * This is an efficient integer-only algorithm to find the largest
 * integer `x` such that `x*x <= n`.
 */
static mrb_int
isqrt(mrb_int n)
{
  mrb_assert(n >= 0);
  if (n < 2) return n;

  mrb_int x = n;
  /* (x + 1) / 2, without the x + 1 that overflows at MRB_INT_MAX */
  mrb_int y = x - x / 2;

  // Babylonian method (integer version)
  while (y < x) {
    x = y;
    y = (x + n / x) / 2;
  }

  return x;
}

/*
 *  call-seq:
 *    Integer.sqrt(n) -> integer
 *
 *  Returns the integer square root of the non-negative integer `n`,
 *  which is the largest integer `i` such that `i*i <= n`.
 *
 *    Integer.sqrt(0)    # => 0
 *    Integer.sqrt(1)    # => 1
 *    Integer.sqrt(24)   # => 4
 *    Integer.sqrt(25)   # => 5
 *    Integer.sqrt(4.9)  # => 2
 *    Integer.sqrt(10**40) # => 10**20
 */
static mrb_value
int_sqrt(mrb_state *mrb, mrb_value self)
{
  mrb_value arg = mrb_ensure_integer_type(mrb, mrb_get_arg1(mrb));

#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(arg)) {
    return mrb_bint_sqrt(mrb, arg);
  }
#endif
  mrb_int n = mrb_integer(arg);
  if (n < 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "non-negative integer required");
  }
  return mrb_int_value(mrb, isqrt(n));
}

/* `self & mask`, for the mask that is the argument */
static mrb_value
int_masked(mrb_state *mrb, mrb_value self, mrb_value *mask)
{
  mrb_value m = mrb_ensure_integer_type(mrb, mrb_get_arg1(mrb));

  *mask = m;
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(self)) return mrb_bint_and(mrb, self, m);
  if (mrb_bigint_p(m)) return mrb_bint_and(mrb, m, self);
#endif
  return mrb_int_value(mrb, mrb_integer(self) & mrb_integer(m));
}

/*
 *  call-seq:
 *    int.allbits?(mask)  ->  true or false
 *
 *  Returns `true` if all bits of ``int` & `mask`` are 1.
 */
static mrb_value
int_allbits(mrb_state *mrb, mrb_value self)
{
  mrb_value mask;
  mrb_value v = int_masked(mrb, self, &mask);

  return mrb_bool_value(mrb_equal(mrb, v, mask));
}

/*
 *  call-seq:
 *    int.anybits?(mask)  ->  true or false
 *
 *  Returns `true` if any bits of ``int` & `mask`` are 1.
 */
static mrb_value
int_anybits(mrb_state *mrb, mrb_value self)
{
  mrb_value mask;

  return mrb_bool_value(!int_zero_p(mrb, int_masked(mrb, self, &mask)));
}

/*
 *  call-seq:
 *    int.nobits?(mask)  ->  true or false
 *
 *  Returns `true` if no bits of ``int` & `mask`` are 1.
 */
static mrb_value
int_nobits(mrb_state *mrb, mrb_value self)
{
  mrb_value mask;

  return mrb_bool_value(int_zero_p(mrb, int_masked(mrb, self, &mask)));
}

static const mrb_mt_entry integer_ext_rom_entries[] = {
  MRB_MT_ENTRY(int_remainder,  MRB_SYM(remainder), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(int_powm,       MRB_SYM(pow), MRB_ARGS_ARG(1,1)),
  MRB_MT_ENTRY(int_digits,     MRB_SYM(digits), MRB_ARGS_OPT(1)),
  MRB_MT_ENTRY(int_size,       MRB_SYM(size),    MRB_ARGS_NONE()),
  MRB_MT_ENTRY(int_bit_length, MRB_SYM(bit_length), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(int_aref,       MRB_OPSYM(aref),  MRB_ARGS_ARG(1,1)),
  MRB_MT_ENTRY(int_odd,        MRB_SYM_Q(odd),   MRB_ARGS_NONE()),
  MRB_MT_ENTRY(int_even,       MRB_SYM_Q(even),  MRB_ARGS_NONE()),
  MRB_MT_ENTRY(int_allbits,    MRB_SYM_Q(allbits), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(int_anybits,    MRB_SYM_Q(anybits), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(int_nobits,     MRB_SYM_Q(nobits), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(int_gcd,        MRB_SYM(gcd), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(int_lcm,        MRB_SYM(lcm), MRB_ARGS_REQ(1)),
};


void
mrb_mruby_numeric_ext_gem_init(mrb_state* mrb)
{
  struct RClass *ic = mrb->integer_class;

  mrb_define_alias_id(mrb, ic, MRB_SYM(modulo), MRB_OPSYM(mod));
  MRB_MT_INIT_ROM(mrb, ic, integer_ext_rom_entries);
  mrb_define_class_method_id(mrb, ic, MRB_SYM(sqrt), int_sqrt, MRB_ARGS_REQ(1));

#ifndef MRB_NO_FLOAT
  struct RClass *fc = mrb->float_class;

  mrb_define_alias_id(mrb, fc, MRB_SYM(modulo), MRB_OPSYM(mod));
  mrb_define_method_id(mrb, fc, MRB_SYM(remainder), flo_remainder, MRB_ARGS_REQ(1));
  mrb_define_method_id(mrb, fc, MRB_SYM(next_float), flo_next_float, MRB_ARGS_NONE());
  mrb_define_method_id(mrb, fc, MRB_SYM(prev_float), flo_prev_float, MRB_ARGS_NONE());

  mrb_define_const_id(mrb, fc, MRB_SYM(RADIX),        mrb_fixnum_value(MRB_FLT_RADIX));
  mrb_define_const_id(mrb, fc, MRB_SYM(MANT_DIG),     mrb_fixnum_value(MRB_FLT_MANT_DIG));
  mrb_define_const_id(mrb, fc, MRB_SYM(EPSILON),      mrb_float_value(mrb, MRB_FLT_EPSILON));
  mrb_define_const_id(mrb, fc, MRB_SYM(DIG),          mrb_fixnum_value(MRB_FLT_DIG));
  mrb_define_const_id(mrb, fc, MRB_SYM(MIN_EXP),      mrb_fixnum_value(MRB_FLT_MIN_EXP));
  mrb_define_const_id(mrb, fc, MRB_SYM(MIN),          mrb_float_value(mrb, MRB_FLT_MIN));
  mrb_define_const_id(mrb, fc, MRB_SYM(MIN_10_EXP),   mrb_fixnum_value(MRB_FLT_MIN_10_EXP));
  mrb_define_const_id(mrb, fc, MRB_SYM(MAX_EXP),      mrb_fixnum_value(MRB_FLT_MAX_EXP));
  mrb_define_const_id(mrb, fc, MRB_SYM(MAX),          mrb_float_value(mrb, MRB_FLT_MAX));
  mrb_define_const_id(mrb, fc, MRB_SYM(MAX_10_EXP),   mrb_fixnum_value(MRB_FLT_MAX_10_EXP));
#endif /* MRB_NO_FLOAT */
}

void
mrb_mruby_numeric_ext_gem_final(mrb_state* mrb)
{
}
