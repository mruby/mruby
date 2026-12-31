/*
** numeric.c - Numeric, Integer, Float class
**
** See Copyright Notice in mruby.h
*/

#include <mruby.h>
#include <mruby/array.h>
#include <mruby/numeric.h>
#include <mruby/string.h>
#include <mruby/class.h>
#include <mruby/internal.h>
#include <string.h>

#ifndef MRB_NO_FLOAT
#ifdef MRB_USE_FLOAT32
#define trunc(f) truncf(f)
#define fmod(x,y) fmodf(x,y)
#else
#endif
#endif

/* `x op y` of an Integer x and a Rational y, for the divisions that Rational
   has in Ruby; y read as an Integer or a Float would lose its fraction */
#ifdef MRB_USE_RATIONAL
#define INT_RATIONAL_OP(mrb, x, y, op) do {\
  mrb_value rat_ = (y);\
  if (mrb_type(rat_) == MRB_TT_RATIONAL) {\
    return mrb_funcall_argv(mrb, mrb_as_rational(mrb, x), op, 1, &rat_);\
  }\
} while (0)
#else
#define INT_RATIONAL_OP(mrb, x, y, op) (void)0
#endif

#ifdef MRB_USE_COERCE
/* `x op y` for a `y` of no numeric type of mruby's own that answers coerce,
   as `a op b` from `y.coerce(x)`; an operator asks it only where it would
   give up on `y` otherwise, so the numbers mruby knows never get here */
#define NUM_COERCE(mrb, x, y, op) do {\
  mrb_value operand_ = (y);\
  if (!mrb_integer_p(operand_) && !mrb_float_p(operand_)) {\
    mrb_value coerced_ = mrb_num_coerce_bin(mrb, x, operand_, op);\
    if (!mrb_undef_p(coerced_)) return coerced_;\
  }\
} while (0)

/* `x == y` for a `y` of a class of its own, answered by `y == x` as in
   CRuby; when that `==` asks `x == y` back, the pair is not equal */
static mrb_value
num_eq_other(mrb_state *mrb, mrb_value x, mrb_value y)
{
  if (MRB_RECURSIVE_BINARY_P(mrb, MRB_OPSYM(eq), x, y)) {
    return mrb_false_value();
  }
  return mrb_bool_value(mrb_equal(mrb, y, x));
}
#else
#define NUM_COERCE(mrb, x, y, op) (void)0
#endif

/**
 * This function is called to raise a RangeError when an integer operation
 * results in an overflow. It's marked mrb_noreturn as it always raises an
 * exception and does not return.
 *
 * @param mrb The mruby state.
 * @param reason A string describing the operation that caused the overflow
 *               (e.g., "addition", "multiplication").
 */
mrb_noreturn void
mrb_int_overflow(mrb_state *mrb, const char *reason)
{
  mrb_raisef(mrb, E_RANGE_ERROR, "integer overflow in %s", reason);
}

/**
 * Answer with the Integer that holds `v`, whatever width the caller counted
 * it in.  A value inside `mrb_int` is a Fixnum, one outside it a Bignum, and
 * where the build carries no mruby-bigint there is no Integer wide enough and
 * this raises.
 *
 * A caller reaching for this has a C integer that mrb_int may be too narrow
 * for: a `time_t`, a `size_t`, a count of bits.  Answering it here rather than
 * at each of those keeps one `#ifdef MRB_USE_BIGINT` in the tree instead of
 * one per caller, and keeps them agreeing on what an unrepresentable value is.
 * They did not: a time past 2038 read back as a Float where a bit count of the
 * same size raised, so `Time#to_i` answered with something that was not an
 * integer.
 */
MRB_API mrb_value
mrb_uint64_value(mrb_state *mrb, uint64_t v)
{
  if (v <= (uint64_t)MRB_INT_MAX) {
    return mrb_int_value(mrb, (mrb_int)v);
  }
#ifdef MRB_USE_BIGINT
  return mrb_bint_new_uint64(mrb, v);
#else
  mrb_int_overflow(mrb, "conversion");
#endif
}

/**
 * The signed counterpart of mrb_uint64_value().  See its comment.
 */
MRB_API mrb_value
mrb_int64_value(mrb_state *mrb, int64_t v)
{
  if (v >= (int64_t)MRB_INT_MIN && v <= (int64_t)MRB_INT_MAX) {
    return mrb_int_value(mrb, (mrb_int)v);
  }
#ifdef MRB_USE_BIGINT
  return mrb_bint_new_int64(mrb, v);
#else
  mrb_int_overflow(mrb, "conversion");
#endif
}

/**
 * Answer with the C integer `x` holds, whatever width the Integer is stored
 * in.  A Fixnum answers what it holds, a Bignum that suits `uint64_t` answers
 * that, and one that does not raises RangeError.  This reads what
 * mrb_uint64_value() writes: a value that went through that call comes back
 * out of this one.
 *
 * `x` that is not an Integer is taken as mrb_ensure_integer_type() takes it,
 * so a Float truncates and an object with no integer to give raises TypeError.
 * A negative Integer has no `uint64_t` to answer with, however it is stored,
 * and raises RangeError.
 *
 * A caller reaching for this has a C integer to fill that mrb_int may be too
 * narrow for, and reaches for it rather than mrb_bint_* so it needs neither
 * the gem's headers nor an #ifdef of its own.
 */
MRB_API uint64_t
mrb_as_uint64(mrb_state *mrb, mrb_value x)
{
  mrb_int i;

  x = mrb_ensure_integer_type(mrb, x);
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    return mrb_bint_as_uint64(mrb, x);
  }
#endif
  i = mrb_integer(x);
  if (i < 0) {
    mrb_raise(mrb, E_RANGE_ERROR, "integer out of range");
  }
  return (uint64_t)i;
}

/**
 * The signed counterpart of mrb_as_uint64().  See its comment.
 */
MRB_API int64_t
mrb_as_int64(mrb_state *mrb, mrb_value x)
{
  x = mrb_ensure_integer_type(mrb, x);
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    return mrb_bint_as_int64(mrb, x);
  }
#endif
  return (int64_t)mrb_integer(x);
}

/**
 * This function is called to raise a ZeroDivisionError. It's marked
 * mrb_noreturn as it always raises an exception and does not return.
 *
 * @param mrb The mruby state.
 */
mrb_noreturn void
mrb_int_zerodiv(mrb_state *mrb)
{
  mrb_raise(mrb, E_ZERODIV_ERROR, "divided by 0");
}

static mrb_noreturn void
mrb_int_noconv(mrb_state *mrb, mrb_value y)
{
  mrb_raisef(mrb, E_TYPE_ERROR, "can't convert %Y into Integer", y);
}

/* the arguments of #round: [ndigits], half: :up */
static enum mrb_round_half
round_args(mrb_state *mrb, mrb_int *ndigits)
{
  *ndigits = 0;
  if (!mrb->c->ci->kw) {
    mrb_get_args(mrb, "|i", ndigits);
    return MRB_ROUND_HALF_UP;
  }

  mrb_sym name = MRB_SYM(half);
  mrb_value half;
  const mrb_kwargs kw = {1, 0, &name, &half, NULL};

  mrb_get_args(mrb, "|i:", ndigits, &kw);
  if (mrb_undef_p(half) || mrb_nil_p(half)) return MRB_ROUND_HALF_UP;

  mrb_value str = mrb_symbol_p(half) ? mrb_sym_str(mrb, mrb_symbol(half)) : half;
  if (mrb_string_p(str)) {
    if (MRB_STR_CASECMP_P(str, "up")) return MRB_ROUND_HALF_UP;
    if (MRB_STR_CASECMP_P(str, "down")) return MRB_ROUND_HALF_DOWN;
    if (MRB_STR_CASECMP_P(str, "even")) return MRB_ROUND_HALF_EVEN;
  }
  mrb_raisef(mrb, E_ARGUMENT_ERROR, "invalid rounding mode: %v", half);
}

#ifndef MRB_NO_FLOAT
/**
 * Compares an integer with a Float without rounding either operand.
 *
 * The usual arithmetic conversions turn the integer into an `mrb_float`, and a
 * Float holds fewer significant bits than an `mrb_int` does. Every integer past
 * the significand lands on a neighbouring Float, so it answers equal to a Float
 * it is not equal to. Compare the integer parts as integers instead, and let
 * what the Float carries below them break the tie.
 *
 * @param x The integer operand.
 * @param y The Float operand.
 * @return 1, 0 or -1 as `x` is greater than, equal to or less than `y`, and -2
 *         when `y` is NaN, which stands in no order with anything.
 */
mrb_int
mrb_int_float_cmp(mrb_int x, mrb_float y)
{
  if (isnan(y)) return -2;
  /* Outside the `mrb_int` range the sign of `y` settles the comparison, and
     the infinities are answered here as well. Both bounds are built from
     `MRB_INT_MIN`, whose magnitude is a power of two and so is exact as a
     Float; `MRB_INT_MAX` cast to a Float would have been rounded up to a value
     no `mrb_int` reaches. */
  if (y < (mrb_float)MRB_INT_MIN) return 1;
  if (y >= -(mrb_float)MRB_INT_MIN) return -1;

  mrb_int yi = (mrb_int)y;      /* truncates toward zero, and exactly */
  if (x > yi) return 1;
  if (x < yi) return -1;
  /* The integer parts are equal, so what the truncation dropped decides.
     `(mrb_float)yi` is exact: either `yi` fits the significand, or `y` was too
     large to carry a fraction and `yi` is the value of `y` itself. */
  if (y > (mrb_float)yi) return -1;
  if (y < (mrb_float)yi) return 1;
  return 0;
}
#endif

/**
 * Calculates x raised to the power of y, where x is an integer.
 * y can be an integer or float. The result type can be Integer,
 * Float, or BigInt depending on the inputs and intermediate calculations.
 *
 * @param mrb The mruby state.
 * @param x The base (must be an integer type, possibly BigInt).
 * @param y The exponent (can be Integer, Float or Rational).
 * @return An mrb_value representing the result of the exponentiation.
 *         This can be an Integer, Float, or BigInt. A Rational exponent gives
 *         what Rational#** does.
 * Handles potential overflows by promoting to BigInt if MRB_USE_BIGINT is defined,
 * or by raising RangeError if not.
 * Handles negative exponents by returning a Float if MRB_NO_FLOAT is not defined,
 * or raising RangeError if it is.
 */
#if defined(MRB_USE_BIGINT) && !defined(MRB_NO_FLOAT)
static mrb_float int_fdiv_int(mrb_state *mrb, mrb_value x, mrb_value y);

/* x to a negative power where x or y is a big Integer */
static mrb_float
bint_pow_negative(mrb_state *mrb, mrb_value x, mrb_value y)
{
  if (mrb_integer_p(x)) {
    mrb_int base = mrb_integer(x);
    if (base == 0) mrb_raise(mrb, E_ZERODIV_ERROR, "divided by 0");
    if (base == 1) return 1.0;
    if (base == -1) {
      return mrb_integer(mrb_bint_and(mrb, y, mrb_fixnum_value(1))) ? -1.0 : 1.0;
    }
    return 0.0;                 /* 2 to it is too small for a Float already */
  }
  if (mrb_integer_p(y) && mrb_integer(y) == -1) {
    /* x may be too large for a Float when its reciprocal is not too small */
    return int_fdiv_int(mrb, mrb_fixnum_value(1), x);
  }
  return pow(mrb_bint_as_float(mrb, x), mrb_as_float(mrb, y));
}
#endif

mrb_value
mrb_int_pow(mrb_state *mrb, mrb_value x, mrb_value y)
{
#ifdef MRB_USE_RATIONAL
  if (mrb_type(y) == MRB_TT_RATIONAL) {
    return mrb_rational_pow(mrb, mrb_as_rational(mrb, x), y);
  }
#endif
#ifdef MRB_USE_BIGINT
#ifndef MRB_NO_FLOAT
  if (mrb_bigint_p(y) ? mrb_bint_sign(mrb, y) < 0
                      : mrb_bigint_p(x) && mrb_integer_p(y) && mrb_integer(y) < 0) {
    return mrb_float_value(mrb, bint_pow_negative(mrb, x, y));
  }
#endif
  if (mrb_bigint_p(x)) {
#ifndef MRB_NO_FLOAT
    if (mrb_float_p(y)) {
      return mrb_float_value(mrb, pow(mrb_bint_as_float(mrb, x), mrb_float(y)));
    }
#endif
    NUM_COERCE(mrb, x, y, MRB_OPSYM(pow));
    return mrb_bint_pow(mrb, x, y);
  }
#endif
  mrb_int base = mrb_integer(x);
  mrb_int result = 1;
  mrb_int exp;

#ifndef MRB_NO_FLOAT
  if (mrb_float_p(y)) {
    return mrb_float_value(mrb, pow((double)base, mrb_float(y)));
  }
  else if (mrb_integer_p(y)) {
    exp = mrb_integer(y);
  }
  else
#endif
  {
    NUM_COERCE(mrb, x, y, MRB_OPSYM(pow));
    exp = mrb_as_int(mrb, y);
  }
  if (exp < 0) {
#ifndef MRB_NO_FLOAT
    if (base == 0) {
      mrb_raise(mrb, E_ZERODIV_ERROR, "divided by 0");
    }
    return mrb_float_value(mrb, pow((double)base, (double)exp));
#else
    mrb_int_overflow(mrb, "negative power");
#endif
  }
  for (;;) {
    if (exp & 1) {
      if (mrb_int_mul_overflow(result, base, &result)) {
#ifdef MRB_USE_BIGINT
        return mrb_bint_pow(mrb, x, y);
#else
        mrb_int_overflow(mrb, "power");
#endif
      }
    }
    exp >>= 1;
    if (exp == 0) break;
    if (mrb_int_mul_overflow(base, base, &base)) {
#ifdef MRB_USE_BIGINT
      return mrb_bint_pow(mrb, x, y);
#else
      mrb_int_overflow(mrb, "power");
#endif
    }
  }
  return mrb_int_value(mrb, result);
}

/*
 * call-seq:
 *
 *  num ** other  ->  num
 *
 * Raises `num` the `other` power.
 *
 *    2.0**3      #=> 8.0
 */
static mrb_value
int_pow(mrb_state *mrb, mrb_value x)
{
  return mrb_int_pow(mrb, x, mrb_get_arg1(mrb));
}

/**
 * Performs integer division of x by y. This function implements specific
 * rounding behavior for negative numbers to match Ruby's / operator for
 * integers (floor division).
 *
 * @param x The dividend.
 * @param y The divisor.
 * @return The result of the integer division (mrb_int).
 * Note: This function does not handle division by zero; the caller is
 *       expected to check for this.
 */
mrb_int
mrb_div_int(mrb_int x, mrb_int y)
{
  mrb_int div = x / y;

  if ((x ^ y) < 0 && x != div * y) {
    div -= 1;
  }
  return div;
}

/**
 * Performs integer division of x by y and returns the result as an mrb_value.
 * It uses mrb_div_int for the division logic.
 *
 * @param mrb The mruby state.
 * @param x The dividend.
 * @param y The divisor.
 * @return An mrb_value (integer) representing the result of the division.
 * @raise ZeroDivisionError if y is 0.
 * @raise RangeError for overflow conditions (specifically MRB_INT_MIN / -1).
 */
mrb_value
mrb_div_int_value(mrb_state *mrb, mrb_int x, mrb_int y)
{
  if (y == 0) {
    mrb_int_zerodiv(mrb);
  }
  else if (x == MRB_INT_MIN && y == -1) {
#ifdef MRB_USE_BIGINT
    return mrb_bint_mul_ii(mrb, x, y);
#else
    mrb_int_overflow(mrb, "division");
#endif
  }
  return mrb_int_value(mrb, mrb_div_int(x, y));
}

/* 15.2.8.3.6 */
/*
 * call-seq:
 *   int / num  ->  num
 *
 * Performs division: the class of the resulting object depends on
 * the class of `num` and on the magnitude of the
 * result.
 */
static mrb_value
int_div(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    if (mrb_bigint_p(y) || mrb_integer_p(y)) {
      return mrb_bint_div(mrb, x, y);
    }
  } else
#endif
  if (mrb_integer_p(y)) {
    return mrb_div_int_value(mrb, mrb_integer(x), mrb_integer(y));
  }
  switch (mrb_type(y)) {
#ifdef MRB_USE_BIGINT
  case MRB_TT_INTEGER:
  case MRB_TT_BIGINT:
    return mrb_bint_div(mrb, x, y);
#endif
#ifdef MRB_USE_RATIONAL
  case MRB_TT_RATIONAL:
    return mrb_rational_div(mrb, mrb_as_rational(mrb, x), y);
#endif
#ifdef MRB_USE_COMPLEX
  case MRB_TT_COMPLEX:
#ifdef MRB_COMPLEX_FLOAT_ONLY
    x = mrb_complex_new(mrb, mrb_as_float(mrb, x), 0);
#else
    x = mrb_complex_new_value(mrb, x, mrb_fixnum_value(0));
#endif
    return mrb_complex_div(mrb, x, y);
#endif
#ifndef MRB_NO_FLOAT
  case MRB_TT_FLOAT:
    return mrb_float_value(mrb, mrb_div_float(mrb_as_float(mrb, x), mrb_as_float(mrb, y)));
#endif
  default:
    NUM_COERCE(mrb, x, y, MRB_OPSYM(div));
    mrb_int_noconv(mrb, y);
  }
}

/* 15.2.9.3.19(x) */
/*
 *  call-seq:
 *     num.quo(numeric)  ->  real
 *
 *  Returns most exact division.
 */

#ifndef MRB_NO_FLOAT
static mrb_value flo_rounding_int(mrb_state *mrb, mrb_float f);

/* `div` with a Float on either side is `(x / y).floor`, as in CRuby */
static mrb_value
flo_floor_div(mrb_state *mrb, mrb_float x, mrb_float y)
{
  if (y == 0.0) mrb_int_zerodiv(mrb);
  /* The quotient is a Float before it is floored, as CRuby's x / y is: on
     x87 an expression stays in extended precision, and 1.div(0.1) floored
     9.999... instead of 10.0. */
  volatile mrb_float q = x / y;
  mrb_float f = floor(q);
  mrb_check_num_exact(mrb, f);
  return flo_rounding_int(mrb, f);
}
#endif

/*
 * call-seq:
 *   int.div(other)  ->  int
 *
 * Performs division: resulting integer.
 */
static mrb_value
int_idiv(mrb_state *mrb, mrb_value x)
{
#ifndef MRB_NO_FLOAT
  if (mrb_float_p(mrb_get_arg1(mrb))) {
    return flo_floor_div(mrb, mrb_as_float(mrb, x), mrb_float(mrb_get_arg1(mrb)));
  }
#endif
  INT_RATIONAL_OP(mrb, x, mrb_get_arg1(mrb), MRB_SYM(div));
  NUM_COERCE(mrb, x, mrb_get_arg1(mrb), MRB_SYM(div));
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x) || mrb_bigint_p(mrb_get_arg1(mrb))) {
    return mrb_bint_div(mrb, x, mrb_get_arg1(mrb));
  }
#endif
  mrb_int y = mrb_as_int(mrb,  mrb_get_arg1(mrb));
  return mrb_div_int_value(mrb, mrb_integer(x), y);
}

#ifndef MRB_NO_FLOAT
/* Double a remainder below d, returning the next bit of the quotient without
   overflowing mrb_uint. */
static int
int_fdiv_bit(mrb_uint *r, mrb_uint d)
{
  if (*r >= d - *r) {
    *r -= d - *r;
    return 1;
  }
  *r <<= 1;
  return 0;
}

/* Correctly rounded a / b for two inline Integers. Converting each operand to
   Float first can round them in opposite directions before the division. */
static mrb_float
int_fdiv_ii(mrb_int a, mrb_int b)
{
  if (a == 0 || b == 0) {
    return mrb_div_float((mrb_float)a, (mrb_float)b);
  }

  mrb_bool neg = (a < 0) != (b < 0);
  mrb_uint x = a < 0 ? (mrb_uint)0 - (mrb_uint)a : (mrb_uint)a;
  mrb_uint y = b < 0 ? (mrb_uint)0 - (mrb_uint)b : (mrb_uint)b;
  mrb_uint d, r;
  int e;

  if ((uint64_t)(x | y) >> MRB_FLT_MANT_DIG == 0) {
    /* both are exact as a Float, so the division rounds only once */
    return mrb_div_float((mrb_float)a, (mrb_float)b);
  }

  if (x >= y) {
    int xb = 0, yb = 0;
    for (mrb_uint u = x; u; u >>= 1) xb++;
    for (mrb_uint u = y; u; u >>= 1) yb++;
    e = xb - yb;
    if (y > (mrb_uint)~(mrb_uint)0 >> e || (d = y << e) > x) {
      e--;
      d = y << e;
    }
    r = x - d;
  }
  else {
    d = y;
    r = x;
    e = 0;
    do {
      e--;
    } while (!int_fdiv_bit(&r, d));
  }

  uint64_t m = 1;
  for (int i = 1; i < MRB_FLT_MANT_DIG; i++) {
    m = (m << 1) | (uint64_t)int_fdiv_bit(&r, d);
  }
  int guard = int_fdiv_bit(&r, d);
  if (guard && (r != 0 || (m & 1))) {
    m++;
    if (m == (UINT64_C(1) << MRB_FLT_MANT_DIG)) {
      m >>= 1;
      e++;
    }
  }
#ifdef MRB_USE_FLOAT32
  mrb_float q = ldexpf((float)m, e - (MRB_FLT_MANT_DIG - 1));
#else
  mrb_float q = ldexp((double)m, e - (MRB_FLT_MANT_DIG - 1));
#endif
  return neg ? -q : q;
}

#ifdef MRB_USE_BIGINT
/* The number of bits in the magnitude of the Integer x. */
static mrb_int
int_bit_length(mrb_value x)
{
  if (mrb_bigint_p(x)) {
    return (mrb_int)mrb_bint_abs_bit_length(x);
  }
  mrb_int n = mrb_integer(x);
  mrb_uint u = n < 0 ? (mrb_uint)0 - (mrb_uint)n : (mrb_uint)n;
  mrb_int bits = 0;
  while (u > 0) {
    bits++;
    u >>= 1;
  }
  return bits;
}

static mrb_bool int_zero_p(mrb_state *mrb, mrb_value x);

/* The positive Integer z as the nearest Float, ties to even. */
static mrb_float
int_round_to_float(mrb_state *mrb, mrb_value z)
{
  return mrb_bigint_p(z) ? mrb_bint_as_float(mrb, z) : (mrb_float)mrb_integer(z);
}

/* The bits CRuby's big_fdiv cuts the divisor to: those of a Float's
   mantissa, rounded past a whole number of 32-bit digits. */
#define FDIV_DIGIT_BITS 32
#define FDIV_DIVISOR_BITS   ((MRB_FLT_MANT_DIG + FDIV_DIGIT_BITS) / FDIV_DIGIT_BITS * FDIV_DIGIT_BITS)

/* x / (y * 2**ey), negated if neg, for an Integer x and a positive Integer y
   of FDIV_DIVISOR_BITS bits, as CRuby's big_fdiv: x is cut to about twice
   as many bits and the quotient of the Integers rounded to a Float, so
   neither operand has to fit a Float. */
static mrb_float
int_fdiv_scaled(mrb_state *mrb, mrb_value x, mrb_value y, mrb_int ey, mrb_bool neg)
{
  x = mrb_as_bint(mrb, x);
  if (mrb_bint_sign(mrb, x) < 0) {
    x = mrb_bint_neg(mrb, x);
    neg = !neg;
  }

  mrb_int ex = int_bit_length(x) - 2 * FDIV_DIVISOR_BITS;
  if (ex > FDIV_DIGIT_BITS) ex -= FDIV_DIGIT_BITS;
  else if (ex > 0) ex = 0;
  mrb_value xs = mrb_bint_rshift(mrb, x, ex);

  /* The quotient is truncated, so a remainder, or bits cut from x, would be
     lost when it is rounded: keep them as one more bit below the quotient,
     set when anything was cut, so that what looks like a tie rounds up. */
  mrb_value z = mrb_bint_div(mrb, xs, y);
  mrb_value r = mrb_bint_sub(mrb, xs, mrb_bint_mul(mrb, mrb_as_bint(mrb, z), y));
  mrb_bool cut = !int_zero_p(mrb, r) ||
    (ex > 0 && mrb_bint_cmp(mrb, mrb_as_bint(mrb, mrb_bint_lshift(mrb, xs, ex)), x) != 0);
  mrb_int e = ex - ey;
  if (cut) {
    z = mrb_bint_add(mrb, mrb_as_bint(mrb, mrb_bint_lshift(mrb, z, 1)),
                     mrb_fixnum_value(1));
    e--;
  }

  mrb_float q = int_round_to_float(mrb, z);
#if MRB_INT_MAX > INT_MAX
  if (e > INT_MAX) q = HUGE_VAL;
  else if (e < INT_MIN) q = 0;
  else
#endif
  q = ldexp(q, (int)e);
  return neg ? -q : q;
}

/* x.fdiv(y) for an Integer y, as CRuby's big_fdiv_int. */
static mrb_float
int_fdiv_int(mrb_state *mrb, mrb_value x, mrb_value y)
{
  mrb_bool neg = FALSE;

  y = mrb_as_bint(mrb, y);
  if (mrb_bint_sign(mrb, y) < 0) {
    y = mrb_bint_neg(mrb, y);
    neg = TRUE;
  }
  mrb_int ey = int_bit_length(y) - FDIV_DIVISOR_BITS;
  y = mrb_bint_rshift(mrb, y, ey);
  return int_fdiv_scaled(mrb, x, y, ey, neg);
}

/* x.fdiv(y) for a finite, non-zero Float y, as CRuby's big_fdiv_float. */
static mrb_float
int_fdiv_float(mrb_state *mrb, mrb_value x, mrb_float y)
{
  int e;
  mrb_float m = ldexp(frexp(fabs(y), &e), MRB_FLT_MANT_DIG);

  return int_fdiv_scaled(mrb, x, mrb_bint_new_float(mrb, m),
                         (mrb_int)e - MRB_FLT_MANT_DIG, y < 0);
}
#endif

static mrb_value
int_fdiv(mrb_state *mrb, mrb_value x)
{
  mrb_value other = mrb_get_arg1(mrb);
  NUM_COERCE(mrb, x, other, MRB_SYM(fdiv));
  if (mrb_integer_p(x) && mrb_integer_p(other)) {
    return mrb_float_value(mrb, int_fdiv_ii(mrb_integer(x), mrb_integer(other)));
  }
  mrb_float y = mrb_as_float(mrb, other);

#ifdef MRB_USE_BIGINT
  /* A Bignum too big for a Float converts to Infinity, so CRuby divides as
     Integers instead when y is a Bignum, or x is one too big. */
  if (mrb_bigint_p(other)) {
    return mrb_float_value(mrb, int_fdiv_int(mrb, x, other));
  }
  if (mrb_bigint_p(x)) {
    mrb_float fx = mrb_bint_as_float(mrb, x);

    if (isinf(fx)) {
      if (y == 0) {
        mrb_int_zerodiv(mrb);
      }
      if (mrb_integer_p(other)) {
        return mrb_float_value(mrb, int_fdiv_int(mrb, x, other));
      }
      if (isinf(y)) {
        /* x is finite, however big */
        return mrb_float_value(mrb, (fx < 0) != (y < 0) ? -0.0 : 0.0);
      }
      if (!isnan(y)) {
        return mrb_float_value(mrb, int_fdiv_float(mrb, x, y));
      }
    }
    return mrb_float_value(mrb, mrb_div_float(fx, y));
  }
#endif
  return mrb_float_value(mrb, mrb_div_float((mrb_float)mrb_integer(x), y));
}
#endif

static mrb_value
int_quo(mrb_state *mrb, mrb_value x)
{
  NUM_COERCE(mrb, x, mrb_get_arg1(mrb), MRB_SYM(quo));
#ifndef MRB_USE_RATIONAL

#ifdef MRB_NO_FLOAT
  return int_idiv(mrb, x);
#else
  mrb_value y = mrb_get_arg1(mrb);
  if (mrb_integer_p(y) && mrb_integer(y) == 0) {
    mrb_int_zerodiv(mrb);
  }
  return int_fdiv(mrb, x);
#endif

#else
  mrb_value y = mrb_get_arg1(mrb);
  if (mrb_integer_p(x) && mrb_integer_p(y) && mrb_class_defined_id(mrb, MRB_SYM(Rational))) {
    return mrb_rational_new(mrb, mrb_integer(x), mrb_integer(y));
  }
  switch (mrb_type(y)) {
#ifdef MRB_USE_BIGINT
  case MRB_TT_INTEGER:
  case MRB_TT_BIGINT:
    if (!mrb_class_defined_id(mrb, MRB_SYM(Rational))) break;
    /* fall through */
#endif
  case MRB_TT_RATIONAL:
    return mrb_rational_div(mrb, mrb_as_rational(mrb, x), y);
  default:
    break;
  }
#ifndef MRB_NO_FLOAT
  return mrb_float_value(mrb, mrb_div_float(mrb_as_float(mrb, x), mrb_as_float(mrb, y)));
#else
  mrb_int_noconv(mrb, y);
#endif
#endif
}

static mrb_value
coerce_step_counter(mrb_state *mrb, mrb_value self)
{
  mrb->c->ci->mid = 0;
#ifndef MRB_NO_FLOAT
  mrb_value step = mrb_get_arg1(mrb);
  if (mrb_float_p(step)) {
    return mrb_ensure_float_type(mrb, self);
  }
#endif
  return self;
}

#ifndef MRB_NO_FLOAT
/********************************************************************
 *
 * Document-class: Float
 *
 *  `Float` objects represent inexact real numbers using
 *  the native architecture's double-precision floating-point
 *  representation.
 */

static mrb_value
flo_pow(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  NUM_COERCE(mrb, x, y, MRB_OPSYM(pow));
  mrb_float d = pow(mrb_as_float(mrb, x), mrb_as_float(mrb, y));
  return mrb_float_value(mrb, d);
}

static mrb_value
flo_idiv(mrb_state *mrb, mrb_value xv)
{
  NUM_COERCE(mrb, xv, mrb_get_arg1(mrb), MRB_SYM(div));
  return flo_floor_div(mrb, mrb_float(xv), mrb_as_float(mrb, mrb_get_arg1(mrb)));
}

mrb_float
mrb_div_float(mrb_float x, mrb_float y)
{
  if (y != 0.0) {
    return x / y;
  }
  else if (x == 0.0) {
    return NAN;
  }
  else {
    return x * (signbit(y) ? -1.0 : 1.0) * INFINITY;
  }
}

/* 15.2.9.3.6 */
/*
 * call-seq:
 *   float / num  ->  float
 *
 * Returns a new Float which is the result of dividing float by num.
 */
static mrb_value
flo_div(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  mrb_float a = mrb_float(x);

  switch(mrb_type(y)) {
#ifdef MRB_USE_COMPLEX
  case MRB_TT_COMPLEX:
    return mrb_complex_div(mrb, mrb_complex_new(mrb, a, 0), y);
#endif
  case MRB_TT_FLOAT:
    a = mrb_div_float(a, mrb_float(y));
    return mrb_float_value(mrb, a);
  default:
    NUM_COERCE(mrb, x, y, MRB_OPSYM(div));
    a = mrb_div_float(a, mrb_as_float(mrb, y));
    return mrb_float_value(mrb, a);
  }
  return mrb_float_value(mrb, a);
}

static mrb_value
num_fdiv(mrb_state *mrb, mrb_value x)
{
  return flo_div(mrb, mrb_ensure_float_type(mrb, x));
}

/**
 * Converts an mrb_value float to a new mrb_value string.
 * It handles formatting to ensure the string representation includes a
 * decimal point and fractional part (e.g., ".0" is appended if not present).
 *
 * @param mrb The mruby state.
 * @param flo The float mrb_value to convert.
 * @param fmt This argument is noted as no longer used and can be NULL.
 *            The function uses a default format.
 * @return A new mrb_value string representing the float.
 */
/* the argument `fmt` is no longer used; you can pass `NULL` */
mrb_value
mrb_float_to_str(mrb_state *mrb, mrb_value flo, const char *fmt)
{
  char buf[25];
  int len;

  (void)fmt;
  len = mrb_format_float(mrb_float(flo), buf, sizeof(buf), (char)('g' | 0x80), -2, '\0');
  return mrb_str_new(mrb, buf, len);
}

/* 15.2.9.3.16(x) */
/*
 *  call-seq:
 *     flt.to_s  ->  string
 *     flt.inspect  ->  string
 *
 *  Returns a string containing a representation of self. As well as a
 *  fixed or exponential form of the number, the call may return
 *  "`NaN`", "`Infinity`", and
 *  "`-Infinity`".
 *
 *     3.0.to_s   #=> 3.0
 *     3.25.to_s  #=> 3.25
 */

mrb_value
mrb_flo_to_s(mrb_state *mrb, mrb_value flt)
{
  mrb_float f = mrb_float(flt);
  mrb_value str;

  if (!isfinite(f)) {
    if (isinf(f)) {
      str = f < 0 ? mrb_str_new_lit(mrb, "-Infinity")
                  : mrb_str_new_lit(mrb, "Infinity");
    }
    else {
      str = mrb_str_new_lit(mrb, "NaN");
    }
  }
  else {
    str = mrb_float_to_str(mrb, flt, NULL);
  }

  RSTR_CODERANGE_SET(mrb_str_ptr(str), MRB_STR_CODERANGE_7BIT);
  return str;
}

/* 15.2.9.3.3 */
/*
 * call-seq:
 *   float + other  ->  float
 *
 * Returns a new float which is the sum of `float`
 * and `other`.
 */
static mrb_value
flo_add(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  mrb_float a = mrb_float(x);

  switch (mrb_type(y)) {
  case MRB_TT_FLOAT:
    return mrb_float_value(mrb, a + mrb_float(y));
#if defined(MRB_USE_COMPLEX)
  case MRB_TT_COMPLEX:
    return mrb_complex_add(mrb, y, x);
#endif
  default:
    NUM_COERCE(mrb, x, y, MRB_OPSYM(add));
    return mrb_float_value(mrb, a + mrb_as_float(mrb, y));
  }
}

/* 15.2.9.3.4 */
/*
 * call-seq:
 *   float - other  ->  float
 *
 * Returns a new float which is the difference of `float`
 * and `other`.
 */

static mrb_value
flo_sub(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  mrb_float a = mrb_float(x);

  switch (mrb_type(y)) {
  case MRB_TT_FLOAT:
    return mrb_float_value(mrb, a - mrb_float(y));
#if defined(MRB_USE_COMPLEX)
  case MRB_TT_COMPLEX:
    return mrb_complex_sub(mrb, mrb_complex_new(mrb, a, 0), y);
#endif
  default:
    NUM_COERCE(mrb, x, y, MRB_OPSYM(sub));
    return mrb_float_value(mrb, a - mrb_as_float(mrb, y));
  }
}

/* 15.2.9.3.5 */
/*
 * call-seq:
 *   float * other  ->  float
 *
 * Returns a new float which is the product of `float`
 * and `other`.
 */

static mrb_value
flo_mul(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  mrb_float a = mrb_float(x);

  switch (mrb_type(y)) {
  case MRB_TT_FLOAT:
    return mrb_float_value(mrb, a * mrb_float(y));
#if defined(MRB_USE_COMPLEX)
  case MRB_TT_COMPLEX:
    return mrb_complex_mul(mrb, y, x);
#endif
  default:
    NUM_COERCE(mrb, x, y, MRB_OPSYM(mul));
    return mrb_float_value(mrb, a * mrb_as_float(mrb, y));
  }
}

static void
flodivmod(mrb_state *mrb, double x, double y, mrb_float *divp, mrb_float *modp)
{
  double div, mod;

  if (isnan(y)) {
    /* y is NaN so all results are NaN */
    div = mod = y;
    goto exit;
  }
  if (y == 0.0) {
    mrb_int_zerodiv(mrb);
  }
  if (isinf(y) && !isinf(x)) {
    mod = x;
  }
  else {
    mod = fmod(x, y);
  }
  if (isinf(x) && !isinf(y)) {
    div = x;
  }
  else {
    div = (x - mod) / y;
    if (modp && divp) div = round(div);
  }
  if (div == 0) div = 0.0;
  if (mod == 0) mod = 0.0;
  if (y*mod < 0) {
    mod += y;
    div -= 1.0;
  }
 exit:
  if (modp) *modp = mod;
  if (divp) *divp = div;
}

/* 15.2.9.3.5 */
/*
 *  call-seq:
 *     flt % other        ->  float
 *     flt.modulo(other)  ->  float
 *
 *  Return the modulo after division of `flt` by `other`.
 *
 *     6543.21.modulo(137)      #=> 104.21
 *     6543.21.modulo(137.24)   #=> 92.9299999999996
 */

static mrb_value
flo_mod(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  mrb_float mod;

  NUM_COERCE(mrb, x, y, MRB_OPSYM(mod));
  flodivmod(mrb, mrb_float(x), mrb_as_float(mrb, y), NULL, &mod);
  return mrb_float_value(mrb, mod);
}
#endif

/* 15.2.8.3.16 */
/*
 *  call-seq:
 *     num.eql?(numeric)  ->  true or false
 *
 *  Returns `true` if `num` and `numeric` are the
 *  same type and have equal values.
 *
 *     1 == 1.0          #=> true
 *     1.eql?(1.0)       #=> false
 *     (1.0).eql?(1.0)   #=> true
 */
static mrb_value
num_eql(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);

#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    /* `eql?` compares class as well as value, and `mrb_bint_cmp()` compares a
       Float argument numerically, so reject non-Integer arguments up front. */
    if (!mrb_bigint_p(y) && !mrb_integer_p(y)) return mrb_false_value();
    return mrb_bool_value(mrb_bint_cmp(mrb, x, y) == 0);
  }
#endif
#ifndef MRB_NO_FLOAT
  if (mrb_float_p(x)) {
    if (!mrb_float_p(y)) return mrb_false_value();
    return mrb_bool_value(mrb_float(x) == mrb_float(y));
  }
#endif
  if (mrb_integer_p(x)) {
    if (!mrb_integer_p(y)) return mrb_false_value();
    return mrb_bool_value(mrb_integer(x) == mrb_integer(y));
  }
  /* Numeric subclasses such as Rational and Complex land here. Their `==`
     converts the argument, so `Rational(2,1) == 2` is true; `eql?` must not,
     because `#hash` does not treat them as the same key either. */
  if (mrb_type(x) != mrb_type(y)) return mrb_false_value();
  return mrb_bool_value(mrb_equal(mrb, x, y));
}

#ifndef MRB_NO_FLOAT
/* 15.2.9.3.7 */
/*
 *  call-seq:
 *     flt == obj  ->  true or false
 *
 *  Returns `true` only if *obj* has the same value
 *  as *flt*. Contrast this with `Float#eql?`, which
 *  requires *obj* to be a `Float`.
 *
 *     1.0 == 1   #=> true
 *
 */

static mrb_value
flo_eq(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);

  switch (mrb_type(y)) {
  case MRB_TT_INTEGER:
    return mrb_bool_value(mrb_int_float_cmp(mrb_integer(y), mrb_float(x)) == 0);
  case MRB_TT_FLOAT:
    return mrb_bool_value(mrb_float(x) == mrb_float(y));
#ifdef MRB_USE_BIGINT
  case MRB_TT_BIGINT:
    /* `mrb_bint_cmp()` takes the big integer first and compares a Float
       argument exactly; `int_equal()` makes the same call for the mirror
       image of this comparison. */
    return mrb_bool_value(mrb_bint_cmp(mrb, y, x) == 0);
#endif
#ifdef MRB_USE_RATIONAL
  case MRB_TT_RATIONAL:
    return mrb_bool_value(mrb_float(x) == mrb_as_float(mrb, y));
#endif
#ifdef MRB_USE_COMPLEX
  case MRB_TT_COMPLEX:
    return mrb_bool_value(mrb_equal(mrb, y, x));
#endif
  default:
#ifdef MRB_USE_COERCE
    return num_eq_other(mrb, x, y);
#else
    return mrb_false_value();
#endif
  }
}

/* 15.2.9.3.13 */
/*
 * Document-method: Float#to_f
 *
 * call-seq:
 *   flt.to_f  ->  self
 *
 * As `flt` is already a float, returns `self`.
 */

/* 15.2.9.3.11 */
/*
 *  call-seq:
 *     flt.infinite?  ->  nil, -1, +1
 *
 *  Returns `nil`, -1, or +1 depending on whether *flt*
 *  is finite, -infinity, or +infinity.
 *
 *     (0.0).infinite?        #=> nil
 *     (-1.0/0.0).infinite?   #=> -1
 *     (+1.0/0.0).infinite?   #=> 1
 */

static mrb_value
flo_infinite_p(mrb_state *mrb, mrb_value num)
{
  mrb_float value = mrb_float(num);

  if (isinf(value)) {
    return mrb_fixnum_value(value < 0 ? -1 : 1);
  }
  return mrb_nil_value();
}

/* whether Numeric#step can use the Float value of `val` */
static mrb_bool
step_float_p(mrb_state *mrb, mrb_value val)
{
  if (mrb_float_p(val) || mrb_integer_p(val)) return TRUE;
  return mrb_obj_is_kind_of(mrb, val, mrb_class_get_id(mrb, MRB_SYM(Numeric))) &&
         mrb_respond_to(mrb, val, MRB_SYM(to_f));
}

/*
 * Internal helper of Numeric#step: how many times `step` goes into the way
 * from `flt` to `limit`, with the margin ruby_float_step_size() of CRuby
 * allows for rounding errors. Infinity without a limit; `nil` when the values
 * can't be taken from a count, because a number is not finite, has no Float
 * value or is so big that the calculation overflows.
 */
static mrb_value
flo_step_count(mrb_state *mrb, mrb_value flt)
{
  mrb_float beg = mrb_float(flt);
  mrb_float fin, unit, sum, err;
  mrb_value limit, step;

  mrb_get_args(mrb, "oo", &limit, &step);
  if (!step_float_p(mrb, step)) return mrb_nil_value();
  unit = mrb_as_float(mrb, step);
  if (!isfinite(beg) || !isfinite(unit) || unit == 0) return mrb_nil_value();
  if (mrb_nil_p(limit) || (mrb_float_p(limit) && isinf(mrb_float(limit)))) {
    fin = unit > 0 ? MRB_FLT_MAX : -MRB_FLT_MAX;
    return isfinite(fin - beg) ? mrb_float_value(mrb, INFINITY) : mrb_nil_value();
  }
  if (!step_float_p(mrb, limit)) return mrb_nil_value();
  fin = mrb_as_float(mrb, limit);
  sum = fabs(beg) + fabs(fin) + fabs(fin - beg);
  if (!isfinite(sum)) return mrb_nil_value();
  err = sum / fabs(unit) * MRB_FLOAT_EPSILON;
  if (0.5 < err) err = 0.5;
  return mrb_float_value(mrb, (fin - beg) / unit + err);
}

/* 15.2.9.3.9 */
/*
 *  call-seq:
 *     flt.finite?  ->  true or false
 *
 *  Returns `true` if *flt* is a valid IEEE floating
 *  point number (it is not infinite, and `nan?` is
 *  `false`).
 *
 */

static mrb_value
flo_finite_p(mrb_state *mrb, mrb_value num)
{
  return mrb_bool_value(isfinite(mrb_float(num)));
}

/*
 *  Document-class: FloatDomainError
 *
 *  Raised when attempting to convert special float values
 *  (in particular infinite or NaN)
 *  to numerical classes which don't support them.
 *
 *     Float::INFINITY.to_i
 *
 *  <em>raises the exception:</em>
 *
 *     FloatDomainError: Infinity
 */
/* ------------------------------------------------------------------------*/
/**
 * Checks if a mrb_float value is Infinity or NaN. If it is, this function
 * raises a FloatDomainError. This is used to prevent conversions of these
 * special float values to exact number types like Integer.
 *
 * @param mrb The mruby state.
 * @param num The float value to check.
 * It does not return a value (void function) but will raise an exception
 * if the number is not exact.
 */
void
mrb_check_num_exact(mrb_state *mrb, mrb_float num)
{
  if (isinf(num)) {
    mrb_raise(mrb, E_FLOATDOMAIN_ERROR, num < 0 ? "-Infinity" : "Infinity");
  }
  if (isnan(num)) {
    mrb_raise(mrb, E_FLOATDOMAIN_ERROR, "NaN");
  }
}

static mrb_value
flo_rounding_int(mrb_state *mrb, mrb_float f)
{
  if (!FIXABLE_FLOAT(f)) {
#ifdef MRB_USE_BIGINT
    return mrb_bint_new_float(mrb, f);
#else
    mrb_int_overflow(mrb, "rounding");
#endif
  }
  return mrb_int_value(mrb, (mrb_int)f);
}

static mrb_value flo_to_i(mrb_state *mrb, mrb_value num);
static mrb_value int_ceil_by(mrb_state *mrb, mrb_value x, mrb_int nd);
static mrb_value int_floor_by(mrb_state *mrb, mrb_value x, mrb_int nd);
static mrb_value int_round_by(mrb_state *mrb, mrb_value x, mrb_int nd, enum mrb_round_half half);

static inline mrb_bool
no_args_p(mrb_state *mrb)
{
  mrb_callinfo *ci = mrb->c->ci;
  return ci->n == 0 && !ci->kw;
}

/* whether f has no digits after the first ndigits decimal places, so that
   scaling it by 10**ndigits and back could only change it; the second test is
   float_round_overflow() of CRuby */
static mrb_bool
flo_no_digits_p(mrb_float f, mrb_int ndigits)
{
  int e;

  if (f == floor(f)) return TRUE;
  frexp(f, &e);
  return ndigits >= MRB_FLT_DIG + 2 - (e > 0 ? e / 4 : e / 3 - 1);
}

static mrb_value
flo_rounding(mrb_state *mrb, mrb_value num, double (*func)(double),
             mrb_value (*int_func)(mrb_state*, mrb_value, mrb_int), mrb_bool is_floor)
{
  mrb_float f = mrb_float(num);

  if (!no_args_p(mrb)) {
    mrb_int ndigits = 0;
    mrb_get_args(mrb, "|i", &ndigits);
    if (f == 0.0) {
      return ndigits > 0 ? mrb_float_value(mrb, f) : mrb_fixnum_value(0);
    }
    if (ndigits > 0) {
      if (!isfinite(f) || flo_no_digits_p(f, ndigits)) return num;
      /* scale in double: a float32 product can round up to the next
         integer, and floor would then exceed the receiver */
      double d = pow(10, (double)ndigits);
      if (isinf(d)) return num;
      /* volatile drops the excess precision of x87 */
      volatile double x = (double)f * d;
      volatile double t = func(x);
      if (is_floor) {
        /* f * d may fall just short of an integer: 4.35 * 100 is
           434.99999999999994, and CRuby takes 4.35.floor(2) for 4.35 */
        volatile double t1 = t + 1;
        volatile mrb_float next = (mrb_float)(t1 / d);
        if (next <= f) t = t1;
      }
      volatile mrb_float v = (mrb_float)(t / d);
      /* the last digits of a double cannot be scaled exactly */
      if (is_floor ? v > f : v < f) return num;
      return mrb_float_value(mrb, v);
    }
    if (ndigits < 0) {
      mrb_float t = func(f);
      mrb_check_num_exact(mrb, t);
#ifndef MRB_USE_BIGINT
      if (FIXABLE_FLOAT(t))
#endif
      {
        /* round the integer part, as CRuby does, so the result is exact */
        return int_func(mrb, flo_rounding_int(mrb, t), ndigits);
      }
#ifndef MRB_USE_BIGINT
      mrb_float d = pow(10, -(double)ndigits);
      /* 0 * d below is NaN when the power of ten is infinite */
      if (isinf(d) && (is_floor ? f > 0 : f < 0)) return mrb_fixnum_value(0);
      f = func(f / d) * d;
      mrb_check_num_exact(mrb, f);
      return flo_rounding_int(mrb, f);
#endif
    }
  }
  f = func(f);
  mrb_check_num_exact(mrb, f);
  return flo_rounding_int(mrb, f);
}

/* 15.2.9.3.10 */
/*
 *  call-seq:
 *     float.floor([ndigits])  ->  integer or float
 *
 *  Returns the largest number less than or equal to `float` with
 *  a precision of `ndigits` decimal digits (default: 0).
 *
 *  When the precision is negative, the returned value is an integer
 *  with at least `ndigits.abs` trailing zeros.
 *
 *  Returns a floating-point number when `ndigits` is positive,
 *  otherwise returns an integer.
 *
 *     1.2.floor      #=> 1
 *     2.0.floor      #=> 2
 *     (-1.2).floor   #=> -2
 *     (-2.0).floor   #=> -2
 *
 *     1.234567.floor(2)   #=> 1.23
 *     1.234567.floor(3)   #=> 1.234
 *     1.234567.floor(4)   #=> 1.2345
 *     1.234567.floor(5)   #=> 1.23456
 *
 *     34567.89.floor(-5)  #=> 0
 *     34567.89.floor(-4)  #=> 30000
 *     34567.89.floor(-3)  #=> 34000
 *     34567.89.floor(-2)  #=> 34500
 *     34567.89.floor(-1)  #=> 34560
 *     34567.89.floor(0)   #=> 34567
 *     34567.89.floor(1)   #=> 34567.8
 *     34567.89.floor(2)   #=> 34567.89
 *     34567.89.floor(3)   #=> 34567.89
 *
 *  Note that the limited precision of floating-point arithmetic
 *  might lead to surprising results:
 *
 *     (0.3 / 0.1).floor  #=> 2 (!)
 */
static mrb_value
flo_floor(mrb_state *mrb, mrb_value num)
{
  return flo_rounding(mrb, num, floor, int_floor_by, TRUE);
}

/* 15.2.9.3.8 */
/*
 *  call-seq:
 *     float.ceil([ndigits])  ->  integer or float
 *
 *  Returns the smallest number greater than or equal to `float` with
 *  a precision of `ndigits` decimal digits (default: 0).
 *
 *  When the precision is negative, the returned value is an integer
 *  with at least `ndigits.abs` trailing zeros.
 *
 *  Returns a floating-point number when `ndigits` is positive,
 *  otherwise returns an integer.
 *
 *     1.2.ceil      #=> 2
 *     2.0.ceil      #=> 2
 *     (-1.2).ceil   #=> -1
 *     (-2.0).ceil   #=> -2
 *
 *     1.234567.ceil(2)   #=> 1.24
 *     1.234567.ceil(3)   #=> 1.235
 *     1.234567.ceil(4)   #=> 1.2346
 *     1.234567.ceil(5)   #=> 1.23457
 *
 *     34567.89.ceil(-5)  #=> 100000
 *     34567.89.ceil(-4)  #=> 40000
 *     34567.89.ceil(-3)  #=> 35000
 *     34567.89.ceil(-2)  #=> 34600
 *     34567.89.ceil(-1)  #=> 34570
 *     34567.89.ceil(0)   #=> 34568
 *     34567.89.ceil(1)   #=> 34567.9
 *     34567.89.ceil(2)   #=> 34567.89
 *     34567.89.ceil(3)   #=> 34567.89
 *
 *  Note that the limited precision of floating-point arithmetic
 *  might lead to surprising results:
 *
 *     (2.1 / 0.7).ceil  #=> 4 (!)
 */

static mrb_value
flo_ceil(mrb_state *mrb, mrb_value num)
{
  return flo_rounding(mrb, num, ceil, int_ceil_by, FALSE);
}

/* 15.2.9.3.12 */
/*
 *  call-seq:
 *     flt.round([ndigits], half: :up)  ->  integer or float
 *
 *  Rounds *flt* to a given precision in decimal digits (default 0 digits).
 *  Precision may be negative.  Returns a floating-point number when ndigits
 *  is more than zero.  A value halfway between two results goes away from
 *  zero, or as `half` says: `:up`, `:down` (toward zero) or `:even` (toward
 *  the even digit).
 *
 *     2.5.round               #=> 3
 *     2.5.round(half: :down)  #=> 2
 *     2.5.round(half: :even)  #=> 2
 *     3.5.round(half: :even)  #=> 4
 *
 *     1.4.round      #=> 1
 *     1.5.round      #=> 2
 *     1.6.round      #=> 2
 *     (-1.5).round   #=> -2
 *
 *     1.234567.round(2)  #=> 1.23
 *     1.234567.round(3)  #=> 1.235
 *     1.234567.round(4)  #=> 1.2346
 *     1.234567.round(5)  #=> 1.23457
 *
 *     34567.89.round(-5) #=> 0
 *     34567.89.round(-4) #=> 30000
 *     34567.89.round(-3) #=> 35000
 *     34567.89.round(-2) #=> 34600
 *     34567.89.round(-1) #=> 34570
 *     34567.89.round(0)  #=> 34568
 *     34567.89.round(1)  #=> 34567.9
 *     34567.89.round(2)  #=> 34567.89
 *     34567.89.round(3)  #=> 34567.89
 *
 */

/* The product and the quotient as a double. The x87 FPU keeps more digits in a
   register, which would tell a half that rounding makes from a real one. */
static double
flo_scale_up(double x, double s)
{
  volatile double d = x * s;
  return d;
}

static double
flo_scale_down(double x, double s)
{
  volatile double d = x / s;
  return d;
}

/* x * s rounded to an integer, as round_half_up(), round_half_down() and
   round_half_even() of CRuby: the product is rounded itself, so compare the
   half with x again. Not if the product is an integer, unlike CRuby: a half
   added to a large one can be lost, and the comparison would hold for nothing. */
static double
flo_round_half(double x, double s, enum mrb_round_half half)
{
  double a = fabs(x);
  double xs = flo_scale_up(a, s);
  double f;

  if (half == MRB_ROUND_HALF_DOWN) {
    f = round(xs);
    if (f > xs && flo_scale_down(f - 0.5, s) >= a) f -= 1;
  }
  else if (half == MRB_ROUND_HALF_EVEN) {
    double u, uf, vs = flo_scale_up(modf(a, &u), s);
    double d;

    u = flo_scale_up(u, s);
    f = floor(vs);
    uf = u + f;
    d = vs - f;
    if (d > 0.5) {
      f += 1;
    }
    else if (d > 0) {
      double mid = flo_scale_down(uf + 0.5, s);

      if (d == 0.5 || (xs != floor(xs) && mid <= a)) {
        /* take the even one only if x is on the half before scaling too */
        if (mid < a) f += 1;
        else if (mid == a) f += fmod(uf, 2.0);
      }
    }
    f += u;
  }
  else {
    f = round(xs);
    if (f < xs && flo_scale_down(f + 0.5, s) <= a) f += 1;
  }
  return copysign(f, x);
}

static mrb_value
flo_round(mrb_state *mrb, mrb_value num)
{
  double number = mrb_float(num);
  mrb_int ndigits = 0;
  enum mrb_round_half half = MRB_ROUND_HALF_UP;

  if (!no_args_p(mrb)) {
    half = round_args(mrb, &ndigits);
  }

  if (ndigits == 0) {
    mrb_check_num_exact(mrb, number);
    number = flo_round_half(number, 1.0, half);
  }
  else {
    double f;

    if (0 < ndigits && (isinf(number) || isnan(number))) {
      return num;
    }
    mrb_check_num_exact(mrb, number);

#ifndef MRB_USE_BIGINT
    if (ndigits < 0 && FIXABLE_FLOAT(number))
#else
    if (ndigits < 0)
#endif
    {
      /* round the truncated value, as CRuby does, so the result is exact */
      return int_round_by(mrb, flo_to_i(mrb, num), ndigits, half);
    }

    if (ndigits < -DBL_MAX_10_EXP-1) return mrb_fixnum_value(0);

    mrb_int i = ndigits >= 0 ? ndigits : -ndigits;
    if (ndigits > 0 && flo_no_digits_p(mrb_float(num), ndigits)) return num;
    f = pow(10, (double)i);

    if (isinf(f)) {
      if (ndigits < 0) number = 0;
    }
    else {
      /* number * f would be rounded itself: 0.0041 * 10**18 becomes a half,
         and from 2**52 up a double has no half */
      if (ndigits > 14 || ndigits < 0 || fabs(number) * f >= 4503599627370496.0) {
        /* the truncated value for negative ndigits, as above */
        if (ndigits < 0) number = trunc(number);
        number = mrb_float_round_digits((mrb_float)number, (int)ndigits, half);
      }
      else {
        number = flo_round_half(number, f, half) / f;
      }
    }

    if (ndigits > 0) {
      if (!isfinite(number)) return num;
      return mrb_float_value(mrb, number);
    }
  }
#ifdef MRB_USE_BIGINT
  return flo_rounding_int(mrb, number);
#else
  if (!FIXABLE_FLOAT(number))
    return mrb_float_value(mrb, number);
  return mrb_int_value(mrb, (mrb_int)number);
#endif
}

/* 15.2.9.3.14 */
static mrb_value
flo_to_i(mrb_state *mrb, mrb_value num)
{
  mrb_float f = mrb_float(num);

  mrb_check_num_exact(mrb, f);
  if (!FIXABLE_FLOAT(f)) {
#ifdef MRB_USE_BIGINT
    return mrb_bint_new_float(mrb, f);
#else
    mrb_int_overflow(mrb, "to_i");
#endif
  }
  return mrb_int_value(mrb, (mrb_int)f);
}

/* 15.2.9.3.15 */
/*
 *  call-seq:
 *     flt.to_i      ->  integer
 *     flt.truncate  ->  integer
 *
 *  Returns *flt* truncated to an `Integer`.
 */

static mrb_value
flo_truncate(mrb_state *mrb, mrb_value num)
{
  mrb_float f = mrb_float(num);
  if (no_args_p(mrb) && FIXABLE_FLOAT(f)) {
    return mrb_int_value(mrb, (mrb_int)f);
  }
  if (signbit(f)) return flo_ceil(mrb, num);
  return flo_floor(mrb, num);
}

static mrb_value
flo_nan_p(mrb_state *mrb, mrb_value num)
{
  return mrb_bool_value(isnan(mrb_float(num)));
}

static mrb_value
flo_abs(mrb_state *mrb, mrb_value num)
{
  mrb_float f = mrb_float(num);

  if (signbit(f)) return mrb_float_value(mrb, -f);
  return num;
}
#endif

/*
 * Document-class: Integer
 *
 *  `Integer` is hold whole numbers.
 *
 */

/* 15.2.9.3.24 */
/*
 *  Document-method: Integer#to_i
 *  Document-method: Integer#to_int
 *
 *  call-seq:
 *     int.to_i      ->  integer
 *     int.to_int    ->  integer
 *
 *  As *int* is already an `Integer`, all these
 *  methods simply return the receiver.
 */

/**
 * Multiplies two mrb_values, x and y, where x is expected to be an integer.
 * y can be an integer, BigInt, Rational, Complex, or Float. The function
 * handles type promotion and dispatches to appropriate handlers
 * (e.g., mrb_bint_mul for BigInts).
 *
 * @param mrb The mruby state.
 * @param x The first operand (integer).
 * @param y The second operand (can be various numeric types).
 * @return An mrb_value representing the product. The type of the result
 *         depends on the types of the inputs and the magnitude of the result
 *         (e.g., could be Integer, BigInt, Float, Rational, Complex).
 * Handles potential integer overflows by promoting to BigInt if MRB_USE_BIGINT
 * is defined, or raising RangeError otherwise.
 * If y is not a recognized numeric type, it raises E_TYPE_ERROR.
 */
mrb_value
mrb_int_mul(mrb_state *mrb, mrb_value x, mrb_value y)
{
  mrb_int a = mrb_integer(x);

  if (mrb_integer_p(y)) {
    mrb_int b, c;

    if (a == 0) return x;
    if (a == 1) return y;
    b = mrb_integer(y);
    if (b == 0) return y;
    if (b == 1) return x;
    if (mrb_int_mul_overflow(a, b, &c)) {
#ifdef MRB_USE_BIGINT
      return mrb_bint_mul_ii(mrb, a, b);
#else
      mrb_int_overflow(mrb, "multiplication");
#endif
    }
    return mrb_int_value(mrb, c);
  }
  switch (mrb_type(y)) {
#ifdef MRB_USE_BIGINT
  case MRB_TT_BIGINT:
    if (a == 0) return x;
    if (a == 1) return y;
    return mrb_bint_mul(mrb, y, x);
#endif
#ifdef MRB_USE_RATIONAL
  case MRB_TT_RATIONAL:
    if (a == 0) return x;
    if (a == 1) return y;
    return mrb_rational_mul(mrb, y, x);
#endif
#ifdef MRB_USE_COMPLEX
  case MRB_TT_COMPLEX:
    if (a == 0) return x;
    if (a == 1) return y;
    return mrb_complex_mul(mrb, y, x);
#endif
#ifndef MRB_NO_FLOAT
  case MRB_TT_FLOAT:
    return mrb_float_value(mrb, (mrb_float)a * mrb_as_float(mrb, y));
#endif
  default:
    NUM_COERCE(mrb, x, y, MRB_OPSYM(mul));
    mrb_int_noconv(mrb, y);
  }
}

/* 15.2.8.3.5 */
/*
 * call-seq:
 *   int * numeric  ->  numeric_result
 *
 * Performs multiplication: the class of the resulting object depends on
 * the class of `numeric` and on the magnitude of the
 * result.
 */

static mrb_value
int_mul(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);

#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    NUM_COERCE(mrb, x, y, MRB_OPSYM(mul));
    return mrb_bint_mul(mrb, x, y);
  }
#endif
  return mrb_int_mul(mrb, x, y);
}

static void
intdivmod(mrb_state *mrb, mrb_int x, mrb_int y, mrb_int *divp, mrb_int *modp)
{
  if (y == 0) {
    mrb_int_zerodiv(mrb);
  }
  else if (x == MRB_INT_MIN && y == -1) {
    mrb_int_overflow(mrb, "division");
  }
  else {
    mrb_int div = x / y;
    mrb_int mod = x - div * y;

    if ((x ^ y) < 0 && x != div * y) {
      mod += y;
      div -= 1;
    }
    if (divp) *divp = div;
    if (modp) *modp = mod;
  }
}

/* 15.2.8.3.7 */
/*
 *  call-seq:
 *    int % num        ->  num
 *
 *  Returns `int` modulo `other`.
 *  See `numeric.divmod` for more information.
 */

static mrb_value
int_mod(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  mrb_int a, b;

  INT_RATIONAL_OP(mrb, x, y, MRB_OPSYM(mod));
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
#ifndef MRB_NO_FLOAT
    if (mrb_float_p(y)) {
      mrb_float mod;

      flodivmod(mrb, mrb_bint_as_float(mrb, x), mrb_float(y), NULL, &mod);
      return mrb_float_value(mrb, mod);
    }
#endif
    NUM_COERCE(mrb, x, y, MRB_OPSYM(mod));
    return mrb_bint_mod(mrb, x, y);
  }
  if (mrb_bigint_p(y)) {
    return mrb_bint_mod(mrb, x, y);
  }
#endif
  a = mrb_integer(x);
  if (mrb_integer_p(y)) {
    b = mrb_integer(y);
    if (b == 0) mrb_int_zerodiv(mrb);
    if (a == MRB_INT_MIN && b == -1) return mrb_fixnum_value(0);
    mrb_int mod = a % b;
    if ((a < 0) != (b < 0) && mod != 0) {
      mod += b;
    }
    return mrb_int_value(mrb, mod);
  }
  NUM_COERCE(mrb, x, y, MRB_OPSYM(mod));
#ifdef MRB_NO_FLOAT
  mrb_raise(mrb, E_TYPE_ERROR, "non integer modulo");
#else
  mrb_float mod;

  flodivmod(mrb, (mrb_float)a, mrb_as_float(mrb, y), NULL, &mod);
  return mrb_float_value(mrb, mod);
#endif
}

#ifndef MRB_NO_FLOAT
static mrb_value flo_divmod(mrb_state *mrb, mrb_value x);
#endif

/*
 *  call-seq:
 *     int.divmod(numeric)  ->  array
 *
 *  See `Numeric#divmod`.
 */
static mrb_value
int_divmod(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);

  INT_RATIONAL_OP(mrb, x, y, MRB_SYM(divmod));
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
#ifndef MRB_NO_FLOAT
    if (mrb_float_p(y)) {
      mrb_float f = mrb_bint_as_float(mrb, x);
      return flo_divmod(mrb, mrb_float_value(mrb, f));
    }
#endif
    NUM_COERCE(mrb, x, y, MRB_SYM(divmod));
    return mrb_bint_divmod(mrb, x, y);
  }
  if (mrb_bigint_p(y)) {
    return mrb_bint_divmod(mrb, x, y);
  }
#endif
  if (mrb_integer_p(y)) {
    mrb_int div, mod;

#ifdef MRB_USE_BIGINT
    /* the quotient MRB_INT_MIN / -1 is promoted, as in `/` and `div` */
    if (mrb_integer(x) == MRB_INT_MIN && mrb_integer(y) == -1) {
      return mrb_assoc_new(mrb, mrb_bint_mul_ii(mrb, MRB_INT_MIN, -1), mrb_fixnum_value(0));
    }
#endif
    intdivmod(mrb, mrb_integer(x), mrb_integer(y), &div, &mod);
    return mrb_assoc_new(mrb, mrb_int_value(mrb, div), mrb_int_value(mrb, mod));
  }
  NUM_COERCE(mrb, x, y, MRB_SYM(divmod));
#ifdef MRB_NO_FLOAT
  mrb_raise(mrb, E_TYPE_ERROR, "non integer divmod");
#else
  return flo_divmod(mrb, mrb_ensure_float_type(mrb, x));
#endif
}

#ifndef MRB_NO_FLOAT
static mrb_value
flo_divmod(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  mrb_float div, mod;
  mrb_value a, b;

  NUM_COERCE(mrb, x, y, MRB_SYM(divmod));
  flodivmod(mrb, mrb_float(x), mrb_as_float(mrb, y), &div, &mod);
  mrb_check_num_exact(mrb, div);
  a = flo_rounding_int(mrb, div);
  b = mrb_float_value(mrb, mod);
  return mrb_assoc_new(mrb, a, b);
}
#endif

/* 15.2.8.3.2 */
/*
 * call-seq:
 *   int == other  ->  true or false
 *
 * Return `true` if `int` equals `other`
 * numerically.
 *
 *   1 == 2      #=> false
 *   1 == 1.0    #=> true
 */

static mrb_value
int_equal(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);

#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    if (mrb_integer_p(y) || mrb_bigint_p(y) || mrb_float_p(y)) {
      return mrb_bool_value(mrb_bint_cmp(mrb, x, y) == 0);
    }
  }
#endif
  switch (mrb_type(y)) {
  case MRB_TT_INTEGER:
    return mrb_bool_value(mrb_integer(x) == mrb_integer(y));
#ifndef MRB_NO_FLOAT
  case MRB_TT_FLOAT:
    return mrb_bool_value(mrb_int_float_cmp(mrb_integer(x), mrb_float(y)) == 0);
#endif
#ifdef MRB_USE_BIGINT
  case MRB_TT_BIGINT:
    return mrb_bool_value(mrb_bint_cmp(mrb, y, x) == 0);
#endif
#ifdef MRB_USE_RATIONAL
  case MRB_TT_RATIONAL:
    return mrb_bool_value(mrb_equal(mrb, y, x));
#endif
#ifdef MRB_USE_COMPLEX
  case MRB_TT_COMPLEX:
    return mrb_bool_value(mrb_equal(mrb, y, x));
#endif
  default:
#ifdef MRB_USE_COERCE
    return num_eq_other(mrb, x, y);
#else
    return mrb_false_value();
#endif
  }
}

/* 15.2.8.3.8 */
/*
 * call-seq:
 *   ~int  ->  integer
 *
 * One's complement: returns a number where each bit is flipped.
 *   ex.0---00001 (1)-> 1---11110 (-2)
 *   ex.0---00010 (2)-> 1---11101 (-3)
 *   ex.0---00100 (4)-> 1---11011 (-5)
 */

static mrb_value
int_rev(mrb_state *mrb, mrb_value num)
{
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(num)) {
    return mrb_bint_rev(mrb, num);
  }
#endif
  mrb_int val = mrb_integer(num);
  return mrb_int_value(mrb, ~val);
}

#ifdef MRB_USE_BIGINT
#define bit_integer_p(v) (mrb_integer_p(v) || mrb_bigint_p(v))
#else
#define bit_integer_p(v) mrb_integer_p(v)
#endif

#define bit_op(x,y,op1,op2) do {\
  if (!bit_integer_p(y)) mrb_int_noconv(mrb, y);\
  return mrb_int_value(mrb, (mrb_integer(x) op2 mrb_integer(y)));\
} while(0)

/* 15.2.8.3.9 */
/*
 * call-seq:
 *   int & integer  ->  integer_result
 *
 * Bitwise AND.
 */

static mrb_value
int_and(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);

  if (!bit_integer_p(y)) mrb_int_noconv(mrb, y);
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    return mrb_bint_and(mrb, x, y);
  }
  if (mrb_bigint_p(y)) {
    return mrb_bint_and(mrb, y, x);
  }
#endif
  bit_op(x, y, and, &);
}

/* 15.2.8.3.10 */
/*
 * call-seq:
 *   int | integer  ->  integer_result
 *
 * Bitwise OR.
 */

static mrb_value
int_or(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);

  if (!bit_integer_p(y)) mrb_int_noconv(mrb, y);
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    return mrb_bint_or(mrb, x, y);
  }
  if (mrb_bigint_p(y)) {
    return mrb_bint_or(mrb, y, x);
  }
#endif
  bit_op(x, y, or, |);
}

/* 15.2.8.3.11 */
/*
 * call-seq:
 *   int ^ integer  ->  integer_result
 *
 * Bitwise EXCLUSIVE OR.
 */

static mrb_value
int_xor(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);

  if (!bit_integer_p(y)) mrb_int_noconv(mrb, y);
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    return mrb_bint_xor(mrb, x, y);
  }
  if (mrb_bigint_p(y)) {
    return mrb_bint_xor(mrb, y, x);
  }
#endif
  bit_op(x, y, xor, ^);
}

#define NUMERIC_SHIFT_WIDTH_MAX (MRB_INT_BIT-1)

/**
 * Performs a bitwise shift operation (left or right) on an mrb_int value
 * (val) by width positions.
 *
 * @param mrb The mruby state (though not directly used in the function
 *            logic, it's often part of MRB_API signatures).
 * @param val The integer value to be shifted.
 * @param width The number of positions to shift. Positive for left shift,
 *              negative for right shift.
 * @param num A pointer to an mrb_int where the result of the shift will be
 *            stored.
 * @return An mrb_bool indicating whether the shift was successful.
 *         - TRUE if the shift was performed without overflow.
 *         - FALSE if the shift would result in an overflow (e.g., shifting
 *           a large positive number too far left, or a negative number
 *           too far left).
 * Special handling for right shifts of negative numbers (arithmetic shift)
 * and large shift widths.
 */
mrb_bool
mrb_num_shift(mrb_state *mrb, mrb_int val, mrb_int width, mrb_int *num)
{
  if (width < 0) {              /* rshift */
    if (width == MRB_INT_MIN || -width >= NUMERIC_SHIFT_WIDTH_MAX) {
      if (val < 0) {
        *num = -1;
      }
      else {
        *num = 0;
      }
    }
    else {
      *num = val >> -width;
    }
  }
  else if (val > 0) {
    if ((width > NUMERIC_SHIFT_WIDTH_MAX) ||
        (val   > (MRB_INT_MAX >> width))) {
      return FALSE;
    }
    *num = val << width;
  }
  else {
    if ((width > NUMERIC_SHIFT_WIDTH_MAX) ||
        (val   < (MRB_INT_MIN >> width))) {
      return FALSE;
    }
    if (width == NUMERIC_SHIFT_WIDTH_MAX)
      *num = MRB_INT_MIN;
    else
      *num = val * ((mrb_int)1 << width);
  }
  return TRUE;
}

/* What is left of `x` once a shift moves every bit out: 0, or -1 for a
   negative number */
static mrb_value
int_shifted_out(mrb_state *mrb, mrb_value x)
{
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    return mrb_fixnum_value(mrb_bint_sign(mrb, x) < 0 ? -1 : 0);
  }
#endif
  return mrb_fixnum_value(mrb_integer(x) < 0 ? -1 : 0);
}

/* Whether every bit of `x` lies below bit MRB_INT_MAX, so that shifting it
   by a count no mrb_int holds moves all of them out */
static mrb_bool
int_narrower_than_count(mrb_state *mrb, mrb_value x)
{
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    return mrb_bint_bytes_size(mrb, x) <= MRB_INT_MAX / 8;
  }
#endif
  return TRUE;
}

static mrb_bool
int_zero_p(mrb_state *mrb, mrb_value x)
{
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) return mrb_bint_cmp(mrb, x, mrb_fixnum_value(0)) == 0;
#endif
  return mrb_integer(x) == 0;
}

/* 1 for a shift count above every mrb_int, -1 for one below, 0 otherwise */
static int
int_count_overflow(mrb_state *mrb, mrb_value w)
{
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(w)) {
    if (mrb_bint_cmp(mrb, w, mrb_int_value(mrb, MRB_INT_MAX)) > 0) return 1;
    if (mrb_bint_cmp(mrb, w, mrb_int_value(mrb, MRB_INT_MIN)) < 0) return -1;
  }
#endif
  return 0;
}

/* 15.2.8.3.12 */
/*
 * call-seq:
 *   int << count  ->  integer or float
 *
 * Shifts _int_ left _count_ positions (right if _count_ is negative).
 */

static mrb_value
int_lshift(mrb_state *mrb, mrb_value x)
{
  mrb_int width, val;
  mrb_value w = mrb_get_arg1(mrb);
  int over = int_count_overflow(mrb, w);

  if (over != 0 && int_zero_p(mrb, x)) return mrb_fixnum_value(0);
  if (over < 0 && int_narrower_than_count(mrb, x)) {
    return int_shifted_out(mrb, x);
  }
  width = mrb_as_int(mrb, w);
  if (width == 0) {
    return x;
  }
  if (width == MRB_INT_MIN) {
    if (int_narrower_than_count(mrb, x)) return int_shifted_out(mrb, x);
    mrb_int_overflow(mrb, "bit shift");
  }
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    return mrb_bint_lshift(mrb, x, width);
  }
#endif
  val = mrb_integer(x);
  if (val == 0) return x;
  if (!mrb_num_shift(mrb, val, width, &val)) {
#ifdef MRB_USE_BIGINT
    return mrb_bint_lshift(mrb, x, width);
#else
    mrb_int_overflow(mrb, "bit shift");
#endif
  }
  return mrb_int_value(mrb, val);
}

/* 15.2.8.3.13 */
/*
 * call-seq:
 *   int >> count  ->  integer or float
 *
 * Shifts _int_ right _count_ positions (left if _count_ is negative).
 */

static mrb_value
int_rshift(mrb_state *mrb, mrb_value x)
{
  mrb_int width, val;
  mrb_value w = mrb_get_arg1(mrb);
  int over = int_count_overflow(mrb, w);

  if (over != 0 && int_zero_p(mrb, x)) return mrb_fixnum_value(0);
  if (over > 0 && int_narrower_than_count(mrb, x)) {
    return int_shifted_out(mrb, x);
  }
  width = mrb_as_int(mrb, w);
  if (width == 0) {
    return x;
  }
  if (width == MRB_INT_MIN) mrb_int_overflow(mrb, "bit shift");
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    return mrb_bint_rshift(mrb, x, width);
  }
#endif
  val = mrb_integer(x);
  if (val == 0) return x;
  if (!mrb_num_shift(mrb, val, -width, &val)) {
#ifdef MRB_USE_BIGINT
    return mrb_bint_rshift(mrb, x, width);
#else
    mrb_int_overflow(mrb, "bit shift");
#endif
  }
  return mrb_int_value(mrb, val);
}

/* 10**-nd */
static mrb_value
int_power_of_ten(mrb_state *mrb, mrb_int nd)
{
  if (nd == MRB_INT_MIN) mrb_int_overflow(mrb, "rounding");
  return mrb_int_pow(mrb, mrb_fixnum_value(10), mrb_int_value(mrb, -nd));
}

/* the unit to round x to: 10**-nd, nil when there is nothing to round, or undef
   when it is too large to divide x by */
static mrb_value
int_rounding_unit(mrb_state *mrb, mrb_value x, mrb_int nd)
{
  double bytes = (double)sizeof(mrb_int) - 0.125;

  if (nd >= 0) {
    return mrb_nil_value();
  }
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    bytes = (double)mrb_bint_memsize(x) + 0.125;
  }
#endif
  if (-0.415241 * nd > bytes) {
    return mrb_undef_value();
  }
  return int_power_of_ten(mrb, nd);
}

static mrb_int
int_rounding_digits(mrb_state *mrb)
{
  mrb_int nd = 0;

  mrb_get_args(mrb, "|i", &nd);
  return nd;
}

static mrb_bool
int_negative_p(mrb_state *mrb, mrb_value x)
{
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) return mrb_bint_sign(mrb, x) < 0;
#endif
  return mrb_integer(x) < 0;
}

/* 15.2.8.3.14 Integer#ceil */
/*
 *  call-seq:
 *     int.ceil          ->  int
 *     int.ceil(ndigits) ->  int
 *
 *  Returns self.
 *
 *  When the precision (ndigits) is negative, the returned value is an integer
 *  with at least `ndigits.abs` trailing zeros.
 */
static mrb_value
int_ceil_by(mrb_state *mrb, mrb_value x, mrb_int nd)
{
  mrb_value f = int_rounding_unit(mrb, x, nd);
  if (mrb_undef_p(f)) {
    /* the next multiple up is 0, or 10**-nd itself */
    if (int_negative_p(mrb, x) || (mrb_integer_p(x) && mrb_integer(x) == 0)) return mrb_fixnum_value(0);
    return int_power_of_ten(mrb, nd);
  }
  if (mrb_nil_p(f)) return x;
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    mrb_value m = mrb_bint_mod(mrb, x, f);
    if (mrb_integer_p(m) && mrb_integer(m) == 0) return x;
    x = mrb_bint_sub_n(mrb, x, m);
    return mrb_bint_add(mrb, x, f);
  }
#endif
  mrb_int a = mrb_integer(x);
  mrb_int b = mrb_integer(f);
  mrb_int c = a % b;
  if (c == 0) return x;
  int neg = a < 0;
  a -= c;
  if (!neg) {
    if (mrb_int_add_overflow(a, b, &c)) {
#ifdef MRB_USE_BIGINT
      return mrb_bint_add_ii(mrb, a, b);
#else
      mrb_int_overflow(mrb, "ceil");
#endif
    }
    a = c;
  }
  return mrb_int_value(mrb, a);
}

static mrb_value
int_ceil(mrb_state *mrb, mrb_value x)
{
  return int_ceil_by(mrb, x, int_rounding_digits(mrb));
}

/* 15.2.8.3.17 Integer#floor */
/*
 *  call-seq:
 *     int.floor          ->  int
 *     int.floor(ndigits) ->  int
 *
 *  Returns self.
 *
 *  When the precision (ndigits) is negative, the returned value is an integer
 *  with at least `ndigits.abs` trailing zeros.
 */
static mrb_value
int_floor_by(mrb_state *mrb, mrb_value x, mrb_int nd)
{
  mrb_value f = int_rounding_unit(mrb, x, nd);
  if (mrb_undef_p(f)) {
    /* the next multiple down is 0, or -10**-nd */
    if (!int_negative_p(mrb, x)) return mrb_fixnum_value(0);
    return mrb_num_sub(mrb, mrb_fixnum_value(0), int_power_of_ten(mrb, nd));
  }
  if (mrb_nil_p(f)) return x;
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    return mrb_bint_sub(mrb, x, mrb_bint_mod(mrb, x, f));
  }
#endif
  mrb_int a = mrb_integer(x);
  mrb_int b = mrb_integer(f);
  mrb_int c = a % b;
  if (c == 0) return x;
  int neg = a < 0;
  a -= c;
  if (neg) {
    if (mrb_int_sub_overflow(a, b, &c)) {
#ifdef MRB_USE_BIGINT
      return mrb_bint_sub_ii(mrb, a, b);
#else
      mrb_int_overflow(mrb, "floor");
#endif
    }
    a = c;
  }
  return mrb_int_value(mrb, a);
}

static mrb_value
int_floor(mrb_state *mrb, mrb_value x)
{
  return int_floor_by(mrb, x, int_rounding_digits(mrb));
}

/* 15.2.8.3.20 Integer#round */
/*
 *  call-seq:
 *     int.round                     ->  int
 *     int.round(ndigits, half: :up) ->  int
 *
 *  Returns self.
 *
 *  When the precision (ndigits) is negative, the returned value is an integer
 *  with at least `ndigits.abs` trailing zeros.  A value halfway between two
 *  results goes away from zero, or as `half` says: `:up`, `:down` (toward
 *  zero) or `:even` (toward the even digit).
 *
 *     25.round(-1)               #=> 30
 *     25.round(-1, half: :down)  #=> 20
 *     25.round(-1, half: :even)  #=> 20
 *     35.round(-1, half: :even)  #=> 40
 */
static mrb_value
int_round_by(mrb_state *mrb, mrb_value x, mrb_int nd, enum mrb_round_half mode)
{
  mrb_value f = int_rounding_unit(mrb, x, nd);
  if (mrb_undef_p(f)) {
    /* 10**-nd may not fit in mrb_int while half of it does */
    mrb_int half = 5;
    if (!mrb_integer_p(x)) return mrb_fixnum_value(0);
    for (mrb_int i = nd + 1; i < 0; i++) {
      if (mrb_int_mul_overflow(half, 10, &half)) return mrb_fixnum_value(0);
    }
    /* 0 is the even one */
    if (mode != MRB_ROUND_HALF_UP && (mrb_integer(x) == half || mrb_integer(x) == -half)) {
      return mrb_fixnum_value(0);
    }
    if (mrb_integer(x) >= half) return int_power_of_ten(mrb, nd);
    if (mrb_integer(x) > -half) return mrb_fixnum_value(0);
    return mrb_num_sub(mrb, mrb_fixnum_value(0), int_power_of_ten(mrb, nd));
  }
  if (mrb_nil_p(f)) return x;
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    mrb_value r = mrb_bint_mod(mrb, x, f);
    mrb_value n = mrb_bint_sub(mrb, x, r);
    mrb_value h = mrb_bigint_p(f) ? mrb_bint_rshift(mrb, f, 1) : mrb_int_value(mrb, mrb_integer(f)>>1);
    mrb_int cmp = mrb_bigint_p(r) ? mrb_bint_cmp(mrb, r, h) : (mrb_bigint_p(h) ? -mrb_bint_cmp(mrb, h, r) : (mrb_integer(r)-mrb_integer(h)));
    if (cmp == 0) {
      /* n is below x, also for a negative x */
      if (mode == MRB_ROUND_HALF_EVEN) {
        cmp = mrb_bint_bit_at(mrb_as_bint(mrb, mrb_bint_div(mrb, mrb_as_bint(mrb, n), f)), 0);
      }
      else {
        cmp = (mrb_bint_sign(mrb, x) > 0) == (mode == MRB_ROUND_HALF_UP);
      }
    }
    if (cmp > 0) {
      n = mrb_as_bint(mrb, n);
      n = mrb_bint_add(mrb, n, f);
    }
    return n;
  }
#endif
  mrb_int a = mrb_integer(x);
  mrb_int b = mrb_integer(f);
  mrb_int c = a % b;
  mrb_int half = b / 2;
  a -= c;
  if ((c == half || c == -half) &&
      (mode == MRB_ROUND_HALF_DOWN ||
       (mode == MRB_ROUND_HALF_EVEN && a / b % 2 == 0))) {
    return mrb_int_value(mrb, a);
  }
  if (c < 0) {
    if (-c < half) return mrb_int_value(mrb, a);
    if (mrb_int_sub_overflow(a, b, &c)) {
#ifdef MRB_USE_BIGINT
      return mrb_bint_sub_ii(mrb, a, b);
#else
      mrb_int_overflow(mrb, "round");
#endif
    }
  }
  else {
    if (c < half) return mrb_int_value(mrb, a);
    if (mrb_int_add_overflow(a, b, &c)) {
#ifdef MRB_USE_BIGINT
      return mrb_bint_add_ii(mrb, a, b);
#else
      mrb_int_overflow(mrb, "round");
#endif
    }
  }
  return mrb_int_value(mrb, c);
}

static mrb_value
int_round(mrb_state *mrb, mrb_value x)
{
  mrb_int nd;
  enum mrb_round_half half = round_args(mrb, &nd);

  return int_round_by(mrb, x, nd, half);
}

/* 15.2.8.3.26 Integer#truncate */
/*
 *  call-seq:
 *     int.truncate          ->  int
 *     int.truncate(ndigits) ->  int
 *
 *  Returns self.
 *
 *  When the precision (ndigits) is negative, the returned value is an integer
 *  with at least `ndigits.abs` trailing zeros.
 */
static mrb_value
int_truncate(mrb_state *mrb, mrb_value x)
{
  mrb_value f = int_rounding_unit(mrb, x, int_rounding_digits(mrb));
  if (mrb_undef_p(f)) return mrb_fixnum_value(0);
  if (mrb_nil_p(f)) return x;
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    mrb_value m = mrb_bint_mod(mrb, x, f);
    if (mrb_integer_p(m) && mrb_integer(m) == 0) return x;
    if (mrb_bint_cmp(mrb, x, mrb_fixnum_value(0)) < 0) {
      /* `m` is counted up from the multiple below; step to the one above */
      x = mrb_bint_sub_n(mrb, x, m);
      return mrb_bint_add(mrb, x, f);
    }
    return mrb_bint_sub(mrb, x, m);
  }
#endif
  mrb_int a = mrb_integer(x);
  mrb_int b = mrb_integer(f);
  return mrb_int_value(mrb, a - (a % b));
}

/* 15.2.8.3.23 */
/*
 *  call-seq:
 *     int.to_f  ->  float
 *
 *  Converts *int* to a `Float`.
 *
 */

#ifndef MRB_NO_FLOAT
static mrb_value
int_to_f(mrb_state *mrb, mrb_value num)
{
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(num)) {
    return mrb_float_value(mrb, mrb_bint_as_float(mrb, num));
  }
#endif
  return mrb_float_value(mrb, (mrb_float)mrb_integer(num));
}

/**
 * Converts an mrb_value float to an mrb_value integer.
 *
 * @param mrb The mruby state.
 * @param x The float mrb_value to convert.
 * @return An mrb_value integer if the conversion is successful.
 * @raise E_TYPE_ERROR if the input is not a float.
 * @raise E_RANGE_ERROR if the float is Infinity or NaN.
 */
MRB_API mrb_value
mrb_float_to_integer(mrb_state *mrb, mrb_value x)
{
  if (!mrb_float_p(x)) {
    mrb_raise(mrb, E_TYPE_ERROR, "non float value");
  }
  mrb_float f = mrb_float(x);
  if (isinf(f) || isnan(f)) {
    mrb_raisef(mrb, E_RANGE_ERROR, "float %f out of range", f);
  }
  return flo_to_i(mrb, x);
}
#endif

/**
 * Adds two mrb_values, x and y, where x is expected to be an integer.
 * y can be an integer, BigInt, Rational, Complex, or Float. The function
 * handles type promotion and dispatches to appropriate handlers.
 *
 * @param mrb The mruby state.
 * @param x The first operand (integer).
 * @param y The second operand (can be various numeric types).
 * @return An mrb_value representing the sum. The type of the result depends
 *         on the types of the inputs and the magnitude of the result.
 * Handles potential integer overflows by promoting to BigInt if MRB_USE_BIGINT
 * is defined, or raising RangeError otherwise.
 * If y is not a recognized numeric type and MRB_NO_FLOAT is defined, it
 * raises E_TYPE_ERROR. If MRB_NO_FLOAT is not defined, it attempts to
 * convert y to a float.
 */
mrb_value
mrb_int_add(mrb_state *mrb, mrb_value x, mrb_value y)
{
  mrb_int a = mrb_integer(x);

  if (mrb_integer_p(y)) {
    mrb_int b, c;

    if (a == 0) return y;
    b = mrb_integer(y);
    if (b == 0) return x;
    if (mrb_int_add_overflow(a, b, &c)) {
#ifdef MRB_USE_BIGINT
      return mrb_bint_add_ii(mrb, a, b);
#else
      mrb_int_overflow(mrb, "addition");
#endif
    }
    return mrb_int_value(mrb, c);
  }
  switch (mrb_type(y)) {
#ifdef MRB_USE_BIGINT
  case MRB_TT_BIGINT:
    return mrb_bint_add(mrb, y, x);
#endif
#ifdef MRB_USE_RATIONAL
  case MRB_TT_RATIONAL:
    return mrb_rational_add(mrb, y, x);
#endif
#ifdef MRB_USE_COMPLEX
  case MRB_TT_COMPLEX:
    return mrb_complex_add(mrb, y, x);
#endif
  default:
    NUM_COERCE(mrb, x, y, MRB_OPSYM(add));
#ifdef MRB_NO_FLOAT
    mrb_raise(mrb, E_TYPE_ERROR, "non integer addition");
#else
    return mrb_float_value(mrb, (mrb_float)a + mrb_as_float(mrb, y));
#endif
  }
}

/* 15.2.8.3.3 */
/*
 * call-seq:
 *   int + numeric  ->  numeric_result
 *
 * Performs addition: the class of the resulting object depends on
 * the class of `numeric` and on the magnitude of the
 * result.
 */
static mrb_value
int_add(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);

#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(self)) {
    NUM_COERCE(mrb, self, other, MRB_OPSYM(add));
    return mrb_bint_add(mrb, self, other);
  }
#endif
  return mrb_int_add(mrb, self, other);
}

/**
 * Subtracts mrb_value y from mrb_value x, where x is expected to be an
 * integer. y can be an integer, BigInt, Rational, Complex, or Float.
 * The function handles type promotion and dispatches to appropriate handlers.
 *
 * @param mrb The mruby state.
 * @param x The minuend (integer).
 * @param y The subtrahend (can be various numeric types).
 * @return An mrb_value representing the difference. The type of the result
 *         depends on the types of the inputs and the magnitude of the result.
 * Handles potential integer overflows by promoting to BigInt if MRB_USE_BIGINT
 * is defined, or raising RangeError otherwise.
 * If y is not a recognized numeric type and MRB_NO_FLOAT is defined, it
 * raises E_TYPE_ERROR. If MRB_NO_FLOAT is not defined, it attempts to
 * convert y to a float.
 */
mrb_value
mrb_int_sub(mrb_state *mrb, mrb_value x, mrb_value y)
{
  mrb_int a = mrb_integer(x);

  if (mrb_integer_p(y)) {
    mrb_int b, c;

    b = mrb_integer(y);
    if (mrb_int_sub_overflow(a, b, &c)) {
#ifdef MRB_USE_BIGINT
      return mrb_bint_sub_ii(mrb, a, b);
#else
      mrb_int_overflow(mrb, "subtraction");
#endif
    }
    return mrb_int_value(mrb, c);
  }
  switch (mrb_type(y)) {
#ifdef MRB_USE_BIGINT
  case MRB_TT_BIGINT:
    return mrb_bint_sub(mrb, x, y);
#endif
#ifdef MRB_USE_RATIONAL
  case MRB_TT_RATIONAL:
    return mrb_rational_sub(mrb, mrb_rational_new(mrb, a, 1), y);
#endif
#ifdef MRB_USE_COMPLEX
  case MRB_TT_COMPLEX:
#ifdef MRB_COMPLEX_FLOAT_ONLY
    return mrb_complex_sub(mrb, mrb_complex_new(mrb, (mrb_float)a, 0), y);
#else
    return mrb_complex_sub(mrb, mrb_complex_new_value(mrb, mrb_int_value(mrb, a), mrb_fixnum_value(0)), y);
#endif
#endif
  default:
    NUM_COERCE(mrb, x, y, MRB_OPSYM(sub));
#ifdef MRB_NO_FLOAT
    mrb_raise(mrb, E_TYPE_ERROR, "non integer subtraction");
#else
    return mrb_float_value(mrb, (mrb_float)a - mrb_as_float(mrb, y));
#endif
  }
}

/* 15.2.8.3.4 */
/*
 * call-seq:
 *   int - numeric  ->  numeric
 *
 * Performs subtraction: the class of the resulting object depends on
 * the class of `numeric` and on the magnitude of the
 * result.
 */
static mrb_value
int_sub(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);

#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(self)) {
    NUM_COERCE(mrb, self, other, MRB_OPSYM(sub));
    return mrb_bint_sub(mrb, self, other);
  }
#endif
  return mrb_int_sub(mrb, self, other);
}

/**
 * Converts an mrb_int to a C-style string.
 *
 * @param buf The buffer to write the string to.
 * @param len The size of the buffer.
 * @param n The integer to convert.
 * @param base The radix for conversion (2-36).
 * @return A pointer to the beginning of the string in the buffer,
 *         or NULL if an error occurs (e.g., invalid base, buffer too small).
 */
MRB_API char*
mrb_int_to_cstr(char *buf, size_t len, mrb_int n, mrb_int base)
{
  char *bufend = buf + len;
  char *b = bufend-1;

  if (base < 2 || 36 < base) return NULL;
  if (len < 2) return NULL;

  if (n == 0) {
    buf[0] = '0';
    buf[1] = '\0';
    return buf;
  }

  *b = '\0';
  if (n < 0) {
    do {
      if (b-- == buf) return NULL;
      *b = mrb_digitmap[-(n % base)];
    } while (n /= base);
    if (b-- == buf) return NULL;
    *b = '-';
  }
  else {
    do {
      if (b-- == buf) return NULL;
      *b = mrb_digitmap[(int)(n % base)];
    } while (n /= base);
  }
  return b;
}

/**
 * Converts an mrb_value representing an integer to a new mrb_value string.
 *
 * @param mrb The mruby state.
 * @param x The integer mrb_value to convert.
 * @param base The radix for conversion (2-36).
 * @return A new mrb_value string representing the integer,
 *         or raises an E_ARGUMENT_ERROR if the base is invalid.
 */
MRB_API mrb_value
mrb_integer_to_str(mrb_state *mrb, mrb_value x, mrb_int base)
{
  /* The widest conversion is base 2 of the smallest Integer, whose magnitude
     spends every one of MRB_INT_BIT digits and still takes a sign in front of
     them, so the terminator makes MRB_INT_BIT+2. */
  char buf[MRB_INT_BIT+2];

  if (base < 2 || 36 < base) {
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "invalid radix %i", base);
  }
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) {
    return mrb_bint_to_s(mrb, x, base);
  }
#endif
  mrb_int val = mrb_integer(x);
  const char *p = mrb_int_to_cstr(buf, sizeof(buf), val, base);
  mrb_assert(p != NULL);
  mrb_value str = mrb_str_new_cstr(mrb, p);
  RSTR_CODERANGE_SET(mrb_str_ptr(str), MRB_STR_CODERANGE_7BIT);
  return str;
}

/* 15.2.8.3.25 */
/*
 *  call-seq:
 *     int.to_s(base=10)  ->  string
 *
 *  Returns a string containing the representation of *int* radix
 *  *base* (between 2 and 36).
 *
 *     12345.to_s       #=> "12345"
 *     12345.to_s(2)    #=> "11000000111001"
 *     12345.to_s(8)    #=> "30071"
 *     12345.to_s(10)   #=> "12345"
 *     12345.to_s(16)   #=> "3039"
 *     12345.to_s(36)   #=> "9ix"
 *
 */
static mrb_value
int_to_s(mrb_state *mrb, mrb_value self)
{
  mrb_int base;

  if (mrb_get_argc(mrb) > 0) {
    /* a String or nil radix must raise, not be read as an Integer's bits */
    base = mrb_as_int(mrb, mrb_get_arg1(mrb));
  }
  else {
    base = 10;
  }
  return mrb_integer_to_str(mrb, self, base);
}

/* `cmpnum()` answers this for a pair that stands in no order, which is what a
   NaN operand makes of every comparison. It is neither 0, which would say the
   two are equal, nor -2, which says they cannot be compared at all: `num_cmp()`
   answers nil for both, but `num_lt()` and its neighbours raise on -2 while a
   comparison against NaN is false rather than an error. */
#define CMP_UNORDERED (-3)

#ifndef MRB_NO_FLOAT
/* An integer wider than the significand rounds when it is cast to `mrb_float`,
   so a mixed pair is compared exactly rather than as two Floats further down.
   `mrb_int_float_cmp()` reports a NaN as -2, the only answer it has for a pair
   it cannot place; report it here as unordered instead, which is the one the
   callers of `cmpnum()` can tell apart from a type mismatch. */
static mrb_int
cmpnum_int_float(mrb_int x, mrb_float y)
{
  mrb_int c = mrb_int_float_cmp(x, y);
  return c == -2 ? CMP_UNORDERED : c;
}

/* Only 1, 0 and -1 flip when the operands are read the other way round: a pair
   that cannot be compared, or that stands in no order, is the same pair either
   way round and its answer has no opposite. */
static mrb_int
cmpnum_rev(mrb_int c)
{
  return (c == -2 || c == CMP_UNORDERED) ? c : -c;
}

#ifdef MRB_USE_BIGINT
/* `mrb_bint_cmp()` answers -2 both for a NaN on the right and for a value it
   cannot compare with at all. Every call below has settled the types first, so
   the only -2 left to answer is the NaN. */
static mrb_int
cmpnum_bint(mrb_state *mrb, mrb_value x, mrb_value y)
{
  mrb_int c = mrb_bint_cmp(mrb, x, y);
  return c == -2 ? CMP_UNORDERED : c;
}
#endif
#endif

/* What `v2 <=> v1` answered, for the pair the other way round. Only its sign
   counts: a 2 reversed is -2, which stands for a pair that cannot be compared,
   as anything but an Integer does. */
static mrb_int
cmpnum_rev_answer(mrb_state *mrb, mrb_value v)
{
  mrb_int n;

  if (mrb_integer_p(v)) {
    n = mrb_integer(v);
  }
#ifdef MRB_USE_BIGINT
  else if (mrb_bigint_p(v)) {
    n = mrb_bint_cmp(mrb, v, mrb_fixnum_value(0));
  }
#endif
  else {
    return -2;
  }
  return (n < 0) - (n > 0);
}

/* compare two numbers: (1:0:-1; -2 for error, -3 for an unordered pair) */
static mrb_int
cmpnum(mrb_state *mrb, mrb_value v1, mrb_value v2)
{
#ifdef MRB_NO_FLOAT             /* integer version */

#ifdef MRB_USE_BIGINT
  /* A big integer on the left is compared without being narrowed first.
     Neither path below can carry one: mrb_as_int() raises on a big integer
     that does not fit, and handing the comparison to the other side asks this
     same function again, which is what made `(1<<70) <=> (1<<71)` run out of
     stack. A big integer on the right needs nothing here -- the hand-over
     below reaches this arm with the two the other way round. */
  if (mrb_bigint_p(v1) && (mrb_integer_p(v2) || mrb_bigint_p(v2))) {
    return mrb_bint_cmp(mrb, v1, v2);
  }
#endif
  /* Whether the value on the right is an Integer, which `mrb_fixnum_p()` does
     not answer: word boxing keeps an Integer in the value itself only while it
     fits a tagged machine word and allocates an object for a wider one, and
     only the first of the two is a fixnum. Asking it here handed every Integer
     past the inline range to the other side, and that hand-over asks this same
     function again with the pair reversed, so two of them were passed back and
     forth until the stack ran out. */
  if (!mrb_integer_p(v2)) {
    if (!mrb_obj_is_kind_of(mrb, v2, mrb_class_get_id(mrb, MRB_SYM(Numeric)))) {
      return -2;
    }
    return cmpnum_rev_answer(mrb, mrb_funcall_argv(mrb, v2, MRB_OPSYM(cmp), 1, &v1));
  }
  mrb_int x = mrb_as_int(mrb, v1);
  mrb_int y = mrb_integer(v2);

#else                           /* float version */

  mrb_float x, y;

  if (mrb_integer_p(v1) && mrb_float_p(v2)) {
    return cmpnum_int_float(mrb_integer(v1), mrb_float(v2));
  }
  if (mrb_float_p(v1) && mrb_integer_p(v2)) {
    return cmpnum_rev(cmpnum_int_float(mrb_integer(v2), mrb_float(v1)));
  }

  /* A pair of Integers is compared as Integers however each of the two is
     stored: `mrb_integer_p()` takes in the ones word boxing allocates an
     object for, which are exactly the ones the cast below would round, and a
     rounded pair reads as equal wherever the two sit inside one significand. */
  if (mrb_integer_p(v1)) {
    if (mrb_integer_p(v2)) {
      mrb_int x = mrb_integer(v1);
      mrb_int y = mrb_integer(v2);

      if (x > y) return 1;
      else if (x < y) return -1;
      return 0;
    }
#ifdef MRB_USE_BIGINT
    if (mrb_bigint_p(v2)) {
      return -mrb_bint_cmp(mrb, v2, v1);
    }
#endif
    x = (mrb_float)mrb_integer(v1);
  }
#ifdef MRB_USE_BIGINT
  else if (mrb_bigint_p(v1)) {
    if (mrb_integer_p(v2) || mrb_bigint_p(v2) || mrb_float_p(v2)) {
      return cmpnum_bint(mrb, v1, v2);
    }
    x = mrb_as_float(mrb, v1);
  }
#endif
  else {
    x = mrb_as_float(mrb, v1);
  }

#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(v2)) {
    /* The switch below would convert `v2` with `mrb_as_float()` and lose the
       low bits of a big integer. `mrb_bint_cmp()` keeps it exact. The operands
       are read the other way round here, so the answer is reversed rather than
       the pair. */
    return cmpnum_rev(cmpnum_bint(mrb, v2, mrb_float_value(mrb, x)));
  }
#endif

  switch (mrb_type(v2)) {
#ifdef MRB_USE_RATIONAL
  case MRB_TT_RATIONAL:
#endif
  case MRB_TT_INTEGER:
    if (mrb_fixnum_p(v2)) {
      y = (mrb_float)mrb_integer(v2);
      break;
    }
    /* fall through */
  case MRB_TT_FLOAT:
    y = mrb_as_float(mrb, v2);
    break;
  default:
    if (!mrb_obj_is_kind_of(mrb, v2, mrb_class_get_id(mrb, MRB_SYM(Numeric)))) {
      return -2;
    }
    /* fall through */
#ifdef MRB_USE_COMPLEX
  case MRB_TT_COMPLEX:
#endif
    return cmpnum_rev_answer(mrb, mrb_funcall_argv(mrb, v2, MRB_OPSYM(cmp), 1, &v1));
  }

  /* Neither test below holds when either side is NaN, and falling out of them
     would answer 0, which says the two are equal. */
  if (isnan(x) || isnan(y)) return CMP_UNORDERED;
#endif
  if (x > y)
    return 1;
  else if (x < y)
    return -1;
  return 0;
}

static mrb_value
int_hash(mrb_state *mrb, mrb_value self)
{
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(self)) {
    return mrb_bint_hash(mrb, self);
  }
#endif
  mrb_int n = mrb_integer(self);
  return mrb_int_value(mrb, mrb_byte_hash((uint8_t*)&n, sizeof(n)));
}

/* 15.2.8.3.1 */
/* 15.2.9.3.1 */
/*
 * call-seq:
 *     self.f <=> other.f    => -1, 0, +1, or nil
 *             <  => -1
 *             =  =>  0
 *             >  => +1
 *  Comparison---Returns -1, 0, or +1 depending on whether *int* is
 *  less than, equal to, or greater than *numeric*. This is the
 *  basis for the tests in `Comparable`. When the operands are
 *  not comparable, it returns nil instead of raising an exception.
 */
static mrb_value
num_cmp(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);
  mrb_int n = cmpnum(mrb, self, other);

  if (n == -2) NUM_COERCE(mrb, self, other, MRB_OPSYM(cmp));
  if (n == -2 || n == CMP_UNORDERED) return mrb_nil_value();
  return mrb_fixnum_value(n);
}

static mrb_noreturn void
cmperr(mrb_state *mrb, mrb_value v1, mrb_value v2)
{
  mrb_raisef(mrb, E_ARGUMENT_ERROR, "comparison of %t with %t failed", v1, v2);
}

#ifdef MRB_USE_COERCE
/* a comparison through coerce that answers nil has failed, as in CRuby */
#define NUM_COERCE_RELOP(mrb, x, y, op) do {\
  mrb_value coerced_ = mrb_num_coerce_bin(mrb, x, y, op);\
  if (!mrb_undef_p(coerced_)) {\
    if (mrb_nil_p(coerced_)) cmperr(mrb, x, y);\
    return coerced_;\
  }\
} while (0)
#else
#define NUM_COERCE_RELOP(mrb, x, y, op) (void)0
#endif

static mrb_value
num_lt(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);
  mrb_int n = cmpnum(mrb, self, other);

  /* A NaN stands in no order with anything, so every comparison against one is
     false; an exception is not an answer CRuby gives here either. */
  if (n == CMP_UNORDERED) return mrb_false_value();
  if (n == -2) {
    NUM_COERCE_RELOP(mrb, self, other, MRB_OPSYM(lt));
    cmperr(mrb, self, other);
  }
  if (n < 0) return mrb_true_value();
  return mrb_false_value();
}

static mrb_value
num_le(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);
  mrb_int n = cmpnum(mrb, self, other);

  if (n == CMP_UNORDERED) return mrb_false_value();
  if (n == -2) {
    NUM_COERCE_RELOP(mrb, self, other, MRB_OPSYM(le));
    cmperr(mrb, self, other);
  }
  if (n <= 0) return mrb_true_value();
  return mrb_false_value();
}

static mrb_value
num_gt(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);
  mrb_int n = cmpnum(mrb, self, other);

  if (n == CMP_UNORDERED) return mrb_false_value();
  if (n == -2) {
    NUM_COERCE_RELOP(mrb, self, other, MRB_OPSYM(gt));
    cmperr(mrb, self, other);
  }
  if (n > 0) return mrb_true_value();
  return mrb_false_value();
}

static mrb_value
num_ge(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);
  mrb_int n = cmpnum(mrb, self, other);

  if (n == CMP_UNORDERED) return mrb_false_value();
  if (n == -2) {
    NUM_COERCE_RELOP(mrb, self, other, MRB_OPSYM(ge));
    cmperr(mrb, self, other);
  }
  if (n >= 0) return mrb_true_value();
  return mrb_false_value();
}

/* `mrb_cmp()` reports an unordered pair as one it cannot compare. Its callers
   sort, search and test ranges with the answer, and a NaN belongs at neither
   end of an order; -2 is the answer they already refuse, which is what CRuby
   does with a NaN in `Array#sort`. */
static mrb_int
cmpnum_total(mrb_state *mrb, mrb_value v1, mrb_value v2)
{
  mrb_int n = cmpnum(mrb, v1, v2);
  return n == CMP_UNORDERED ? -2 : n;
}

/**
 * Compares two mrb_value objects (obj1 and obj2).
 *
 * @param mrb The mruby state.
 * @param obj1 The first object.
 * @param obj2 The second object.
 * @return An mrb_int indicating the comparison result:
 *         - 0 if obj1 is equal to obj2.
 *         - 1 if obj1 is greater than obj2.
 *         - -1 if obj1 is less than obj2.
 *         - -2 if the objects are not comparable (error).
 * It handles comparisons for integers, floats, bigints, and strings directly.
 * For other types, it attempts to call the <=> (spaceship) operator on obj1
 * with obj2 as an argument.
 */
MRB_API mrb_int
mrb_cmp(mrb_state *mrb, mrb_value obj1, mrb_value obj2)
{
  mrb_value v;

  if (mrb_fixnum_p(obj1) || mrb_float_p(obj1)) {
    return cmpnum_total(mrb, obj1, obj2);
  }
  switch (mrb_type(obj1)) {
  case MRB_TT_INTEGER:
  case MRB_TT_FLOAT:
  case MRB_TT_BIGINT:
    return cmpnum_total(mrb, obj1, obj2);
  case MRB_TT_STRING:
    if (mrb_string_p(obj2)) {
      return mrb_str_cmp(mrb, obj1, obj2);
    }
    /* String#<=> may ask obj2 */
    /* fall through */
  default:
    v = mrb_funcall_argv(mrb, obj1, MRB_OPSYM(cmp), 1, &obj2);
    if (mrb_nil_p(v) || !mrb_integer_p(v))
      return -2;
    /* only the sign counts, and -2 is taken */
    mrb_int n = mrb_integer(v);
    return (n > 0) - (n < 0);
  }
}

static mrb_value
num_finite_p(mrb_state *mrb, mrb_value self)
{
  return mrb_true_value();
}

static mrb_value
num_infinite_p(mrb_state *mrb, mrb_value self)
{
  return mrb_nil_value();
}

#ifndef MRB_NO_FLOAT
static mrb_value
flo_hash(mrb_state *mrb, mrb_value flo)
{
  mrb_float f = mrb_float(flo);
  /* normalize -0.0 to 0.0 */
  if (f == 0) f = 0.0;
  return mrb_int_value(mrb, (mrb_int)mrb_byte_hash((uint8_t*)&f, sizeof(f)));
}
#endif

/* ------------------------------------------------------------------------*/
static const mrb_mt_entry numeric_rom_entries[] = {
  MRB_MT_ENTRY(num_finite_p,   MRB_SYM_Q(finite), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(num_infinite_p, MRB_SYM_Q(infinite), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(num_eql,        MRB_SYM_Q(eql), MRB_ARGS_REQ(1)),  /* 15.2.8.3.16 */
#ifndef MRB_NO_FLOAT
  MRB_MT_ENTRY(num_fdiv, MRB_SYM(fdiv), MRB_ARGS_REQ(1)),
#endif
};

/*
 * Integer.__ensure(val) -> Integer
 *
 * Internal. Converts `val` the way `mrb_ensure_int_type()` does, as a check
 * ON its argument rather than a dispatch TO it. `val.__to_int` used to be the
 * mrblib idiom, but `__to_int` was an ordinary public method, so an object
 * defining one was accepted where an object defining `to_int` is rejected
 * (#7014).
 */
static mrb_value
int_s_ensure(mrb_state *mrb, mrb_value self)
{
  mrb_value val;
  mrb_get_args(mrb, "o", &val);
  return mrb_ensure_int_type(mrb, val);
}

static const mrb_mt_entry integer_rom_entries[] = {
  MRB_MT_ENTRY(int_pow,              MRB_OPSYM(pow),    MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(num_cmp,              MRB_OPSYM(cmp),    MRB_ARGS_REQ(1)),  /* 15.2.8.3.1  */
  MRB_MT_ENTRY(num_lt,               MRB_OPSYM(lt),     MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(num_le,               MRB_OPSYM(le),     MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(num_gt,               MRB_OPSYM(gt),     MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(num_ge,               MRB_OPSYM(ge),     MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(mrb_obj_itself,       MRB_SYM(to_i),                MRB_ARGS_NONE()),  /* 15.2.8.3.24 */
  MRB_MT_ENTRY(mrb_obj_itself,       MRB_SYM(to_int),              MRB_ARGS_NONE()),
  MRB_MT_ENTRY(int_add,              MRB_OPSYM(add),    MRB_ARGS_REQ(1)),  /* 15.2.8.3.1 */
  MRB_MT_ENTRY(int_sub,              MRB_OPSYM(sub),    MRB_ARGS_REQ(1)),  /* 15.2.8.3.2 */
  MRB_MT_ENTRY(int_mul,              MRB_OPSYM(mul),    MRB_ARGS_REQ(1)),  /* 15.2.8.3.3 */
  MRB_MT_ENTRY(int_mod,              MRB_OPSYM(mod),    MRB_ARGS_REQ(1)),  /* 15.2.8.3.5 */
  MRB_MT_ENTRY(int_div,              MRB_OPSYM(div),    MRB_ARGS_REQ(1)),  /* 15.2.8.3.6 */
  MRB_MT_ENTRY(int_quo,              MRB_SYM(quo),      MRB_ARGS_REQ(1)),  /* 15.2.7.4.5(x) */
  MRB_MT_ENTRY(int_idiv,             MRB_SYM(div),      MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(int_equal,            MRB_OPSYM(eq),     MRB_ARGS_REQ(1)),  /* 15.2.8.3.7 */
  MRB_MT_ENTRY(int_rev,              MRB_OPSYM(neg),               MRB_ARGS_NONE()),  /* 15.2.8.3.8 */
  MRB_MT_ENTRY(int_and,              MRB_OPSYM(and),    MRB_ARGS_REQ(1)),  /* 15.2.8.3.9 */
  MRB_MT_ENTRY(int_or,               MRB_OPSYM(or),     MRB_ARGS_REQ(1)),  /* 15.2.8.3.10 */
  MRB_MT_ENTRY(int_xor,              MRB_OPSYM(xor),    MRB_ARGS_REQ(1)),  /* 15.2.8.3.11 */
  MRB_MT_ENTRY(int_lshift,           MRB_OPSYM(lshift), MRB_ARGS_REQ(1)),  /* 15.2.8.3.12 */
  MRB_MT_ENTRY(int_rshift,           MRB_OPSYM(rshift), MRB_ARGS_REQ(1)),  /* 15.2.8.3.13 */
  MRB_MT_ENTRY(int_ceil,             MRB_SYM(ceil),     MRB_ARGS_OPT(1)),  /* 15.2.8.3.14 */
  MRB_MT_ENTRY(int_floor,            MRB_SYM(floor),    MRB_ARGS_OPT(1)),  /* 15.2.8.3.17 */
  MRB_MT_ENTRY(int_round,            MRB_SYM(round),    MRB_ARGS_OPT(1)|MRB_ARGS_KEY(1,0)),  /* 15.2.8.3.20 */
  MRB_MT_ENTRY(int_truncate,         MRB_SYM(truncate), MRB_ARGS_OPT(1)),  /* 15.2.8.3.26 */
  MRB_MT_ENTRY(int_hash,             MRB_SYM(hash),                MRB_ARGS_NONE()),  /* 15.2.8.3.18 */
  MRB_MT_ENTRY(int_to_s,             MRB_SYM(to_s),     MRB_ARGS_OPT(1)),  /* 15.2.8.3.25 */
  MRB_MT_ENTRY(int_to_s,             MRB_SYM(inspect),  MRB_ARGS_OPT(1)),
  MRB_MT_ENTRY(int_divmod,           MRB_SYM(divmod),   MRB_ARGS_REQ(1)),  /* 15.2.8.3.30(x) */
  MRB_MT_ENTRY(coerce_step_counter,  MRB_SYM(__coerce_step_counter), MRB_ARGS_REQ(1)),
#ifndef MRB_NO_FLOAT
  MRB_MT_ENTRY(int_fdiv, MRB_SYM(fdiv), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(int_to_f, MRB_SYM(to_f), MRB_ARGS_NONE()),  /* 15.2.8.3.23 */
#endif
};

#ifndef MRB_NO_FLOAT
static const mrb_mt_entry float_rom_entries[] = {
  MRB_MT_ENTRY(flo_pow,        MRB_OPSYM(pow), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(flo_div,        MRB_OPSYM(div), MRB_ARGS_REQ(1)),  /* 15.2.9.3.6 */
  MRB_MT_ENTRY(flo_div,        MRB_SYM(quo), MRB_ARGS_REQ(1)),  /* 15.2.7.4.5(x) */
  MRB_MT_ENTRY(flo_div,        MRB_SYM(fdiv), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(flo_idiv,       MRB_SYM(div), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(flo_add,        MRB_OPSYM(add), MRB_ARGS_REQ(1)),  /* 15.2.9.3.3 */
  MRB_MT_ENTRY(flo_sub,        MRB_OPSYM(sub), MRB_ARGS_REQ(1)),  /* 15.2.9.3.4 */
  MRB_MT_ENTRY(flo_mul,        MRB_OPSYM(mul), MRB_ARGS_REQ(1)),  /* 15.2.9.3.5 */
  MRB_MT_ENTRY(flo_mod,        MRB_OPSYM(mod), MRB_ARGS_REQ(1)),  /* 15.2.9.3.7 */
  MRB_MT_ENTRY(num_cmp,        MRB_OPSYM(cmp), MRB_ARGS_REQ(1)),  /* 15.2.8.3.1  */
  MRB_MT_ENTRY(num_lt,         MRB_OPSYM(lt), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(num_le,         MRB_OPSYM(le), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(num_gt,         MRB_OPSYM(gt), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(num_ge,         MRB_OPSYM(ge), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(flo_eq,         MRB_OPSYM(eq), MRB_ARGS_REQ(1)),  /* 15.2.9.3.2  */
  MRB_MT_ENTRY(flo_ceil,       MRB_SYM(ceil), MRB_ARGS_OPT(1)),  /* 15.2.9.3.8  */
  MRB_MT_ENTRY(flo_finite_p,   MRB_SYM_Q(finite), MRB_ARGS_NONE()),  /* 15.2.9.3.9  */
  MRB_MT_ENTRY(flo_floor,      MRB_SYM(floor), MRB_ARGS_OPT(1)),  /* 15.2.9.3.10 */
  MRB_MT_ENTRY(flo_infinite_p, MRB_SYM_Q(infinite), MRB_ARGS_NONE()),  /* 15.2.9.3.11 */
  MRB_MT_ENTRY(flo_step_count, MRB_SYM(__step_count), MRB_ARGS_REQ(2)),
  MRB_MT_ENTRY(flo_round,      MRB_SYM(round), MRB_ARGS_OPT(1)|MRB_ARGS_KEY(1,0)),  /* 15.2.9.3.12 */
  MRB_MT_ENTRY(mrb_obj_itself, MRB_SYM(to_f),     MRB_ARGS_NONE()),  /* 15.2.9.3.13 */
  MRB_MT_ENTRY(flo_to_i,       MRB_SYM(to_i),     MRB_ARGS_NONE()),  /* 15.2.9.3.14 */
  MRB_MT_ENTRY(flo_truncate,   MRB_SYM(truncate), MRB_ARGS_OPT(1)),  /* 15.2.9.3.15 */
  MRB_MT_ENTRY(flo_divmod,     MRB_SYM(divmod), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(mrb_flo_to_s,       MRB_SYM(to_s),     MRB_ARGS_NONE()),  /* 15.2.9.3.16(x) */
  MRB_MT_ENTRY(mrb_flo_to_s,       MRB_SYM(inspect),  MRB_ARGS_NONE()),
  MRB_MT_ENTRY(flo_nan_p,      MRB_SYM_Q(nan),    MRB_ARGS_NONE()),
  MRB_MT_ENTRY(flo_abs,        MRB_SYM(abs),      MRB_ARGS_NONE()),  /* 15.2.7.4.3 */
  MRB_MT_ENTRY(flo_hash,       MRB_SYM(hash),     MRB_ARGS_NONE()),
};
#endif /* !MRB_NO_FLOAT */

void
mrb_init_numeric(mrb_state *mrb)
{
  struct RClass *numeric, *integer;
#ifndef MRB_NO_FLOAT
  struct RClass *fl;
#endif

  /* Numeric Class */
  numeric = mrb_define_class_id(mrb, MRB_SYM(Numeric), mrb->object_class);                  /* 15.2.7 */
  MRB_MT_INIT_ROM(mrb, numeric, numeric_rom_entries);

  /* Integer Class */
  mrb->integer_class = integer = mrb_define_class_id(mrb, MRB_SYM(Integer),  numeric);     /* 15.2.8 */
  MRB_SET_INSTANCE_TT(integer, MRB_TT_INTEGER);
  MRB_UNDEF_ALLOCATOR(integer);
  mrb_undef_class_method_id(mrb, integer, MRB_SYM(new));
  MRB_MT_INIT_ROM(mrb, integer, integer_rom_entries);
  mrb_define_class_method_id(mrb, integer, MRB_SYM(__ensure), int_s_ensure, MRB_ARGS_REQ(1));

  /* Fixnum Class for compatibility */
  mrb_define_const_id(mrb, mrb->object_class, MRB_SYM(Fixnum), mrb_obj_value(integer));

#ifndef MRB_NO_FLOAT
  /* Float Class */
  mrb->float_class = fl = mrb_define_class_id(mrb, MRB_SYM(Float), numeric);               /* 15.2.9 */
  MRB_SET_INSTANCE_TT(fl, MRB_TT_FLOAT);
  MRB_UNDEF_ALLOCATOR(fl);
  mrb_undef_class_method(mrb,  fl, "new");
  MRB_MT_INIT_ROM(mrb, fl, float_rom_entries);

#ifdef INFINITY
  mrb_define_const_id(mrb, fl, MRB_SYM(INFINITY), mrb_float_value(mrb, INFINITY));
#endif
#ifdef NAN
  mrb_define_const_id(mrb, fl, MRB_SYM(NAN), mrb_float_value(mrb, NAN));
#endif
#endif
}
