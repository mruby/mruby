#include <mruby.h>
#include <mruby/class.h>
#include <mruby/error.h>
#include <mruby/numeric.h>
#include <mruby/string.h>
#include <mruby/internal.h>

#ifndef MRB_NO_FLOAT
#include <math.h>
mrb_value mrb_complex_new(mrb_state *, mrb_float, mrb_float);
#endif
mrb_bool mrb_complex_eq(mrb_state *mrb, mrb_value, mrb_value);
mrb_value mrb_complex_add(mrb_state *mrb, mrb_value, mrb_value);
mrb_value mrb_complex_sub(mrb_state *mrb, mrb_value, mrb_value);
mrb_value mrb_complex_mul(mrb_state *mrb, mrb_value, mrb_value);
mrb_value mrb_complex_div(mrb_state *mrb, mrb_value, mrb_value);
mrb_value mrb_complex_pow(mrb_state *mrb, mrb_value, mrb_value);
mrb_value mrb_bint_mul_n(mrb_state *mrb, mrb_value x, mrb_value y);
mrb_bool mrb_bint_reduce(mrb_state *mrb, mrb_value *x, mrb_value *y);

#ifdef MRB_USE_BIGINT
struct mrb_rational {
  union {
    struct {
      mrb_int num;
      mrb_int den;
    } i;
    struct {
      struct RBasic *num;
      struct RBasic *den;
    } b;
  };
};
#define numerator i.num
#define denominator i.den
#define RAT_BIGINT 1
#define RAT_BIGINT_P(obj) (mrb_obj_ptr(obj)->flags & RAT_BIGINT)
#else
struct mrb_rational {
  mrb_int numerator;
  mrb_int denominator;
};
#endif

#define ONE mrb_fixnum_value(1)
#define ZERO mrb_fixnum_value(0)

#if defined(MRB_INT64) && defined(MRB_32BIT)
struct RRational {
  MRB_OBJECT_HEADER;
  struct mrb_rational *p;
};

static struct mrb_rational*
rat_ptr(mrb_state *mrb, mrb_value v)
{
  struct RRational *r = (struct RRational*)mrb_obj_ptr(v);

  if (!r->p) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "uninitialized rational");
  }
  return r->p;
}
#else
#define RATIONAL_INLINE
struct RRational {
  MRB_OBJECT_HEADER;
  struct mrb_rational r;
};
#define rat_ptr(mrb, v) (&((struct RRational*)mrb_obj_ptr(v))->r)
#endif

mrb_static_assert_object_size(struct RRational);

static struct mrb_rational*
rat_alloc(mrb_state *mrb, struct RClass *c, struct RBasic **obj)
{
  struct RRational *s = MRB_OBJ_ALLOC(mrb, MRB_TT_RATIONAL, c);
  struct mrb_rational *p;
#ifdef RATIONAL_INLINE
  p = &s->r;
#else
  p = s->p = (struct mrb_rational*)mrb_malloc(mrb, sizeof(struct mrb_rational));
#endif
  *obj = (struct RBasic*)s;
  return p;
}

#ifdef RAT_BIGINT
int
mrb_rational_mark(mrb_state *mrb, struct RBasic *rat)
{
  if (!(rat->flags & RAT_BIGINT)) return 0;

  mrb_value self = mrb_obj_value(rat);
  struct mrb_rational *p = rat_ptr(mrb, self);
  mrb_gc_mark(mrb, p->b.num);
  mrb_gc_mark(mrb, p->b.den);
  return 2;
}
#endif

static mrb_value
rat_numerator(mrb_state *mrb, mrb_value self)
{
  struct mrb_rational *p = rat_ptr(mrb, self);
#ifdef RAT_BIGINT
  if (RAT_BIGINT_P(self)) {
    return mrb_obj_value(p->b.num);
  }
#endif
  return mrb_int_value(mrb, p->numerator);
}

/*
 * call-seq:
 *   rational.numerator -> integer
 *
 * Returns the numerator of the rational number.
 *
 *   Rational(3, 4).numerator  #=> 3
 *   Rational(-2, 5).numerator #=> -2
 *   Rational(6, 8).numerator  #=> 3 (reduced form)
 */
/* normalized version of rat_numerator() */
static mrb_value
rational_numerator(mrb_state *mrb, mrb_value self)
{
  mrb_value n = rat_numerator(mrb, self);
#ifdef RAT_BIGINT
  if (mrb_bigint_p(n)) {
    /* normalize bigint */
    return mrb_bint_mul(mrb, n, ONE);
  }
#endif
  return n;
}

static mrb_value
rat_denominator(mrb_state *mrb, mrb_value self)
{
  struct mrb_rational *p = rat_ptr(mrb, self);
#ifdef RAT_BIGINT
  if (RAT_BIGINT_P(self)) {
    return mrb_obj_value(p->b.den);
  }
#endif
  return mrb_int_value(mrb, p->denominator);
}

/*
 * call-seq:
 *   rational.denominator -> integer
 *
 * Returns the denominator of the rational number.
 * The denominator is always positive.
 *
 *   Rational(3, 4).denominator  #=> 4
 *   Rational(-2, 5).denominator #=> 5
 *   Rational(6, 8).denominator  #=> 4 (reduced form)
 */
/* normalized version of rat_denominator() */
static mrb_value
rational_denominator(mrb_state *mrb, mrb_value self)
{
  mrb_value n = rat_denominator(mrb, self);
#ifdef RAT_BIGINT
  if (mrb_bigint_p(n)) {
    /* normalize bigint */
    return mrb_bint_mul(mrb, n, ONE);
  }
#endif
  return n;
}

static mrb_noreturn void
rat_overflow(mrb_state *mrb)
{
  mrb_raise(mrb, E_RANGE_ERROR, "integer overflow in rational");
}

/* mrb_int arithmetic overflowed: answer with the bigint spelling of the same
   operation where the build has one */
#ifdef RAT_BIGINT
#define RAT_OVERFLOW(mrb, bint) return (bint)
#else
#define RAT_OVERFLOW(mrb, bint) rat_overflow(mrb)
#endif

static mrb_noreturn void
rat_zerodiv(mrb_state *mrb)
{
  mrb_raise(mrb, E_ZERODIV_ERROR, "divided by 0 in rational");
}

static mrb_noreturn void
rat_type_error(mrb_state *mrb, mrb_value x)
{
  mrb_raisef(mrb, E_TYPE_ERROR, "%T cannot be converted to Rational", x);
}

#ifdef MRB_USE_COERCE
/* `x op y` from `y.coerce(x)`, for a `y` of no numeric type of mruby's own
   that answers coerce (mruby-coerce) */
#define RAT_COERCE(mrb, x, y, op) do {\
  mrb_value coerced_ = mrb_num_coerce_bin(mrb, x, y, op);\
  if (!mrb_undef_p(coerced_)) return coerced_;\
} while (0)
#else
#define RAT_COERCE(mrb, x, y, op) (void)0
#endif

inline static mrb_int
i_gcd(mrb_int x, mrb_int y)
{
  mrb_uint u, v, t;
  int shift;

  if (x < 0)
    x = -x;
  if (y < 0)
    y = -y;

  if (x == 0)
    return y;
  if (y == 0)
    return x;

  u = (mrb_uint)x;
  v = (mrb_uint)y;
  for (shift = 0; ((u | v) & 1) == 0; shift++) {
    u >>= 1;
    v >>= 1;
  }

  while ((u & 1) == 0)
    u >>= 1;

  do {
    while ((v & 1) == 0)
      v >>= 1;

    if (u > v) {
      t = v;
      v = u;
      u = t;
    }
    v = v - u;
  } while (v != 0);

  return (mrb_int)(u << shift);
}

#ifdef RAT_BIGINT
static mrb_value
rational_new_b(mrb_state *mrb, mrb_value n, mrb_value d)
{
  /* lowest terms with a positive denominator, halves that fit mrb_int
     demoted the way bint_norm() would */
  if (!mrb_bint_reduce(mrb, &n, &d)) {
    rat_zerodiv(mrb);
  }
  struct RClass *c = mrb_class_get_id(mrb, MRB_SYM(Rational));
  struct RBasic *rat;
  if (!mrb_bigint_p(n) && !mrb_bigint_p(d)) {
    /* both halves fit mrb_int: store the same layout mrb_rational_new()
       would, so this value hashes the same as one built from fixnums */
    struct mrb_rational *p = rat_alloc(mrb, c, &rat);
    p->numerator = mrb_integer(n);
    p->denominator = mrb_integer(d);
    rat->frozen = 1;
    return mrb_obj_value(rat);
  }
  /* Box a half that fits mrb_int before the Rational is allocated, not
     after: a GC run by that allocation can leave the Rational old, and a
     young half stored into it has no barrier to keep it alive. */
  n = mrb_as_bint(mrb, n);
  d = mrb_as_bint(mrb, d);
  struct mrb_rational *p = rat_alloc(mrb, c, &rat);
  rat->flags |= RAT_BIGINT;
  p->b.num = (struct RBasic*)mrb_obj_ptr(n);
  p->b.den = (struct RBasic*)mrb_obj_ptr(d);
  rat->frozen = 1;
  return mrb_obj_value(rat);
}
#endif

mrb_value
mrb_rational_new(mrb_state *mrb, mrb_int nume, mrb_int deno)
{
  if (deno == 0) {
    rat_zerodiv(mrb);
  }
  if (nume == MRB_INT_MIN || deno == MRB_INT_MIN) {
#ifdef RAT_BIGINT
    return rational_new_b(mrb, mrb_int_value(mrb, nume), mrb_int_value(mrb, deno));
#else
    rat_overflow(mrb);
#endif
  }
  if (deno < 0) {
    nume *= -1;
    deno *= -1;
  }

  mrb_int a = i_gcd(nume, deno);
  nume /= a;
  deno /= a;

  struct RClass *c = mrb_class_get_id(mrb, MRB_SYM(Rational));
  struct RBasic *rat;
  struct mrb_rational *p = rat_alloc(mrb, c, &rat);
  p->numerator = nume;
  p->denominator = deno;
  rat->frozen = 1;
  return mrb_obj_value(rat);
}

#define rational_new_i(mrb,n,d) mrb_rational_new(mrb, n, d)

/* (n/1) is the Integer n to the callers that hand a Rational back to the
   rest of the tower, such as an exact Complex division; every other value
   passes through untouched.  The denominator is 1 and not -1 or 0 here,
   because both constructors move the sign onto the numerator and refuse a
   zero denominator. */
mrb_value
mrb_rational_canonicalize(mrb_state *mrb, mrb_value x)
{
  if (mrb_type(x) != MRB_TT_RATIONAL) return x;
  struct mrb_rational *p = rat_ptr(mrb, x);
#ifdef RAT_BIGINT
  if (RAT_BIGINT_P(x)) {
    if (mrb_bint_cmp(mrb, mrb_obj_value(p->b.den), mrb_int_value(mrb, 1)) != 0) {
      return x;
    }
    /* rational_new_b() demotes a half that fits an mrb_int, so a bigint
       numerator beside a denominator of 1 is a value only a Bigint holds */
    return mrb_obj_value(p->b.num);
  }
#endif
  if (p->denominator != 1) return x;
  return mrb_int_value(mrb, p->numerator);
}

#ifndef MRB_NO_FLOAT

#if defined(MRB_INT32) || defined(MRB_USE_FLOAT32)
/* The numerator is an mrb_int, so the mantissa is taken at the width of a
   float.  Only the mantissa is narrowed: the exponent is the value's own,
   which a float may not reach. */
static double
frexp_rat(mrb_float x, int *exp)
{
  return (double)(float)frexp(x, exp);
}
#define RAT_MANT_DIG FLT_MANT_DIG
#else
#define frexp_rat frexp
#define RAT_MANT_DIG DBL_MANT_DIG
#endif

static mrb_value
rational_new_f(mrb_state *mrb, mrb_float f)
{
  mrb_check_num_exact(mrb, f);
  if (f == 0.0) {
    return rational_new_i(mrb, 0, 1);
  }
  int exp;
  // Extract mantissa and exponent
  double mantissa = frexp_rat(f, &exp);
  const mrb_int precision = ((mrb_int)1) << RAT_MANT_DIG;

  mrb_int nume = (mrb_int)(mantissa * precision);
  mrb_int deno = precision;

  if (exp > 0) {
    mrb_int temp;
    /* Check exp < MRB_INT_BIT-1 to avoid undefined behavior from shifting into sign bit */
    if (exp >= MRB_INT_BIT - 1 || mrb_int_mul_overflow(nume, ((mrb_int)1)<<exp, &temp)) {
#ifndef RAT_BIGINT
      rat_overflow(mrb);
#else
      mrb_value n = mrb_bint_lshift(mrb, mrb_bint_new_int(mrb, nume), exp);
      return rational_new_b(mrb, n, mrb_int_value(mrb, deno));
#endif
    }
    nume = temp;
  }
  else if (exp < 0) {
    /* exp is negative, so we need to multiply denominator by 2^(-exp) */
    int neg_exp = -exp;
    mrb_int temp;
    if (neg_exp >= MRB_INT_BIT - 1 || mrb_int_mul_overflow(deno, ((mrb_int)1)<<neg_exp, &temp)) {
#ifndef RAT_BIGINT
      rat_overflow(mrb);
#else
      mrb_value d = mrb_bint_lshift(mrb, mrb_bint_new_int(mrb, deno), neg_exp);
      return rational_new_b(mrb, mrb_int_value(mrb, nume), d);
#endif
    }
    deno = temp;
  }
  return rational_new_i(mrb, nume, deno);
}

static mrb_float
rat_float(mrb_state *mrb, mrb_value x)
{
  struct mrb_rational *p = rat_ptr(mrb, x);

#ifdef RAT_BIGINT
  if (RAT_BIGINT_P(x)) {
    mrb_value den = mrb_obj_value(p->b.den);
    mrb_value f = mrb_funcall_argv(mrb, mrb_obj_value(p->b.num), MRB_SYM(fdiv), 1, &den);
    return mrb_as_float(mrb, f); /* a redefined fdiv may return anything */
  }
#endif
  return (mrb_float)p->numerator / (mrb_float)p->denominator;
}

mrb_value
mrb_rational_to_f(mrb_state *mrb, mrb_value self)
{
  mrb_float f = rat_float(mrb, self);
  return mrb_float_value(mrb, f);
}
#endif

/*
 * call-seq:
 *   rational.to_i -> integer
 *
 * Returns the rational number truncated to an integer.
 *
 *   Rational(3, 4).to_i   #=> 0
 *   Rational(7, 3).to_i   #=> 2
 *   Rational(-5, 2).to_i  #=> -2
 */
mrb_value
mrb_rational_to_i(mrb_state *mrb, mrb_value self)
{
  struct mrb_rational *p = rat_ptr(mrb, self);
#ifdef RAT_BIGINT
  if (RAT_BIGINT_P(self)) {
    mrb_value num = mrb_obj_value(p->b.num);
    mrb_value den = mrb_obj_value(p->b.den);
    if (mrb_bint_sign(mrb, num) < 0) {
      mrb_value q = mrb_bint_div(mrb, mrb_bint_neg(mrb, num), den);
      if (mrb_integer_p(q)) return mrb_int_value(mrb, -mrb_integer(q));
      return mrb_bint_neg(mrb, q);
    }
    return mrb_bint_div(mrb, num, den);
  }
#endif
  return mrb_int_value(mrb, p->numerator / p->denominator);
}

mrb_value
mrb_as_rational(mrb_state *mrb, mrb_value x)
{
  switch(mrb_type(x)) {
  case MRB_TT_INTEGER:
    return rational_new_i(mrb, mrb_integer(x), 1);
#ifdef RAT_BIGINT
  case MRB_TT_BIGINT:
    return rational_new_b(mrb, x, ONE);
#endif
  case MRB_TT_RATIONAL:
    return x;
#ifndef MRB_NO_FLOAT
#ifdef MRB_USE_COMPLEX
  case MRB_TT_COMPLEX:
#endif
  case MRB_TT_FLOAT:
    return rational_new_f(mrb, mrb_as_float(mrb, x));
#endif
  default:
    rat_type_error(mrb, x);
  }
}

/*
 * call-seq:
 *   rational.negative? -> true or false
 *
 * Returns true if the rational number is negative, false otherwise.
 *
 *   Rational(-1, 2).negative?  #=> true
 *   Rational(1, 2).negative?   #=> false
 *   Rational(0, 1).negative?   #=> false
 */
static mrb_value
rational_negative_p(mrb_state *mrb, mrb_value self)
{
  struct mrb_rational *p = rat_ptr(mrb, self);
#ifdef RAT_BIGINT
  if (RAT_BIGINT_P(self)) {
    mrb_int cmp = mrb_bint_cmp(mrb, mrb_obj_value(p->b.num), ZERO);
    return mrb_bool_value(cmp < 0);
  }
#endif
  return mrb_bool_value(p->numerator < 0);
}

#ifndef MRB_NO_FLOAT
/*
 * call-seq:
 *   float.to_r -> rational
 *
 * Converts the float to a rational number. The conversion preserves
 * the exact value of the float as a fraction.
 *
 *   0.5.to_r    #=> Rational(1, 2)
 *   0.25.to_r   #=> Rational(1, 4)
 *   1.5.to_r    #=> Rational(3, 2)
 */
static mrb_value
float_to_r(mrb_state *mrb, mrb_value self)
{
  return rational_new_f(mrb, mrb_float(self));
}

/* internal method: the number of binary places of half a unit in the last
   place of a float, as float_to_r() reads it */
static mrb_value
float_half_ulp(mrb_state *mrb, mrb_value self)
{
  int exp;
  frexp(mrb_float(self), &exp);
  return mrb_int_value(mrb, RAT_MANT_DIG + 1 - exp);
}
#endif

/*
 * call-seq:
 *   integer.to_r -> rational
 *
 * Converts the integer to a rational number with denominator 1.
 *
 *   5.to_r     #=> Rational(5, 1)
 *   (-3).to_r  #=> Rational(-3, 1)
 *   0.to_r     #=> Rational(0, 1)
 */
static mrb_value
int_to_r(mrb_state *mrb, mrb_value self)
{
#ifdef RAT_BIGINT
  if (mrb_bigint_p(self)) {
    return rational_new_b(mrb, self, ONE);
  }
#endif
  return rational_new_i(mrb, mrb_integer(self), 1);
}

/*
 * call-seq:
 *   nil.to_r -> rational
 *
 * Converts nil to Rational(0, 1).
 *
 *   nil.to_r  #=> Rational(0, 1)
 */
static mrb_value
nil_to_r(mrb_state *mrb, mrb_value self)
{
  return rational_new_i(mrb, 0, 1);
}

#if defined(RAT_BIGINT) && !defined(MRB_NO_FLOAT)
/* An operand of Rational(a, b) as a Rational.  mrb_as_rational() refuses a
   Numeric of no built-in type, which counts as its #to_f here. */
static mrb_value
rat_operand(mrb_state *mrb, mrb_value x)
{
  switch (mrb_type(x)) {
  case MRB_TT_INTEGER:
  case MRB_TT_BIGINT:
  case MRB_TT_RATIONAL:
    return mrb_as_rational(mrb, x);
  default:
    return rational_new_f(mrb, mrb_as_float(mrb, x));
  }
}
#endif

#ifndef MRB_NO_FLOAT
/* Whether an operand of Rational(a, b) is taken by its Float value: a Float,
   and a Numeric of no built-in type, which counts as its #to_f */
static mrb_bool
rat_by_float_p(mrb_value x)
{
  return !(mrb_integer_p(x) || mrb_bigint_p(x) ||
           mrb_type(x) == MRB_TT_RATIONAL || mrb_type(x) == MRB_TT_COMPLEX);
}
#endif

static mrb_value
rational_new(mrb_state *mrb, mrb_value a, mrb_value b)
{
  /* Rational(a, b) is a/b, and with a Rational among exact operands the
     quotient is exact, so a Rational is asked about before anything that
     would convert it: rational_new_b() below reaches a non-Bigint through
     mrb_as_int(), and the integer coercion and the Float arm each lose it
     the same way. */
#ifdef MRB_NO_FLOAT
  if (mrb_type(a) == MRB_TT_RATIONAL || mrb_type(b) == MRB_TT_RATIONAL) {
    return mrb_rational_div(mrb, mrb_as_rational(mrb, a), b);
  }
#ifdef RAT_BIGINT
  /* A Bigint operand takes the same route as in the arm below:
     mrb_ensure_int_type() narrows a Bigint to an mrb_int, which is what
     rational_new_b() exists to avoid. */
  if (mrb_bigint_p(a) || mrb_bigint_p(b)) {
    return rational_new_b(mrb, a, b);
  }
#endif
  a = mrb_ensure_int_type(mrb, a);
  b = mrb_ensure_int_type(mrb, b);
  return rational_new_i(mrb, mrb_integer(a), mrb_integer(b));
#else
  if (mrb_integer_p(a) && mrb_integer_p(b)) {
    return rational_new_i(mrb, mrb_integer(a), mrb_integer(b));
  }
  /* A pair with a Float or such an operand in it goes to the last arm, even
     with a Rational or a Bigint beside the Float. */
  mrb_bool exact = !rat_by_float_p(a) && !rat_by_float_p(b);
  if (exact && (mrb_type(a) == MRB_TT_RATIONAL || mrb_type(b) == MRB_TT_RATIONAL)) {
    return mrb_rational_div(mrb, mrb_as_rational(mrb, a), b);
  }
#ifdef RAT_BIGINT
  else if (exact && (mrb_bigint_p(a) || mrb_bigint_p(b))) {
    return rational_new_b(mrb, a, b);
  }
  else {
    /* a finite Float is a fraction itself, so this quotient is exact too */
    a = rat_operand(mrb, a);
    b = rat_operand(mrb, b);
    return mrb_rational_div(mrb, a, b);
  }
#else
  else {
    /* the exact quotient of two Floats seldom fits an mrb_int, so it is
       rounded to a Float here */
    mrb_float x = mrb_as_float(mrb, a);
    mrb_float y = mrb_as_float(mrb, b);
    /* a zero denominator is a ZeroDivisionError, as with Integers, and
       never reaches the division */
    if (y == 0.0) rat_zerodiv(mrb);
    return rational_new_f(mrb, x/y);
  }
#endif
#endif
}

/* A decimal number in a string: its digits, from p to e, with one point and
   underscores among them, stand for an integer times ten to the exp */
struct rat_decimal {
  const char *p, *e;
  mrb_int exp;
};

/* an exponent past this is refused, before it takes the memory */
#define RAT_EXP_MAX 1000000

/* Reads digits, with single underscores between them, from p; answers the end
   of them, which is p where there is none */
static mrb_noinline const char*
rat_scan_digits(const char *p, const char *e)
{
  while (p < e && ISDIGIT(*p)) {
    p++;
    if (p + 1 < e && *p == '_' && ISDIGIT(p[1])) p++;
  }
  return p;
}

/* Reads `digits[.digits][e[+-]digits]` from p into d; answers the end of it, or
   NULL where there is no number.  A point needs no digits after it, but then
   takes no exponent. */
static mrb_noinline const char*
rat_scan_decimal(mrb_state *mrb, const char *p, const char *e, struct rat_decimal *d)
{
  const char *q = rat_scan_digits(p, e);
  mrb_bool whole = p < q;

  d->p = p;
  d->e = q;
  d->exp = 0;
  if (q < e && *q == '.') {
    const char *f = rat_scan_digits(q + 1, e);
    if (f == q + 1) return whole ? f : NULL;
    /* zeros at the end count for nothing, and may not fit an mrb_int */
    d->e = f;
    while (q + 1 < d->e && (d->e[-1] == '0' || d->e[-1] == '_')) d->e--;
    for (const char *c = q + 1; c < d->e; c++) {
      if (*c != '_') d->exp--;
    }
    q = f;
  }
  else if (!whole) {
    return NULL;
  }
  if (q < e && (*q == 'e' || *q == 'E')) {
    const char *x = q + 1;
    mrb_bool neg = FALSE;
    if (x < e && (*x == '+' || *x == '-')) neg = *x++ == '-';
    const char *xe = rat_scan_digits(x, e);
    if (x < xe) {
      int32_t n = 0;
      for (; x < xe; x++) {
        if (*x == '_') continue;
        n = n * 10 + (*x - '0');
        if (n > RAT_EXP_MAX) mrb_raise(mrb, E_ARGUMENT_ERROR, "exponent is too large");
      }
      d->exp += neg ? -n : n;
      q = xe;
    }
  }
  return q;
}

/* The digits of d as an Integer, times ten to the zeros if more than 0 */
static mrb_noinline mrb_value
rat_decimal_int(mrb_state *mrb, const struct rat_decimal *d, mrb_bool neg, mrb_int zeros)
{
  if (zeros < 0) zeros = 0;
  mrb_value str = mrb_str_new(mrb, NULL, (d->e - d->p) + zeros + 1);
  char *s = RSTRING_PTR(str), *o = s;

  *o++ = neg ? '-' : '+';
  for (const char *c = d->p; c < d->e; c++) {
    if (ISDIGIT(*c)) *o++ = *c;
  }
  while (zeros-- > 0) *o++ = '0';
  mrb_str_resize(mrb, str, o - s);
  return mrb_str_to_integer(mrb, str, 10, FALSE);
}

/* `[+-]number[/number]` with white space around it.  Where strict, anything
   else is an ArgumentError; otherwise what follows the number is ignored, and a
   string without one is 0. */
static mrb_value
rat_from_str(mrb_state *mrb, mrb_value str, mrb_bool strict)
{
  const char *p = RSTRING_PTR(str), *e = p + RSTRING_LEN(str);
  struct rat_decimal num, den;
  mrb_bool neg = FALSE;

  den.p = "1";
  den.e = den.p + 1;
  den.exp = 0;
  /* leaves room for the sums of lengths and exponents below */
  if (RSTRING_LEN(str) > MRB_INT_MAX / 2 - 3 * RAT_EXP_MAX) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "string is too long");
  }
  while (p < e && ISSPACE(*p)) p++;
  if (p < e && (*p == '+' || *p == '-')) neg = *p++ == '-';
  p = rat_scan_decimal(mrb, p, e, &num);
  if (!p) {
    if (!strict) return rational_new_i(mrb, 0, 1);
    goto invalid;
  }
  if (p < e && *p == '/') {
    struct rat_decimal d;
    const char *q = rat_scan_decimal(mrb, p + 1, e, &d);
    if (q) {
      den = d;
      p = q;
    }
  }
  if (strict) {
    while (p < e && ISSPACE(*p)) p++;
    if (p < e) {
    invalid:
      mrb_raisef(mrb, E_ARGUMENT_ERROR, "invalid value for convert(): %!v", str);
    }
  }

  mrb_int exp = num.exp - den.exp;
  mrb_value n = rat_decimal_int(mrb, &num, neg, exp);
  return rational_new(mrb, n, rat_decimal_int(mrb, &den, FALSE, -exp));
}

/*
 * call-seq:
 *   str.to_r -> rational
 *
 * Returns the number at the start of the string as a rational, exactly;
 * what follows it is ignored, and without a number the result is 0.
 *
 *   "1.5".to_r      #=> (3/2)
 *   " 2/3 m".to_r   #=> (2/3)
 *   "1e-2".to_r     #=> (1/100)
 *   "abc".to_r      #=> (0/1)
 */
static mrb_value
str_to_r(mrb_state *mrb, mrb_value self)
{
  return rat_from_str(mrb, self, FALSE);
}

static mrb_value
rat_str_body(mrb_state *mrb, void *str)
{
  return rat_from_str(mrb, *(mrb_value*)str, TRUE);
}

static mrb_value
rat_new_body(mrb_state *mrb, void *ab)
{
  return rational_new(mrb, ((mrb_value*)ab)[0], ((mrb_value*)ab)[1]);
}

/* Rational(ab[0], ab[1], exception: false): nil where an argument has no
   rational to convert to.  A zero denominator or a Float that is not finite
   raises even so, as in CRuby. */
static mrb_value
rat_no_exception(mrb_state *mrb, mrb_value ab[2])
{
  mrb_bool error;

  for (int i = 0; i < 2; i++) {
    if (!mrb_string_p(ab[i])) continue;
    ab[i] = mrb_protect_error(mrb, rat_str_body, &ab[i], &error);
    if (error) {
      /* from an inspect written in Ruby, for the message */
      if (mrb_break_p(ab[i])) mrb_exc_raise(mrb, ab[i]);
      return mrb_nil_value();
    }
  }

  mrb_value ret = mrb_protect_error(mrb, rat_new_body, ab, &error);
  if (!error) return ret;
  /* a `return` or a `throw` from a to_f written in Ruby goes on, too */
  if (mrb_break_p(ret) || mrb_obj_is_kind_of(mrb, ret, E_ZERODIV_ERROR)
#ifndef MRB_NO_FLOAT
      || mrb_obj_is_kind_of(mrb, ret, E_FLOATDOMAIN_ERROR)
#endif
     ) {
    mrb_exc_raise(mrb, ret);
  }
  return mrb_nil_value();
}

/*
 * call-seq:
 *   Rational(numerator, denominator = 1, exception: true) -> rational or nil
 *
 * Creates a rational number from numerator and denominator.
 * The rational is automatically reduced to lowest terms.
 *
 *   Rational(1, 2)    #=> Rational(1, 2)
 *   Rational(6, 8)    #=> Rational(3, 4)
 *   Rational(5)       #=> Rational(5, 1)
 *   Rational(-2, 4)   #=> Rational(-1, 2)
 *
 * Either may be a String of a decimal number or a fraction of two.
 *
 *   Rational("1.5")   #=> Rational(3, 2)
 *   Rational("2/3")   #=> Rational(2, 3)
 *   Rational("x")     #=> ArgumentError
 *
 * With `exception: false`, the result is nil where an argument cannot be
 * converted.
 *
 *   Rational("x", exception: false)   #=> nil
 */
static mrb_value
rational_m(mrb_state *mrb, mrb_value self)
{
  mrb_value a, b = ONE;
  mrb_int argc;

  if (mrb->c->ci->kw) {
    const mrb_sym kw_names[1] = { MRB_SYM(exception) };
    mrb_value kw_values[1];
    const mrb_kwargs kwargs = { 1, 0, kw_names, kw_values, NULL };

    argc = mrb_get_args(mrb, "o|o:", &a, &b, &kwargs);
    if (!mrb_undef_p(kw_values[0]) && !mrb_test(kw_values[0])) {
      mrb_value ab[2] = { a, b };
      return rat_no_exception(mrb, ab);
    }
  }
  else {
    argc = mrb_get_args(mrb, "o|o", &a, &b);
  }
  if (mrb_string_p(a)) {
    a = rat_from_str(mrb, a, TRUE);
    if (argc == 1) return a;
  }
  if (mrb_string_p(b)) b = rat_from_str(mrb, b, TRUE);
  return rational_new(mrb, a, b);
}

#ifdef RAT_BIGINT
/* The bigint half of the union is what this reads, and rational_eq() reaches
   it only for a rational that carries RAT_BIGINT, so a build without bigint
   support has neither the fields nor a caller. */
static mrb_value
rational_eq_b(mrb_state *mrb, mrb_value x, mrb_value y)
{
  struct mrb_rational *p1 = rat_ptr(mrb, x);
  mrb_bool result;

  switch (mrb_type(y)) {
  case MRB_TT_INTEGER:
    {
      /* For bigint-backed rationals, check if denominator is 1 */
      mrb_value den = mrb_obj_value(p1->b.den);
      mrb_int den_cmp = mrb_bint_cmp(mrb, den, mrb_int_value(mrb, 1));
      if (den_cmp != 0) return mrb_false_value();
      mrb_value num = mrb_obj_value(p1->b.num);
      result = mrb_bint_cmp(mrb, num, y) == 0;
      break;
    }
#ifdef MRB_USE_BIGINT
  case MRB_TT_BIGINT:
    {
      /* For bigint-backed rationals comparing with bigint */
      mrb_value den = mrb_obj_value(p1->b.den);
      mrb_int den_cmp = mrb_bint_cmp(mrb, den, mrb_int_value(mrb, 1));
      if (den_cmp != 0) return mrb_false_value();
      mrb_value num = mrb_obj_value(p1->b.num);
      result = mrb_bint_cmp(mrb, num, y) == 0;
      break;
    }
#endif
#ifndef MRB_NO_FLOAT
  case MRB_TT_FLOAT:
    {
      /* For bigint-backed rationals, convert to float and compare */
      mrb_float num_f = mrb_bint_as_float(mrb, mrb_obj_value(p1->b.num));
      mrb_float den_f = mrb_bint_as_float(mrb, mrb_obj_value(p1->b.den));
      result = (num_f / den_f) == mrb_float(y);
      break;
    }
#endif
  case MRB_TT_RATIONAL:
    {
      /* Cross-multiply instead of dividing: num1/den1 == num2/den2 becomes
         num1*den2 == num2*den1, which is exact and needs no Float. Both
         denominators are positive (rational_new_b() moves the sign onto the
         numerator), so the direction of the equality is unaffected. */
      mrb_value num2 = rat_numerator(mrb, y);
      mrb_value den2 = rat_denominator(mrb, y);
      mrb_value a = mrb_bint_mul_n(mrb, mrb_obj_value(p1->b.num), den2);
      mrb_value b = mrb_bint_mul_n(mrb, num2, mrb_obj_value(p1->b.den));
      result = mrb_bint_cmp(mrb, a, b) == 0;
      break;
    }

#ifdef MRB_USE_COMPLEX
  case MRB_TT_COMPLEX:
   {
      result = mrb_complex_eq(mrb, y, mrb_rational_to_f(mrb, x));
      break;
    }
#endif
  default:
    result = mrb_equal(mrb, y, x);
    break;
  }
  return mrb_bool_value(result);
}
#endif  /* RAT_BIGINT */

/*
 * call-seq:
 *   rational == other -> true or false
 *
 * Returns true if rational equals other. Comparison is done by cross-multiplication
 * to avoid floating point precision issues.
 *
 *   Rational(1, 2) == Rational(2, 4)  #=> true
 *   Rational(1, 2) == 0.5             #=> true
 *   Rational(1, 2) == Rational(1, 3)  #=> false
 */
mrb_bool
mrb_rational_eq(mrb_state *mrb, mrb_value x, mrb_value y)
{
#ifdef RAT_BIGINT
  if (RAT_BIGINT_P(x)) return mrb_test(rational_eq_b(mrb, x, y));
  /* rational_eq_b() reads the bigint half of the union from its left operand
     only, so a bigint-backed right-hand side is answered by swapping the two.
     Equality is symmetric, and without the swap the MRB_TT_RATIONAL arm below
     reads y's `struct RBasic*` fields through the mrb_int half. */
  if (mrb_type(y) == MRB_TT_RATIONAL && RAT_BIGINT_P(y)) {
    return mrb_test(rational_eq_b(mrb, y, x));
  }
#endif
  struct mrb_rational *p1 = rat_ptr(mrb, x);
  mrb_bool result;

  switch (mrb_type(y)) {
  case MRB_TT_INTEGER:
    if (p1->denominator != 1) return FALSE;
    result = p1->numerator == mrb_integer(y);
    break;
#ifdef MRB_USE_BIGINT
  case MRB_TT_BIGINT:
    /* Non-bigint rational comparing with bigint */
    if (p1->denominator != 1) return FALSE;
    result = mrb_bint_cmp(mrb, y, mrb_int_value(mrb, p1->numerator)) == 0;
    break;
#endif
#ifndef MRB_NO_FLOAT
  case MRB_TT_FLOAT:
    result = ((double)p1->numerator/p1->denominator) == mrb_float(y);
    break;
#endif
  case MRB_TT_RATIONAL:
    {
      /* both are in lowest terms with a positive denominator */
      struct mrb_rational *p2 = rat_ptr(mrb, y);
      result = p1->numerator == p2->numerator && p1->denominator == p2->denominator;
      break;
    }

#ifdef MRB_USE_COMPLEX
  case MRB_TT_COMPLEX:
   {
      result = mrb_complex_eq(mrb, y, mrb_rational_to_f(mrb, x));
      break;
    }
#endif
  default:
    result = mrb_equal(mrb, y, x);
    break;
  }
  return result;
}

static mrb_value
rational_eq(mrb_state *mrb, mrb_value x)
{
  return mrb_bool_value(mrb_rational_eq(mrb, x, mrb_get_arg1(mrb)));
}

/*
 * call-seq:
 *   -rational -> rational
 *
 * Returns the negation of the rational number.
 *
 *   -Rational(1, 2)   #=> Rational(-1, 2)
 *   -Rational(-3, 4)  #=> Rational(3, 4)
 */
static mrb_value
rational_minus(mrb_state *mrb, mrb_value x)
{
  struct mrb_rational *p = rat_ptr(mrb, x);
#ifdef RAT_BIGINT
  if (RAT_BIGINT_P(x)) {
    return rational_new_b(mrb, mrb_bint_neg(mrb, mrb_obj_value(p->b.num)), mrb_obj_value(p->b.den));
  }
#endif
  mrb_int n = p->numerator;
  if (n == MRB_INT_MIN) {
#ifdef RAT_BIGINT
    /* x is not bigint-backed: its denominator is the mrb_int one */
    mrb_value num = mrb_as_bint(mrb, mrb_int_value(mrb, n));
    return rational_new_b(mrb, mrb_bint_neg(mrb, num), mrb_int_value(mrb, p->denominator));
#else
    rat_overflow(mrb);
#endif
  }
  return rational_new_i(mrb, -n, p->denominator);
}

#ifdef RAT_BIGINT
/* the numerator and the denominator of `y`, a Rational or an Integer */
static void
rat_parts(mrb_state *mrb, mrb_value y, mrb_value *num, mrb_value *den)
{
  if (mrb_type(y) == MRB_TT_RATIONAL) {
    *num = rat_numerator(mrb, y);
    *den = rat_denominator(mrb, y);
  }
  else {
    *num = y;
    *den = ONE;
  }
}

/* x + y, or x - y where `sub` says so */
static mrb_value
rat_addsub_b(mrb_state *mrb, mrb_value x, mrb_value y, mrb_bool sub)
{
  mrb_value num1 = rat_numerator(mrb, x);
  mrb_value den1 = rat_denominator(mrb, x);
  mrb_value num2, den2;

  rat_parts(mrb, y, &num2, &den2);

  mrb_value a = mrb_bint_mul_n(mrb, num1, den2);
  mrb_value b = mrb_bint_mul_n(mrb, num2, den1);
  a = sub ? mrb_bint_sub_n(mrb, a, b) : mrb_bint_add_n(mrb, a, b);
  b = mrb_bint_mul_n(mrb, den1, den2);
  return rational_new_b(mrb, a, b);
}
#endif

mrb_value
mrb_rational_add(mrb_state *mrb, mrb_value x, mrb_value y)
{
  struct mrb_rational *p1 = rat_ptr(mrb, x);

  switch (mrb_type(y)) {
  case MRB_TT_INTEGER:
#ifdef RAT_BIGINT
    if (RAT_BIGINT_P(x)) return rat_addsub_b(mrb, x, y, FALSE);
#endif
    {
      mrb_int z = mrb_integer(y);
      if (mrb_int_mul_overflow(z, p1->denominator, &z) ||
          mrb_int_add_overflow(p1->numerator, z, &z)) {
        RAT_OVERFLOW(mrb, rat_addsub_b(mrb, x, y, FALSE));
      }
      return rational_new_i(mrb, z, p1->denominator);
    }
  case MRB_TT_RATIONAL:
#ifdef RAT_BIGINT
    if (RAT_BIGINT_P(x) || RAT_BIGINT_P(y))
      return rat_addsub_b(mrb, x, y, FALSE);
#endif
    {
      struct mrb_rational *p2 = rat_ptr(mrb, y);
      mrb_int a, b;

      if (mrb_int_mul_overflow(p1->numerator, p2->denominator, &a) ||
          mrb_int_mul_overflow(p2->numerator, p1->denominator, &b) ||
          mrb_int_add_overflow(a, b, &a) ||
          mrb_int_mul_overflow(p1->denominator, p2->denominator, &b)) {
        RAT_OVERFLOW(mrb, rat_addsub_b(mrb, x, y, FALSE));
      }
      return rational_new_i(mrb, a, b);
    }

#ifndef MRB_NO_FLOAT
  case MRB_TT_FLOAT:
    return mrb_float_value(mrb, rat_float(mrb, x) + mrb_float(y));
#endif

#ifdef RAT_BIGINT
  case MRB_TT_BIGINT:
    return rat_addsub_b(mrb, x, y, FALSE);
#endif

#if defined(MRB_USE_COMPLEX)
  case MRB_TT_COMPLEX:
#ifdef MRB_COMPLEX_FLOAT_ONLY
    return mrb_complex_add(mrb, mrb_complex_new(mrb, rat_float(mrb, x), 0), y);
#else
    return mrb_complex_add(mrb, mrb_complex_new_value(mrb, x, mrb_fixnum_value(0)), y);
#endif
#endif

  default:
    return mrb_funcall_argv(mrb, y, MRB_OPSYM(add), 1, &x);
  }
}

/*
 * call-seq:
 *   rational + numeric -> rational or numeric
 *
 * Returns the sum of rational and numeric. If numeric is a rational,
 * returns a rational. If numeric is a float, returns a float.
 *
 *   Rational(1, 2) + Rational(1, 3)  #=> Rational(5, 6)
 *   Rational(1, 2) + 1               #=> Rational(3, 2)
 *   Rational(1, 2) + 0.5             #=> 1.0
 */
static mrb_value
rational_add(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  return mrb_rational_add(mrb, x, y);
}


mrb_value
mrb_rational_sub(mrb_state *mrb, mrb_value x, mrb_value y)
{
  struct mrb_rational *p1 = rat_ptr(mrb, x);

  switch (mrb_type(y)) {
  case MRB_TT_INTEGER:
#ifdef RAT_BIGINT
    if (RAT_BIGINT_P(x)) return rat_addsub_b(mrb, x, y, TRUE);
#endif
    {
      mrb_int z = mrb_integer(y);
      if (mrb_int_mul_overflow(z, p1->denominator, &z) ||
          mrb_int_sub_overflow(p1->numerator, z, &z)) {
        RAT_OVERFLOW(mrb, rat_addsub_b(mrb, x, y, TRUE));
      }
      return rational_new_i(mrb, z, p1->denominator);
    }
  case MRB_TT_RATIONAL:
#ifdef RAT_BIGINT
    if (RAT_BIGINT_P(x) || RAT_BIGINT_P(y))
      return rat_addsub_b(mrb, x, y, TRUE);
#endif
    {
      struct mrb_rational *p2 = rat_ptr(mrb, y);
      mrb_int a, b;

      if (mrb_int_mul_overflow(p1->numerator, p2->denominator, &a) ||
          mrb_int_mul_overflow(p2->numerator, p1->denominator, &b) ||
          mrb_int_sub_overflow(a, b, &a) ||
          mrb_int_mul_overflow(p1->denominator, p2->denominator, &b)) {
        RAT_OVERFLOW(mrb, rat_addsub_b(mrb, x, y, TRUE));
      }
      return rational_new_i(mrb, a, b);
    }

#ifdef RAT_BIGINT
  case MRB_TT_BIGINT:
    return rat_addsub_b(mrb, x, y, TRUE);
#endif

#if defined(MRB_USE_COMPLEX)
  case MRB_TT_COMPLEX:
#ifdef MRB_COMPLEX_FLOAT_ONLY
    return mrb_complex_sub(mrb, mrb_complex_new(mrb, rat_float(mrb, x), 0), y);
#else
    return mrb_complex_sub(mrb, mrb_complex_new_value(mrb, x, mrb_fixnum_value(0)), y);
#endif
#endif

#ifndef MRB_NO_FLOAT
  case MRB_TT_FLOAT:
  default:
    if (!mrb_float_p(y)) RAT_COERCE(mrb, x, y, MRB_OPSYM(sub));
    return mrb_float_value(mrb, rat_float(mrb, x) - mrb_as_float(mrb, y));
#else
  default:
    RAT_COERCE(mrb, x, y, MRB_OPSYM(sub));
    rat_type_error(mrb, y);
#endif
  }
}

/*
 * call-seq:
 *   rational - numeric -> rational or numeric
 *
 * Returns the difference of rational and numeric. If numeric is a rational,
 * returns a rational. If numeric is a float, returns a float.
 *
 *   Rational(1, 2) - Rational(1, 3)  #=> Rational(1, 6)
 *   Rational(3, 2) - 1               #=> Rational(1, 2)
 *   Rational(1, 2) - 0.25            #=> 0.25
 */
static mrb_value
rational_sub(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  return mrb_rational_sub(mrb, x, y);
}

#ifdef RAT_BIGINT
static mrb_value
rat_mul_b(mrb_state *mrb, mrb_value x, mrb_value y)
{
  mrb_value num, den;

  rat_parts(mrb, y, &num, &den);

  mrb_value a = mrb_bint_mul_n(mrb, rat_numerator(mrb, x), num);
  mrb_value b = mrb_bint_mul_n(mrb, rat_denominator(mrb, x), den);
  return rational_new_b(mrb, a, b);
}
#endif

mrb_value
mrb_rational_mul(mrb_state *mrb, mrb_value x, mrb_value y)
{
  switch (mrb_type(y)) {
  case MRB_TT_INTEGER:
#ifdef RAT_BIGINT
    if (RAT_BIGINT_P(x)) return rat_mul_b(mrb, x, y);
#endif
    {
      struct mrb_rational *p1 = rat_ptr(mrb, x);
      mrb_int z = mrb_integer(y);
      if (mrb_int_mul_overflow(p1->numerator, z, &z)) {
        RAT_OVERFLOW(mrb, rat_mul_b(mrb, x, y));
      }
      return rational_new_i(mrb, z, p1->denominator);
    }
  case MRB_TT_RATIONAL:
#ifdef RAT_BIGINT
    if (RAT_BIGINT_P(x) || RAT_BIGINT_P(y))
      return rat_mul_b(mrb, x, y);
#endif
    {
      struct mrb_rational *p1 = rat_ptr(mrb, x);
      struct mrb_rational *p2 = rat_ptr(mrb, y);
      mrb_int a, b;

      if (mrb_int_mul_overflow(p1->numerator, p2->numerator, &a) ||
          mrb_int_mul_overflow(p1->denominator, p2->denominator, &b)) {
        RAT_OVERFLOW(mrb, rat_mul_b(mrb, x, y));
      }
      return rational_new_i(mrb, a, b);
    }

#ifdef RAT_BIGINT
  case MRB_TT_BIGINT:
    return rat_mul_b(mrb, x, y);
#endif

#ifndef MRB_NO_FLOAT
  case MRB_TT_FLOAT:
    return mrb_float_value(mrb, rat_float(mrb, x) * mrb_float(y));
#endif

#if defined(MRB_USE_COMPLEX)
  case MRB_TT_COMPLEX:
#ifdef MRB_COMPLEX_FLOAT_ONLY
    return mrb_complex_mul(mrb, mrb_complex_new(mrb, rat_float(mrb, x), 0), y);
#else
    return mrb_complex_mul(mrb, mrb_complex_new_value(mrb, x, mrb_fixnum_value(0)), y);
#endif
#endif

  default:
    RAT_COERCE(mrb, x, y, MRB_OPSYM(mul));
    rat_type_error(mrb, y);
  }
}

/*
 * call-seq:
 *   rational * numeric -> rational or numeric
 *
 * Returns the product of rational and numeric. Uses standard rational
 * multiplication: (a/b) * (c/d) = (a*c)/(b*d).
 *
 *   Rational(1, 2) * Rational(2, 3)  #=> Rational(1, 3)
 *   Rational(1, 2) * 3               #=> Rational(3, 2)
 *   Rational(1, 2) * 2.0             #=> 1.0
 */
static mrb_value
rational_mul(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  return mrb_rational_mul(mrb, x, y);
}

#ifdef RAT_BIGINT
static mrb_value
rat_div_b(mrb_state *mrb, mrb_value x, mrb_value y)
{
  mrb_value num, den;

  rat_parts(mrb, y, &num, &den);

  mrb_value a = mrb_bint_mul_n(mrb, rat_numerator(mrb, x), den);
  mrb_value b = mrb_bint_mul_n(mrb, rat_denominator(mrb, x), num);
  return rational_new_b(mrb, a, b);
}
#endif

mrb_value
mrb_rational_div(mrb_state *mrb, mrb_value x, mrb_value y)
{
  switch (mrb_type(y)) {
  case MRB_TT_INTEGER:
#ifdef RAT_BIGINT
    if (RAT_BIGINT_P(x)) return rat_div_b(mrb, x, y);
#endif
    {
      struct mrb_rational *p1 = rat_ptr(mrb, x);
      mrb_int z = mrb_integer(y);
      if (z == 0) mrb_int_zerodiv(mrb);
      if (mrb_int_mul_overflow(p1->denominator, z, &z)) {
        RAT_OVERFLOW(mrb, rat_div_b(mrb, x, y));
      }
      return rational_new_i(mrb, p1->numerator, z);
    }
  case MRB_TT_RATIONAL:
#ifdef RAT_BIGINT
    if (RAT_BIGINT_P(x) || RAT_BIGINT_P(y)) return rat_div_b(mrb, x, y);
#endif
    {
      struct mrb_rational *p1 = rat_ptr(mrb, x);
      struct mrb_rational *p2 = rat_ptr(mrb, y);
      mrb_int a, b;

      if (mrb_int_mul_overflow(p1->numerator, p2->denominator, &a) ||
          mrb_int_mul_overflow(p2->numerator, p1->denominator, &b)) {
        RAT_OVERFLOW(mrb, rat_div_b(mrb, x, y));
      }
      return rational_new_i(mrb, a, b);
    }

#ifdef RAT_BIGINT
  case MRB_TT_BIGINT:
    return rat_div_b(mrb, x, y);
#endif

#ifdef MRB_USE_COMPLEX
  case MRB_TT_COMPLEX:
#ifdef MRB_COMPLEX_FLOAT_ONLY
    return mrb_complex_div(mrb, mrb_complex_new(mrb, rat_float(mrb, x), 0), y);
#else
    return mrb_complex_div(mrb, mrb_complex_new_value(mrb, x, mrb_fixnum_value(0)), y);
#endif
#endif

#ifndef MRB_NO_FLOAT
  case MRB_TT_FLOAT:
    return mrb_float_value(mrb, mrb_div_float(rat_float(mrb, x), mrb_float(y)));
#endif

  default:
    RAT_COERCE(mrb, x, y, MRB_OPSYM(div));
    rat_type_error(mrb, y);
    /* not reached */
    return mrb_nil_value();
  }
}

/*
 * call-seq:
 *   rational / numeric -> rational or numeric
 *   rational.quo(numeric) -> rational or numeric
 *
 * Returns the quotient of rational divided by numeric. Uses standard rational
 * division: (a/b) / (c/d) = (a/b) * (d/c) = (a*d)/(b*c).
 *
 *   Rational(1, 2) / Rational(1, 3)  #=> Rational(3, 2)
 *   Rational(3, 4) / 2               #=> Rational(3, 8)
 *   Rational(1, 2) / 0.5             #=> 1.0
 */
static mrb_value
rational_div(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  return mrb_rational_div(mrb, x, y);
}

mrb_value mrb_int_pow(mrb_state *mrb, mrb_value x, mrb_value y);

/* the parts as normalized Integers */
void
mrb_rational_parts(mrb_state *mrb, mrb_value x, mrb_value *num, mrb_value *den)
{
  *num = rational_numerator(mrb, x);
  *den = rational_denominator(mrb, x);
}

/* (n/d) raised to a whole number, which is exact: the numerator and the
   denominator are raised on their own, and a negative exponent turns the
   fraction over first. mrb_int_pow() is what Integer#** answers with, so a
   result too large to hold ends the same way there as here. */
static mrb_value
rat_pow_int(mrb_state *mrb, mrb_value x, mrb_value e)
{
  mrb_value num = rat_numerator(mrb, x);
  mrb_value den = rat_denominator(mrb, x);
  mrb_bool inverse = FALSE;

  if (mrb_integer_p(e)) {
    mrb_int n = mrb_integer(e);
    if (n == 0) return rational_new_i(mrb, 1, 1);
    if (n < 0) {
      /* -MRB_INT_MIN is not an mrb_int, and nothing survives being raised to
         it anyway */
      if (n == MRB_INT_MIN) rat_overflow(mrb);
      inverse = TRUE;
      e = mrb_int_value(mrb, -n);
    }
  }

  mrb_value a = mrb_int_pow(mrb, num, e);
  mrb_value b = mrb_int_pow(mrb, den, e);
  if (inverse) {
    mrb_value t = a; a = b; b = t;   /* 0 in the numerator becomes 0 below */
  }
  return rational_new(mrb, a, b);
}

mrb_value
mrb_rational_pow(mrb_state *mrb, mrb_value x, mrb_value y)
{
#ifdef MRB_USE_COMPLEX
  if (mrb_type(y) == MRB_TT_COMPLEX) return mrb_complex_pow(mrb, x, y);
#endif
  mrb_value e = y;

  /* a Rational exponent whose denominator is 1 is a whole number */
  if (mrb_type(e) == MRB_TT_RATIONAL) {
    mrb_value d = rat_denominator(mrb, e);
    e = (mrb_integer_p(d) && mrb_integer(d) == 1) ? rat_numerator(mrb, e)
                                                  : mrb_nil_value();
  }
  if (mrb_integer_p(e)
#ifdef MRB_USE_BIGINT
      || mrb_bigint_p(e)
#endif
      ) {
    return rat_pow_int(mrb, x, e);
  }

  if (!mrb_float_p(y) && mrb_type(y) != MRB_TT_RATIONAL) {
    RAT_COERCE(mrb, x, y, MRB_OPSYM(pow));
  }

#ifndef MRB_NO_FLOAT
  double d1 = rat_float(mrb, x);
  double d2 = mrb_as_float(mrb, y);

  /* what is left is an exponent with a fraction in it, and the answer to that
     is a Float, as it is in CRuby */
  return mrb_float_value(mrb, pow(d1, d2));
#else
  mrb_raisef(mrb, E_NOTIMP_ERROR,
             "Rational#** with a fractional exponent needs Float");
  /* not reached */
  return mrb_nil_value();
#endif
}

/*
 * call-seq:
 *   rational ** numeric -> numeric
 *
 * Returns rational raised to the power of numeric. A whole-number exponent
 * gives a Rational, worked out exactly; an exponent with a fraction in it
 * gives a Float.
 *
 *   Rational(1, 2) ** 2          #=> Rational(1, 4)
 *   Rational(3, 7) ** 3          #=> Rational(27, 343)
 *   Rational(2, 3) ** -3         #=> Rational(27, 8)
 *   Rational(4, 1) ** Rational(2, 1) #=> Rational(16, 1)
 *   Rational(4, 1) ** 0.5        #=> 2.0
 */
static mrb_value
rational_pow(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  return mrb_rational_pow(mrb, x, y);
}

/*
 * call-seq:
 *   rational.hash -> integer
 *
 * Returns a hash value for the rational number. Two rationals with
 * the same value will have the same hash value.
 *
 *   Rational(1, 2).hash == Rational(2, 4).hash  #=> true
 */
mrb_value
mrb_rational_hash(mrb_state *mrb, mrb_value rat)
{
  struct mrb_rational *r = rat_ptr(mrb, rat);
  uint32_t hash;

#ifdef RAT_BIGINT
  if (RAT_BIGINT_P(rat)) {
    mrb_value tmp = mrb_bint_hash(mrb, mrb_obj_value(r->b.num));
    uint32_t num_hash = (uint32_t)mrb_integer(tmp);
    tmp = mrb_bint_hash(mrb, mrb_obj_value(r->b.den));
    uint32_t den_hash = (uint32_t)mrb_integer(tmp);
    /* chain rather than XOR, so swapping the halves changes the hash the
       same way the mrb_int path below does */
    hash = mrb_byte_hash((uint8_t*)&num_hash, sizeof(num_hash));
    hash = mrb_byte_hash_step((uint8_t*)&den_hash, sizeof(den_hash), hash);
    return mrb_int_value(mrb, hash);
  }
#endif
  hash = mrb_byte_hash((uint8_t*)&r->numerator, sizeof(mrb_int));
  hash = mrb_byte_hash_step((uint8_t*)&r->denominator, sizeof(mrb_int), hash);
  return mrb_int_value(mrb, hash);
}

/* Compare a/b with c/d, both denominators positive, without forming either
   product, so that no multiplication can overflow. Each round compares the
   two integer parts; where they agree, what is left of each is a proper
   fraction, and the two are compared by their reciprocals, which reverses the
   answer. That is the continued fraction of the two numbers, and it ends
   because the remainders shrink. */
static mrb_int
rat_cmp_frac(mrb_int a, mrb_int b, mrb_int c, mrb_int d)
{
  mrb_int sign = 1;

  for (;;) {
    /* floor division: `a % b` is negative where `a` is, and the remainder a
       continued fraction wants is the one inside [0, b) */
    mrb_int qa = a / b, ra = a % b;
    mrb_int qc = c / d, rc = c % d;

    if (ra < 0) { qa--; ra += b; }
    if (rc < 0) { qc--; rc += d; }
    if (qa != qc) return qa < qc ? -sign : sign;
    if (ra == 0) return rc == 0 ? 0 : -sign;
    if (rc == 0) return sign;
    /* every value is positive from here on */
    a = b; b = ra;
    c = d; d = rc;
    sign = -sign;
  }
}

#ifdef RAT_BIGINT
/* The bigint spelling of the same comparison, for a rational that carries
   RAT_BIGINT or a right-hand side that does. */
static mrb_int
rational_cmp_b(mrb_state *mrb, mrb_value x, mrb_value y)
{
  mrb_value n1 = rat_numerator(mrb, x);
  mrb_value d1 = rat_denominator(mrb, x);
  mrb_value n2, d2;

  rat_parts(mrb, y, &n2, &d2);
  /* both denominators are positive, so cross-multiplying keeps the direction */
  return mrb_bint_cmp(mrb, mrb_bint_mul_n(mrb, n1, d2),
                      mrb_bint_mul_n(mrb, n2, d1));
}
#endif

/*
 * call-seq:
 *   rational.__cmp(other) -> -1, 0, 1 or false
 *
 * The exact half of Rational#<=>: an Integer or another Rational is answered
 * here without a Float in the way, so that the answer survives a numerator
 * that a Float cannot hold and a build carrying no Float at all. Anything
 * else answers false, and Rational#<=> takes it from there.
 */
static mrb_value
rational_cmp(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  mrb_int result;

  switch (mrb_type(y)) {
  case MRB_TT_INTEGER:
  case MRB_TT_RATIONAL:
#ifdef MRB_USE_BIGINT
  case MRB_TT_BIGINT:
#endif
    break;
  default:
    return mrb_false_value();
  }

#ifdef RAT_BIGINT
  if (RAT_BIGINT_P(x) || mrb_type(y) == MRB_TT_BIGINT ||
      (mrb_type(y) == MRB_TT_RATIONAL && RAT_BIGINT_P(y))) {
    result = rational_cmp_b(mrb, x, y);
  }
  else
#endif
  {
    struct mrb_rational *p1 = rat_ptr(mrb, x);
    mrb_int n1 = p1->numerator, d1 = p1->denominator;
    mrb_int n2, d2, a, b;

    if (mrb_type(y) == MRB_TT_RATIONAL) {
      struct mrb_rational *p2 = rat_ptr(mrb, y);
      n2 = p2->numerator;
      d2 = p2->denominator;
    }
    else {
      n2 = mrb_integer(y);
      d2 = 1;
    }
    if (mrb_int_mul_overflow(n1, d2, &a) || mrb_int_mul_overflow(n2, d1, &b)) {
      result = rat_cmp_frac(n1, d1, n2, d2);
    }
    else {
      result = a < b ? -1 : (a > b ? 1 : 0);
    }
  }
  return mrb_int_value(mrb, result);
}

/* ---------------------------*/
static const mrb_mt_entry rational_rom_entries[] = {
  MRB_MT_ENTRY(rational_numerator,   MRB_SYM(numerator), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(rational_denominator, MRB_SYM(denominator), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_rational_to_i,    MRB_SYM(to_i),     MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_obj_itself,       MRB_SYM(to_r),     MRB_ARGS_NONE()),  /* Returns self - already a rational */
  MRB_MT_ENTRY(rational_negative_p,  MRB_SYM_Q(negative), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(rational_eq,          MRB_OPSYM(eq), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(rational_cmp,         MRB_SYM(__cmp), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(rational_minus,       MRB_OPSYM(minus),  MRB_ARGS_NONE()),
  MRB_MT_ENTRY(rational_add,         MRB_OPSYM(add), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(rational_sub,         MRB_OPSYM(sub), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(rational_mul,         MRB_OPSYM(mul), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(rational_div,         MRB_OPSYM(div), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(rational_div,         MRB_SYM(quo), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(rational_pow,         MRB_OPSYM(pow), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(mrb_rational_hash,    MRB_SYM(hash),     MRB_ARGS_NONE()),
#ifndef MRB_NO_FLOAT
  MRB_MT_ENTRY(mrb_rational_to_f,   MRB_SYM(to_f),     MRB_ARGS_NONE()),
#endif
};

void mrb_mruby_rational_gem_init(mrb_state *mrb)
{
  struct RClass *rat = mrb_define_class_id(mrb, MRB_SYM(Rational), mrb_class_get_id(mrb, MRB_SYM(Numeric)));
  MRB_SET_INSTANCE_TT(rat, MRB_TT_RATIONAL);
  MRB_UNDEF_ALLOCATOR(rat);
  mrb_undef_class_method_id(mrb, rat, MRB_SYM(new));
  MRB_MT_INIT_ROM(mrb, rat, rational_rom_entries);
  mrb_define_method_id(mrb, mrb->integer_class, MRB_SYM(to_r), int_to_r, MRB_ARGS_NONE());
  mrb_define_method_id(mrb, mrb->nil_class, MRB_SYM(to_r), nil_to_r, MRB_ARGS_NONE());
  mrb_define_method_id(mrb, mrb->string_class, MRB_SYM(to_r), str_to_r, MRB_ARGS_NONE());
  mrb_define_module_function_id(mrb, mrb->kernel_module, MRB_SYM(Rational), rational_m, MRB_ARGS_REQ(1)|MRB_ARGS_OPT(1)|MRB_ARGS_KEY(1, 0));
#ifndef MRB_NO_FLOAT
  mrb_define_method_id(mrb, mrb->float_class, MRB_SYM(to_r), float_to_r, MRB_ARGS_NONE());
  mrb_define_method_id(mrb, mrb->float_class, MRB_SYM(__half_ulp), float_half_ulp, MRB_ARGS_NONE());
#endif
}

void
mrb_mruby_rational_gem_final(mrb_state* mrb)
{
}
