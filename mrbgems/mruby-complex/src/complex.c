#include <mruby.h>
#include <mruby/class.h>
#include <mruby/error.h>
#include <mruby/numeric.h>
#include <mruby/string.h>
#include <mruby/internal.h>

#ifdef MRB_NO_FLOAT
# error Complex conflicts with 'MRB_NO_FLOAT' configuration
#endif

#ifdef MRB_USE_FLOAT32
#define F(x) x##f
#else
#define F(x) x
#endif

#ifdef MRB_USE_RATIONAL
mrb_value mrb_rational_to_i(mrb_state *mrb, mrb_value self);
#endif

/* A Complex answers with the parts it was given.  Two Floats stay the two
   mrb_float they always were; any other pair from the numeric tower is held
   as two mrb_value, with COMP_VALUE on the object saying which half of the
   union is live.  MRB_COMPLEX_FLOAT_ONLY compiles the value half away and
   coerces every part through Float on the way in, which is this gem's
   historical behavior. */
struct mrb_complex {
  union {
    struct {
      mrb_float real;
      mrb_float imaginary;
    } f;
#ifndef MRB_COMPLEX_FLOAT_ONLY
    struct {
      mrb_value real;
      mrb_value imaginary;
    } v;
#endif
  };
};

#ifndef MRB_COMPLEX_FLOAT_ONLY
#define COMP_VALUE 1
#define COMP_VALUE_P(cpx) (mrb_obj_ptr(cpx)->flags & COMP_VALUE)
#else
#define COMP_VALUE_P(cpx) FALSE
#endif

#ifdef MRB_COMPLEX_INDIRECT

struct RComplex {
  MRB_OBJECT_HEADER;
  struct mrb_complex *p;
};

static struct mrb_complex*
complex_ptr(mrb_state *mrb, mrb_value v)
{
  struct RComplex *r = (struct RComplex*)mrb_obj_ptr(v);

  if (!r->p) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "uninitialized complex");
  }
  return r->p;
}

#else
#define COMPLEX_INLINE
struct RComplex {
  MRB_OBJECT_HEADER;
  struct mrb_complex r;
};
#define complex_ptr(mrb, v) (&((struct RComplex*)mrb_obj_ptr(v))->r)
#endif

mrb_static_assert_object_size(struct RComplex);

static struct RBasic*
complex_alloc(mrb_state *mrb, struct RClass *c, struct mrb_complex **p)
{
  struct RComplex *s;
  s = MRB_OBJ_ALLOC(mrb, MRB_TT_COMPLEX, c);
#ifdef COMPLEX_INLINE
  *p = &s->r;
#else
  *p = s->p = (struct mrb_complex*)mrb_malloc(mrb, sizeof(struct mrb_complex));
#endif
  return (struct RBasic*)s;
}

/* Both parts as floats, whichever half of the union is live. */
static mrb_float
comp_float_real(mrb_state *mrb, mrb_value cpx)
{
  struct mrb_complex *p = complex_ptr(mrb, cpx);
#ifndef MRB_COMPLEX_FLOAT_ONLY
  if (COMP_VALUE_P(cpx)) return mrb_as_float(mrb, p->v.real);
#endif
  return p->f.real;
}

static mrb_float
comp_float_imaginary(mrb_state *mrb, mrb_value cpx)
{
  struct mrb_complex *p = complex_ptr(mrb, cpx);
#ifndef MRB_COMPLEX_FLOAT_ONLY
  if (COMP_VALUE_P(cpx)) return mrb_as_float(mrb, p->v.imaginary);
#endif
  return p->f.imaginary;
}

/* Both parts as values: what #real and #imaginary answer. */
static mrb_value
part_real(mrb_state *mrb, mrb_value cpx)
{
  struct mrb_complex *p = complex_ptr(mrb, cpx);
#ifndef MRB_COMPLEX_FLOAT_ONLY
  if (COMP_VALUE_P(cpx)) return p->v.real;
#endif
  return mrb_float_value(mrb, p->f.real);
}

static mrb_value
part_imaginary(mrb_state *mrb, mrb_value cpx)
{
  struct mrb_complex *p = complex_ptr(mrb, cpx);
#ifndef MRB_COMPLEX_FLOAT_ONLY
  if (COMP_VALUE_P(cpx)) return p->v.imaginary;
#endif
  return mrb_float_value(mrb, p->f.imaginary);
}

void
mrb_complex_get(mrb_state *mrb, mrb_value cpx, mrb_float *r, mrb_float *i)
{
  *r = comp_float_real(mrb, cpx);
  *i = comp_float_imaginary(mrb, cpx);
}

mrb_value
mrb_complex_new(mrb_state *mrb, mrb_float real, mrb_float imaginary)
{
  struct RClass *c = mrb_class_get_id(mrb, MRB_SYM(Complex));
  struct mrb_complex *p;
  struct RBasic *comp = complex_alloc(mrb, c, &p);
  p->f.real = real;
  p->f.imaginary = imaginary;
  comp->frozen = 1;

  return mrb_obj_value(comp);
}

#define complex_new(mrb, real, imag) mrb_complex_new(mrb, real, imag)

/* The set a part can be: the numeric tower as this build has it, minus
   Complex itself and Float, which has its own storage. */
static mrb_bool
part_exact_type_p(mrb_value v)
{
  switch (mrb_type(v)) {
  case MRB_TT_INTEGER:
#ifdef MRB_USE_BIGINT
  case MRB_TT_BIGINT:
#endif
#ifdef MRB_USE_RATIONAL
  case MRB_TT_RATIONAL:
#endif
    return TRUE;
  default:
    return FALSE;
  }
}

/* Equality on the closed set a part can be.  Every pair lands on an exact
   C comparison; nothing here calls back into Ruby. */
static mrb_noinline mrb_bool
part_eq(mrb_state *mrb, mrb_value a, mrb_value b)
{
#ifdef MRB_USE_RATIONAL
  if (mrb_type(a) == MRB_TT_RATIONAL) return mrb_rational_eq(mrb, a, b);
  if (mrb_type(b) == MRB_TT_RATIONAL) return mrb_rational_eq(mrb, b, a);
#endif
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(a)) return mrb_bint_cmp(mrb, a, b) == 0;
  if (mrb_bigint_p(b)) return mrb_bint_cmp(mrb, b, a) == 0;
#endif
  if (mrb_float_p(a)) {
    if (mrb_float_p(b)) return mrb_float(a) == mrb_float(b);
    return mrb_int_float_cmp(mrb_integer(b), mrb_float(a)) == 0;
  }
  if (mrb_float_p(b)) return mrb_int_float_cmp(mrb_integer(a), mrb_float(b)) == 0;
  return mrb_integer(a) == mrb_integer(b);
}

#define part_zero_p(mrb, v) part_eq(mrb, v, mrb_fixnum_value(0))

#ifndef MRB_COMPLEX_FLOAT_ONLY

/* A member of the tower passes through as itself; everything else keeps its
   old answer, a coercion through Float.  For a Complex argument that is its
   real part when the imaginary part is zero and a RangeError otherwise. */
static mrb_value
part_coerce(mrb_state *mrb, mrb_value v)
{
  if (part_exact_type_p(v) || mrb_float_p(v)) return v;
  return mrb_float_value(mrb, mrb_as_float(mrb, v));
}

mrb_value
mrb_complex_new_value(mrb_state *mrb, mrb_value real, mrb_value imaginary)
{
  if (mrb_float_p(real) && mrb_float_p(imaginary)) {
    return mrb_complex_new(mrb, mrb_float(real), mrb_float(imaginary));
  }

  struct RClass *c = mrb_class_get_id(mrb, MRB_SYM(Complex));
  struct mrb_complex *p;
  struct RBasic *comp = complex_alloc(mrb, c, &p);
  comp->flags |= COMP_VALUE;
  p->v.real = real;
  p->v.imaginary = imaginary;
  comp->frozen = 1;

  return mrb_obj_value(comp);
}

int
mrb_complex_mark(mrb_state *mrb, struct RBasic *comp)
{
  if (!(comp->flags & COMP_VALUE)) return 0;

  struct mrb_complex *p;
#ifdef COMPLEX_INLINE
  p = &((struct RComplex*)comp)->r;
#else
  p = ((struct RComplex*)comp)->p;
  if (!p) return 0;
#endif
  int children = 0;
  if (!mrb_immediate_p(p->v.real)) {
    mrb_gc_mark(mrb, mrb_basic_ptr(p->v.real));
    children++;
  }
  if (!mrb_immediate_p(p->v.imaginary)) {
    mrb_gc_mark(mrb, mrb_basic_ptr(p->v.imaginary));
    children++;
  }
  return children;
}

#endif /* MRB_COMPLEX_FLOAT_ONLY */

/* A Complex of any two parts */
static mrb_value
comp_new_parts(mrb_state *mrb, mrb_value real, mrb_value imaginary)
{
#ifdef MRB_COMPLEX_FLOAT_ONLY
  mrb_float r = mrb_as_float(mrb, real);
  return complex_new(mrb, r, mrb_as_float(mrb, imaginary));
#else
  real = part_coerce(mrb, real);
  return mrb_complex_new_value(mrb, real, part_coerce(mrb, imaginary));
#endif
}

/*
 * call-seq:
 *   complex.real -> numeric
 *
 * Returns the real part of the complex number, in the class it was
 * given as.
 *
 *   Complex(3, 4).real    #=> 3
 *   Complex(-1.5).real    #=> -1.5
 */
static mrb_value
complex_real(mrb_state *mrb, mrb_value self)
{
  return part_real(mrb, self);
}

/*
 * call-seq:
 *   complex.imaginary -> numeric
 *   complex.imag      -> numeric
 *
 * Returns the imaginary part of the complex number, in the class it was
 * given as.
 *
 *   Complex(3, 4).imaginary  #=> 4
 *   Complex(5).imag          #=> 0
 */
static mrb_value
complex_imaginary(mrb_state *mrb, mrb_value self)
{
  return part_imaginary(mrb, self);
}

/*
 * call-seq:
 *   Complex.rectangular(real, imag = 0) -> complex
 *   Complex.rect(real, imag = 0)        -> complex
 *
 * Returns a complex number with the given real and imaginary parts.
 * The imaginary part defaults to 0 if not specified.
 *
 *   Complex.rectangular(1, 2)  #=> (1+2i)
 *   Complex.rect(3)            #=> (3+0i)
 *   Complex.rect(1, -1)        #=> (1-1i)
 */
static mrb_value
complex_s_rect(mrb_state *mrb, mrb_value self)
{
  mrb_value real, imaginary = mrb_fixnum_value(0);

  mrb_get_args(mrb, "o|o", &real, &imaginary);
  return comp_new_parts(mrb, real, imaginary);
}

/* The Integer this float is, by the rules #to_i has always used. */
static mrb_value
complex_float_to_i(mrb_state *mrb, mrb_value self, mrb_float f)
{
  mrb_check_num_exact(mrb, f);
#ifdef MRB_USE_BIGINT
  if (!FIXABLE_FLOAT(f)) {
    return mrb_bint_new_float(mrb, f);
  }
#else
  if (!FIXABLE_FLOAT(f)) {
    mrb_raisef(mrb, E_RANGE_ERROR, "can't convert %v into Integer", self);
  }
#endif
  return mrb_int_value(mrb, (mrb_int)f);
}

/*
 * call-seq:
 *   complex.to_f -> float
 *
 * Returns the real part of the complex number as a float.
 * Raises RangeError if the imaginary part is not zero.
 *
 *   Complex(3, 0).to_f  #=> 3.0
 *   Complex(3, 4).to_f  #=> RangeError: can't convert (3+4i) into Float
 */
mrb_value
mrb_complex_to_f(mrb_state *mrb, mrb_value self)
{
#ifndef MRB_COMPLEX_FLOAT_ONLY
  if (COMP_VALUE_P(self)) {
    struct mrb_complex *p = complex_ptr(mrb, self);

    if (!part_zero_p(mrb, p->v.imaginary)) {
      mrb_raisef(mrb, E_RANGE_ERROR, "can't convert %v into Float", self);
    }
    return mrb_float_value(mrb, mrb_as_float(mrb, p->v.real));
  }
#endif
  struct mrb_complex *p = complex_ptr(mrb, self);

  if (p->f.imaginary != 0) {
    mrb_raisef(mrb, E_RANGE_ERROR, "can't convert %v into Float", self);
  }

  return mrb_float_value(mrb, p->f.real);
}

/*
 * call-seq:
 *   complex.to_i -> integer
 *
 * Returns the real part of the complex number as an integer.
 * Raises RangeError if the imaginary part is not zero.
 *
 *   Complex(3, 0).to_i  #=> 3
 *   Complex(3, 4).to_i  #=> RangeError: can't convert (3+4i) into Integer
 */
mrb_value
mrb_complex_to_i(mrb_state *mrb, mrb_value self)
{
#ifndef MRB_COMPLEX_FLOAT_ONLY
  if (COMP_VALUE_P(self)) {
    struct mrb_complex *p = complex_ptr(mrb, self);

    if (!part_zero_p(mrb, p->v.imaginary)) {
      mrb_raisef(mrb, E_RANGE_ERROR, "can't convert %v into Integer", self);
    }
    switch (mrb_type(p->v.real)) {
    case MRB_TT_INTEGER:
#ifdef MRB_USE_BIGINT
    case MRB_TT_BIGINT:
#endif
      return p->v.real;
#ifdef MRB_USE_RATIONAL
    case MRB_TT_RATIONAL:
      return mrb_rational_to_i(mrb, p->v.real);
#endif
    default:
      return complex_float_to_i(mrb, self, mrb_float(p->v.real));
    }
  }
#endif
  struct mrb_complex *p = complex_ptr(mrb, self);

  if (p->f.imaginary != 0) {
    mrb_raisef(mrb, E_RANGE_ERROR, "can't convert %v into Integer", self);
  }
  return complex_float_to_i(mrb, self, p->f.real);
}

mrb_bool
mrb_complex_eq(mrb_state *mrb, mrb_value x, mrb_value y)
{
  if (mrb_type(y) == MRB_TT_COMPLEX) {
    if (!COMP_VALUE_P(x) && !COMP_VALUE_P(y)) {
      struct mrb_complex *p1 = complex_ptr(mrb, x), *p2 = complex_ptr(mrb, y);
      return p1->f.real == p2->f.real && p1->f.imaginary == p2->f.imaginary;
    }
    return part_eq(mrb, part_real(mrb, x), part_real(mrb, y)) &&
           part_eq(mrb, part_imaginary(mrb, x), part_imaginary(mrb, y));
  }
  /* not `y == x` for a number, which comes back here */
  if (part_exact_type_p(y) || mrb_float_p(y)) {
    if (!part_zero_p(mrb, part_imaginary(mrb, x))) return FALSE;
    if (COMP_VALUE_P(x)) return part_eq(mrb, part_real(mrb, x), y);
    /* two Float parts compare as Floats, as in CRuby */
    return comp_float_real(mrb, x) == mrb_as_float(mrb, y);
  }
  return mrb_equal(mrb, y, x);
}

/*
 * call-seq:
 *   complex == object -> true or false
 *
 * Returns true if complex equals object. Two complex numbers are equal
 * if their real and imaginary parts are equal.
 *
 *   Complex(1, 2) == Complex(1, 2)  #=> true
 *   Complex(1, 2) == Complex(2, 1)  #=> false
 *   Complex(1, 0) == 1              #=> true
 */
static mrb_value
complex_eq(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  return mrb_bool_value(mrb_complex_eq(mrb, x, y));
}

#ifndef MRB_COMPLEX_FLOAT_ONLY
static mrb_bool
part_eql(mrb_state *mrb, mrb_value a, mrb_value b)
{
  if (mrb_type(a) != mrb_type(b)) return FALSE;
  return part_eq(mrb, a, b);
}

/*
 * call-seq:
 *   complex.eql?(object) -> true or false
 *
 * Returns true if object is a Complex whose parts are of the same classes
 * and equal.  `==` converts across part classes; `eql?` must not, because
 * #hash keys each part by its class as well as its value.
 *
 *   Complex(1, 2).eql?(Complex(1, 2))      #=> true
 *   Complex(1, 2).eql?(Complex(1.0, 2.0))  #=> false
 */
static mrb_value
complex_eql(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);

  if (mrb_type(y) != MRB_TT_COMPLEX) return mrb_false_value();
  return mrb_bool_value(part_eql(mrb, part_real(mrb, x), part_real(mrb, y)) &&
                        part_eql(mrb, part_imaginary(mrb, x), part_imaginary(mrb, y)));
}

static mrb_value
complex_op_value(mrb_state *mrb, mrb_value x, mrb_value y, char op)
{
  mrb_value ar = part_real(mrb, x);
  mrb_value ai = part_imaginary(mrb, x);

  if (mrb_type(y) != MRB_TT_COMPLEX) {
    /* part-wise, not the four-product formula with a zero imaginary part:
       multiplying an Integer part by that zero would answer in whatever
       class the other side's arithmetic returns, not the part's own */
    mrb_value s = part_coerce(mrb, y);

    switch (op) {
    case '+':
      return mrb_complex_new_value(mrb, mrb_num_add(mrb, ar, s), ai);
    case '-':
      return mrb_complex_new_value(mrb, mrb_num_sub(mrb, ar, s), ai);
    default: /* '*' */
      return mrb_complex_new_value(mrb, mrb_num_mul(mrb, ar, s), mrb_num_mul(mrb, ai, s));
    }
  }

  mrb_value br = part_real(mrb, y);
  mrb_value bi = part_imaginary(mrb, y);

  switch (op) {
  case '+':
    return mrb_complex_new_value(mrb, mrb_num_add(mrb, ar, br), mrb_num_add(mrb, ai, bi));
  case '-':
    return mrb_complex_new_value(mrb, mrb_num_sub(mrb, ar, br), mrb_num_sub(mrb, ai, bi));
  default: /* '*' */
    {
      mrb_value r = mrb_num_sub(mrb, mrb_num_mul(mrb, ar, br), mrb_num_mul(mrb, ai, bi));
      mrb_value i = mrb_num_add(mrb, mrb_num_mul(mrb, ar, bi), mrb_num_mul(mrb, ai, br));
      return mrb_complex_new_value(mrb, r, i);
    }
  }
}

/* A pair of float-form operands takes the float arms below; anything
   holding a value form goes part-wise through the tower's own dispatch. */
#define COMP_OP_VALUE_P(x, y) \
  (COMP_VALUE_P(x) || (mrb_type(y) == MRB_TT_COMPLEX && COMP_VALUE_P(y)))
#endif /* MRB_COMPLEX_FLOAT_ONLY */

static mrb_value
complex_op(mrb_state *mrb, mrb_value x, mrb_value y, char op)
{
#ifndef MRB_COMPLEX_FLOAT_ONLY
  if (COMP_OP_VALUE_P(x, y)) {
    return complex_op_value(mrb, x, y, op);
  }
#endif
  struct mrb_complex *p1 = complex_ptr(mrb, x);
  mrb_float r, i;

  switch (mrb_type(y)) {
  case MRB_TT_COMPLEX: {
    struct mrb_complex *p2 = complex_ptr(mrb, y);
    r = p2->f.real;
    i = p2->f.imaginary;
    break;
  }
  default: {
    r = mrb_as_float(mrb, y);
    i = 0;
    break;
  }
  }

  switch (op) {
  case '+':
    return mrb_complex_new(mrb, p1->f.real + r, p1->f.imaginary + i);
  case '-':
    return mrb_complex_new(mrb, p1->f.real - r, p1->f.imaginary - i);
  case '*':
    return mrb_complex_new(mrb, p1->f.real * r - p1->f.imaginary * i, p1->f.real * i + p1->f.imaginary * r);
  }
  return mrb_nil_value(); /* should not happen */
}

mrb_value
mrb_complex_add(mrb_state *mrb, mrb_value x, mrb_value y)
{
  return complex_op(mrb, x, y, '+');
}

/*
 * call-seq:
 *   complex + numeric -> complex
 *
 * Returns the sum of complex and numeric. If numeric is a complex number,
 * adds both real and imaginary parts. If numeric is real, adds only to
 * the real part.
 *
 *   Complex(1, 2) + Complex(3, 4)  #=> (4+6i)
 *   Complex(1, 2) + 3              #=> (4+2i)
 */
static mrb_value
complex_add(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  return mrb_complex_add(mrb, x, y);
}

mrb_value
mrb_complex_sub(mrb_state *mrb, mrb_value x, mrb_value y)
{
  return complex_op(mrb, x, y, '-');
}

/*
 * call-seq:
 *   complex - numeric -> complex
 *
 * Returns the difference of complex and numeric. If numeric is a complex number,
 * subtracts both real and imaginary parts. If numeric is real, subtracts only
 * from the real part.
 *
 *   Complex(5, 6) - Complex(1, 2)  #=> (4+4i)
 *   Complex(5, 6) - 2              #=> (3+6i)
 */
static mrb_value
complex_sub(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  return mrb_complex_sub(mrb, x, y);
}

mrb_value
mrb_complex_mul(mrb_state *mrb, mrb_value x, mrb_value y)
{
  return complex_op(mrb, x, y, '*');
}

/*
 * call-seq:
 *   complex * numeric -> complex
 *
 * Returns the product of complex and numeric. Uses the standard complex
 * multiplication formula: (a+bi) * (c+di) = (ac-bd) + (ad+bc)i
 *
 *   Complex(1, 2) * Complex(3, 4)  #=> (-5+10i)
 *   Complex(1, 2) * 3              #=> (3+6i)
 */
static mrb_value
complex_mul(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  return mrb_complex_mul(mrb, x, y);
}

#ifndef MRB_COMPLEX_FLOAT_ONLY
static mrb_bool
comp_no_float_parts_p(mrb_state *mrb, mrb_value cpx)
{
  if (!COMP_VALUE_P(cpx)) return FALSE;
  struct mrb_complex *p = complex_ptr(mrb, cpx);
  return !mrb_float_p(p->v.real) && !mrb_float_p(p->v.imaginary);
}
#endif

#if !defined(MRB_COMPLEX_FLOAT_ONLY) && defined(MRB_USE_RATIONAL)
/* Exact division of two parts: what Integer#quo answers, folded back to an
   Integer when the quotient has denominator 1, the way every part of an
   exact quotient reads in CRuby. */
static mrb_value
part_quo(mrb_state *mrb, mrb_value a, mrb_value b)
{
  return mrb_rational_canonicalize(mrb, mrb_rational_div(mrb, mrb_as_rational(mrb, a), b));
}

/* One part divided by an exact real scalar: a Float part divides as a
   float, an exact part quotients exactly, the way CRuby's f_divide runs
   quo over each part and canonicalizes its scalar arm. */
static mrb_value
part_quo_scalar(mrb_state *mrb, mrb_value part, mrb_value rhs)
{
  if (mrb_float_p(part)) {
    return mrb_float_value(mrb, mrb_div_float(mrb_float(part), mrb_as_float(mrb, rhs)));
  }
  return part_quo(mrb, part, rhs);
}

/* A complex divisor stays exact only while no float is anywhere in it, the
   same condition CRuby's f_divide asks before it skips canonicalization. */
static mrb_bool
comp_div_exact_p(mrb_state *mrb, mrb_value x, mrb_value rhs)
{
  return comp_no_float_parts_p(mrb, x) && comp_no_float_parts_p(mrb, rhs);
}

static mrb_value
complex_div_exact(mrb_state *mrb, mrb_value x, mrb_value rhs)
{
  mrb_value ar = part_real(mrb, x);
  mrb_value ai = part_imaginary(mrb, x);

  mrb_value br = part_real(mrb, rhs);
  mrb_value bi = part_imaginary(mrb, rhs);
  /* multiply through by the conjugate; with exact parts there is no
     rounding for the float arm's r-scaling to save */
  mrb_value n = mrb_num_add(mrb, mrb_num_mul(mrb, br, br), mrb_num_mul(mrb, bi, bi));
  if (part_zero_p(mrb, n)) mrb_int_zerodiv(mrb);
  mrb_value zr = mrb_num_add(mrb, mrb_num_mul(mrb, ar, br), mrb_num_mul(mrb, ai, bi));
  mrb_value zi = mrb_num_sub(mrb, mrb_num_mul(mrb, ai, br), mrb_num_mul(mrb, ar, bi));
  return mrb_complex_new_value(mrb, part_quo(mrb, zr, n), part_quo(mrb, zi, n));
}
#endif /* !MRB_COMPLEX_FLOAT_ONLY && MRB_USE_RATIONAL */

/* Whether a divisor is a zero with no Float in it, which raises; a Float zero
   divides to an infinity or NaN.  MRB_COMPLEX_FLOAT_ONLY has lost the class of
   a part, and raises for any Complex zero. */
static mrb_bool
comp_div_zero_p(mrb_state *mrb, mrb_value rhs)
{
#ifndef MRB_COMPLEX_FLOAT_ONLY
  if (mrb_type(rhs) == MRB_TT_COMPLEX) {
    return comp_div_zero_p(mrb, part_real(mrb, rhs)) &&
           comp_div_zero_p(mrb, part_imaginary(mrb, rhs));
  }
  return part_exact_type_p(rhs) && part_zero_p(mrb, rhs);
#else
  if (mrb_type(rhs) == MRB_TT_COMPLEX) {
    return comp_float_real(mrb, rhs) == 0.0 && comp_float_imaginary(mrb, rhs) == 0.0;
  }
#ifdef MRB_USE_RATIONAL
  if (mrb_type(rhs) == MRB_TT_RATIONAL) {
    return mrb_rational_eq(mrb, rhs, mrb_fixnum_value(0));
  }
#endif
  return mrb_integer_p(rhs) && mrb_integer(rhs) == 0;
#endif
}

mrb_value
mrb_complex_div(mrb_state *mrb, mrb_value self, mrb_value rhs)
{
#if !defined(MRB_COMPLEX_FLOAT_ONLY) && defined(MRB_USE_RATIONAL)
  /* The class check is runtime, not compile-time, because mrbtest runs each
     gem's tests in a state that initializes only its declared dependencies;
     without Rational the quotient falls to the float arms, the same answer
     Integer#quo gives there. */
  if (mrb_type(rhs) != MRB_TT_COMPLEX) {
    if (COMP_VALUE_P(self) && part_exact_type_p(rhs) &&
        mrb_class_defined_id(mrb, MRB_SYM(Rational))) {
      if (part_zero_p(mrb, rhs)) mrb_int_zerodiv(mrb);
      return mrb_complex_new_value(mrb,
                                   part_quo_scalar(mrb, part_real(mrb, self), rhs),
                                   part_quo_scalar(mrb, part_imaginary(mrb, self), rhs));
    }
  }
  else if (comp_div_exact_p(mrb, self, rhs) &&
           mrb_class_defined_id(mrb, MRB_SYM(Rational))) {
    return complex_div_exact(mrb, self, rhs);
  }
#endif
  mrb_float ar = comp_float_real(mrb, self);
  mrb_float ai = comp_float_imaginary(mrb, self);
  mrb_float r, den;

  if (mrb_type(rhs) != MRB_TT_COMPLEX) {
#ifndef MRB_COMPLEX_FLOAT_ONLY
    /* two Float parts take any zero, as Float#/ does */
    if (COMP_VALUE_P(self))
#endif
    if (comp_div_zero_p(mrb, rhs)) mrb_int_zerodiv(mrb);
    mrb_float f = mrb_as_float(mrb, rhs);
    return complex_new(mrb, mrb_div_float(ar, f), mrb_div_float(ai, f));
  }

  if (comp_div_zero_p(mrb, rhs)) mrb_int_zerodiv(mrb);
  mrb_float br = comp_float_real(mrb, rhs);
  mrb_float bi = comp_float_imaginary(mrb, rhs);

  /* mrb_div_float(): a zero divisor (both parts zero) is NaN, as
     elsewhere, without a C division by zero */
  if (F(fabs)(br) > F(fabs)(bi)) {
    r = bi / br;
    den = br + r * bi;
    return complex_new(mrb, mrb_div_float(ar + ai * r, den), mrb_div_float(ai - ar * r, den));
  }
  r = mrb_div_float(br, bi);
  den = bi + r * br;
  return complex_new(mrb, mrb_div_float(ar * r + ai, den), mrb_div_float(ai * r - ar, den));
}

/*
 * call-seq:
 *   complex / numeric -> complex
 *   complex.quo(numeric) -> complex
 *
 * Returns the quotient of complex divided by numeric. With no Float
 * anywhere in it the quotient is exact; otherwise it divides with the
 * standard float algorithm.
 *
 *   Complex(10, 5) / Complex(2, 1)  #=> (5+0i)
 *   Complex(6, 4) / 2               #=> (3+2i)
 */
static mrb_value
complex_div(mrb_state *mrb, mrb_value x)
{
  mrb_value y = mrb_get_arg1(mrb);
  return mrb_complex_div(mrb, x, y);
}

#ifndef MRB_COMPLEX_FLOAT_ONLY
/* One part's contribution to #hash.  Keyed by class as well as value, the
   same distinction #eql? draws; both float zeros hash as one key because
   0.0 and -0.0 are eql?. */
static uint32_t
part_hash32(mrb_state *mrb, mrb_value v)
{
  switch (mrb_type(v)) {
  case MRB_TT_INTEGER:
    {
      mrb_int i = mrb_integer(v);
      return mrb_byte_hash((uint8_t*)&i, sizeof(i));
    }
#ifdef MRB_USE_BIGINT
  case MRB_TT_BIGINT:
    return (uint32_t)mrb_integer(mrb_bint_hash(mrb, v));
#endif
#ifdef MRB_USE_RATIONAL
  case MRB_TT_RATIONAL:
    return (uint32_t)mrb_integer(mrb_rational_hash(mrb, v));
#endif
  default:
    {
      mrb_float f = mrb_float(v);
      if (f == 0.0) f = 0.0;
      return mrb_byte_hash((uint8_t*)&f, sizeof(f));
    }
  }
}
#endif

/*
 * call-seq:
 *   complex.hash -> integer
 *
 * Returns a hash value for the complex number. Two complex numbers with
 * eql? parts will have the same hash value.
 *
 *   Complex(1, 2).hash == Complex(1, 2).hash  #=> true
 */
static mrb_value
complex_hash(mrb_state *mrb, mrb_value cpx)
{
  uint32_t hash;
#ifndef MRB_COMPLEX_FLOAT_ONLY
  if (COMP_VALUE_P(cpx)) {
    struct mrb_complex *c = complex_ptr(mrb, cpx);
    uint32_t hr = part_hash32(mrb, c->v.real);
    uint32_t hi = part_hash32(mrb, c->v.imaginary);
    hash = mrb_byte_hash((uint8_t*)&hr, sizeof(hr));
    hash = mrb_byte_hash_step((uint8_t*)&hi, sizeof(hi), hash);
    return mrb_int_value(mrb, hash);
  }
#endif
  struct mrb_complex *c = complex_ptr(mrb, cpx);
  /* -0.0 == 0.0, and Float#eql? agrees, so the two must hash alike */
  mrb_float fr = c->f.real;
  mrb_float fi = c->f.imaginary;
  if (fr == 0.0) fr = 0.0;
  if (fi == 0.0) fi = 0.0;
  hash = mrb_byte_hash((uint8_t*)&fr, sizeof(mrb_float));
  hash = mrb_byte_hash_step((uint8_t*)&fi, sizeof(mrb_float), hash);
  return mrb_int_value(mrb, hash);
}

/*
 * call-seq:
 *   nil.to_c -> complex
 *
 * Returns Complex(0, 0).
 *
 *   nil.to_c  #=> (0+0i)
 */
static mrb_value
nil_to_c(mrb_state *mrb, mrb_value self)
{
  return comp_new_parts(mrb, mrb_fixnum_value(0), mrb_fixnum_value(0));
}

static mrb_value
complex_one(mrb_state *mrb)
{
  return comp_new_parts(mrb, mrb_fixnum_value(1), mrb_fixnum_value(0));
}

#if defined(MRB_USE_BIGINT) && !defined(MRB_COMPLEX_FLOAT_ONLY)
/* Integer#** refuses a result past a million bits ("exponent too large").
   Exact parts grow the same way under repeated multiplying, a bit or more
   per unit of the exponent, so they are held to the same size here: without
   it a large exponent multiplies ever longer integers for good. */
#define COMPLEX_POW_MAX_BYTES (1000000 / 8)

static void
complex_pow_check(mrb_state *mrb, mrb_value z)
{
  if (mrb_type(z) != MRB_TT_COMPLEX || !COMP_VALUE_P(z)) return;

  struct mrb_complex *p = complex_ptr(mrb, z);
  if ((mrb_bigint_p(p->v.real) && mrb_bint_memsize(p->v.real) > COMPLEX_POW_MAX_BYTES) ||
      (mrb_bigint_p(p->v.imaginary) && mrb_bint_memsize(p->v.imaginary) > COMPLEX_POW_MAX_BYTES)) {
    mrb_raise(mrb, E_RANGE_ERROR, "exponent too large");
  }
}
#else
#define complex_pow_check(mrb, z) ((void)0)
#endif

/* Square-and-multiply, n >= 0.  Exact parts stay exact; float parts repeat
   the same float multiply, which still beats the polar arm's transcendental
   round trip: (1+2i)**2 is (-3+4i), not (-3+4.000000000000002i). */
static mrb_value
complex_pow_int(mrb_state *mrb, mrb_value x, mrb_int n)
{
  if (n == 0) return complex_one(mrb);

  mrb_value r = mrb_undef_value();
  mrb_value z = x;
  int ai = mrb_gc_arena_save(mrb);

  while (n > 0) {
    /* not from 1+0i: its zero times an infinite part is NaN */
    if (n & 1) r = mrb_undef_p(r) ? z : mrb_complex_mul(mrb, r, z);
    n >>= 1;
    if (n) {
      z = mrb_complex_mul(mrb, z, z);
      complex_pow_check(mrb, z);
    }
    mrb_gc_arena_restore(mrb, ai);
    mrb_gc_protect(mrb, r);
    mrb_gc_protect(mrb, z);
  }
  return r;
}

#if defined(MRB_USE_RATIONAL) && defined(MRB_USE_BIGINT) && !defined(MRB_COMPLEX_FLOAT_ONLY)
mrb_value mrb_int_pow(mrb_state *mrb, mrb_value x, mrb_value y);

/* Exact parts with a Rational among them, n > 0.  Multiplying would reduce
   ever longer fractions at every step; this raises Integers over a common
   denominator and reduces once.  Both powers are held to a size. */
static mrb_value
complex_pow_rational(mrb_state *mrb, mrb_value x, mrb_int n)
{
  mrb_value re = mrb_as_rational(mrb, part_real(mrb, x));
  mrb_value im = mrb_as_rational(mrb, part_imaginary(mrb, x));
  mrb_value num, den, d;

  /* the least common denominator */
  mrb_rational_parts(mrb, re, &num, &d);
  mrb_rational_parts(mrb, im, &num, &den);
  mrb_rational_parts(mrb, mrb_rational_div(mrb, mrb_as_rational(mrb, den), d), &num, &den);
  mrb_rational_parts(mrb, mrb_rational_mul(mrb, mrb_as_rational(mrb, d), num), &d, &den);

  mrb_rational_parts(mrb, mrb_rational_mul(mrb, re, d), &re, &den);
  mrb_rational_parts(mrb, mrb_rational_mul(mrb, im, d), &im, &den);
  d = mrb_int_pow(mrb, d, mrb_int_value(mrb, n));
  x = complex_pow_int(mrb, comp_new_parts(mrb, re, im), n);
  re = mrb_rational_div(mrb, mrb_as_rational(mrb, part_real(mrb, x)), d);
  im = mrb_rational_div(mrb, mrb_as_rational(mrb, part_imaginary(mrb, x)), d);
  return mrb_complex_new_value(mrb, re, im);
}
#endif

/*
 * call-seq:
 *   cmp ** numeric -> complex
 *
 * Returns the result of raising cmp to the power of numeric.
 *
 *   Complex(1, 2) ** 2            #=> (-3+4i)
 *   Complex(1, 2) ** Complex(1, 0) #=> (1+2i)
 */
static mrb_value
complex_pow(mrb_state *mrb, mrb_value self)
{
  return mrb_complex_pow(mrb, self, mrb_get_arg1(mrb));
}

/* x+yi to the n-th where x+yi is on the imaginary axis or a diagonal: the
   power of a real number, turned by a multiple of 45 degrees.  Multiplying
   would give NaN where the parts overflow. */
static mrb_bool
float_pow_turn(mrb_float x, mrb_float y, mrb_int n, mrb_float *r, mrb_float *i)
{
  static const signed char cosine[] = {1, 1, 0, -1, -1, -1, 0, 1};
  mrb_float f, p;
  int dir;

  if (x == 0)       { f = y; dir = 2; }
  else if (x == y)  { f = x; dir = 1; }
  else if (x == -y) { f = y; dir = 3; }
  else return FALSE;
  if (f < 0) { f = -f; dir += 4; }

  if (dir & 1) {
    /* (1+i)**2 is 2i; the odd one goes last, toward the result and not past
       it */
    p = F(pow)(2 * f * f, (mrb_float)(n / 2));
    if (n & 1) p = n > 0 ? p * f : p / (2 * f);
  }
  else {
    p = F(pow)(f, (mrb_float)n);
  }
  dir = (dir * (int)(n & 7)) & 7;
  *r = cosine[dir] ? cosine[dir] * p : 0;
  dir = (dir + 6) & 7;          /* the sine */
  *i = cosine[dir] ? cosine[dir] * p : 0;
  return TRUE;
}

/* `self` may be a real number, which is where Integer#**, Float#** and
   Rational#** come with a Complex exponent. */
mrb_value
mrb_complex_pow(mrb_state *mrb, mrb_value self, mrb_value other)
{
  if (mrb_type(self) != MRB_TT_COMPLEX) {
    self = comp_new_parts(mrb, self, mrb_fixnum_value(0));
  }

#ifdef MRB_USE_RATIONAL
  /* an exponent whose denominator is 1 is a whole number */
  if (mrb_type(other) == MRB_TT_RATIONAL) {
    mrb_value num, den;
    mrb_rational_parts(mrb, other, &num, &den);
    if (mrb_integer_p(den) && mrb_integer(den) == 1) other = num;
  }
#endif

  if (mrb_type(other) == MRB_TT_COMPLEX) {
    mrb_value im = part_imaginary(mrb, other);
    if (part_zero_p(mrb, im)) {
      mrb_value re = part_real(mrb, other);
      if (part_zero_p(mrb, re)) return complex_one(mrb);
      /* an exponent with an exact zero there is the real number it holds */
      if (!mrb_float_p(im)) other = re;
    }
  }

  if (mrb_integer_p(other)) {
    mrb_int n = mrb_integer(other);
    if (n == 1) return self;
    if (n != 0 && part_zero_p(mrb, part_imaginary(mrb, self))) {
      /* on the real axis it is the power of a real number; multiplying would
         give NaN where that overflows, and dividing where it underflows */
      mrb_value real = part_real(mrb, self);
      if (mrb_float_p(real)) {
        mrb_float f = mrb_float(real);
#ifdef MRB_COMPLEX_FLOAT_ONLY
        if (n < 0 && f == 0) mrb_int_zerodiv(mrb);
#endif
        /* the sign from n itself, as a Float of it can lose the last bit */
        mrb_float r = F(pow)(F(fabs)(f), (mrb_float)n);
        return complex_new(mrb, (n & 1) && signbit(f) ? -r : r, 0.0);
      }
#ifndef MRB_COMPLEX_FLOAT_ONLY
      if (n < 0 && part_zero_p(mrb, real)) mrb_int_zerodiv(mrb);
#ifdef MRB_USE_RATIONAL
      if (mrb_type(real) == MRB_TT_RATIONAL) {
        real = mrb_rational_pow(mrb, real, other);
        return mrb_complex_new_value(mrb, real, mrb_rational_new(mrb, 0, 1));
      }
#endif
#endif
    }
#ifndef MRB_COMPLEX_FLOAT_ONLY
    if (!comp_no_float_parts_p(mrb, self))
#endif
    {
      mrb_float r, i;
      if (n != 0 && n != -1 &&
#ifndef MRB_COMPLEX_FLOAT_ONLY
          /* an Integer part can round to the Float of the other one */
          (!COMP_VALUE_P(self) || part_zero_p(mrb, part_real(mrb, self))) &&
#endif
          float_pow_turn(comp_float_real(mrb, self), comp_float_imaginary(mrb, self), n, &r, &i)) {
        return complex_new(mrb, r, i);
      }
      if (n < 0 && n != MRB_INT_MIN) {
        /* first, as the power can overflow where its reciprocal does not */
        self = mrb_complex_div(mrb, complex_one(mrb), self);
        n = -n;
      }
    }
#if defined(MRB_USE_RATIONAL) && defined(MRB_USE_BIGINT) && !defined(MRB_COMPLEX_FLOAT_ONLY)
    else if (n != 0 && n != MRB_INT_MIN &&
             (mrb_type(part_real(mrb, self)) == MRB_TT_RATIONAL ||
              mrb_type(part_imaginary(mrb, self)) == MRB_TT_RATIONAL)) {
      if (n < 0) {
        self = mrb_complex_div(mrb, complex_one(mrb), self);
        n = -n;
      }
      return complex_pow_rational(mrb, self, n);
    }
#endif
    if (n >= 0) return complex_pow_int(mrb, self, n);
    /* -MRB_INT_MIN has no mrb_int negation; that one exponent answers its
       magnitude-zero-or-infinity question in the polar arm below */
    if (n != MRB_INT_MIN) {
      return mrb_complex_div(mrb, complex_one(mrb), complex_pow_int(mrb, self, -n));
    }
  }

  mrb_float self_real = comp_float_real(mrb, self);
  mrb_float self_imaginary = comp_float_imaginary(mrb, self);

  if (mrb_type(other) == MRB_TT_COMPLEX) {
    mrb_float x = comp_float_real(mrb, other);
    mrb_float y = comp_float_imaginary(mrb, other);

    /* the logarithm of zero would make this NaN */
    if (x > 0 && isfinite(y) && self_real == 0 && self_imaginary == 0) return complex_new(mrb, 0, 0);

    mrb_float log_abs_self = F(log)(F(hypot)(self_real, self_imaginary));
    mrb_float arg_self = F(atan2)(self_imaginary, self_real);

    mrb_float a = x * log_abs_self - y * arg_self;
    mrb_float b = x * arg_self + y * log_abs_self;

    mrb_float exp_a = F(exp)(a);
    return mrb_complex_new(mrb, exp_a * F(cos)(b), exp_a * F(sin)(b));
  }
  else {
    mrb_float other_float = mrb_as_float(mrb, other);

    mrb_float abs_self = F(hypot)(self_real, self_imaginary);
    mrb_float arg_self = F(atan2)(self_imaginary, self_real);

    mrb_float pow_abs_self = F(pow)(abs_self, other_float);
    mrb_float new_arg = arg_self * other_float;

    return mrb_complex_new(mrb, pow_abs_self * F(cos)(new_arg), pow_abs_self * F(sin)(new_arg));
  }
}

#define comp_sign_p(p, e) ((p) < (e) && (*(p) == '+' || *(p) == '-'))
#define comp_unit_p(p, e) ((p) < (e) && ((*(p) | 0x20) == 'i' || (*(p) | 0x20) == 'j'))

/* Reads digits, with single underscores between them, from p; answers the end
   of them, which is p where there is none */
static const char*
comp_scan_digits(const char *p, const char *e)
{
  while (p < e && ISDIGIT(*p)) {
    p++;
    if (p + 1 < e && *p == '_' && ISDIGIT(p[1])) p++;
  }
  return p;
}

/* Reads `[+-]digits[.digits][e[+-]digits][/digits]` from *pp into *num, as an
   Integer, a Float or a Rational (a Float without mruby-rational), and moves
   *pp to the end of it.  A sign or nothing before an imaginary unit is 1 or -1.
   FALSE where something is missing; *num is then the number before that, or 0. */
static mrb_bool
comp_scan_num(mrb_state *mrb, const char **pp, const char *e, mrb_value *num)
{
  const char *s = *pp, *p = s, *q, *slash = NULL;
  mrb_bool ok = TRUE, flt = FALSE;

  if (comp_sign_p(p, e)) p++;
  if (comp_unit_p(p, e)) {
    *num = mrb_fixnum_value(*s == '-' ? -1 : 1);
    *pp = p;
    return TRUE;
  }
  q = comp_scan_digits(p, e);
  if (p == q && !(p < e && *p == '.')) {
    *num = mrb_fixnum_value(0);
    return FALSE;
  }
  p = q;
  for (const char *m = ".e/"; *m && p < e; m++) {
    if (*p != *m && !(*m == 'e' && *p == 'E')) continue;
    const char *x = p + 1;
    if (*m == 'e' && comp_sign_p(x, e)) x++;
    q = comp_scan_digits(x, e);
    if (q == x) {
      ok = FALSE;
      break;
    }
    if (*m == '/') slash = p;
    else flt = TRUE;
    p = q;
  }
  *pp = p;

  mrb_value str = mrb_str_new(mrb, s, p - s);
  if (slash && mrb_respond_to(mrb, str, MRB_SYM(to_r))) {
    *num = mrb_funcall_argv(mrb, str, MRB_SYM(to_r), 0, NULL);
  }
  else if (slash) {
    /* no mruby-rational; the conversion of `str` stops at the slash */
    mrb_value den = mrb_str_new(mrb, slash + 1, p - slash - 1);
    *num = mrb_float_value(mrb, mrb_div_float((mrb_float)mrb_str_to_dbl(mrb, str, FALSE),
                                              (mrb_float)mrb_str_to_dbl(mrb, den, FALSE)));
  }
  else if (flt) {
    *num = mrb_float_value(mrb, (mrb_float)mrb_str_to_dbl(mrb, str, FALSE));
  }
  else {
    *num = mrb_str_to_integer(mrb, str, 10, FALSE);
  }
  return ok;
}

/* `real`, `imaginary i`, `real[+-]imaginary i` or `abs@arg`, with white space
   around it.  Where strict, anything else is an ArgumentError; otherwise what
   follows the number is ignored, and a string without one is 0. */
static mrb_value
comp_from_str(mrb_state *mrb, mrb_value str, mrb_bool strict)
{
  /* String#to_r can be redefined, and must not change what is read here */
  mrb_value src = mrb_str_dup(mrb, str);
  const char *p = RSTRING_PTR(src), *e = p + RSTRING_LEN(src);
  const mrb_value zero = mrb_fixnum_value(0);
  mrb_value real = zero, imaginary = zero, arg = mrb_nil_value();
  mrb_bool ok = TRUE;

  while (p < e && ISSPACE(*p)) p++;
  if (!comp_scan_num(mrb, &p, e, &real)) {
    ok = FALSE;
  }
  else if (comp_unit_p(p, e)) {
    imaginary = real;
    real = zero;
    p++;
  }
  else if (p < e && *p == '@') {
    p++;
    ok = comp_scan_num(mrb, &p, e, &arg);
    /* no digit at all */
    if (!ISDIGIT(p[-1])) arg = mrb_nil_value();
  }
  else if (comp_sign_p(p, e)) {
    const char *q = p;
    mrb_value n;
    ok = comp_scan_num(mrb, &q, e, &n) && comp_unit_p(q, e);
    if (ok) {
      imaginary = n;
      p = q + 1;
    }
  }

  if (strict) {
    while (p < e && ISSPACE(*p)) p++;
    if (!ok || p < e) {
      mrb_raisef(mrb, E_ARGUMENT_ERROR, "invalid value for convert(): %!v", str);
    }
  }
  if (!mrb_nil_p(arg)) {
    mrb_value argv[2] = { real, arg };
    return mrb_funcall_argv(mrb, mrb_obj_value(mrb_class_get_id(mrb, MRB_SYM(Complex))),
                            MRB_SYM(polar), 2, argv);
  }
  return comp_new_parts(mrb, real, imaginary);
}

/*
 * call-seq:
 *   str.to_c -> complex
 *
 * Returns the number at the start of the string as a complex; what follows it
 * is ignored, and without a number the result is 0.
 *
 *   "1+2i".to_c      #=> (1+2i)
 *   "-2.5i".to_c     #=> (0-2.5i)
 *   " 3 m".to_c      #=> (3+0i)
 *   "2@0".to_c       #=> (2+0.0i)
 *   "abc".to_c       #=> (0+0i)
 */
static mrb_value
str_to_c(mrb_state *mrb, mrb_value self)
{
  return comp_from_str(mrb, self, FALSE);
}

static mrb_bool
comp_exact_zero_p(mrb_state *mrb, mrb_value v)
{
  return part_exact_type_p(v) && part_zero_p(mrb, v);
}

/* Whether comp_arg() has something to do */
#define comp_arg_p(v) (mrb_string_p(v) || mrb_type(v) == MRB_TT_COMPLEX)

/* Splits an argument of Complex() into its parts; the imaginary part is an
   exact 0 for anything but a Complex.  Answers the argument itself, or what was
   read from a String. */
static mrb_value
comp_arg(mrb_state *mrb, mrb_value v, mrb_value part[2])
{
  if (mrb_string_p(v)) v = comp_from_str(mrb, v, TRUE);
  part[0] = v;
  part[1] = mrb_fixnum_value(0);
  if (mrb_type(v) == MRB_TT_COMPLEX) {
    part[0] = part_real(mrb, v);
    part[1] = part_imaginary(mrb, v);
  }
  return v;
}

static mrb_value
comp_convert_body(mrb_state *mrb, void *ab)
{
  mrb_value x = ((mrb_value*)ab)[0], y = ((mrb_value*)ab)[1];
  mrb_value a[2], b[2];

  if (!comp_arg_p(x) && !comp_arg_p(y)) return comp_new_parts(mrb, x, y);
  x = comp_arg(mrb, x, a);
  comp_arg(mrb, y, b);
  if (!comp_exact_zero_p(mrb, a[1]) && comp_exact_zero_p(mrb, b[0]) && comp_exact_zero_p(mrb, b[1])) {
    return x;
  }

  mrb_value c = comp_new_parts(mrb, a[0], b[0]);
  if (part_zero_p(mrb, a[1]) && part_zero_p(mrb, b[1])) return c;
  /* (a0 + a1*i) + (b0 + b1*i)*i, where no part is multiplied, as an infinite
     one would become NaN */
  return comp_new_parts(mrb, mrb_num_sub(mrb, part_real(mrb, c), b[1]),
                        mrb_num_add(mrb, part_imaginary(mrb, c), a[1]));
}

/*
 * call-seq:
 *   Complex(real, imaginary = 0, exception: true) -> complex or nil
 *
 * Returns real + imaginary * i.  Each is a number, which may be a Complex
 * itself, or a String of one.
 *
 *   Complex(1, 2)        #=> (1+2i)
 *   Complex("1+2i")      #=> (1+2i)
 *   Complex("1/2", 3)    #=> ((1/2)+3i)
 *   Complex("1+2i", 1)   #=> (1+3i)
 *   Complex("x")         #=> ArgumentError
 *
 * With `exception: false`, the result is nil where an argument cannot be
 * converted.
 *
 *   Complex("x", exception: false)   #=> nil
 */
static mrb_value
complex_m(mrb_state *mrb, mrb_value self)
{
  mrb_value ab[2];
  ab[1] = mrb_fixnum_value(0);

  if (!mrb->c->ci->kw) {
    mrb_get_args(mrb, "o|o", &ab[0], &ab[1]);
    return comp_convert_body(mrb, ab);
  }

  const mrb_sym kw_names[1] = { MRB_SYM(exception) };
  mrb_value kw_values[1];
  const mrb_kwargs kwargs = { 1, 0, kw_names, kw_values, NULL };
  mrb_bool error;

  mrb_get_args(mrb, "o|o:", &ab[0], &ab[1], &kwargs);
  if (mrb_undef_p(kw_values[0]) || mrb_test(kw_values[0])) {
    return comp_convert_body(mrb, ab);
  }

  mrb_value ret = mrb_protect_error(mrb, comp_convert_body, ab, &error);
  if (!error) return ret;
  /* a zero denominator raises even so, as in CRuby, and a `return` or a
     `throw` from a to_f written in Ruby goes on */
  if (mrb_break_p(ret) || mrb_obj_is_kind_of(mrb, ret, E_ZERODIV_ERROR)) {
    mrb_exc_raise(mrb, ret);
  }
  return mrb_nil_value();
}

/* ---------------------------*/
static const mrb_mt_entry complex_rom_entries[] = {
  MRB_MT_ENTRY(complex_real,      MRB_SYM(real),   MRB_ARGS_NONE()),
  MRB_MT_ENTRY(complex_imaginary, MRB_SYM(imaginary), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_complex_to_f,  MRB_SYM(to_f),   MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_complex_to_i,  MRB_SYM(to_i),   MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_obj_itself,    MRB_SYM(to_c),   MRB_ARGS_NONE()),
  MRB_MT_ENTRY(complex_add,       MRB_OPSYM(add), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(complex_sub,       MRB_OPSYM(sub), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(complex_mul,       MRB_OPSYM(mul), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(complex_div,       MRB_OPSYM(div), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(complex_div,       MRB_SYM(quo), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(complex_eq,        MRB_OPSYM(eq), MRB_ARGS_REQ(1)),
#ifndef MRB_COMPLEX_FLOAT_ONLY
  MRB_MT_ENTRY(complex_eql,       MRB_SYM_Q(eql), MRB_ARGS_REQ(1)),
#endif
  MRB_MT_ENTRY(complex_hash,      MRB_SYM(hash),   MRB_ARGS_NONE()),
  MRB_MT_ENTRY(complex_pow,       MRB_OPSYM(pow), MRB_ARGS_REQ(1)),
};

void mrb_mruby_complex_gem_init(mrb_state *mrb)
{
  struct RClass *comp;

  comp = mrb_define_class_id(mrb, MRB_SYM(Complex), mrb_class_get_id(mrb, MRB_SYM(Numeric)));
  MRB_SET_INSTANCE_TT(comp, MRB_TT_COMPLEX);
  MRB_UNDEF_ALLOCATOR(comp);

  mrb_undef_class_method_id(mrb, comp, MRB_SYM(new));
  mrb_define_class_method_id(mrb, comp, MRB_SYM(rectangular), complex_s_rect, MRB_ARGS_REQ(1)|MRB_ARGS_OPT(1));
  mrb_define_class_method_id(mrb, comp, MRB_SYM(rect), complex_s_rect, MRB_ARGS_REQ(1)|MRB_ARGS_OPT(1));

  MRB_MT_INIT_ROM(mrb, comp, complex_rom_entries);
  mrb_define_method_id(mrb, mrb->nil_class, MRB_SYM(to_c), nil_to_c, MRB_ARGS_NONE());
  mrb_define_module_function_id(mrb, mrb->kernel_module, MRB_SYM(Complex), complex_m, MRB_ARGS_REQ(1)|MRB_ARGS_OPT(1)|MRB_ARGS_KEY(1, 0));
  mrb_define_method_id(mrb, mrb->string_class, MRB_SYM(to_c), str_to_c, MRB_ARGS_NONE());
}

void
mrb_mruby_complex_gem_final(mrb_state* mrb)
{
}
