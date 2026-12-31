#include <mruby.h>
#include <mruby/range.h>
#include <mruby/class.h>
#include <mruby/numeric.h>
#include <mruby/internal.h>
#include <string.h>

static mrb_bool
r_less(mrb_state *mrb, mrb_value a, mrb_value b, mrb_bool excl)
{
  switch (mrb_cmp(mrb, a, b)) {
  case -2:                      /* failure */
  case 1:
    return FALSE;
  case 0:
    return !excl;
  case -1:
  default:                      /* just in case */
    return TRUE;
  }
}

static mrb_bool
int_p(mrb_value v)
{
  return mrb_integer_p(v) || mrb_bigint_p(v);
}

/* Whether the values of `val`, which excludes its end, stay within `end`
   although that end is past it, as those of 1...5 stay within 4 */
static mrb_bool
values_within_p(mrb_state *mrb, mrb_value val, mrb_value end)
{
  const struct RRange *r = mrb_range_ptr(mrb, val);
  mrb_value beg2 = RANGE_BEG(r), end2 = RANGE_END(r);

  if ((mrb_nil_p(beg2) || int_p(beg2)) && int_p(end2)) {
#ifndef MRB_USE_BIGINT
    if (mrb_integer(end2) == MRB_INT_MIN) return FALSE;  /* has no predecessor */
#endif
    return r_less(mrb, mrb_num_sub(mrb, end2, mrb_fixnum_value(1)), end, FALSE);
  }
  if (int_p(beg2) || !mrb_respond_to(mrb, beg2, MRB_SYM(succ))) return FALSE;
  return mrb_test(mrb_funcall_argv(mrb, val, MRB_SYM_Q(__within), 1, &end));
}

/* Whether every value `val` covers is covered by `r`, as CRuby decides it.
   A backward or empty `val` is covered by nothing. */
static mrb_bool
cover_range_p(mrb_state *mrb, const struct RRange *r, mrb_value val)
{
  const struct RRange *r2 = mrb_range_ptr(mrb, val);
  mrb_value beg = RANGE_BEG(r), end = RANGE_END(r);
  mrb_value beg2 = RANGE_BEG(r2), end2 = RANGE_END(r2);

  if (!mrb_nil_p(end) && mrb_nil_p(end2)) return FALSE;
  if (!mrb_nil_p(beg) && mrb_nil_p(beg2)) return FALSE;
  if (!mrb_nil_p(beg2)) {
    if (!mrb_nil_p(end2) && !r_less(mrb, beg2, end2, RANGE_EXCL(r2))) return FALSE;
    if (!mrb_nil_p(beg) && !r_less(mrb, beg, beg2, FALSE)) return FALSE;
    if (!mrb_nil_p(end) && !r_less(mrb, beg2, end, RANGE_EXCL(r))) return FALSE;
  }

  mrb_int cmp;
  if (!mrb_nil_p(end)) cmp = mrb_cmp(mrb, end2, end);
  else cmp = mrb_nil_p(end2) ? 0 : -1;
  if (cmp == -2) return FALSE;
  if (cmp < 0) return TRUE;
  if (cmp == 0) return !RANGE_EXCL(r) || RANGE_EXCL(r2);
  /* past the end, but (1..4) covers (1...5): the values count */
  if (RANGE_EXCL(r) || !RANGE_EXCL(r2)) return FALSE;
  return values_within_p(mrb, val, end);
}

/*
 *  call-seq:
 *     rng.cover?(obj)   -> true or false
 *     rng.cover?(range) -> true or false
 *
 *  Returns true if the given argument is within self, false otherwise.
 *
 *  With non-range argument object, evaluates with <= and <.
 *
 *  For range self with included end value (exclude_end? == false),
 *  evaluates thus:
 *
 *    self.begin <= object <= self.end
 *
 *     ("a".."z").cover?("c")    #=> true
 *     ("a".."z").cover?("5")    #=> false
 *     ("a".."z").cover?("cc")   #=> true
 */
static mrb_value
range_cover(mrb_state *mrb, mrb_value range)
{
  struct RRange *r = mrb_range_ptr(mrb, range);
  mrb_value val = mrb_get_arg1(mrb);
  mrb_value beg = RANGE_BEG(r);
  mrb_value end = RANGE_END(r);

  if (mrb_range_p(val)) return mrb_bool_value(cover_range_p(mrb, r, val));

  if (mrb_nil_p(beg) && mrb_nil_p(end)) return mrb_true_value();

  if (mrb_nil_p(beg) || r_less(mrb, beg, val, FALSE)) {
    if (mrb_nil_p(end)) {
      return mrb_true_value();
    }
    if (r_less(mrb, val, end, RANGE_EXCL(r)))
      return mrb_true_value();
  }
  return mrb_false_value();
}

/* An endpoint this gem counts in Integer arithmetic: an inline Integer, or a
   bigint where mrb_int is too narrow to hold the value (a 2**62 endpoint on a
   32-bit build, say).  mrb_bigint_p() is defined either way and is false
   without the gem, so the macro reads as plain mrb_integer_p() there. */
#ifdef MRB_USE_BIGINT
#define RANGE_INT_P(v) (mrb_integer_p(v) || mrb_bigint_p(v))
#else
#define RANGE_INT_P(v) mrb_integer_p(v)
#endif

/* Sign of (x - y) for two RANGE_INT_P values, without doing the subtraction:
   an empty range must answer 0 rather than overflow on its span. */
static mrb_int
range_int_cmp(mrb_state *mrb, mrb_value x, mrb_value y)
{
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(x)) return mrb_bint_cmp(mrb, x, y);
  if (mrb_bigint_p(y)) return -mrb_bint_cmp(mrb, y, x);
#endif
  mrb_int a = mrb_integer(x);
  mrb_int b = mrb_integer(y);
  return (a > b) - (a < b);
}

/* The size of a range with two Integer endpoints, counted exactly.  The span,
   or an endpoint itself where mrb_int is too narrow, can pass MRB_INT_MAX, so
   the count is a bigint once it does, or a RangeError without the gem. */
static mrb_value
range_int_size(mrb_state *mrb, mrb_value beg, mrb_value end, mrb_bool excl)
{
  mrb_int cmp = range_int_cmp(mrb, end, beg);
  if (cmp < 0 || (excl && cmp == 0)) return mrb_fixnum_value(0);

  mrb_value size;
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(beg) || mrb_bigint_p(end)) {
    mrb_value b = mrb_bigint_p(beg) ? beg : mrb_bint_new_int(mrb, mrb_integer(beg));
    mrb_value e = mrb_bigint_p(end) ? end : mrb_bint_new_int(mrb, mrb_integer(end));
    size = mrb_bint_sub(mrb, e, b);
  }
  else
#endif
    size = mrb_int_sub(mrb, end, beg);
  if (excl) return size;
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(size)) return mrb_bint_add(mrb, size, mrb_fixnum_value(1));
#endif
  return mrb_int_add(mrb, size, mrb_fixnum_value(1));
}

/*
 *  call-seq:
 *     rng.size                   -> num
 *
 *  Returns the number of elements in the range. Both the begin and the end of
 *  the Range must be Numeric, otherwise nil is returned.
 *
 *    (10..20).size    #=> 11
 *    ('a'..'z').size  #=> nil
 */

#ifndef MRB_NO_FLOAT
static mrb_value
range_size(mrb_state *mrb, mrb_value range)
{
  struct RRange *r = mrb_range_ptr(mrb, range);
  mrb_value beg = RANGE_BEG(r);
  mrb_value end = RANGE_END(r);

  if (mrb_float_p(beg)) {
    mrb_raise(mrb, E_TYPE_ERROR, "can't iterate from Float");
  }
  if (mrb_nil_p(beg)) {
    mrb_raise(mrb, E_TYPE_ERROR, "can't iterate from nil");
  }
#ifdef MRB_USE_RATIONAL
  if (mrb_type(beg) == MRB_TT_RATIONAL) {
    mrb_raise(mrb, E_TYPE_ERROR, "can't iterate from Rational");
  }
#endif
  if (RANGE_INT_P(beg) && mrb_nil_p(end)) {
    return mrb_float_value(mrb, INFINITY);
  }

  mrb_bool excl = RANGE_EXCL(r);
#ifdef MRB_USE_RATIONAL
  if (RANGE_INT_P(beg) && mrb_type(end) == MRB_TT_RATIONAL) {
    /* the last element is at or before the floor of the end */
    mrb_value last = mrb_funcall_argv(mrb, end, MRB_SYM(floor), 0, NULL);
    if (excl && !mrb_equal(mrb, last, end)) excl = FALSE;
    end = last;
  }
#endif
  mrb_float beg_f, end_f;
  mrb_bool num_p = TRUE;

  if (RANGE_INT_P(beg) && RANGE_INT_P(end)) {
    return range_int_size(mrb, beg, end, excl);
  }

  if (mrb_integer_p(beg)) {
    beg_f = (mrb_float)mrb_integer(beg);
  }
  else if (mrb_float_p(beg)) {
    beg_f = mrb_float(beg);
  }
  else {
    num_p = FALSE;
  }
  if (mrb_integer_p(end)) {
    end_f = (mrb_float)mrb_integer(end);
  }
  else if (mrb_float_p(end)) {
    end_f = mrb_float(end);
  }
  else {
    num_p = FALSE;
  }
  if (num_p) {
    mrb_float n = end_f - beg_f;
    mrb_float err = (fabs(beg_f) + fabs(end_f) + fabs(end_f-beg_f)) * MRB_FLOAT_EPSILON;

    if (err>0.5) err=0.5;
    if (excl) {
      if (n<=0) return mrb_fixnum_value(0);
      if (n<1)
        n = 0;
      else
        n = floor(n - err);
    }
    else {
      if (n<0) return mrb_fixnum_value(0);
      n = floor(n + err);
    }
    if (isinf(n+1))
      return mrb_float_value(mrb, INFINITY);
    return mrb_float_to_integer(mrb, mrb_float_value(mrb, n+1));
  }
  return mrb_nil_value();
}
#else
static mrb_value
range_size(mrb_state *mrb, mrb_value range)
{
  struct RRange *r = mrb_range_ptr(mrb, range);

  mrb_value beg = RANGE_BEG(r);
  mrb_value end = RANGE_END(r);
  if (mrb_nil_p(beg)) {
    mrb_raise(mrb, E_TYPE_ERROR, "can't iterate from nil");
  }
  if (mrb_integer_p(beg) && mrb_nil_p(end)) {
    return mrb_nil_value();
  }

  if (RANGE_INT_P(beg) && RANGE_INT_P(end)) {
    return range_int_size(mrb, beg, end, RANGE_EXCL(r));
  }
  return mrb_nil_value();
}
#endif /* MRB_NO_FLOAT */

#ifndef MRB_NO_FLOAT
/*
 * Internal helper of Range#step: the number of elements from beg to fin
 * by unit (a Float, Float::INFINITY for an endless range), counted as
 * ruby_float_step_size() of CRuby counts them.
 */
static mrb_value
range_float_step_size(mrb_state *mrb, mrb_value range)
{
  mrb_float beg, fin, unit, n, err;
  mrb_bool excl;

  mrb_get_args(mrb, "fffb", &beg, &fin, &unit, &excl);
  if (isinf(unit)) {
    mrb_bool one = 0 < unit ? beg <= fin : fin <= beg;
    return mrb_float_value(mrb, one ? 1 : 0);
  }
  n = (fin - beg) / unit;
  err = (fabs(beg) + fabs(fin) + fabs(fin - beg)) / fabs(unit) * MRB_FLOAT_EPSILON;
  if (0.5 < err) err = 0.5;
  if (excl) {
    mrb_float d;

    if (n <= 0) return mrb_float_value(mrb, 0);
    if (n < 1)
      n = 0;
    else
      n = floor(n - err);
    d = (n + 1) * unit + beg;
    if (beg < fin) {
      if (d < fin) n++;
    }
    else if (fin < beg) {
      if (fin < d) n++;
    }
  }
  else {
    if (n < 0) return mrb_float_value(mrb, 0);
    n = floor(n + err);
  }
  return mrb_float_value(mrb, n + 1);
}
#endif /* MRB_NO_FLOAT */

#ifndef MRB_NO_FLOAT
/* The bits of a Float as an integer in the same order: those of a negative one
   count down from 0. Both zeros are 0, which gives 0.0 back. */
#ifdef MRB_USE_FLOAT32
typedef int32_t flo_order;
#define FLO_ORDER_MIN INT32_MIN
#else
typedef int64_t flo_order;
#define FLO_ORDER_MIN INT64_MIN
#endif

static flo_order
flo_to_order(mrb_float f)
{
  flo_order i;

  mrb_static_assert(sizeof(i) == sizeof(f));
  memcpy(&i, &f, sizeof(i));
  return i < 0 ? -(i - FLO_ORDER_MIN) : i;
}

static mrb_value
order_to_flo(mrb_state *mrb, flo_order i)
{
  mrb_float f;

  if (i < 0) i = -i + FLO_ORDER_MIN;
  memcpy(&f, &i, sizeof(f));
  return mrb_float_value(mrb, f);
}

/* For #bsearch: the Float with as many Floats down to `lo` as up to `hi` */
static mrb_value
range_float_mid(mrb_state *mrb, mrb_value range)
{
  mrb_float lo, hi;

  mrb_get_args(mrb, "ff", &lo, &hi);
  flo_order a = flo_to_order(lo), b = flo_to_order(hi);
  return order_to_flo(mrb, (a < 0) == (b < 0) ? a + (b - a) / 2 : (a + b) / 2);
}

/* For #bsearch: the Float next to `f`, above or below it */
static mrb_value
range_float_next(mrb_state *mrb, mrb_value range)
{
  mrb_float f;
  mrb_bool up;

  mrb_get_args(mrb, "fb", &f, &up);
  return order_to_flo(mrb, flo_to_order(f) + (up ? 1 : -1));
}
#endif /* MRB_NO_FLOAT */

/*
 * Internal helper method to check if a range would be empty given
 * the specified begin, end, and exclude_end parameters.
 * Returns true if the range would be empty, false otherwise.
 * Used internally by overlap? and other range methods.
 */

static mrb_value
range_empty_p(mrb_state *mrb, mrb_value range)
{
  mrb_value b, e;
  mrb_bool excl;

  mrb_get_args(mrb, "oob", &b, &e, &excl);
  if (mrb_nil_p(b) || mrb_nil_p(e))
    return mrb_false_value();

  mrb_int comp = mrb_cmp(mrb, b, e);
  return mrb_bool_value(comp == -2 || comp > 0 || (comp == 0 && excl));
}

static const mrb_mt_entry range_ext_rom_entries[] = {
  MRB_MT_ENTRY(range_cover,   MRB_SYM_Q(cover), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(range_size,    MRB_SYM(size),          MRB_ARGS_NONE()),
  MRB_MT_ENTRY(range_empty_p, MRB_SYM_Q(__empty_range), MRB_ARGS_REQ(3)),
#ifndef MRB_NO_FLOAT
  MRB_MT_ENTRY(range_float_step_size, MRB_SYM(__float_step_size), MRB_ARGS_REQ(4)),
  MRB_MT_ENTRY(range_float_mid, MRB_SYM(__float_mid), MRB_ARGS_REQ(2)),
  MRB_MT_ENTRY(range_float_next, MRB_SYM(__float_next), MRB_ARGS_REQ(2)),
#endif
};

void
mrb_mruby_range_ext_gem_init(mrb_state* mrb)
{
  struct RClass *s = mrb->range_class;

  MRB_MT_INIT_ROM(mrb, s, range_ext_rom_entries);
}

void
mrb_mruby_range_ext_gem_final(mrb_state* mrb)
{
}
