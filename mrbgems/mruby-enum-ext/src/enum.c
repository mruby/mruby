#include <mruby.h>
#include <mruby/array.h>
#include <mruby/class.h>
#include <mruby/error.h>
#include <mruby/internal.h>
#include <mruby/numeric.h>
#include <math.h>

/* `Enumerable#minmax` reaches an element through a call to `each`, a block
   call and a `__svalue` send, then compares it with two `<=>` sends. An Array
   is walked in place instead, and `mrb_cmp()` answers for an Integer, a Float
   and a String without a send at all, as `Array#sort` already does. */
static mrb_int
ary_cmp_ordered(mrb_state *mrb, mrb_value a, mrb_value b)
{
  mrb_int cmp = mrb_cmp(mrb, a, b);
  if (cmp == -2) {
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "comparison of %T with %T failed", a, b);
  }
  return cmp;
}

/* `<=>` can run Ruby, which can grow the array, shrink it or drop an element
   held as an answer so far, so the length and the element are read afresh each
   time round and both answers are kept in the arena. The pair is made once the
   comparisons are done, so that Ruby cannot reach it through ObjectSpace. */
static mrb_value
ary_minmax(mrb_state *mrb, mrb_value self)
{
  if (RARRAY_LEN(self) == 0) {
    return mrb_assoc_new(mrb, mrb_nil_value(), mrb_nil_value());
  }

  mrb_value min = RARRAY_PTR(self)[0];
  mrb_value max = min;
  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int i = 1; i < RARRAY_LEN(self); i++) {
    mrb_value val = RARRAY_PTR(self)[i];
    if (ary_cmp_ordered(mrb, val, max) > 0) max = val;
    if (ary_cmp_ordered(mrb, val, min) < 0) min = val;
    mrb_gc_arena_restore(mrb, ai);
    mrb_gc_protect(mrb, min);
    mrb_gc_protect(mrb, max);
  }
  return mrb_assoc_new(mrb, min, max);
}

/* `Enumerable#count` with an argument reaches an element the same way and
   compares it with `==`. An Array is walked in place instead, and the pair is
   compared with `mrb_equal()`, which is what `Array#index` and `#delete`
   search with and what `OP_EQ` tests before it dispatches `==`.

   `==` can run Ruby that grows or shrinks the array under us, so the length
   and the pointer are read afresh each turn, and whatever that Ruby built on
   the way is dropped from the arena before the next turn adds to it. A count
   walks every element, so without the restore an `==` answering with a fresh
   object each time fills a fixed arena. What `mrb_equal()` returns is a C
   value and outlives the restore. */
static mrb_value
ary_count(mrb_state *mrb, mrb_value self)
{
  mrb_value obj = mrb_get_arg1(mrb);
  mrb_int n = 0;

  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int i = 0; i < RARRAY_LEN(self); i++) {
    if (mrb_equal(mrb, RARRAY_PTR(self)[i], obj)) n++;
    mrb_gc_arena_restore(mrb, ai);
  }
  return mrb_int_value(mrb, n);
}

#ifndef MRB_NO_FLOAT
static mrb_bool
real_p(mrb_value v)
{
  switch (mrb_type(v)) {
  case MRB_TT_INTEGER:
  case MRB_TT_FLOAT:
  case MRB_TT_BIGINT:
  case MRB_TT_RATIONAL:
    return TRUE;
  default:
    return FALSE;
  }
}
#endif

/* internal method: `Enumerable#sum` keeps [sum, lost], and this adds `x` to
   it where it is a matter of Integers or of Floats, or answers false for the
   caller to send `+`. Floats are added as in CRuby, by the Kahan-Babuska
   algorithm: `lost` is the total of what rounding took from each addition,
   and nil until a Float comes. */
static mrb_value
ary_sum_add(mrb_state *mrb, mrb_value self)
{
  mrb_value x = mrb_get_arg1(mrb);
  if (RARRAY_LEN(self) != 2) return mrb_false_value();
  mrb_value v = RARRAY_PTR(self)[0];

  if (mrb_integer_p(v) && mrb_integer_p(x)) {
    mrb_int n;
    if (mrb_int_add_overflow(mrb_integer(v), mrb_integer(x), &n)) return mrb_false_value();
    mrb_ary_set(mrb, self, 0, mrb_int_value(mrb, n));
    return mrb_true_value();
  }
#ifndef MRB_NO_FLOAT
  if ((mrb_float_p(v) || mrb_float_p(x)) && real_p(v) && real_p(x)) {
    mrb_value lost = RARRAY_PTR(self)[1];
    mrb_float c = mrb_float_p(lost) ? mrb_float(lost) : 0.0;
    mrb_float f = mrb_as_float(mrb, v);
    mrb_float y = mrb_as_float(mrb, x);
    /* volatile, for an x87 not to keep the bits that are to be counted lost */
    volatile mrb_float t = f + y;

    if (isinf(t) || isnan(t)) {
      c = 0.0;
    }
    else if (fabs(f) >= fabs(y)) {
      volatile mrb_float d = f - t;
      c += d + y;
    }
    else {
      volatile mrb_float d = y - t;
      c += d + f;
    }
    mrb_ary_set(mrb, self, 0, mrb_float_value(mrb, t));
    mrb_ary_set(mrb, self, 1, mrb_float_value(mrb, c));
    return mrb_true_value();
  }
#endif
  return mrb_false_value();
}

/* internal method: the sum of the pair that `__sum_add` adds to */
static mrb_value
ary_sum_value(mrb_state *mrb, mrb_value self)
{
  mrb_value v = mrb_ary_entry(self, 0);
#ifndef MRB_NO_FLOAT
  mrb_value lost = mrb_ary_entry(self, 1);
  if (mrb_float_p(v) && mrb_float_p(lost)) {
    return mrb_float_value(mrb, mrb_float(v) + mrb_float(lost));
  }
#endif
  return v;
}

/* internal method: whether #each is the one of Hash, as this method is */
static mrb_value
hash_core_each_p(mrb_state *mrb, mrb_value self)
{
  struct RClass *c = mrb_class(mrb, self);
  mrb_method_search_vm(mrb, &c, MRB_SYM(each));
  return mrb_bool_value(c == mrb->c->ci->u.target_class);
}

/* internal method: the first pair, without a copy of all */
static mrb_value
hash_first(mrb_state *mrb, mrb_value self)
{
  mrb_value key, val;
  if (!mrb_hash_first(mrb, self, &key, &val)) return mrb_nil_value();
  return mrb_assoc_new(mrb, key, val);
}

void
mrb_mruby_enum_ext_gem_init(mrb_state *mrb)
{
  mrb_define_method_id(mrb, mrb->array_class, MRB_SYM(__sum_add), ary_sum_add, MRB_ARGS_REQ(1));
  mrb_define_method_id(mrb, mrb->array_class, MRB_SYM(__sum_value), ary_sum_value, MRB_ARGS_NONE());
  mrb_define_method_id(mrb, mrb->array_class, MRB_SYM(__minmax), ary_minmax, MRB_ARGS_NONE());
  mrb_define_method_id(mrb, mrb->array_class, MRB_SYM(__count), ary_count, MRB_ARGS_REQ(1));
  mrb_define_method_id(mrb, mrb->hash_class, MRB_SYM_Q(__core_each), hash_core_each_p, MRB_ARGS_NONE());
  mrb_define_method_id(mrb, mrb->hash_class, MRB_SYM(__first), hash_first, MRB_ARGS_NONE());
}

void
mrb_mruby_enum_ext_gem_final(mrb_state *mrb)
{
}
