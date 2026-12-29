/*
** kernel.c - Kernel module
**
** See Copyright Notice in mruby.h
*/

#include <mruby.h>
#include <mruby/array.h>
#include <mruby/hash.h>
#include <mruby/class.h>
#include <mruby/proc.h>
#include <mruby/string.h>
#include <mruby/variable.h>
#include <mruby/error.h>
#include <mruby/istruct.h>
#include <mruby/internal.h>

/*
 * Checks if the method `mid` for object `obj` is implemented by
 * the C function `func`.
 */
MRB_API mrb_bool
mrb_func_basic_p(mrb_state *mrb, mrb_value obj, mrb_sym mid, mrb_func_t func)
{
  struct RClass *c = mrb_class(mrb, obj);
  mrb_method_t m = mrb_method_search_vm(mrb, &c, mid);
  const struct RProc *p;

  if (MRB_METHOD_UNDEF_P(m)) return FALSE;
  if (MRB_METHOD_FUNC_P(m))
    return MRB_METHOD_FUNC(m) == func;
  p = MRB_METHOD_PROC(m);
  if (MRB_PROC_CFUNC_P(p) && (MRB_PROC_CFUNC(p) == func))
    return TRUE;
  return FALSE;
}

static mrb_bool
mrb_obj_basic_to_s_p(mrb_state *mrb, mrb_value obj)
{
  return mrb_func_basic_p(mrb, obj, MRB_SYM(to_s), mrb_any_to_s);
}

struct inspect_i {
  mrb_value obj, str;
  mrb_value ivars;              /* the names to show, or nil for all */
};

static int
inspect_i(mrb_state *mrb, mrb_sym sym, mrb_value v, void *p)
{
  struct inspect_i *a = (struct inspect_i*)p;
  /* An ivar whose name Ruby cannot spell (set from C without the '@') is
     internal state, not part of the object's picture: instance_variables
     leaves it out, and so does inspect. */
  if (!mrb_iv_name_sym_p(mrb, sym)) return 0;
  if (!mrb_nil_p(a->ivars)) {
    mrb_int i = 0;
    for (;; i++) {
      /* read afresh, as the inspect of a value may change the array */
      if (i >= RARRAY_LEN(a->ivars)) return 0;
      mrb_value name = RARRAY_PTR(a->ivars)[i];
      if (mrb_symbol_p(name) && mrb_symbol(name) == sym) break;
    }
  }
  if (mrb_nil_p(a->str)) {
    const char *cn = mrb_obj_classname(mrb, a->obj);
    a->str = mrb_str_new_capa(mrb, 30);
    /* Each value's inspect runs Ruby, which must not reach the string
       through ObjectSpace: it could swap in a shared buffer, and the first
       byte below is written in place. mrb_obj_inspect() sets the class back. */
    mrb_str_ptr(a->str)->c = NULL; /* hide from ObjectSpace.each_object */

    mrb_str_cat_lit(mrb, a->str, "-<");
    mrb_str_cat_cstr(mrb, a->str, cn);
    mrb_str_cat_lit(mrb, a->str, ":");
    mrb_str_cat_str(mrb, a->str, mrb_ptr_to_str(mrb, mrb_obj_ptr(a->obj)));

    if (MRB_RECURSIVE_UNARY_P(mrb, MRB_SYM(inspect), a->obj)) {
      RSTRING_PTR(a->str)[0] = '#';
      mrb_str_cat_lit(mrb, a->str, " ...");
      return 1;
    }
  }

  char *sp = RSTRING_PTR(a->str);

  if (sp[0] == '-') { /* first element */
    sp[0] = '#';
    mrb_str_cat_lit(mrb, a->str, " ");
  }
  else {
    mrb_str_cat_lit(mrb, a->str, ", ");
  }

  mrb_int len;
  const char *s = mrb_sym_name_len(mrb, sym, &len);
  mrb_str_cat(mrb, a->str, s, len);
  mrb_str_cat_lit(mrb, a->str, "=");

  mrb_value ins = mrb_inspect(mrb, v);
  mrb_str_cat_str(mrb, a->str, ins);
  return 0;
}

/* Kernel#instance_variables_to_inspect: all of them */
static mrb_value
obj_ivars_to_inspect(mrb_state *mrb, mrb_value self)
{
  return mrb_nil_value();
}

/* the names `obj` wants to be inspected with, or nil for all */
static mrb_value
ivars_to_inspect(mrb_state *mrb, mrb_value obj)
{
  mrb_sym mid = MRB_SYM(instance_variables_to_inspect);

  if (mrb_func_basic_p(mrb, obj, mid, obj_ivars_to_inspect) || !mrb_respond_to(mrb, obj, mid)) {
    return mrb_nil_value();
  }
  mrb_value ivars = mrb_funcall_argv(mrb, obj, mid, 0, NULL);
  if (!mrb_nil_p(ivars) && !mrb_array_p(ivars)) {
    mrb_raisef(mrb, E_TYPE_ERROR, "Expected #instance_variables_to_inspect to return an Array or nil, but it returned %T", ivars);
  }
  return ivars;
}

/* 15.3.1.3.17 */
/*
 *  call-seq:
 *     obj.inspect   -> string
 *
 *  Returns a string containing a human-readable representation of
 *  *obj*. If not overridden and no instance variables, uses the
 *  `to_s` method to generate the string.
 *  *obj*.  If not overridden, uses the `to_s` method to
 *  generate the string.
 *
 *     [ 1, 2, 3..4, 'five' ].inspect   #=> "[1, 2, 3..4, \"five\"]"
 *     Time.new.inspect                 #=> "2008-03-08 19:43:39 +0900"
 *
 *  If the private method `instance_variables_to_inspect` returns an array of
 *  names, only those of the instance variables are shown.
 *
 *     class DatabaseConfig
 *       def initialize(host, password)
 *         @host, @password = host, password
 *       end
 *
 *       private def instance_variables_to_inspect = [:@host]
 *     end
 *     DatabaseConfig.new("localhost", "hunter2").inspect
 *                                      #=> #<DatabaseConfig:0x300c868 @host="localhost">
 */
MRB_API mrb_value
mrb_obj_inspect(mrb_state *mrb, mrb_value obj)
{
  if (mrb_object_p(obj) && mrb_obj_basic_to_s_p(mrb, obj)) {
    struct inspect_i a = { obj, mrb_nil_value(), ivars_to_inspect(mrb, obj) };
    mrb_iv_foreach(mrb, obj, inspect_i, &a);
    if (!mrb_nil_p(a.str)) {
      mrb_assert(mrb_string_p(a.str));
      mrb_str_cat_lit(mrb, a.str, ">");
      mrb_str_ptr(a.str)->c = mrb->string_class;
      return a.str;
    }
  }
  return mrb_any_to_s(mrb, obj);
}

/* 15.3.1.3.2  */
/*
 *  call-seq:
 *     obj === other   -> true or false
 *
 *  Case Equality---For class `Object`, effectively the same
 *  as calling  `#==`, but typically overridden by descendants
 *  to provide meaningful semantics in `case` statements.
 */
static mrb_value
mrb_eqq_m(mrb_state *mrb, mrb_value self)
{
  mrb_value arg = mrb_get_arg1(mrb);

#ifndef MRB_NO_FLOAT
  /* Case equality is `==` for an Object, and a NaN is equal to nothing at all,
     itself included. `mrb_equal()` answers a value that holds what the other
     one holds before it asks `==` anything, which is the answer a container
     searching for the object it was handed wants, and the wrong one here. */
  if (mrb_float_p(self) && isnan(mrb_float(self))) return mrb_false_value();
#endif
  return mrb_bool_value(mrb_equal(mrb, self, arg));
}

/* 11.4.4 Step c) */
/*
 *  call-seq:
 *     obj !~ other  -> true or false
 *
 *  Returns true when *obj* does not match *other*, which is what `=~`
 *  answering a false value means.  Overriding `=~` is what gives a class a
 *  meaning for both operators; overriding this one separately is what makes
 *  the two disagree, as it does in CRuby.
 */
static mrb_value
mrb_obj_not_match(mrb_state *mrb, mrb_value self)
{
  mrb_value arg = mrb_get_arg1(mrb);

  /* Dispatching `=~` is the meaning of this method rather than a convenience,
     so the VM call belongs here.  What comes back is read as a truth value and
     then dropped, so nothing has to survive the arena restore, and an exception
     raised by `=~` unwinds past this frame with nothing left behind to clean
     up.  Answering from C is also what keeps `=~` writing `$~` into the scope
     that wrote `!~`, the way CRuby's `rb_obj_not_match()` does. */
  int ai = mrb_gc_arena_save(mrb);
  mrb_bool matched = mrb_test(mrb_funcall_argv(mrb, self, MRB_OPSYM(match), 1, &arg));
  mrb_gc_arena_restore(mrb, ai);
  return mrb_bool_value(!matched);
}

/* Whether two frames run the same method body: a C function has no irep to
   tell it by, but there is one of a name in a class. */
static mrb_bool
same_method_p(const mrb_callinfo *a, const mrb_callinfo *b)
{
  const mrb_irep *ia = a->proc && !MRB_PROC_CFUNC_P(a->proc) ? a->proc->body.irep : NULL;
  const mrb_irep *ib = b->proc && !MRB_PROC_CFUNC_P(b->proc) ? b->proc->body.irep : NULL;

  return ia == ib && mrb_vm_ci_target_class(a) == mrb_vm_ci_target_class(b);
}

/* Whether the method running in `cur` is already running for `obj1` (and
   `obj2`) further down the stack. An override that came here by `super`, or
   by an alias, has the name and the receiver of `cur` but is another method,
   and is no recursion. `obj2` is undef for a method without an argument. */
static mrb_bool
recursive_p(mrb_state *mrb, const mrb_callinfo *cur, mrb_sym mid, mrb_value obj1, mrb_value obj2)
{
  for (const mrb_callinfo *ci=cur; ci-->mrb->c->cibase;) {
    if (ci->mid != mid && ci->mid != cur->mid) continue;
    if (!mrb_obj_eq(mrb, obj1, ci->stack[0]) || !same_method_p(ci, cur)) continue;
    if (mrb_undef_p(obj2)) return TRUE;

    mrb_value arg = ci->stack[1];
    /* a C function is left its arguments packed, as a bare `super` passes them */
    if (ci->n == 15 && (!ci->proc || MRB_PROC_CFUNC_P(ci->proc)) &&
        mrb_array_p(arg) && RARRAY_LEN(arg) > 0) {
      arg = RARRAY_PTR(arg)[0];
    }
    if (mrb_obj_eq(mrb, obj2, arg)) return TRUE;
  }
  return FALSE;
}

static mrb_value
mrb_cmp_m(mrb_state *mrb, mrb_value self)
{
  mrb_value arg = mrb_get_arg1(mrb);

  /* recursive <=> calling returns `nil` */
  if (recursive_p(mrb, mrb->c->ci, MRB_OPSYM(cmp), self, arg)) {
    return mrb_nil_value();
  }

  if (mrb_equal(mrb, self, arg))
    return mrb_fixnum_value(0);
  return mrb_nil_value();
}

/* To be called from the C function of the method that may recur; a nil `obj2`
   stands for none */
MRB_API mrb_bool
mrb_recursive_method_p(mrb_state *mrb, mrb_sym mid, mrb_value obj1, mrb_value obj2)
{
  return recursive_p(mrb, mrb->c->ci, mid, obj1, mrb_nil_p(obj2) ? mrb_undef_value() : obj2);
}

/* The same as mrb_recursive_method_p(); kept for compatibility */
MRB_API mrb_bool
mrb_recursive_func_p(mrb_state *mrb, mrb_sym mid, mrb_value obj1, mrb_value obj2)
{
  return recursive_p(mrb, mrb->c->ci, mid, obj1, mrb_nil_p(obj2) ? mrb_undef_value() : obj2);
}

static mrb_value
mrb_obj_method_recursive_p(mrb_state *mrb, mrb_value obj)
{
  mrb_sym mid;
  mrb_value arg2 = mrb_undef_value();
  mrb_get_args(mrb, "n|o", &mid, &arg2);

  /* asked by a method in Ruby, whose frame is the one below */
  return mrb_bool_value(recursive_p(mrb, mrb->c->ci - 1, mid, obj, arg2));
}

/* 15.3.1.3.3  */
/* 15.3.1.3.33 */
/*
 *  Document-method: __id__
 *  Document-method: object_id
 *
 *  call-seq:
 *     obj.__id__       -> int
 *     obj.object_id    -> int
 *
 *  Returns an integer identifier for *obj*. The same number will
 *  be returned on all calls to `id` for a given object, and
 *  no two active objects will share an id.
 *  `Object#object_id` is a different concept from the
 *  `:name` notation, which returns the symbol id of
 *  `name`. Replaces the deprecated `Object#id`.
 */
mrb_value
mrb_obj_id_m(mrb_state *mrb, mrb_value self)
{
  return mrb_int_value(mrb, mrb_obj_id(self));
}

static int
env_bidx(struct REnv *e)
{
  int bidx;

  /* use saved block arg position */
  bidx = MRB_ENV_BIDX(e);
  /* bidx may be useless (e.g. define_method) */
  if (bidx >= MRB_ENV_LEN(e)) return -1;
  return bidx;
}

/* 15.3.1.2.2  */
/* 15.3.1.2.5  */
/* 15.3.1.3.6  */
/* 15.3.1.3.25 */
/*
 *  call-seq:
 *     block_given?   -> true or false
 *     iterator?      -> true or false
 *
 *  Returns `true` if `yield` would execute a
 *  block in the current context. The `iterator?` form
 *  is mildly deprecated.
 *
 *     def try
 *       if block_given?
 *         yield
 *       else
 *         "no block"
 *       end
 *     end
 *     try                  #=> "no block"
 *     try { "hello" }      #=> "hello"
 *     try do "hello" end   #=> "hello"
 */
static mrb_value
mrb_f_block_given_p_m(mrb_state *mrb, mrb_value self)
{
  mrb_callinfo *ci = &mrb->c->ci[-1];
  mrb_callinfo *cibase = mrb->c->cibase;
  mrb_value *bp;
  int bidx;
  struct REnv *e = NULL;
  const struct RProc *p;

  if (ci <= cibase) {
    /* toplevel does not have block */
    return mrb_false_value();
  }
  p = ci->proc;
  /* search method/class/module proc */
  while (p) {
    if (MRB_PROC_SCOPE_P(p)) break;
    e = MRB_PROC_ENV(p);
    p = p->upper;
  }
  if (p == NULL) return mrb_false_value();
  if (e) {
    bidx = env_bidx(e);
    if (bidx < 0) return mrb_false_value();
    bp = &e->stack[bidx];
    goto block_given;
  }
  /* search ci corresponding to proc */
  while (cibase < ci) {
    if (ci->proc == p) break;
    ci--;
  }
  if (ci == cibase) {
    /* proc is closure */
    if (!MRB_PROC_ENV_P(p)) return mrb_false_value();
    e = MRB_PROC_ENV(p);
    bidx = env_bidx(e);
    if (bidx < 0) return mrb_false_value();
    bp = &e->stack[bidx];
  }
  else if ((e = mrb_vm_ci_env(ci)) != NULL) {
    /* top-level does not have block slot (always false) */
    if (e->stack == mrb->c->stbase) return mrb_false_value();
    bidx = env_bidx(e);
    /* bidx may be useless (e.g. define_method) */
    if (bidx < 0) return mrb_false_value();
    bp = &e->stack[bidx];
  }
  else {
    uint8_t n = ci->n == 15 ? 1 : ci->n;
    uint8_t k = ci->kw;
    bidx = n + k + 1;      /* self + args + kargs => bidx */
    bp = &ci->stack[bidx];
  }
 block_given:
  if (mrb_nil_p(*bp))
    return mrb_false_value();
  return mrb_true_value();
}

/* 15.3.1.3.7  */
/*
 *  call-seq:
 *     obj.class    -> class
 *
 *  Returns the class of *obj*. This method must always be
 *  called with an explicit receiver, as `class` is also a
 *  reserved word in Ruby.
 *
 *     1.class      #=> Integer
 *     self.class   #=> Object
 */
static mrb_value
mrb_obj_class_m(mrb_state *mrb, mrb_value self)
{
  return mrb_obj_value(mrb_obj_class(mrb, self));
}

/*
 * Freezes the object `self`, preventing further modifications.
 * Immediate values cannot be frozen.
 */
MRB_API mrb_value
mrb_obj_freeze(mrb_state *mrb, mrb_value self)
{
  if (!mrb_immediate_p(self)) {
    struct RBasic *b = mrb_basic_ptr(self);
    if (!mrb_frozen_p(b)) {
      b->frozen = 1;
      if (b->c->tt == MRB_TT_SCLASS) b->c->frozen = 1;
    }
  }
  return self;
}

static mrb_value
mrb_obj_frozen(mrb_state *mrb, mrb_value self)
{
  return mrb_bool_value(mrb_immediate_p(self) || mrb_frozen_p(mrb_basic_ptr(self)));
}

/* 15.3.1.3.15 */
/*
 *  call-seq:
 *     obj.hash    -> int
 *
 *  Generates a `Integer` hash value for this object. This
 *  function must have the property that `a.eql?(b)` implies
 *  `a.hash == b.hash`. The hash value is used by class
 *  `Hash`. Any hash value that exceeds the capacity of a
 *  `Integer` will be truncated before being used.
 */
static mrb_value
mrb_obj_hash(mrb_state *mrb, mrb_value self)
{
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(self)) {
    return mrb_bint_hash(mrb, self);
  }
#endif
  return mrb_int_value(mrb, mrb_obj_id(self));
}

/* 15.3.1.3.16 */
mrb_value
mrb_obj_init_copy(mrb_state *mrb, mrb_value self)
{
  mrb_value orig = mrb_get_arg1(mrb);

  if (mrb_obj_equal(mrb, self, orig)) return self;
  if ((mrb_type(self) != mrb_type(orig)) || (mrb_obj_class(mrb, self) != mrb_obj_class(mrb, orig))) {
      mrb_raise(mrb, E_TYPE_ERROR, "initialize_copy should take same class object");
  }
  return self;
}

/* Kernel#initialize_dup and Kernel#initialize_clone: what dup and clone call
   on the copy, for a class to tell the two apart. Both call initialize_copy.
   initialize_clone also takes the `freeze:` given to clone, and ignores it. */
mrb_value
mrb_obj_init_dup(mrb_state *mrb, mrb_value self)
{
  mrb_value orig = mrb_get_arg1(mrb);
  mrb_funcall_argv(mrb, self, MRB_SYM(initialize_copy), 1, &orig);
  return self;
}

mrb_value
mrb_obj_init_clone(mrb_state *mrb, mrb_value self)
{
  mrb_value orig;
  if (mrb->c->ci->kw) {
    mrb_sym name = MRB_SYM(freeze);
    mrb_value freeze;
    const mrb_kwargs kw = {1, 0, &name, &freeze, NULL};
    mrb_get_args(mrb, "o:", &orig, &kw);
    mrb_clone_freeze_check(mrb, freeze);
  }
  else {
    orig = mrb_get_arg1(mrb);
  }
  mrb_funcall_argv(mrb, self, MRB_SYM(initialize_copy), 1, &orig);
  return self;
}

/*
 * Checks if the object `obj` is an instance of the class `c`.
 */
MRB_API mrb_bool
mrb_obj_is_instance_of(mrb_state *mrb, mrb_value obj, const struct RClass* c)
{
  if (mrb_obj_class(mrb, obj) == c) return TRUE;
  return FALSE;
}

/* 15.3.1.3.19 */
/*
 *  call-seq:
 *     obj.instance_of?(class)    -> true or false
 *
 *  Returns `true` if *obj* is an instance of the given
 *  class. See also `Object#kind_of?`.
 */
static mrb_value
obj_is_instance_of(mrb_state *mrb, mrb_value self)
{
  struct RClass *c;

  mrb_get_args(mrb, "c", &c);

  return mrb_bool_value(mrb_obj_is_instance_of(mrb, self, c));
}

/* 15.3.1.3.24 */
/* 15.3.1.3.26 */
/*
 *  call-seq:
 *     obj.is_a?(class)       -> true or false
 *     obj.kind_of?(class)    -> true or false
 *
 *  Returns `true` if *class* is the class of
 *  *obj*, or if *class* is one of the superclasses of
 *  *obj* or modules included in *obj*.
 *
 *     module M;    end
 *     class A
 *       include M
 *     end
 *     class B < A; end
 *     class C < B; end
 *     b = B.new
 *     b.instance_of? A   #=> false
 *     b.instance_of? B   #=> true
 *     b.instance_of? C   #=> false
 *     b.instance_of? M   #=> false
 *     b.kind_of? A       #=> true
 *     b.kind_of? B       #=> true
 *     b.kind_of? C       #=> false
 *     b.kind_of? M       #=> true
 */
static mrb_value
mrb_obj_is_kind_of_m(mrb_state *mrb, mrb_value self)
{
  struct RClass *c;

  mrb_get_args(mrb, "c", &c);

  return mrb_bool_value(mrb_obj_is_kind_of(mrb, self, c));
}

/* 15.3.1.3.32 */
/*
 * call_seq:
 *   nil.nil?               -> true
 *   <anything_else>.nil?   -> false
 *
 * Only the object *nil* responds `true` to `nil?`.
 */
static mrb_value
mrb_false(mrb_state *mrb, mrb_value self)
{
  return mrb_false_value();
}

/* 15.3.1.2.12  */
/* 15.3.1.3.40 */
/*
 *  call-seq:
 *     raise
 *     raise(string)
 *     raise(exception [, string])
 *
 *  With no arguments, raises a `RuntimeError`
 *  With a single `String` argument, raises a
 *  `RuntimeError` with the string as a message. Otherwise,
 *  the first parameter should be the name of an `Exception`
 *  class (or an object that returns an `Exception` object when sent
 *  an `exception` message). The optional second parameter sets the
 *  message associated with the exception, and the third parameter is
 *  its backtrace, an Array of Strings (nil for the backtrace of this
 *  raise). Exceptions are caught by the `rescue` clause of `begin...end`
 *  blocks.
 *
 *     raise "Failed to create socket"
 *     raise ArgumentError, "No parameters", caller
 *
 *  The exception being handled (`$!`) becomes the cause of the one raised;
 *  `cause:` gives another, or with nil none.
 *
 *     raise ArgumentError, "bad value", cause: original_error
 */
mrb_value
mrb_f_raise(mrb_state *mrb, mrb_value self)
{
  mrb_value exc, mesg, bt = mrb_nil_value();
  mrb_sym kw_names[] = { MRB_SYM(cause) };
  mrb_value cause = mrb_undef_value(), opts = mrb_nil_value();
  mrb_kwargs kw = { 1, 0, kw_names, &cause, &opts };
  /* the keyword form allocates a Hash for the rest even when there are none */
  mrb_int argc = mrb->c->ci->kw ? mrb_get_args(mrb, "|ooo:", &exc, &mesg, &bt, &kw)
                                : mrb_get_args(mrb, "|ooo", &exc, &mesg, &bt);

  /* keywords other than cause: are a Hash argument, as in CRuby */
  if (mrb_hash_p(opts) && !mrb_hash_empty_p(mrb, opts)) {
    switch (argc) {
    case 0: exc = opts; break;
    case 1: mesg = opts; break;
    case 2: bt = opts; break;
    default: mrb_argnum_error(mrb, argc + 1, 0, 3);
    }
    argc++;
  }

  mrb->c->ci->mid = 0;
  switch (argc) {
  case 0:
    if (!mrb_undef_p(cause)) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "only cause is given with no arguments");
    }
    /* Re-raise what a rescue clause is running, which is what `$!` names.
       Outside one it is nil, and there being nothing to re-raise is itself
       the RuntimeError.  `!` is not a word, so MRB_GVSYM() cannot spell the
       name and it is interned here, as `$~` and `$?` are. */
    exc = mrb_gv_get(mrb, mrb_intern_lit(mrb, "$!"));
    if (!mrb_nil_p(exc)) {
      mrb_exc_raise(mrb, exc);
    }
    mrb_raise(mrb, E_RUNTIME_ERROR, "");
    break;
  case 1:
    if (mrb_string_p(exc)) {
      mesg = exc;
      exc = mrb_obj_value(E_RUNTIME_ERROR);
    }
    else {
      mesg = mrb_undef_value();
    }
    /* fall through */
  default:
    exc = mrb_make_exception(mrb, exc, mesg);
    /* the third argument is the backtrace, an Array of Strings; nil leaves
       the one the raise records */
    if (argc > 2 && !mrb_nil_p(bt)) {
      mrb_funcall_argv(mrb, exc, MRB_SYM(set_backtrace), 1, &bt);
    }
    mrb_exc_raise_with_cause(mrb, exc, cause);
    break;
  }
  return mrb_nil_value();            /* not reached */
}

/* 15.3.1.3.41 */
/*
 *  call-seq:
 *     obj.remove_instance_variable(symbol)    -> obj
 *
 *  Removes the named instance variable from *obj*, returning that
 *  variable's value.
 *
 *     class Dummy
 *       attr_reader :var
 *       def initialize
 *         @var = 99
 *       end
 *       def remove
 *         remove_instance_variable(:@var)
 *       end
 *     end
 *     d = Dummy.new
 *     d.var      #=> 99
 *     d.remove   #=> 99
 *     d.var      #=> nil
 */
static mrb_value
mrb_obj_remove_instance_variable(mrb_state *mrb, mrb_value self)
{
  mrb_sym sym;

  mrb_get_args(mrb, "n", &sym);
  mrb_iv_name_sym_check(mrb, sym);
  mrb_value val = mrb_iv_remove(mrb, self, sym);
  if (mrb_undef_p(val)) {
    mrb_name_error(mrb, sym, "instance variable %n not defined", sym);
  }
  return val;
}

/* 15.3.1.3.43 */
/*
 *  call-seq:
 *     obj.respond_to?(symbol, include_private=false) -> true or false
 *
 *  Returns `true` if _obj_ responds to the given
 *  method. Private and protected methods are included in the search
 *  only if the optional second parameter evaluates to `true`.
 *
 *  If the method is defined but unimplemented on this machine,
 *  as IO#pread in a build without pread(2), false is returned
 *  and `respond_to_missing?` is not consulted.
 *
 *  If the method is not defined, or is defined where the second
 *  parameter does not reach it, `respond_to_missing?` method is
 *  called and the result is returned.
 */
static mrb_bool
obj_respond_to_p(mrb_state *mrb, mrb_value self, mrb_sym id, mrb_bool priv)
{
  struct RClass *c = mrb_class(mrb, self);
#ifdef MRB_USE_REFINEMENTS
  mrb_method_t m = mrb_vm_find_method_in_scope(mrb, mrb_vm_caller_refinements(mrb), c, &c, id);
#else
  mrb_method_t m = mrb_method_search_vm(mrb, &c, id);
#endif
  if (!MRB_METHOD_UNDEF_P(m)) {
    /* A method that is unimplemented on this machine answers a plain false,
       and leaves `respond_to_missing?` nothing to add. */
    if (MRB_METHOD_NOTIMPL_P(m)) return FALSE;
    /* A method the caller may not reach is answered as if it were not there,
       so `respond_to_missing?` gets its say, as in CRuby. */
    if (priv || !(m.flags & (MRB_METHOD_PRIVATE_FL|MRB_METHOD_PROTECTED_FL))) {
      return TRUE;
    }
  }
  /* An entry `undef_method` left behind is not a redefinition: it stops the
     lookup without standing for one, so it is not asked, as in CRuby. */
  mrb_sym rtm_id = MRB_SYM_Q(respond_to_missing);
  if (!mrb_func_basic_p(mrb, self, rtm_id, mrb_false) && mrb_respond_to(mrb, self, rtm_id)) {
    mrb_value v = mrb_funcall_argv2(mrb, self, rtm_id, mrb_symbol_value(id), mrb_bool_value(priv));
    return mrb_bool(v);
  }
  return FALSE;
}

static mrb_value
obj_respond_to(mrb_state *mrb, mrb_value self)
{
  mrb_sym id;
  mrb_bool priv = FALSE;

  mrb_get_args(mrb, "n|b", &id, &priv);
  return mrb_bool_value(obj_respond_to_p(mrb, self, id, priv));
}

static mrb_value
mrb_obj_ceqq(mrb_state *mrb, mrb_value self)
{
  mrb_value v = mrb_get_arg1(mrb);
  mrb_sym eqq = MRB_OPSYM(eqq);
  mrb_value ary;

  mrb->c->ci->mid = 0;
  if (mrb_array_p(self)) {
    ary = self;
  }
  else if (mrb_nil_p(self)) {
    return mrb_false_value();
  }
  else if (!mrb_respond_to(mrb, self, MRB_SYM(to_a))) {
    mrb_value c = mrb_funcall_argv(mrb, self, eqq, 1, &v);
    if (mrb_test(c)) return mrb_true_value();
    return mrb_false_value();
  }
  else {
    ary = mrb_funcall_argv(mrb, self, MRB_SYM(to_a), 0, NULL);
    if (mrb_nil_p(ary)) {
      return mrb_funcall_argv(mrb, self, eqq, 1, &v);
    }
    mrb_ensure_array_type(mrb, ary);
  }
  /* A pattern's #=== can replace `ary` with a shorter array, which moves the
     buffer as well as the length, so the next index has to be checked against
     what RARRAY_PTR() now points at. The saved length stays as the upper
     bound: a pattern that grows the array does not extend the traversal. */
  mrb_int len = RARRAY_LEN(ary);
  for (mrb_int i=0; i<len && i<RARRAY_LEN(ary); i++) {
    mrb_value c = mrb_funcall_argv(mrb, RARRAY_PTR(ary)[i], eqq, 1, &v);
    if (mrb_test(c)) return mrb_true_value();
  }
  return mrb_false_value();
}

// ISO 15.3.1.2.10 Kernel.print
// ISO 15.3.1.3.35 Kernel#print
mrb_value mrb_print_m(mrb_state *mrb, mrb_value self);

#ifndef HAVE_MRUBY_IO_GEM
// ISO 15.3.1.2.9   Kernel.p
// ISO 15.3.1.3.34  Kernel#p
//
// Print human readable object description
//
static mrb_value
mrb_p_m(mrb_state *mrb, mrb_value self)
{
  mrb_int argc;
  mrb_value *argv;

  mrb_get_args(mrb, "*", &argv, &argc);
  if (argc == 0) return mrb_nil_value();
  for (mrb_int i=0; i<argc; i++) {
    mrb_p(mrb, argv[i]);
  }
  if (argc == 1) return argv[0];
  return mrb_ary_new_from_values(mrb, argc, argv);
}
#endif

#ifdef MRB_USE_TO_ARY
mrb_value mrb_obj_missing(mrb_state *mrb, mrb_value mod);

static mrb_value
to_ary_missing(mrb_state *mrb, void *obj)
{
  mrb_value mid = mrb_symbol_value(MRB_SYM(to_ary));
  return mrb_funcall_argv(mrb, *(mrb_value*)obj, MRB_SYM(method_missing), 1, &mid);
}

/* What `to_ary` of `obj` answers, private or not, and nil where the object has
   none. This asks what CRuby's `rb_check_funcall` does: a `respond_to?` the
   object redefines, then the method, then `respond_to_missing?`, and then a
   `method_missing` it redefines. The NoMethodError of that one says there is
   no `to_ary`, unless one of the others said there is. Refinements have no
   say. */
static mrb_value
check_to_ary(mrb_state *mrb, mrb_value obj)
{
  mrb_value args[2] = {mrb_symbol_value(MRB_SYM(to_ary)), mrb_true_value()};
  mrb_bool vouched = FALSE;     /* the object said it has the method */
  struct RClass *c = mrb_class(mrb, obj);
  mrb_method_t m = mrb_method_search_vm(mrb, &c, MRB_SYM_Q(respond_to));

  if (!MRB_METHOD_UNDEF_P(m) && !mrb_func_basic_p(mrb, obj, MRB_SYM_Q(respond_to), obj_respond_to)) {
    /* one that takes the name only is not told about private methods */
    mrb_aspec const positional = MRB_ARGS_ARG(31, 31) | MRB_ARGS_REST() | MRB_ARGS_POST(31);
    mrb_bool name_only = MRB_METHOD_FUNC_P(m)
      ? (MRB_MT_ASPEC(m.flags) & positional) == MRB_ARGS_REQ(1)
      : mrb_proc_arity(MRB_METHOD_PROC(m)) == 1;
    mrb_int argc = name_only ? 1 : 2;
    if (!mrb_test(mrb_funcall_argv(mrb, obj, MRB_SYM_Q(respond_to), argc, args))) return mrb_nil_value();
    vouched = TRUE;
  }
  if (mrb_respond_to(mrb, obj, MRB_SYM(to_ary))) return mrb_funcall_argv(mrb, obj, MRB_SYM(to_ary), 0, NULL);
  if (mrb_respond_to(mrb, obj, MRB_SYM_Q(respond_to_missing)) &&
      !mrb_func_basic_p(mrb, obj, MRB_SYM_Q(respond_to_missing), mrb_false)) {
    if (!mrb_test(mrb_funcall_argv(mrb, obj, MRB_SYM_Q(respond_to_missing), 2, args))) return mrb_nil_value();
    vouched = TRUE;
  }
  if (!mrb_respond_to(mrb, obj, MRB_SYM(method_missing)) ||
      mrb_func_basic_p(mrb, obj, MRB_SYM(method_missing), mrb_obj_missing)) return mrb_nil_value();
  if (vouched) return to_ary_missing(mrb, &obj);

  mrb_bool error;
  mrb_value ary = mrb_protect_error(mrb, to_ary_missing, &obj, &error);
  if (!error) return ary;
  if (!mrb_obj_is_kind_of(mrb, ary, E_NOMETHOD_ERROR)) mrb_exc_raise(mrb, ary);
  return mrb_nil_value();
}

/* What a multiple assignment or a block takes apart when it is given `v`:
   the array `v` is or its `to_ary` answers, and `v` itself where there is no
   `to_ary` or it answers nil. Can call back into the VM. */
mrb_value
mrb_masgn_ary(mrb_state *mrb, mrb_value v)
{
  if (mrb_array_p(v)) return v;

  mrb_value ary = check_to_ary(mrb, v);
  if (mrb_nil_p(ary)) return v;
  if (!mrb_array_p(ary)) {
    mrb_raisef(mrb, E_TYPE_ERROR, "can't convert %Y into Array (%Y#to_ary gives %Y)", v, v, ary);
  }
  return ary;
}

/* `Object.__masgn_ary(v)`: the call the compiler emits before the targets of
   a multiple assignment. */
static mrb_value
obj_s_masgn_ary(mrb_state *mrb, mrb_value self)
{
  return mrb_masgn_ary(mrb, mrb_get_arg1(mrb));
}
#endif

/* defined? runtime helpers: each returns the CRuby result string, or nil when
   undefined. The compiler emits calls to these for `defined?(...)` operands
   whose kind can only be resolved at run time. */

/* `defined?(meth)`, a call on self with no receiver written: the answer is
   what `respond_to?(:meth, true)` says, asked of the caller's own self, the
   way CRuby's `rb_obj_respond_to` decides it.  A `respond_to?` the object
   redefines is what gets asked, and `respond_to_missing?` where the method
   is not there; a call with a receiver written is answered elsewhere, on
   the terms that call would be made on. */
static mrb_value
mrb_f_defined_method(mrb_state *mrb, mrb_value self)
{
  mrb_sym sym;
  mrb_get_args(mrb, "n", &sym);
  mrb_sym rt_id = MRB_SYM_Q(respond_to);
  mrb_bool found;
  if (mrb_func_basic_p(mrb, self, rt_id, obj_respond_to) || !mrb_respond_to(mrb, self, rt_id)) {
    found = obj_respond_to_p(mrb, self, sym, TRUE);
  }
  else {
    found = mrb_test(mrb_funcall_argv2(mrb, self, rt_id, mrb_symbol_value(sym), mrb_true_value()));
  }
  if (found) return mrb_str_new_lit_frozen(mrb, "method");
  return mrb_nil_value();
}

static mrb_value
mrb_f_defined_ivar(mrb_state *mrb, mrb_value self)
{
  mrb_sym sym;
  mrb_get_args(mrb, "n", &sym);
  if (mrb_iv_defined(mrb, self, sym)) return mrb_str_new_lit_frozen(mrb, "instance-variable");
  return mrb_nil_value();
}

static mrb_value
mrb_f_defined_const(mrb_state *mrb, mrb_value self)
{
  mrb_sym sym;
  mrb_get_args(mrb, "n", &sym);
  /* resolve in the caller's lexical scope (ci[-1]), not this helper's */
  mrb_callinfo *ci = &mrb->c->ci[-1];
  if (ci >= mrb->c->cibase && ci->proc &&
      mrb_vm_const_defined_p(mrb, ci, sym)) {
    return mrb_str_new_lit_frozen(mrb, "constant");
  }
  return mrb_nil_value();
}

static mrb_value
mrb_f_defined_yield(mrb_state *mrb, mrb_value self)
{
  /* mrb_f_block_given_p_m inspects ci[-1], i.e. the frame that used defined? */
  if (mrb_test(mrb_f_block_given_p_m(mrb, self))) return mrb_str_new_lit_frozen(mrb, "yield");
  return mrb_nil_value();
}

static mrb_value
mrb_f_defined_gvar(mrb_state *mrb, mrb_value self)
{
  mrb_sym sym;
  mrb_get_args(mrb, "n", &sym);
  if (mrb_gv_defined(mrb, sym)) return mrb_str_new_lit_frozen(mrb, "global-variable");
  return mrb_nil_value();
}

static mrb_value
mrb_f_defined_cvar(mrb_state *mrb, mrb_value self)
{
  mrb_sym sym;
  mrb_get_args(mrb, "n", &sym);
  /* class-variable scope follows the caller's lexical class (ci[-1]) */
  mrb_callinfo *ci = &mrb->c->ci[-1];
  if (ci >= mrb->c->cibase && ci->proc &&
      mrb_vm_cv_defined_p(mrb, ci->proc, sym)) {
    return mrb_str_new_lit_frozen(mrb, "class variable");
  }
  return mrb_nil_value();
}

static mrb_value
mrb_f_defined_super(mrb_state *mrb, mrb_value self)
{
  /* "super" is defined when the caller's method has a super method */
  mrb_callinfo *ci = &mrb->c->ci[-1];
  if (ci < mrb->c->cibase) return mrb_nil_value();
  mrb_sym mid;
  struct RClass *tc = mrb_vm_super_scope(ci, &mid);
  if (mid != 0 && tc != NULL && tc->super != NULL) {
    struct RClass *c = tc->super;
    mrb_method_t m = mrb_method_search_vm(mrb, &c, mid);
    if (!MRB_METHOD_UNDEF_P(m)) return mrb_str_new_lit_frozen(mrb, "super");
  }
  return mrb_nil_value();
}

/* The module Kernel#autoload registers on: the caller's cref, as in CRuby */
static struct RClass*
autoload_cref_class(mrb_state *mrb)
{
  mrb_callinfo *ci = &mrb->c->ci[-1];
  struct RClass *c = NULL;

  if (ci >= mrb->c->cibase && ci->proc) c = mrb_vm_cref_class(mrb, ci);
  if (!c || c->tt == MRB_TT_SCLASS) c = mrb->object_class;
  return c;
}

/*
 *  call-seq:
 *     autoload(const, path)   -> nil
 *
 *  Module#autoload on the module the call is written in, Object at the
 *  top level.
 */
static mrb_value
mrb_f_autoload(mrb_state *mrb, mrb_value self)
{
  mrb_value *argv;
  mrb_int argc;

  mrb_get_args(mrb, "*", &argv, &argc);
  return mrb_funcall_argv(mrb, mrb_obj_value(autoload_cref_class(mrb)), MRB_SYM(autoload), argc, argv);
}

/*
 *  call-seq:
 *     autoload?(const, inherit = true)   -> String or nil
 *
 *  Module#autoload? on the module the call is written in.
 */
static mrb_value
mrb_f_autoload_p(mrb_state *mrb, mrb_value self)
{
  mrb_value *argv;
  mrb_int argc;

  mrb_get_args(mrb, "*", &argv, &argc);
  return mrb_funcall_argv(mrb, mrb_obj_value(autoload_cref_class(mrb)), MRB_SYM_Q(autoload), argc, argv);
}

/* `path` holds the names of a constant path from its root down, and `start`
   says where to look the first one up: nil for the caller's lexical scope
   (`A::B::C`), or the module the path is rooted at (`Object` for `::A::B`).
   Each name below the root resolves the way reading `outer::NAME` resolves
   it, so a constant Object holds is out of reach through any other module,
   and `const_missing` is not asked.  A name that is missing, or an outer
   value that is not a module, ends the walk at nil rather than raising.
   A pending autoload is loaded for every name but the last, as in CRuby. */
static mrb_value
mrb_f_defined_const_path(mrb_state *mrb, mrb_value self)
{
  mrb_value start, path;
  mrb_get_args(mrb, "oA", &start, &path);
  mrb_int len = RARRAY_LEN(path);
  mrb_int i = 0;
  mrb_value outer;

  if (len == 0) return mrb_nil_value();
  if (!mrb_symbol_p(RARRAY_PTR(path)[0])) return mrb_nil_value();
  if (mrb_nil_p(start)) {
    mrb_callinfo *ci = &mrb->c->ci[-1];
    if (ci < mrb->c->cibase || ci->proc == NULL) return mrb_nil_value();
    outer = mrb_vm_const_get_noraise(mrb, ci, mrb_symbol(RARRAY_PTR(path)[0]), len > 1);
    if (mrb_undef_p(outer)) return mrb_nil_value();
    i = 1;
  }
  else {
    outer = start;
  }
  /* An autoload runs Ruby, which can reach `path` through ObjectSpace and
     shrink it, so its length is read afresh each turn; it can also drop
     the constant that named `outer`, which is then held here alone. */
  int ai = mrb_gc_arena_save(mrb);
  for (; i < RARRAY_LEN(path); i++) {
    mrb_gc_arena_restore(mrb, ai);
    mrb_gc_protect(mrb, outer);
    enum mrb_vtype t = mrb_type(outer);
    if (t != MRB_TT_CLASS && t != MRB_TT_MODULE && t != MRB_TT_SCLASS) {
      return mrb_nil_value();
    }
    if (!mrb_symbol_p(RARRAY_PTR(path)[i])) return mrb_nil_value();
    outer = mrb_const_get_noraise(mrb, mrb_class_ptr(outer), mrb_symbol(RARRAY_PTR(path)[i]), i < RARRAY_LEN(path) - 1);
    if (mrb_undef_p(outer)) return mrb_nil_value();
  }
  return mrb_str_new_lit_frozen(mrb, "constant");
}

/* `defined?(recv.meth)`: the caller has evaluated the receiver and hands it
   over, and `self` here is the caller's own self, which is what decides
   whether a protected method is reachable.  Answer as a call would: a
   private method is not reachable through a receiver, and a name with no
   method behind it is left to `respond_to_missing?`. */
static mrb_value
mrb_f_defined_method_on(mrb_state *mrb, mrb_value self)
{
  mrb_value recv;
  mrb_sym sym;
  mrb_get_args(mrb, "on", &recv, &sym);
  struct RClass *c = mrb_class(mrb, recv);
#ifdef MRB_USE_REFINEMENTS
  mrb_method_t m = mrb_vm_find_method_in_scope(mrb, mrb_vm_caller_refinements(mrb), c, &c, sym);
#else
  mrb_method_t m = mrb_method_search_vm(mrb, &c, sym);
#endif
  if (MRB_METHOD_UNDEF_P(m)) {
    mrb_sym rtm_id = MRB_SYM_Q(respond_to_missing);
    if (!mrb_func_basic_p(mrb, recv, rtm_id, mrb_false) && mrb_respond_to(mrb, recv, rtm_id)) {
      mrb_value v = mrb_funcall_argv2(mrb, recv, rtm_id,
                                      mrb_symbol_value(sym), mrb_false_value());
      if (mrb_test(v)) return mrb_str_new_lit_frozen(mrb, "method");
    }
    return mrb_nil_value();
  }
  /* a method the build does not implement answers false to `respond_to?`,
     and answers nil here for the same reason */
  if (MRB_METHOD_NOTIMPL_P(m)) return mrb_nil_value();
  /* the visibility test the VM applies to OP_SEND, in the same order */
  if (m.flags & MRB_METHOD_PRIVATE_FL) return mrb_nil_value();
#ifdef MRB_USE_REFINEMENTS
  /* a protected method a refinement holds is reached from the refined class */
  if (MRB_CLASS_REFINEMENT_P(c)) c = c->super;
#endif
  if ((m.flags & MRB_METHOD_PROTECTED_FL) && !mrb_obj_is_kind_of(mrb, self, c)) {
    return mrb_nil_value();
  }
  return mrb_str_new_lit_frozen(mrb, "method");
}

/* ---------------------------*/
/*
 * A hash pattern reads what #deconstruct_keys answered through __pat_values,
 * which only Hash carries, so anything else lands here and gets the TypeError
 * CRuby raises for it.
 */
static mrb_value
obj_pat_values(mrb_state *mrb, mrb_value self)
{
  mrb_raise(mrb, E_TYPE_ERROR, "deconstruct_keys must return Hash");
  return mrb_nil_value();       /* not reached */
}

/* The helpers `defined?` compiles to, sent to self: on BasicObject, so that
   an object that is no Object has them too. */
static const mrb_mt_entry defined_rom_entries[] = {
  MRB_MT_ENTRY(mrb_f_defined_const_path, MRB_SYM_Q(__defined_const_path), MRB_ARGS_REQ(2) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_f_defined_method, MRB_SYM_Q(__defined_method), MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_f_defined_method_on, MRB_SYM_Q(__defined_method_on), MRB_ARGS_REQ(2) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_f_defined_ivar,   MRB_SYM_Q(__defined_ivar),   MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_f_defined_const,  MRB_SYM_Q(__defined_const),  MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_f_defined_yield,  MRB_SYM_Q(__defined_yield),  MRB_ARGS_NONE() | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_f_defined_gvar,   MRB_SYM_Q(__defined_gvar),   MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_f_defined_cvar,   MRB_SYM_Q(__defined_cvar),   MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_f_defined_super,  MRB_SYM_Q(__defined_super),  MRB_ARGS_NONE() | MRB_MT_PRIVATE),
};

/* internal: raises FrozenError when the receiver is frozen; what a method
   written in Ruby calls where no C function on its path would */
static mrb_value
obj_check_frozen(mrb_state *mrb, mrb_value self)
{
  mrb_check_frozen_value(mrb, self);
  return mrb_nil_value();
}

static const mrb_mt_entry kernel_rom_entries[] = {
  MRB_MT_ENTRY(mrb_eqq_m,                        MRB_OPSYM(eqq),        MRB_ARGS_REQ(1)),  /* 15.3.1.3.2  */
  MRB_MT_ENTRY(mrb_obj_not_match,                MRB_OPSYM(nmatch),      MRB_ARGS_REQ(1)),  /* 11.4.4 c) */
  MRB_MT_ENTRY(mrb_cmp_m,                        MRB_OPSYM(cmp),         MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(mrb_f_autoload,                   MRB_SYM(autoload),                  MRB_ARGS_REQ(2) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_f_autoload_p,                 MRB_SYM_Q(autoload),                MRB_ARGS_ARG(1,1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_f_block_given_p_m,    MRB_SYM_Q(block_given),                           MRB_ARGS_NONE() | MRB_MT_PRIVATE),  /* 15.3.1.3.6  */
  MRB_MT_ENTRY(mrb_obj_class_m,                  MRB_SYM(class),                     MRB_ARGS_NONE()),  /* 15.3.1.3.7  */
  MRB_MT_ENTRY(mrb_obj_clone_m,                  MRB_SYM(clone),                     MRB_ARGS_KEY(1,0)),  /* 15.3.1.3.8  */
  MRB_MT_ENTRY(mrb_obj_dup,                      MRB_SYM(dup),                       MRB_ARGS_NONE()),  /* 15.3.1.3.9  */
  MRB_MT_ENTRY(mrb_obj_equal_m,                  MRB_SYM_Q(eql),          MRB_ARGS_REQ(1)),  /* 15.3.1.3.10 */
  MRB_MT_ENTRY(mrb_obj_freeze,                   MRB_SYM(freeze),                    MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_obj_frozen,                   MRB_SYM_Q(frozen),                  MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_obj_extend,                   MRB_SYM(extend),          MRB_ARGS_REQ(1)|MRB_ARGS_REST()),  /* 15.3.1.3.13 */
  MRB_MT_ENTRY(mrb_obj_hash,                     MRB_SYM(hash),                      MRB_ARGS_NONE()),  /* 15.3.1.3.15 */
  MRB_MT_ENTRY(mrb_obj_init_copy,        MRB_SYM(initialize_copy),             MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),  /* 15.3.1.3.16 */
  MRB_MT_ENTRY(mrb_obj_init_clone,       MRB_SYM(initialize_clone),            MRB_ARGS_REQ(1) | MRB_ARGS_KEY(1,0) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_obj_init_dup,         MRB_SYM(initialize_dup),              MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_obj_inspect,                  MRB_SYM(inspect),                   MRB_ARGS_NONE()),  /* 15.3.1.3.17 */
  MRB_MT_ENTRY(obj_ivars_to_inspect,             MRB_SYM(instance_variables_to_inspect), MRB_ARGS_NONE() | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(obj_is_instance_of,               MRB_SYM_Q(instance_of),  MRB_ARGS_REQ(1)),  /* 15.3.1.3.19 */
  MRB_MT_ENTRY(mrb_obj_is_kind_of_m,             MRB_SYM_Q(is_a),         MRB_ARGS_REQ(1)),  /* 15.3.1.3.24 */
  MRB_MT_ENTRY(mrb_f_block_given_p_m,    MRB_SYM_Q(iterator),                               MRB_ARGS_NONE() | MRB_MT_PRIVATE),  /* 15.3.1.3.25 */
  MRB_MT_ENTRY(mrb_obj_is_kind_of_m,             MRB_SYM_Q(kind_of),      MRB_ARGS_REQ(1)),  /* 15.3.1.3.26 */
  MRB_MT_ENTRY(mrb_false,                        MRB_SYM_Q(nil),                     MRB_ARGS_NONE()),  /* 15.3.1.3.32 */
  MRB_MT_ENTRY(mrb_obj_id_m,                     MRB_SYM(object_id),                 MRB_ARGS_NONE()),  /* 15.3.1.3.33 */
  MRB_MT_ENTRY(mrb_f_raise,              MRB_SYM(raise),                       MRB_ARGS_OPT(3) | MRB_ARGS_KEY(1,1) | MRB_MT_PRIVATE),  /* 15.3.1.3.40 */
  MRB_MT_ENTRY(mrb_obj_remove_instance_variable, MRB_SYM(remove_instance_variable), MRB_ARGS_REQ(1)),  /* 15.3.1.3.41 */
  MRB_MT_ENTRY(obj_respond_to,                   MRB_SYM_Q(respond_to), MRB_ARGS_ARG(1,1)),  /* 15.3.1.3.43 */
  MRB_MT_ENTRY(mrb_any_to_s,                     MRB_SYM(to_s),                      MRB_ARGS_NONE()),  /* 15.3.1.3.46 */
  MRB_MT_ENTRY(mrb_obj_ceqq,                     MRB_SYM(__case_eqq),     MRB_ARGS_REQ(1)),  /* internal */
  MRB_MT_ENTRY(obj_check_frozen,                 MRB_SYM(__check_frozen), MRB_ARGS_NONE() | MRB_MT_PRIVATE),  /* internal */
  MRB_MT_ENTRY(obj_pat_values,                   MRB_SYM(__pat_values),   MRB_ARGS_REQ(1)),  /* internal */
  MRB_MT_ENTRY(mrb_false,                MRB_SYM_Q(respond_to_missing),      MRB_ARGS_ARG(1,1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_obj_method_recursive_p,       MRB_SYM_Q(__method_recursive), MRB_ARGS_ARG(1,1)),
#ifndef HAVE_MRUBY_IO_GEM
  MRB_MT_ENTRY(mrb_p_m, MRB_SYM(p),     MRB_ARGS_ANY() | MRB_MT_PRIVATE),  /* 15.3.1.3.34 */
  MRB_MT_ENTRY(mrb_print_m, MRB_SYM(print), MRB_ARGS_ANY() | MRB_MT_PRIVATE),  /* 15.3.1.3.35 */
#endif
};

/* Public counterparts on `Kernel` itself, so that the qualified form
   `Kernel.raise` works while the instance methods above stay private.
   This is what `module_function` gives these methods in CRuby. */
static const mrb_mt_entry kernel_module_function_entries[] = {
  MRB_MT_ENTRY(mrb_f_block_given_p_m, MRB_SYM_Q(block_given), MRB_ARGS_NONE()),  /* 15.3.1.2.2  */
  MRB_MT_ENTRY(mrb_f_block_given_p_m, MRB_SYM_Q(iterator),    MRB_ARGS_NONE()),  /* 15.3.1.2.5  */
  MRB_MT_ENTRY(mrb_f_raise,           MRB_SYM(raise),      MRB_ARGS_OPT(3) | MRB_ARGS_KEY(1,1)),  /* 15.3.1.2.12 */
#ifndef HAVE_MRUBY_IO_GEM
  MRB_MT_ENTRY(mrb_p_m,               MRB_SYM(p),          MRB_ARGS_ANY()),
  MRB_MT_ENTRY(mrb_print_m,           MRB_SYM(print),      MRB_ARGS_ANY()),
#endif
};

void
mrb_init_kernel(mrb_state *mrb)
{
  struct RClass *krn;

  mrb->kernel_module = krn = mrb_define_module_id(mrb, MRB_SYM(Kernel));                                                    /* 15.3.1 */

  MRB_MT_INIT_ROM(mrb, mrb_class_get_id(mrb, MRB_SYM(BasicObject)), defined_rom_entries);
  MRB_MT_INIT_ROM(mrb, krn, kernel_rom_entries);
  MRB_MT_INIT_ROM(mrb, mrb_singleton_class_ptr(mrb, mrb_obj_value(krn)),
                  kernel_module_function_entries);

  mrb_include_module(mrb, mrb->object_class, mrb->kernel_module);
#ifdef MRB_USE_TO_ARY
  mrb_define_class_method_id(mrb, mrb->object_class, MRB_SYM(__masgn_ary), obj_s_masgn_ary, MRB_ARGS_REQ(1));
#endif
}
