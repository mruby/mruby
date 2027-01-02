/*
** data.c - Data class
**
** See Copyright Notice in mruby.h
*/

#include <string.h>
#include <mruby.h>
#include <mruby/array.h>
#include <mruby/string.h>
#include <mruby/class.h>
#include <mruby/variable.h>
#include <mruby/hash.h>
#include <mruby/proc.h>
#include <mruby/internal.h>

#define RDATA_LEN(st) RARRAY_LEN(st)
#define RDATA_PTR(st) RARRAY_PTR(st)

#define data_p(o) (mrb_type(o) == MRB_TT_STRUCT)

static struct RClass *
data_class(mrb_state *mrb)
{
  return mrb_class_get_id(mrb, MRB_SYM(Data));
}

static void
data_corrupted(mrb_state *mrb)
{
  mrb_raise(mrb, E_TYPE_ERROR, "corrupted data");
}

static mrb_value
data_s_members(mrb_state *mrb, struct RClass *c)
{
  struct RClass* sclass = data_class(mrb);

  for (;;) {
    mrb_value mem = mrb_iv_get(mrb, mrb_obj_value(c), MRB_SYM(__members__));

    if (!mrb_nil_p(mem)) {
      if (!mrb_array_p(mem)) {
        data_corrupted(mrb);
      }
      return mem;
    }
    c = c->super;
    if (c == sclass || c == 0) {
      mrb_raise(mrb, E_TYPE_ERROR, "uninitialized data");
    }
  }
}

static mrb_value
data_members(mrb_state *mrb, mrb_value obj)
{
  if (!data_p(obj)) {
    data_corrupted(mrb);
  }

  mrb_value members = data_s_members(mrb, mrb_obj_class(mrb, obj));
  if (RDATA_LEN(obj) != RARRAY_LEN(members)) {
    mrb_raisef(mrb, E_TYPE_ERROR,
               "data size differs (%i required %i given)",
               RARRAY_LEN(members), RDATA_LEN(obj));
  }
  return members;
}

/*
 * call-seq:
 *   DataClass.members -> array
 *
 * Returns an array of symbols representing the names of the data
 * structure members for this class.
 *
 *   Customer = Data.define(:name, :address, :zip)
 *   Customer.members  #=> [:name, :address, :zip]
 */
static mrb_value
mrb_data_s_members(mrb_state *mrb, mrb_value klass)
{
  mrb_value members = data_s_members(mrb, mrb_class_ptr(klass));
  return mrb_ary_dup(mrb, members);
}

/*
 *  call-seq:
 *     data.members    -> array
 *
 *  Returns an array of strings representing the names of the instance
 *  variables.
 *
 *     Customer = Data.define(:name, :address, :zip)
 *     joe = Customer.new("Joe Smith", "123 Maple, Anytown NC", 12345)
 *     joe.members   #=> [:name, :address, :zip]
 */

static mrb_value
mrb_data_members(mrb_state *mrb, mrb_value obj)
{
  return mrb_data_s_members(mrb, mrb_obj_value(mrb_obj_class(mrb, obj)));
}

static mrb_value
data_ref(mrb_state *mrb, mrb_value obj, mrb_int i)
{
  mrb_int len = RDATA_LEN(obj);
  mrb_value *ptr = RDATA_PTR(obj);

  if (!ptr || len <= i)
    return mrb_nil_value();
  return ptr[i];
}

static mrb_value
mrb_data_ref(mrb_state *mrb, mrb_value obj)
{
  mrb_int argc = mrb_get_argc(mrb);
  if (argc != 0) {
    mrb_argnum_error(mrb, argc, 0, 0);
  }
  mrb_int i = mrb_integer(mrb_proc_cfunc_env_get(mrb, 0));
  return data_ref(mrb, obj, i);
}

static mrb_value
data_ref_0(mrb_state *mrb, mrb_value obj)
{
  return data_ref(mrb, obj, 0);
}

static mrb_value
data_ref_1(mrb_state *mrb, mrb_value obj)
{
  return data_ref(mrb, obj, 1);
}

static mrb_value
data_ref_2(mrb_state *mrb, mrb_value obj)
{
  return data_ref(mrb, obj, 2);
}

static mrb_value
data_ref_3(mrb_state *mrb, mrb_value obj)
{
  return data_ref(mrb, obj, 3);
}

#define DATA_DIRECT_REF_MAX 4

static mrb_func_t aref[DATA_DIRECT_REF_MAX] = {
  data_ref_0,
  data_ref_1,
  data_ref_2,
  data_ref_3,
};

static void
make_data_define_accessors(mrb_state *mrb, mrb_value members, struct RClass *c)
{
  const mrb_value *ptr_members = RARRAY_PTR(members);
  mrb_int len = RARRAY_LEN(members);
  int ai = mrb_gc_arena_save(mrb);

  for (mrb_int i=0; i<len; i++) {
    mrb_sym id = mrb_symbol(ptr_members[i]);

    if (i < DATA_DIRECT_REF_MAX) {
      mrb_define_method_id(mrb, c, id, aref[i], MRB_ARGS_NONE());
    }
    else {
      mrb_method_t m;
      mrb_value at = mrb_fixnum_value(i);
      struct RProc *aref = mrb_proc_new_cfunc_with_env(mrb, mrb_data_ref, 1, &at);
      mrb_proc_set_cfunc_aspec(aref, MRB_ARGS_NONE());
      MRB_METHOD_FROM_PROC(m, aref);
      mrb_define_method_raw(mrb, c, id, m);
      mrb_gc_arena_restore(mrb, ai);
    }
  }
}

static mrb_value mrb_data_initialize(mrb_state *mrb, mrb_value self);

/* Store the n values into a Data instance and freeze it, bypassing
   #initialize.  Used where #initialize is the default one. */
static void
data_store(mrb_state *mrb, mrb_value data, mrb_int n, mrb_value *vals)
{
  mrb_ary_resize(mrb, data, n);
  for (mrb_int i = 0; i < n; i++) {
    mrb_ary_set(mrb, data, i, vals[i]);
  }
  mrb_obj_freeze(mrb, data);
}

/* Raise for the keywords in the array `keys`, which are missing or unknown */
static void
data_keyword_error(mrb_state *mrb, const char *what, mrb_value keys)
{
  mrb_value names = mrb_str_new(mrb, NULL, 0);
  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int i = 0; i < RARRAY_LEN(keys); i++) {
    if (i > 0) mrb_str_cat_lit(mrb, names, ", ");
    mrb_str_cat_str(mrb, names, mrb_inspect(mrb, RARRAY_PTR(keys)[i]));
    mrb_gc_arena_restore(mrb, ai);
  }
  mrb_raisef(mrb, E_ARGUMENT_ERROR, "%s keyword%s: %v",
             what, RARRAY_LEN(keys) > 1 ? "s" : "", names);
}

/* Raise for `argc` positional arguments where there are not as many members */
static void
data_argnum_error(mrb_state *mrb, mrb_value members, mrb_int argc)
{
  mrb_int n = RARRAY_LEN(members);

  if (argc > n) {
    mrb_argnum_error(mrb, argc, 0, (int)n);
  }
  data_keyword_error(mrb, "missing",
                     mrb_ary_new_from_values(mrb, n - argc, RARRAY_PTR(members) + argc));
}

/* Returns the position `key` names among `members`, or -1 when it names none.
   A member is named by a symbol or a string; unlike Struct, which has `#[]` to
   index by position, Data takes no index here, as CRuby has it.  The search
   starts at `from`, where keys given in member order are found at once. */
static mrb_int
data_pos(mrb_state *mrb, mrb_value members, mrb_value key, mrb_int from)
{
  mrb_sym id;

  if (mrb_symbol_p(key)) {
    id = mrb_symbol(key);
  }
  else if (mrb_string_p(key)) {
    id = mrb_intern_check_str(mrb, key);
    if (id == 0) return -1;     /* no symbol of that name, so no such member */
  }
  else {
    mrb_raisef(mrb, E_TYPE_ERROR, "%!v is not a symbol nor a string", key);
    return -1;                  /* not reached */
  }

  const mrb_value *mems = RARRAY_PTR(members);
  mrb_int len = RARRAY_LEN(members);
  for (mrb_int n=0, i=from; n<len; n++, i++) {
    if (i >= len) i = 0;
    if (mrb_symbol(mems[i]) == id) return i;
  }
  return -1;
}

struct data_kw_arg {
  mrb_value members;
  mrb_value vals;               /* array with an element for each member */
  mrb_value unknown;            /* array of the keys naming no member, or nil */
  mrb_int next;                 /* where the next key is likely to be */
};

static int
data_kw_i(mrb_state *mrb, mrb_value key, mrb_value val, void *p)
{
  struct data_kw_arg *arg = (struct data_kw_arg*)p;
  mrb_int pos = data_pos(mrb, arg->members, key, arg->next);

  if (pos >= 0) {
    mrb_ary_set(mrb, arg->vals, pos, val);
    arg->next = pos + 1;
  }
  else {
    if (mrb_nil_p(arg->unknown)) arg->unknown = mrb_ary_new(mrb);
    mrb_ary_push(mrb, arg->unknown, key);
  }
  return 0;
}

/* Put the values of the hash `kw` into the array `vals`, which holds undef for
   every member that has to be given.  A key is a symbol or a string. */
static void
data_take_keywords(mrb_state *mrb, mrb_value members, mrb_value vals, mrb_value kw)
{
  struct data_kw_arg arg = {members, vals, mrb_nil_value(), 0};
  mrb_value missing = mrb_nil_value();

  mrb_hash_foreach(mrb, mrb_hash_ptr(kw), data_kw_i, &arg);
  for (mrb_int i = 0; i < RARRAY_LEN(members); i++) {
    if (mrb_undef_p(RARRAY_PTR(vals)[i])) {
      if (mrb_nil_p(missing)) missing = mrb_ary_new(mrb);
      mrb_ary_push(mrb, missing, RARRAY_PTR(members)[i]);
    }
  }
  if (!mrb_nil_p(missing)) data_keyword_error(mrb, "missing", missing);
  if (!mrb_nil_p(arg.unknown)) data_keyword_error(mrb, "unknown", arg.unknown);
}

/* An array for data_take_keywords(), with no member given yet */
static mrb_value
data_vals_new(mrb_state *mrb, mrb_int n)
{
  mrb_value vals = mrb_ary_new_capa(mrb, n);

  mrb_ary_ptr(vals)->c = NULL;  /* hide from ObjectSpace.each_object */
  for (mrb_int i = 0; i < n; i++) {
    mrb_ary_push(mrb, vals, mrb_undef_value());
  }
  return vals;
}

/*
 * call-seq:
 *   DataClass.new(*args)     -> data_instance
 *   DataClass.new(**kwargs)  -> data_instance
 *
 * Creates a new instance of the data structure. Arguments can be provided
 * either positionally (in the order the members were defined) or as
 * keyword arguments using member names, which can be symbols or strings.
 *
 *   Customer = Data.define(:name, :address, :zip)
 *   Customer.new("Joe", "123 Main St", 12345)
 *   Customer.new(name: "Joe", address: "123 Main St", zip: 12345)
 */
static mrb_value
mrb_data_new(mrb_state *mrb, mrb_value self)
{
  struct RClass *c = mrb_class_ptr(self);
  mrb_value members = data_s_members(mrb, c);
  mrb_int n = RARRAY_LEN(members);
  mrb_value *mems = RARRAY_PTR(members);

  mrb_value data = mrb_obj_value(MRB_OBJ_ALLOC(mrb, MRB_TT_STRUCT, c));

  if (!mrb_func_basic_p(mrb, data, MRB_SYM(initialize), mrb_data_initialize)) {
    /* overridden initialize: forward the arguments as keyword arguments and
       let the user-defined initialize decide what is required (matches CRuby).
       Positional arguments map to members in definition order. */
    mrb_int argc;
    const mrb_value *argv;
    mrb_value kwrest = mrb_nil_value();
    const mrb_kwargs kw = {0, 0, NULL, NULL, &kwrest};
    mrb_get_args(mrb, "*:", &argv, &argc, &kw);
    if (argc > n) {
      data_argnum_error(mrb, members, argc);
    }
    mrb_value hash = mrb_hash_new_capa(mrb, n);
    for (mrb_int i = 0; i < argc; i++) {
      mrb_hash_set(mrb, hash, mems[i], argv[i]);
    }
    if (!mrb_nil_p(kwrest)) {
      mrb_hash_merge(mrb, hash, kwrest);
    }
    mrb_funcall_argv(mrb, data, MRB_SYM(__init_with_kw), 1, &hash);
    return data;
  }

  /* default initialize: store the members directly (fast path) */
  mrb_value *vals;
  if (mrb->c->ci->kw) {
    mrb_value kwrest;
    const mrb_kwargs kw = {0, 0, NULL, NULL, &kwrest};
    mrb_get_args(mrb, ":", &kw);
    mrb_value ary = data_vals_new(mrb, n);
    data_take_keywords(mrb, members, ary, kwrest);
    vals = RARRAY_PTR(ary);
  }
  else {
    mrb_int argc;
    mrb_get_args(mrb, "*", &vals, &argc);
    if (n != argc) {
      data_argnum_error(mrb, members, argc);
    }
  }

  data_store(mrb, data, n, vals);
  return data;
}

static mrb_value
make_data_class(mrb_state *mrb, mrb_value members, struct RClass *klass)
{
  struct RClass *c = mrb_class_new(mrb, klass);
  MRB_SET_INSTANCE_TT(c, MRB_TT_STRUCT);
  MRB_DEFINE_ALLOCATOR(c);

  mrb_undef_class_method(mrb, c, "define");
  mrb_define_class_method_id(mrb, c, MRB_SYM(new), mrb_data_new, MRB_ARGS_ANY());
  mrb_define_class_method_id(mrb, c, MRB_OPSYM(aref), mrb_data_new, MRB_ARGS_ANY());
  mrb_define_class_method_id(mrb, c, MRB_SYM(members), mrb_data_s_members, MRB_ARGS_NONE());
  /* RSTRUCT(data)->basic.c->super = c->c; */
  make_data_define_accessors(mrb, members, c);

  mrb_value data = mrb_obj_value(c);
  mrb_iv_set(mrb, data, MRB_SYM(__members__), members);
  return data;
}

/*
 *  call-seq:
 *     DataClass.define(arg, ...)       -> obj
 *
 *  `Data::define` returns a new `Class` object,
 *  which can then be used to create specific instances of the new
 *  data structure. The number of actual parameters must be
 *  equal to the number of attributes defined for this class.
 *  Passing too many or too less parameters will raise an
 *  `ArgumentError`.
 *
 *  The remaining methods listed in this section (class and instance)
 *  are defined for this generated class.
 *
 *     # Create a structure named by its constant
 *     Customer = Data.define(:name, :address)  #=> Customer
 *     Customer.new("Dave", "123 Main")         #=> #<data name="Dave", address="123 Main">
 */
static mrb_value
mrb_data_s_def(mrb_state *mrb, mrb_value klass)
{
  const mrb_value *argv;
  mrb_int argc;
  mrb_value b;

  mrb_get_args(mrb, "*&", &argv, &argc, &b);
  mrb_value rest = mrb_ary_new_from_values(mrb, argc, argv);
  /* The members become the class's __members__, which every method reads
     as an array of Symbols; Ruby must not reach it through ObjectSpace and
     rewrite it. Data.members hands out a copy. */
  mrb_ary_ptr(rest)->c = NULL; /* hide from ObjectSpace.each_object */
  for (mrb_int i=0; i<argc; i++) {
    mrb_sym id = mrb_obj_to_sym(mrb, RARRAY_PTR(rest)[i]);
    if (mrb_sym_writer_p(mrb, id)) {
      mrb_raisef(mrb, E_ARGUMENT_ERROR, "invalid data member: %n", id);
    }
    mrb_ary_set(mrb, rest, i, mrb_symbol_value(id));
  }
  /* check member duplication */
  mrb_int len = RARRAY_LEN(rest);
  mrb_value *p = RARRAY_PTR(rest);
  for (mrb_int i=0; i<len; i++) {
    mrb_sym sym = mrb_symbol(p[i]);
    for (mrb_int j=i+1; j<len; j++) {
      if (sym == mrb_symbol(p[j])) {
        mrb_raisef(mrb, E_ARGUMENT_ERROR, "duplicate member: %n", sym);
      }
    }
  }
  mrb_value data = make_data_class(mrb, rest, mrb_class_ptr(klass));
  if (!mrb_nil_p(b)) {
    mrb_yield_with_class(mrb, b, 1, &data, data, mrb_class_ptr(data));
  }
  return data;
}

/*
 * call-seq:
 *   data.initialize(hash) -> data
 *
 * Initializes the data structure with values from a hash.
 * This is typically called internally when creating data instances
 * with custom initialize methods.
 *
 *   # Usually called internally, not directly by user code
 */
static mrb_value
mrb_data_initialize(mrb_state *mrb, mrb_value self)
{
  /* self is not sized yet, so read members from the class (no length check) */
  mrb_value members = data_s_members(mrb, mrb_obj_class(mrb, self));
  mrb_int n = RARRAY_LEN(members);

  /* accept the members as keyword arguments (all required), matching CRuby */
  mrb_value kwrest;
  const mrb_kwargs kw = {0, 0, NULL, NULL, &kwrest};
  mrb_get_args(mrb, ":", &kw);
  mrb_value vals = data_vals_new(mrb, n);
  data_take_keywords(mrb, members, vals, kwrest);

  data_store(mrb, self, n, RARRAY_PTR(vals));
  return self;
}

/*
 * call-seq:
 *   data.initialize_copy(other_data) -> data
 *
 * Initializes this data structure as a copy of another data structure.
 * This is a private method used internally by dup and clone.
 *
 *   customer = Customer.new("Joe", "123 Main St", 12345)
 *   copy = customer.dup  # calls initialize_copy internally
 */
static mrb_value
mrb_data_init_copy(mrb_state *mrb, mrb_value copy)
{
  mrb_value s = mrb_get_arg1(mrb);

  if (mrb_obj_equal(mrb, copy, s)) return copy;
  if (!mrb_obj_is_instance_of(mrb, s, mrb_obj_class(mrb, copy))) {
    mrb_raise(mrb, E_TYPE_ERROR, "wrong argument class");
  }
  if (!data_p(s)) {
    data_corrupted(mrb);
  }
  mrb_ary_replace(mrb, copy, s);
  mrb_obj_freeze(mrb, copy);
  return copy;
}

/*
 *  call-seq:
 *     data == other_data     -> true or false
 *
 *  Equality---Returns `true` if *other_data* is
 *  equal to this one: they must be of the same class as generated by
 *  `Data::define`, and all values of must be equal
 *  (according to `Object#==`).
 *
 *     Customer = Data.define(:name, :address, :zip)
 *     joe  = Customer.new("Joe Smith", "123 Maple, Anytown NC", 12345)
 *     joe2 = Customer.new("Joe Smith", "123 Maple, Anytown NC", 12345)
 *     jane = Customer.new("Jane Doe", "456 Elm, Anytown NC", 12345)
 *     joe == joe2   #=> true
 *     joe == jane   #=> false
 */

static mrb_value
mrb_data_equal(mrb_state *mrb, mrb_value s)
{
  mrb_value s2 = mrb_get_arg1(mrb);

  if (mrb_obj_equal(mrb, s, s2)) {
    return mrb_true_value();
  }
  if (mrb_obj_class(mrb, s) != mrb_obj_class(mrb, s2)) {
    return mrb_false_value();
  }
  if (RDATA_LEN(s) != RDATA_LEN(s2)) {
    return mrb_false_value();
  }
  mrb_value *ptr = RDATA_PTR(s);
  mrb_value *ptr2 = RDATA_PTR(s2);
  mrb_int len = RDATA_LEN(s);
  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int i=0; i<len; i++) {
    if (!mrb_equal(mrb, ptr[i], ptr2[i])) {
      return mrb_false_value();
    }
    mrb_gc_arena_restore(mrb, ai);
  }

  return mrb_true_value();
}

/*
 * call-seq:
 *   data.eql?(other)   -> true or false
 *
 * Two structures are equal if they are the same object, or if all their
 * fields are equal (using `Object#eql?`).
 */
static mrb_value
mrb_data_eql(mrb_state *mrb, mrb_value s)
{
  mrb_value s2 = mrb_get_arg1(mrb);

  if (mrb_obj_equal(mrb, s, s2)) {
    return mrb_true_value();
  }
  if (mrb_obj_class(mrb, s) != mrb_obj_class(mrb, s2)) {
    return mrb_false_value();
  }
  if (RDATA_LEN(s) != RDATA_LEN(s2)) {
    return mrb_false_value();
  }
  mrb_value *ptr = RDATA_PTR(s);
  mrb_value *ptr2 = RDATA_PTR(s2);
  mrb_int len = RDATA_LEN(s);
  for (mrb_int i=0; i<len; i++) {
    if (!mrb_eql(mrb, ptr[i], ptr2[i])) {
      return mrb_false_value();
    }
  }

  return mrb_true_value();
}

/*
 * call-seq:
 *   data.hash   -> integer
 *
 * Returns the hash value for this object. Two objects that are `eql?` have the
 * same hash value, so either one finds the other as a key in a Hash.
 */
static mrb_value
mrb_data_hash(mrb_state *mrb, mrb_value s)
{
  struct RClass *c = mrb_obj_class(mrb, s);
  uint32_t hash = mrb_byte_hash((const uint8_t*)&c, sizeof(c));

  /* a member can lead back to this object; stop there */
  if (MRB_RECURSIVE_UNARY_P(mrb, MRB_SYM(hash), s)) {
    return mrb_int_value(mrb, hash);
  }
  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int i=0; i<RDATA_LEN(s); i++) {
    uint32_t h = mrb_obj_hash_code(mrb, RDATA_PTR(s)[i]);
    hash = mrb_byte_hash_step((const uint8_t*)&h, sizeof(h), hash);
    mrb_gc_arena_restore(mrb, ai);
  }

  return mrb_int_value(mrb, hash);
}

/*
 * call-seq:
 *    data.to_h -> hash
 *
 * Create a hash from member names and values.
 */
static mrb_value
mrb_data_to_h(mrb_state *mrb, mrb_value self)
{
  mrb_value members = data_members(mrb, self);
  mrb_value *mems = RARRAY_PTR(members);

  mrb_value ret = mrb_hash_new_capa(mrb, RARRAY_LEN(members));
  mrb_int len = RARRAY_LEN(members);
  for (mrb_int i=0; i<len; i++) {
    mrb_hash_set(mrb, ret, mems[i], RARRAY_PTR(self)[i]);
  }

  return ret;
}

/*
 * call-seq:
 *    data.deconstruct              -> array
 *    data.deconstruct_keys(keys)   -> hash
 *
 * The two hooks the array and hash patterns of `case/in` call.  `deconstruct`
 * answers the values, in member order.  `deconstruct_keys` answers the members
 * `keys` names and their values, or every member when `keys` is nil.
 *
 * `deconstruct_keys` stops at the first key naming no member, and answers an
 * empty hash when there are more keys than members: a pattern asking for a key
 * the object does not have cannot match, whatever the remaining keys hold.
 *
 *    Point = Data.define(:x, :y)
 *    point = Point.new(1, 2)
 *    point.deconstruct              #=> [1, 2]
 *    point.deconstruct_keys([:x])   #=> {x: 1}
 *    point.deconstruct_keys([:z])   #=> {}
 *
 * A key that is neither a symbol nor a string raises TypeError.
 */
static mrb_value
mrb_data_deconstruct(mrb_state *mrb, mrb_value self)
{
  return mrb_ary_new_from_values(mrb, RDATA_LEN(self), RDATA_PTR(self));
}

static mrb_value
mrb_data_deconstruct_keys(mrb_state *mrb, mrb_value self)
{
  mrb_value keys = mrb_get_arg1(mrb);

  if (mrb_nil_p(keys)) return mrb_data_to_h(mrb, self);
  if (!mrb_array_p(keys)) {
    mrb_raisef(mrb, E_TYPE_ERROR, "wrong argument type %T (expected Array or nil)", keys);
  }

  mrb_int klen = RARRAY_LEN(keys);
  mrb_value members = data_members(mrb, self);
  if (RARRAY_LEN(members) < klen) return mrb_hash_new(mrb);

  mrb_value ret = mrb_hash_new_capa(mrb, klen);
  for (mrb_int i=0; i<klen; i++) {
    mrb_value key = RARRAY_PTR(keys)[i];
    mrb_int pos = data_pos(mrb, members, key, 0);
    if (pos < 0) break;
    mrb_hash_set(mrb, ret, key, RDATA_PTR(self)[pos]);
  }
  return ret;
}

/*
 * call-seq:
 *    data.to_s    -> string
 *    data.inspect -> string
 *
 * Returns a string representation of Data
 */
static mrb_value
mrb_data_to_s(mrb_state *mrb, mrb_value self)
{
  mrb_value members = data_members(mrb, self);
  mrb_int mlen = RARRAY_LEN(members);
  mrb_value *mems = RARRAY_PTR(members);
  mrb_value ret = mrb_str_new_lit(mrb, "#<data ");
  int ai = mrb_gc_arena_save(mrb);
  /* a member's inspect must not reach the string under construction */
  mrb_str_ptr(ret)->c = NULL; /* hide from ObjectSpace.each_object */
  mrb_value cname = mrb_class_path(mrb, mrb_class_real(mrb_class(mrb, self)));

  if (!mrb_nil_p(cname)) {
    mrb_str_cat_str(mrb, ret, cname);
    if (mlen > 0) mrb_str_cat_lit(mrb, ret, " ");
  }
  for (mrb_int i=0; i<mlen; i++) {
    mrb_int len;
    const char *name = mrb_sym_name_len(mrb, mrb_symbol(mems[i]), &len);
    if (i>0) mrb_str_cat_lit(mrb, ret, ", ");
    mrb_str_cat(mrb, ret, name, len);
    mrb_str_cat_lit(mrb, ret, "=");
    mrb_str_cat_str(mrb, ret, mrb_inspect(mrb, RARRAY_PTR(self)[i]));
    mrb_gc_arena_restore(mrb, ai);
  }
  mrb_str_cat_lit(mrb, ret, ">");
  mrb_str_ptr(ret)->c = mrb->string_class;

  return ret;
}

/*
 * call-seq:
 *    data.with(**kwargs) -> new_data
 *
 * Returns a shallow copy of self with the members named by the keyword
 * arguments replaced by the given values. A keyword can be a symbol or a
 * string. The remaining members keep their current values. A custom
 * `initialize` is called with every member, as from `new`. With no arguments,
 * returns self.
 *
 *    Point = Data.define(:x, :y)
 *    a = Point.new(x: 1, y: 2)
 *    a.with(y: 20)   #=> #<data Point x=1, y=20>
 *    a               #=> #<data Point x=1, y=2>  (unchanged)
 */
static mrb_value
mrb_data_with(mrb_state *mrb, mrb_value self)
{
  struct RClass *c = mrb_obj_class(mrb, self);
  mrb_value members = data_members(mrb, self);
  mrb_int n = RARRAY_LEN(members);

  /* positional arguments are not allowed */
  mrb_int argc = mrb_get_argc(mrb);
  if (argc > 0) {
    mrb_argnum_error(mrb, argc, 0, 0);
  }

  mrb_value kwrest;
  const mrb_kwargs kw = {0, 0, NULL, NULL, &kwrest};
  mrb_get_args(mrb, ":", &kw);
  /* no keyword arguments: nothing to update, return self (matches CRuby) */
  if (mrb_hash_empty_p(mrb, kwrest)) {
    return self;
  }

  mrb_value data = mrb_obj_value(MRB_OBJ_ALLOC(mrb, MRB_TT_STRUCT, c));
  if (!mrb_func_basic_p(mrb, data, MRB_SYM(initialize), mrb_data_initialize)) {
    /* overridden initialize: it gets every member, as from .new */
    mrb_value hash = mrb_data_to_h(mrb, self);
    mrb_hash_merge(mrb, hash, kwrest);
    mrb_funcall_argv(mrb, data, MRB_SYM(__init_with_kw), 1, &hash);
    return data;
  }

  /* members not given as keywords keep the receiver's current values */
  mrb_value vals = mrb_ary_new_from_values(mrb, n, RDATA_PTR(self));
  data_take_keywords(mrb, members, vals, kwrest);
  data_store(mrb, data, n, RARRAY_PTR(vals));
  return data;
}

/*
 *  A `Data` is a convenient way to bundle a number of
 *  attributes together, using accessor methods, without having to write
 *  an explicit class.
 *
 *  The `Data` class is a generator of specific classes,
 *  each one of which is defined to hold a set of variables and their
 *  accessors. In these examples, we'll call the generated class
 *  "*Customer*Class," and we'll show an example instance of that
 *  class as "*Customer*Inst."
 *
 *  In the descriptions that follow, the parameter *symbol* refers
 *  to a symbol (such as `:name`).
 */
void
mrb_mruby_data_gem_init(mrb_state* mrb)
{
  struct RClass *d = mrb_define_class_id(mrb, MRB_SYM(Data),  mrb->object_class);
  MRB_SET_INSTANCE_TT(d, MRB_TT_STRUCT);
  MRB_UNDEF_ALLOCATOR(d);

  mrb_undef_class_method_id(mrb, d, MRB_SYM(new));
  mrb_define_class_method_id(mrb, d, MRB_SYM(define), mrb_data_s_def,      MRB_ARGS_ANY());

  mrb_define_method_id(mrb, d, MRB_OPSYM(eq),            mrb_data_equal,      MRB_ARGS_REQ(1));
  mrb_define_method_id(mrb, d, MRB_SYM(members),         mrb_data_members,    MRB_ARGS_NONE());
  mrb_define_method_id(mrb, d, MRB_SYM(initialize),      mrb_data_initialize, MRB_ARGS_ANY());
  mrb_define_private_method_id(mrb, d, MRB_SYM(initialize_copy), mrb_data_init_copy,  MRB_ARGS_ANY());
  mrb_define_method_id(mrb, d, MRB_SYM_Q(eql),           mrb_data_eql,        MRB_ARGS_REQ(1));
  mrb_define_method_id(mrb, d, MRB_SYM(hash),            mrb_data_hash,       MRB_ARGS_NONE());

  mrb_define_method_id(mrb, d, MRB_SYM(with),           mrb_data_with,       MRB_ARGS_ANY());
  mrb_define_method_id(mrb, d, MRB_SYM(__to_h),          mrb_data_to_h,       MRB_ARGS_NONE());
  mrb_define_method_id(mrb, d, MRB_SYM(deconstruct),     mrb_data_deconstruct, MRB_ARGS_NONE());
  mrb_define_method_id(mrb, d, MRB_SYM(deconstruct_keys), mrb_data_deconstruct_keys, MRB_ARGS_REQ(1));
  mrb_define_method_id(mrb, d, MRB_SYM(to_s),            mrb_data_to_s,       MRB_ARGS_NONE());
  mrb_define_method_id(mrb, d, MRB_SYM(inspect),         mrb_data_to_s,       MRB_ARGS_NONE());
}

void
mrb_mruby_data_gem_final(mrb_state* mrb)
{
}
