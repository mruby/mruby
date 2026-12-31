/*
** struct.c - Struct class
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
#include <mruby/range.h>
#include <mruby/proc.h>
#include <mruby/error.h>
#include <mruby/internal.h>

#define RSTRUCT_LEN(st) RARRAY_LEN(st)
#define RSTRUCT_PTR(st) RARRAY_PTR(st)

#define mrb_struct_p(o) (mrb_type(o) == MRB_TT_STRUCT)

static struct RClass *
struct_class(mrb_state *mrb)
{
  return mrb_class_get_id(mrb, MRB_SYM(Struct));
}

static void
struct_corrupted(mrb_state *mrb)
{
  mrb_raise(mrb, E_TYPE_ERROR, "corrupted struct");
}

static mrb_value
struct_s_members(mrb_state *mrb, struct RClass *c)
{
  struct RClass* sclass = struct_class(mrb);

  for (;;) {
    mrb_value members = mrb_iv_get(mrb, mrb_obj_value(c), MRB_SYM(__members__));

    if (!mrb_nil_p(members)) {
      if (!mrb_array_p(members)) {
        struct_corrupted(mrb);
      }
      return members;
    }
    c = c->super;
    if (c == sclass || c == 0) {
      mrb_raise(mrb, E_TYPE_ERROR, "uninitialized struct");
    }
  }
}

static mrb_value
struct_s_keyword_init(mrb_state *mrb, struct RClass *c)
{
  struct RClass *sclass = struct_class(mrb);

  while (c && c != sclass) {
    mrb_value ki = mrb_iv_get(mrb, mrb_obj_value(c), MRB_IVSYM(__keyword_init__));
    if (!mrb_nil_p(ki)) return ki;
    c = c->super;
  }
  return mrb_nil_value();
}

/*
 *  call-seq:
 *     StructClass.keyword_init?    -> true or false or nil
 *
 *  Returns the value of the `keyword_init` option given to
 *  `Struct.new`: `true` (only keyword arguments), `false` (only
 *  positional arguments), or `nil` (either). Subclasses inherit
 *  the value from the struct class they derive from.
 *
 *     Struct.new(:a).keyword_init?                      #=> nil
 *     Struct.new(:a, keyword_init: true).keyword_init?  #=> true
 *     Struct.new(:a, keyword_init: false).keyword_init? #=> false
 */
static mrb_value
mrb_struct_s_keyword_init_p(mrb_state *mrb, mrb_value klass)
{
  return struct_s_keyword_init(mrb, mrb_class_ptr(klass));
}

static mrb_value
struct_members(mrb_state *mrb, mrb_value s)
{
  if (!mrb_struct_p(s)) {
    struct_corrupted(mrb);
  }
  mrb_value members = struct_s_members(mrb, mrb_obj_class(mrb, s));
  mrb_int len = RSTRUCT_LEN(s);
  mrb_int mlen = RARRAY_LEN(members);
  if (len > 0 && len != mlen) {
    mrb_raisef(mrb, E_TYPE_ERROR,
               "struct size differs (%i required %i given)",
               mlen, len);
  }
  return members;
}

static mrb_value
mrb_struct_s_members_m(mrb_state *mrb, mrb_value klass)
{
  mrb_value members = struct_s_members(mrb, mrb_class_ptr(klass));
  mrb_value ary = mrb_ary_new_capa(mrb, RARRAY_LEN(members));
  mrb_ary_replace(mrb, ary, members);
  return ary;
}

#define mrb_struct_modify(mrb,s) mrb_check_frozen((mrb), mrb_basic_ptr(s))

/* 15.2.18.4.6  */
/*
 *  call-seq:
 *     struct.members    -> array
 *
 *  Returns an array of strings representing the names of the instance
 *  variables.
 *
 *     Customer = Struct.new(:name, :address, :zip)
 *     joe = Customer.new("Joe Smith", "123 Maple, Anytown NC", 12345)
 *     joe.members   #=> [:name, :address, :zip]
 */

static mrb_value
mrb_struct_members(mrb_state *mrb, mrb_value obj)
{
  return mrb_struct_s_members_m(mrb, mrb_obj_value(mrb_obj_class(mrb, obj)));
}

static mrb_int
num_members(mrb_state *mrb, mrb_value self)
{
  mrb_value members = struct_members(mrb, self);
  return RARRAY_LEN(members);
}

static mrb_value
mrb_struct_ref(mrb_state *mrb, mrb_value obj)
{
  mrb_int argc = mrb_get_argc(mrb);
  if (argc != 0) {
    mrb_argnum_error(mrb, argc, 0, 0);
  }
  mrb_int i = mrb_integer(mrb_proc_cfunc_env_get(mrb, 0));
  mrb_int len = num_members(mrb, obj);
  mrb_value *ptr = RSTRUCT_PTR(obj);

  if (!ptr || len <= i) return mrb_nil_value();
  return ptr[i];
}

static mrb_sym
mrb_id_attrset(mrb_state *mrb, mrb_sym id)
{
#define ONSTACK_ALLOC_MAX 32
#define ONSTACK_STRLEN_MAX (ONSTACK_ALLOC_MAX - 1) /* '=' character */

  char *buf;
  mrb_int len;
  char onstack[ONSTACK_ALLOC_MAX];

  const char *name = mrb_sym_name_len(mrb, id, &len);
  if (len > ONSTACK_STRLEN_MAX) {
    buf = (char*)mrb_malloc(mrb, (size_t)len+1);
  }
  else {
    buf = onstack;
  }
  memcpy(buf, name, (size_t)len);
  buf[len] = '=';

  mrb_sym mid = mrb_intern(mrb, buf, len+1);
  if (buf != onstack) {
    mrb_free(mrb, buf);
  }
  return mid;
}

static mrb_value
mrb_struct_set_m(mrb_state *mrb, mrb_value obj)
{
  mrb_int i = mrb_integer(mrb_proc_cfunc_env_get(mrb, 0));
  mrb_value val = mrb_get_arg1(mrb);

  mrb_ary_set(mrb, obj, i, val);
  return val;
}

static void
make_struct_define_accessors(mrb_state *mrb, mrb_value members, struct RClass *c)
{
  const mrb_value *ptr_members = RARRAY_PTR(members);
  mrb_int len = RARRAY_LEN(members);
  int ai = mrb_gc_arena_save(mrb);

  for (mrb_int i=0; i<len; i++) {
    mrb_sym id = mrb_symbol(ptr_members[i]);
    mrb_method_t m;
    mrb_value at = mrb_fixnum_value(i);
    struct RProc *aref = mrb_proc_new_cfunc_with_env(mrb, mrb_struct_ref, 1, &at);
    struct RProc *aset = mrb_proc_new_cfunc_with_env(mrb, mrb_struct_set_m, 1, &at);
    mrb_proc_set_cfunc_aspec(aref, MRB_ARGS_NONE());
    mrb_proc_set_cfunc_aspec(aset, MRB_ARGS_REQ(1));
    MRB_METHOD_FROM_PROC(m, aref);
    mrb_define_method_raw(mrb, c, id, m);
    MRB_METHOD_FROM_PROC(m, aset);
    mrb_define_method_raw(mrb, c, mrb_id_attrset(mrb, id), m);
    mrb_gc_arena_restore(mrb, ai);
  }
}

static mrb_value mrb_struct_new(mrb_state *mrb, mrb_value klass);

static mrb_value
make_struct(mrb_state *mrb, mrb_value name, mrb_value members, struct RClass *klass)
{
  struct RClass *c;

  if (mrb_nil_p(name)) {
    c = mrb_class_new(mrb, klass);
  }
  else {
    /* old style: should we warn? */
    mrb_ensure_string_type(mrb, name);

    mrb_sym id = mrb_obj_to_sym(mrb, name);
    if (!mrb_const_name_p(mrb, RSTRING_PTR(name), RSTRING_LEN(name))) {
      mrb_name_error(mrb, id, "identifier %v needs to be constant", name);
    }
    if (mrb_const_defined_at(mrb, mrb_obj_value(klass), id)) {
      mrb_warn(mrb, "redefining constant Struct::%v", name);
      mrb_const_remove(mrb, mrb_obj_value(klass), id);
    }
    c = mrb_define_class_under_id(mrb, klass, id, klass);
  }
  MRB_SET_INSTANCE_TT(c, MRB_TT_STRUCT);
  MRB_DEFINE_ALLOCATOR(c);

  mrb_value nstr = mrb_obj_value(c);
  mrb_iv_set(mrb, nstr, MRB_SYM(__members__), members);

  /* Shadow the class-creating Struct.new inherited through the metaclass
     with a C constructor: while #initialize is not overridden it fills the
     members from its own frame, and otherwise re-sends the arguments
     through a Ruby bridge, which keeps keyword arguments keywords (a C
     funcall cannot). */
  mrb_define_class_method_id(mrb, c, MRB_SYM(new), mrb_struct_new, MRB_ARGS_ANY());
  mrb_define_class_method_id(mrb, c, MRB_OPSYM(aref), mrb_struct_new, MRB_ARGS_ANY());
  mrb_define_class_method_id(mrb, c, MRB_SYM(members), mrb_struct_s_members_m, MRB_ARGS_NONE());
  mrb_define_class_method_id(mrb, c, MRB_SYM_Q(keyword_init), mrb_struct_s_keyword_init_p, MRB_ARGS_NONE());
  /* RSTRUCT(nstr)->basic.c->super = c->c; */
  make_struct_define_accessors(mrb, members, c);
  return nstr;
}

/* 15.2.18.3.1  */
/*
 *  call-seq:
 *     Struct.new([aString] [, aSym]+, keyword_init: false)    -> StructClass
 *     StructClass.new(arg, ...)                               -> obj
 *     StructClass[arg, ...]                                   -> obj
 *
 *  Creates a new class, named by *aString*, containing accessor
 *  methods for the given symbols. If the name *aString* is
 *  omitted, an anonymous structure class will be created. Otherwise,
 *  the name of this struct will appear as a constant in class
 *  `Struct`, so it must be unique for all
 *  `Struct`s in the system and should start with a capital
 *  letter. Assigning a structure class to a constant effectively gives
 *  the class the name of the constant.
 *
 *  `Struct::new` returns a new `Class` object,
 *  which can then be used to create specific instances of the new
 *  structure. The number of actual parameters must be
 *  less than or equal to the number of attributes defined for this
 *  class; unset parameters default to `nil`.  Passing too many
 *  parameters will raise an `ArgumentError`.
 *
 *  If `keyword_init` is true, the struct will accept keyword
 *  arguments for initialization instead of positional arguments:
 *
 *     Person = Struct.new(:name, :age, keyword_init: true)
 *     Person.new(name: "Alice", age: 30)
 *     #=> #<struct Person name="Alice", age=30>
 *
 *  The remaining methods listed in this section (class and instance)
 *  are defined for this generated class.
 *
 *     # Create a structure with a name in Struct
 *     Struct.new("Customer", :name, :address)    #=> Struct::Customer
 *     Struct::Customer.new("Dave", "123 Main")   #=> #<struct Struct::Customer name="Dave", address="123 Main">
 *
 *     # Create a structure named by its constant
 *     Customer = Struct.new(:name, :address)     #=> Customer
 *     Customer.new("Dave", "123 Main")           #=> #<struct Customer name="Dave", address="123 Main">
 *
 *     # Create a structure with keyword initialization
 *     User = Struct.new(:id, :email, keyword_init: true)
 *     User.new(id: 1, email: "user@example.com")
 *     #=> #<struct User id=1, email="user@example.com">
 */
static mrb_value
mrb_struct_s_def(mrb_state *mrb, mrb_value klass)
{
  mrb_value name = mrb_nil_value();
  mrb_value b;
  const mrb_value *argv;
  mrb_int argc;
  mrb_value keyword_init_val = mrb_nil_value();

  mrb_get_args(mrb, "*&", &argv, &argc, &b);

  /* Check for keyword_init option in arguments */
  if (argc > 0 && mrb_hash_p(argv[argc-1])) {
    mrb_value options = argv[argc-1];
    mrb_value keyword_init_sym = mrb_symbol_value(MRB_SYM(keyword_init));

    if (mrb_hash_key_p(mrb, options, keyword_init_sym)) {
      keyword_init_val = mrb_hash_get(mrb, options, keyword_init_sym);
      if (!mrb_nil_p(keyword_init_val)) {
        keyword_init_val = mrb_bool_value(mrb_test(keyword_init_val));
      }
      argc--; /* Don't treat the options hash as a member name */
    }
  }

  const mrb_value *pargv = argv;
  mrb_int argcnt = argc;
  if (argc > 0 && !mrb_symbol_p(argv[0])) {
    /* 1stArgument:!symbol -> name=argv[0] rest=argv[0..n] */
    name = argv[0];
    pargv++;
    argcnt--;
  }
  mrb_value members = mrb_ary_new_from_values(mrb, argcnt, pargv);
  /* The members become the class's __members__, which every method reads
     as an array of Symbols; Ruby must not reach it through ObjectSpace and
     rewrite it. Struct.members hands out a copy. */
  mrb_ary_ptr(members)->c = NULL; /* hide from ObjectSpace.each_object */
  for (mrb_int i=0; i<argcnt; i++) {
    mrb_sym sym = mrb_obj_to_sym(mrb, RARRAY_PTR(members)[i]);
    if (mrb_sym_writer_p(mrb, sym)) {
      mrb_raisef(mrb, E_ARGUMENT_ERROR, "invalid struct member: %n", sym);
    }
    mrb_ary_set(mrb, members, i, mrb_symbol_value(sym));
  }
  /* check member duplication */
  mrb_int len = RARRAY_LEN(members);
  mrb_value *p = RARRAY_PTR(members);
  for (mrb_int i=0; i<len; i++) {
    mrb_sym sym = mrb_symbol(p[i]);
    for (mrb_int j=i+1; j<len; j++) {
      if (sym == mrb_symbol(p[j])) {
        mrb_raisef(mrb, E_ARGUMENT_ERROR, "duplicate member: %n", sym);
      }
    }
  }

  mrb_value st = make_struct(mrb, name, members, mrb_class_ptr(klass));

  /* Set keyword_init value on the struct class */
  mrb_iv_set(mrb, st, MRB_IVSYM(__keyword_init__), keyword_init_val);

  if (!mrb_nil_p(b)) {
    mrb_yield_with_class(mrb, b, 1, &st, st, mrb_class_ptr(st));
  }
  return st;
}

/* 15.2.18.4.8  */
/*
 */
static mrb_value
mrb_struct_init_with_args(mrb_state *mrb, mrb_int argc, const mrb_value *argv, mrb_value self)
{
  mrb_int n = num_members(mrb, self);

  if (n < argc) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "struct size differs");
  }

  for (mrb_int i = 0; i < argc; i++) {
    mrb_ary_set(mrb, self, i, argv[i]);
  }
  for (mrb_int i = argc; i < n; i++) {
    mrb_ary_set(mrb, self, i, mrb_nil_value());
  }
  return self;
}

static mrb_value
mrb_struct_init_with_keywords(mrb_state *mrb, mrb_value hash, mrb_value self)
{
  mrb_value members = struct_members(mrb, self);
  mrb_int member_count = num_members(mrb, self);

  /* Initialize members from hash, defaulting to nil */
  for (mrb_int i = 0; i < member_count; i++) {
    mrb_value member = RARRAY_PTR(members)[i];
    if (mrb_hash_key_p(mrb, hash, member)) {
      mrb_value val = mrb_hash_get(mrb, hash, member);
      mrb_ary_set(mrb, self, i, val);
    }
    else {
      mrb_ary_set(mrb, self, i, mrb_nil_value());
    }
  }

  /* Create a hash of valid members for faster lookup */
  mrb_value members_hash = mrb_hash_new(mrb);
  for (mrb_int i = 0; i < RARRAY_LEN(members); i++) {
    mrb_hash_set(mrb, members_hash, RARRAY_PTR(members)[i], mrb_true_value());
  }

  /* Check if all keys in the hash are valid members. A key's #eql? runs
     Ruby, which must not reach the three temporaries through ObjectSpace. */
  mrb_value invalid_keys = mrb_ary_new(mrb);
  mrb_value keys = mrb_hash_keys(mrb, hash);
  mrb_hash_ptr(members_hash)->c = NULL; /* hide from ObjectSpace.each_object */
  mrb_ary_ptr(invalid_keys)->c = NULL;
  mrb_ary_ptr(keys)->c = NULL;
  for (mrb_int i = 0; i < RARRAY_LEN(keys); i++) {
    mrb_value key = RARRAY_PTR(keys)[i];
    if (!mrb_hash_key_p(mrb, members_hash, key)) {
      mrb_ary_push(mrb, invalid_keys, key);
    }
  }

  /* If there are any invalid keys, raise an error with all of them */
  if (RARRAY_LEN(invalid_keys) > 0) {
    mrb_value keys_str = mrb_ary_join(mrb, invalid_keys, mrb_str_new_lit(mrb, ", "));
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "unknown keywords: %S", keys_str);
  }

  return self;
}

/* Fill `self` from the constructor arguments of the current C frame. */
static mrb_value
struct_init_body(mrb_state *mrb, mrb_value self)
{
  /* Read before mrb_get_args, which folds the kdict into argv and clears
     ci->kw. In #initialize's frame, Class#new and the Ruby bridge always
     forward a kdict, so an empty one means the caller wrote no keywords;
     in the C constructor's frame the flag is the caller's own. */
  mrb_callinfo *ci = mrb->c->ci;
  mrb_bool kw_given = FALSE;
  if (ci->kw) {
    mrb_value kdict = ci->stack[mrb_ci_bidx(ci)-1];
    kw_given = mrb_hash_p(kdict) && !mrb_hash_empty_p(mrb, kdict);
  }

  const mrb_value *argv;
  mrb_int argc;
  mrb_get_args(mrb, "*", &argv, &argc);

  mrb_value keyword_init = struct_s_keyword_init(mrb, mrb_obj_class(mrb, self));

  if (mrb_test(keyword_init)) { /* keyword_init: true */
    if (argc > 1 || (argc == 1 && !mrb_hash_p(argv[0]))) {
      mrb_argnum_error(mrb, argc, 0, 0);
    }
    mrb_value hash = (argc == 1) ? argv[0] : mrb_hash_new(mrb);
    return mrb_struct_init_with_keywords(mrb, hash, self);
  }
  if (mrb_nil_p(keyword_init) && kw_given && argc == 1 && mrb_hash_p(argv[0])) {
    /* keyword_init: nil (default): keyword arguments initialize by member
       name, while a hash passed positionally stays a plain member value */
    return mrb_struct_init_with_keywords(mrb, argv[0], self);
  }
  return mrb_struct_init_with_args(mrb, argc, argv, self);
}

static mrb_value
mrb_struct_initialize(mrb_state *mrb, mrb_value self)
{
  return struct_init_body(mrb, self);
}

/*
 *  call-seq:
 *     StructClass.new(arg, ...)  -> obj
 *     StructClass[arg, ...]      -> obj
 *
 *  Creates a new instance of the generated struct class.
 */
static mrb_value
mrb_struct_new(mrb_state *mrb, mrb_value klass)
{
  struct RArray *p = MRB_OBJ_ALLOC(mrb, MRB_TT_STRUCT, mrb_class_ptr(klass));
  mrb_value obj = mrb_obj_value(p);

  if (!mrb_func_basic_p(mrb, obj, MRB_SYM(initialize), mrb_struct_initialize)) {
    /* overridden initialize */
    if (mrb->c->ci->kw) {
      /* only the VM can pass keyword arguments, so re-send positional
         arguments, keywords, and block through the Ruby bridge (see mrblib) */
      const mrb_value *argv;
      mrb_int argc;
      mrb_value kwrest, blk;
      const mrb_kwargs kw = {0, 0, NULL, NULL, &kwrest};
      mrb_get_args(mrb, "*:&", &argv, &argc, &kw, &blk);
      mrb_value fargs[2];
      fargs[0] = mrb_ary_new_from_values(mrb, argc, argv);
      fargs[1] = kwrest;
      mrb_funcall_with_block(mrb, obj, MRB_SYM(__struct_init_fwd), 2, fargs, blk);
    }
    else {
      const mrb_value *argv;
      mrb_int argc;
      mrb_value blk;
      mrb_get_args(mrb, "*&", &argv, &argc, &blk);
      mrb_funcall_with_block(mrb, obj, MRB_SYM(initialize), argc, argv, blk);
    }
    return obj;
  }

  return struct_init_body(mrb, obj);
}

/* 15.2.18.4.9  */
/* :nodoc: */
static mrb_value
mrb_struct_init_copy(mrb_state *mrb, mrb_value copy)
{
  mrb_value s = mrb_get_arg1(mrb);

  if (mrb_obj_equal(mrb, copy, s)) return copy;
  if (!mrb_obj_is_instance_of(mrb, s, mrb_obj_class(mrb, copy))) {
    mrb_raise(mrb, E_TYPE_ERROR, "wrong argument class");
  }
  if (!mrb_struct_p(s)) {
    struct_corrupted(mrb);
  }
  mrb_ary_replace(mrb, copy, s);
  return copy;
}

/* Returns the position `id` holds among the members of `obj`, or -1 when it
   names no member. */
static mrb_int
struct_member_pos(mrb_state *mrb, mrb_value obj, mrb_sym id)
{
  mrb_value members = struct_members(mrb, obj);
  const mrb_value *ptr_members = RARRAY_PTR(members);
  mrb_int len = RARRAY_LEN(members);
  for (mrb_int i=0; i<len; i++) {
    mrb_value slot = ptr_members[i];
    if (mrb_symbol_p(slot) && mrb_symbol(slot) == id) return i;
  }
  return -1;
}

static mrb_value
struct_aref_sym(mrb_state *mrb, mrb_value obj, mrb_sym id)
{
  mrb_int i = struct_member_pos(mrb, obj, id);

  if (i < 0) {
    mrb_name_error(mrb, id, "no member '%n' in struct", id);
  }
  if (i >= RSTRUCT_LEN(obj)) return mrb_nil_value();
  return RSTRUCT_PTR(obj)[i];
}

static mrb_int
struct_index(mrb_state *mrb, mrb_int i, mrb_int len)
{
  mrb_int idx = i < 0 ? len + i : i;

  if (idx < 0)
    mrb_raisef(mrb, E_INDEX_ERROR,
               "offset %i too small for struct(size:%i)", i, len);
  if (len <= idx)
    mrb_raisef(mrb, E_INDEX_ERROR,
               "offset %i too large for struct(size:%i)", i, len);
  return idx;
}

static mrb_value
struct_aref_int(mrb_state *mrb, mrb_value s, mrb_int i)
{
  mrb_int idx = struct_index(mrb, i, num_members(mrb, s));
  if (idx >= RSTRUCT_LEN(s)) return mrb_nil_value();
  return RSTRUCT_PTR(s)[idx];
}

/* 15.2.18.4.2  */
/*
 *  call-seq:
 *     struct[symbol]    -> anObject
 *     struct[fixnum]    -> anObject
 *
 *  Attribute Reference---Returns the value of the instance variable
 *  named by *symbol*, or indexed (0..length-1) by
 *  *fixnum*. Will raise `NameError` if the named
 *  variable does not exist, or `IndexError` if the index is
 *  out of range.
 *
 *     Customer = Struct.new(:name, :address, :zip)
 *     joe = Customer.new("Joe Smith", "123 Maple, Anytown NC", 12345)
 *
 *     joe["name"]   #=> "Joe Smith"
 *     joe[:name]    #=> "Joe Smith"
 *     joe[0]        #=> "Joe Smith"
 */
static mrb_value
mrb_struct_aref(mrb_state *mrb, mrb_value s)
{
  mrb_value idx = mrb_get_arg1(mrb);

  if (mrb_string_p(idx)) {
    mrb_sym sym = mrb_intern_str(mrb, idx);
    idx = mrb_symbol_value(sym);
  }
  if (mrb_symbol_p(idx)) {
    return struct_aref_sym(mrb, s, mrb_symbol(idx));
  }
  return struct_aref_int(mrb, s, mrb_as_int(mrb, idx));
}

/* What Struct#[] gives, or nil where that raises for `idx` naming no member */
static mrb_value
struct_lookup(mrb_state *mrb, mrb_value s, mrb_value idx)
{
  mrb_int i;

  if (mrb_string_p(idx) || mrb_symbol_p(idx)) {
    mrb_sym id = mrb_symbol_p(idx) ? mrb_symbol(idx) : mrb_intern_check_str(mrb, idx);
    i = id ? struct_member_pos(mrb, s, id) : -1;
  }
  else {
    i = mrb_as_int(mrb, idx);
    if (i < 0) i += num_members(mrb, s);
  }
  if (i < 0 || i >= RSTRUCT_LEN(s)) return mrb_nil_value();
  return RSTRUCT_PTR(s)[i];
}

struct dig_call {
  mrb_value obj;
  mrb_int argc;
  const mrb_value *argv;
};

static mrb_value
struct_dig_next(mrb_state *mrb, void *p)
{
  struct dig_call *call = (struct dig_call*)p;
  return mrb_funcall_argv(mrb, call->obj, MRB_SYM(dig), call->argc, call->argv);
}

/*
 * call-seq:
 *   struct.dig(key, ...)              -> object
 *
 * Extracts the nested value specified by the sequence of *key*
 * objects by calling `dig` at each step, returning `nil` if any
 * intermediate step is `nil`, or if *key* names no member.
 */
static mrb_value
mrb_struct_dig(mrb_state *mrb, mrb_value s)
{
  const mrb_value *argv;
  mrb_int argc;

  mrb_get_args(mrb, "*", &argv, &argc);
  if (argc == 0) mrb_argnum_error(mrb, 0, 1, -1);
  mrb_value v = struct_lookup(mrb, s, argv[0]);
  if (argc == 1 || mrb_nil_p(v)) return v;

  struct dig_call call = {v, argc-1, argv+1};
  if (mrb_respond_to(mrb, v, MRB_SYM(dig))) return struct_dig_next(mrb, &call);

  /* #method_missing may still answer */
  mrb_bool error;
  mrb_value ret = mrb_protect_error(mrb, struct_dig_next, &call, &error);
  if (!error) return ret;
  /* a BasicObject has no #respond_to? to ask */
  if (mrb_obj_is_kind_of(mrb, ret, E_NOMETHOD_ERROR) &&
      mrb_respond_to(mrb, v, MRB_SYM_Q(respond_to)) &&
      !mrb_test(mrb_funcall_id(mrb, v, MRB_SYM_Q(respond_to), 1, mrb_symbol_value(MRB_SYM(dig))))) {
    mrb_raisef(mrb, E_TYPE_ERROR, "%C does not have #dig method", mrb_obj_class(mrb, v));
  }
  mrb_exc_raise(mrb, ret);
}

static mrb_value
mrb_struct_aset_sym(mrb_state *mrb, mrb_value s, mrb_sym id, mrb_value val)
{
  mrb_int i = struct_member_pos(mrb, s, id);

  if (i < 0) {
    mrb_name_error(mrb, id, "no member '%n' in struct", id);
  }
  mrb_ary_set(mrb, s, i, val);
  return val;
}

/* 15.2.18.4.3  */
/*
 *  call-seq:
 *     struct[symbol] = obj    -> obj
 *     struct[fixnum] = obj    -> obj
 *
 *  Attribute Assignment---Assigns to the instance variable named by
 *  *symbol* or *fixnum* the value *obj* and
 *  returns it. Will raise a `NameError` if the named
 *  variable does not exist, or an `IndexError` if the index
 *  is out of range.
 *
 *     Customer = Struct.new(:name, :address, :zip)
 *     joe = Customer.new("Joe Smith", "123 Maple, Anytown NC", 12345)
 *
 *     joe["name"] = "Luke"
 *     joe[:zip]   = "90210"
 *
 *     joe.name   #=> "Luke"
 *     joe.zip    #=> "90210"
 */

static mrb_value
mrb_struct_aset(mrb_state *mrb, mrb_value s)
{
  mrb_value idx;
  mrb_value val;

  mrb_get_args(mrb, "oo", &idx, &val);

  if (mrb_string_p(idx)) {
    mrb_sym sym = mrb_intern_str(mrb, idx);
    idx = mrb_symbol_value(sym);
  }
  if (mrb_symbol_p(idx)) {
    return mrb_struct_aset_sym(mrb, s, mrb_symbol(idx), val);
  }

  mrb_int i = struct_index(mrb, mrb_as_int(mrb, idx), num_members(mrb, s));
  mrb_ary_set(mrb, s, i, val);
  return val;
}

/* 15.2.18.4.1  */
/*
 *  call-seq:
 *     struct == other_struct     -> true or false
 *
 *  Equality---Returns `true` if *other_struct* is
 *  equal to this one: they must be of the same class as generated by
 *  `Struct::new`, and the values of all instance variables
 *  must be equal (according to `Object#==`).
 *
 *     Customer = Struct.new(:name, :address, :zip)
 *     joe   = Customer.new("Joe Smith", "123 Maple, Anytown NC", 12345)
 *     joejr = Customer.new("Joe Smith", "123 Maple, Anytown NC", 12345)
 *     jane  = Customer.new("Jane Doe", "456 Elm, Anytown NC", 12345)
 *     joe == joejr   #=> true
 *     joe == jane    #=> false
 */

static mrb_value
mrb_struct_equal(mrb_state *mrb, mrb_value s)
{
  mrb_value s2 = mrb_get_arg1(mrb);

  if (mrb_obj_equal(mrb, s, s2)) {
    return mrb_true_value();
  }
  if (mrb_obj_class(mrb, s) != mrb_obj_class(mrb, s2)) {
    return mrb_false_value();
  }
  if (RSTRUCT_LEN(s) != RSTRUCT_LEN(s2)) {
    return mrb_false_value();
  }

  /* A pair already being compared is taken as equal, as in CRuby's
     recursive_equal(), and the other members decide the outcome. */
  if (MRB_RECURSIVE_BINARY_FUNC_P(mrb, MRB_OPSYM(eq), s, s2)) {
    return mrb_true_value();
  }

  mrb_int len = RSTRUCT_LEN(s);
  int ai = mrb_gc_arena_save(mrb);
  /* A member's #== runs Ruby, where initialize_copy() replaces a struct's
     member storage, so neither buffer survives the call. Read both afresh,
     and take a struct that changed shape as no longer equal. */
  for (mrb_int i=0; i<len; i++) {
    if (RSTRUCT_LEN(s) != len || RSTRUCT_LEN(s2) != len) {
      return mrb_false_value();
    }
    if (!mrb_equal(mrb, RSTRUCT_PTR(s)[i], RSTRUCT_PTR(s2)[i])) {
      return mrb_false_value();
    }
    mrb_gc_arena_restore(mrb, ai);
  }

  return mrb_true_value();
}

/* 15.2.18.4.12(x)  */
/*
 * call-seq:
 *   struct.eql?(other)   -> true or false
 *
 * Two structures are equal if they are the same object, or if all their
 * fields are equal (using `eql?`).
 */
static mrb_value
mrb_struct_eql(mrb_state *mrb, mrb_value s)
{
  mrb_value s2 = mrb_get_arg1(mrb);
  mrb_int i, len;

  if (mrb_obj_equal(mrb, s, s2)) {
    return mrb_true_value();
  }
  if (mrb_obj_class(mrb, s) != mrb_obj_class(mrb, s2)) {
    return mrb_false_value();
  }
  if (RSTRUCT_LEN(s) != RSTRUCT_LEN(s2)) {
    return mrb_false_value();
  }

  /* see mrb_struct_equal(): the pair being compared is taken as equal */
  if (MRB_RECURSIVE_BINARY_FUNC_P(mrb, MRB_SYM_Q(eql), s, s2)) {
    return mrb_true_value();
  }

  len = RSTRUCT_LEN(s);
  /* see mrb_struct_equal(): the member storage does not survive #eql? */
  for (i=0; i<len; i++) {
    if (RSTRUCT_LEN(s) != len || RSTRUCT_LEN(s2) != len) {
      return mrb_false_value();
    }
    if (!mrb_eql(mrb, RSTRUCT_PTR(s)[i], RSTRUCT_PTR(s2)[i])) {
      return mrb_false_value();
    }
  }

  return mrb_true_value();
}

/*
 * call-seq:
 *   struct.hash   -> integer
 *
 * Returns the hash value of the struct. Two structs that are `eql?` have the
 * same hash value, so either one finds the other as a key in a Hash.
 */
static mrb_value
mrb_struct_hash(mrb_state *mrb, mrb_value s)
{
  struct RClass *c = mrb_obj_class(mrb, s);
  uint32_t hash = mrb_byte_hash((const uint8_t*)&c, sizeof(c));

  /* a member can lead back to this struct; stop there */
  if (MRB_RECURSIVE_UNARY_P(mrb, MRB_SYM(hash), s)) {
    return mrb_int_value(mrb, hash);
  }
  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int i=0; i<RSTRUCT_LEN(s); i++) {
    uint32_t h = mrb_obj_hash_code(mrb, RSTRUCT_PTR(s)[i]);
    hash = mrb_byte_hash_step((const uint8_t*)&h, sizeof(h), hash);
    mrb_gc_arena_restore(mrb, ai);
  }

  return mrb_int_value(mrb, hash);
}

/*
 * call-seq:
 *    struct.length   -> Integer
 *    struct.size     -> Integer
 *
 * Returns number of struct members.
 */
static mrb_value
mrb_struct_len(mrb_state *mrb, mrb_value self)
{
  return mrb_fixnum_value(RSTRUCT_LEN(self));
}

/*
 * call-seq:
 *    struct.to_a    -> array
 *    struct.values  -> array
 *
 * Create an array from struct values.
 */
static mrb_value
mrb_struct_to_a(mrb_state *mrb, mrb_value self)
{
  return mrb_ary_new_from_values(mrb, RSTRUCT_LEN(self), RSTRUCT_PTR(self));
}

/*
 * call-seq:
 *    struct.to_h -> hash
 *
 * Create a hash from member names and struct values.
 */
static mrb_value
mrb_struct_to_h(mrb_state *mrb, mrb_value self)
{
  mrb_value members = struct_members(mrb, self);
  mrb_value ret = mrb_hash_new_capa(mrb, RARRAY_LEN(members));

  for (mrb_int i = 0; i < RARRAY_LEN(members); i++) {
    mrb_hash_set(mrb, ret, RARRAY_PTR(members)[i], mrb_ary_ref(mrb, self, i));
  }

  return ret;
}

/* Returns the position `key` names among the members of `s`, or -1 when it
   names none.  Takes the key forms Struct#[] takes: a member name, spelled as
   a symbol or a string, or an index into the members. */
static mrb_int
struct_pos(mrb_state *mrb, mrb_value s, mrb_value key)
{
  if (mrb_string_p(key)) {
    mrb_sym id = mrb_intern_check_str(mrb, key);
    if (id == 0) return -1;
    return struct_member_pos(mrb, s, id);
  }
  if (mrb_symbol_p(key)) {
    return struct_member_pos(mrb, s, mrb_symbol(key));
  }

  mrb_int len = num_members(mrb, s);
  mrb_int i = mrb_as_int(mrb, key);
  if (i < 0) i += len;
  if (i < 0 || len <= i) return -1;
  return i;
}

/*
 * call-seq:
 *    struct.deconstruct        -> array
 *    struct.deconstruct_keys(keys) -> hash
 *
 * The two hooks the array and hash patterns of `case/in` call.  `deconstruct`
 * answers the values, in member order, as `to_a` does.  `deconstruct_keys`
 * answers the members `keys` names and their values, or every member when
 * `keys` is nil.
 *
 * `deconstruct_keys` stops at the first key naming no member, and answers an
 * empty hash when there are more keys than members: a pattern asking for a key
 * the struct does not have cannot match, whatever the remaining keys hold.
 *
 *    Customer = Struct.new(:name, :address, :zip)
 *    joe = Customer.new("Joe Smith", "123 Maple, Anytown NC", 12345)
 *    joe.deconstruct                #=> ["Joe Smith", "123 Maple, Anytown NC", 12345]
 *    joe.deconstruct_keys([:zip])   #=> {zip: 12345}
 *    joe.deconstruct_keys([:phone]) #=> {}
 */
static mrb_value
mrb_struct_deconstruct_keys(mrb_state *mrb, mrb_value self)
{
  mrb_value keys = mrb_get_arg1(mrb);

  if (mrb_nil_p(keys)) return mrb_struct_to_h(mrb, self);
  if (!mrb_array_p(keys)) {
    mrb_raisef(mrb, E_TYPE_ERROR, "wrong argument type %T (expected Array or nil)", keys);
  }

  mrb_int klen = RARRAY_LEN(keys);
  if (num_members(mrb, self) < klen) return mrb_hash_new(mrb);

  mrb_value ret = mrb_hash_new_capa(mrb, klen);
  /* Storing a key runs its #eql?, which can empty `keys`, so the length is
     read afresh and the key is pinned while it is stored, and must not reach
     the result through ObjectSpace. */
  mrb_hash_ptr(ret)->c = NULL; /* hide from ObjectSpace.each_object */
  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int i=0; i<klen && i<RARRAY_LEN(keys); i++) {
    mrb_value key = RARRAY_PTR(keys)[i];
    mrb_int pos = struct_pos(mrb, self, key);
    if (pos < 0) break;
    mrb_gc_protect(mrb, key);
    mrb_hash_set(mrb, ret, key, mrb_ary_ref(mrb, self, pos));
    mrb_gc_arena_restore(mrb, ai);
  }
  mrb_hash_ptr(ret)->c = mrb->hash_class;
  return ret;
}

static mrb_value
mrb_struct_values_at(mrb_state *mrb, mrb_value self)
{
  mrb_int argc;
  const mrb_value *argv;

  mrb_get_args(mrb, "*", &argv, &argc);

  return mrb_get_values_at(mrb, self, RSTRUCT_LEN(self), argc, argv, struct_aref_int);
}

/*
 * call-seq:
 *    struct.to_s    -> string
 *    struct.inspect -> string
 *
 * Returns a string representation of Data
 */
static mrb_value
mrb_struct_to_s(mrb_state *mrb, mrb_value self)
{
  mrb->c->ci->mid = MRB_SYM(inspect);
  mrb_value ret = mrb_str_new_lit(mrb, "#<struct ");
  int ai = mrb_gc_arena_save(mrb);
  mrb_value cname = mrb_class_path(mrb, mrb_class_real(mrb_class(mrb, self)));
  if (!mrb_nil_p(cname)) {
    mrb_str_cat_str(mrb, ret, cname);
    mrb_str_cat_lit(mrb, ret, " ");
  }
  if (MRB_RECURSIVE_UNARY_P(mrb, MRB_SYM(inspect), self)) {
    mrb_str_cat_lit(mrb, ret, "...>");
    return ret;
  }
  /* a member's inspect must not reach the string under construction */
  mrb_str_ptr(ret)->c = NULL; /* hide from ObjectSpace.each_object */
  mrb_value members = struct_members(mrb, self);
  mrb_int mlen = RARRAY_LEN(members);
  mrb_value *mems = RARRAY_PTR(members);
  for (mrb_int i=0; i<mlen; i++) {
    mrb_int len;
    const char *name = mrb_sym_name_len(mrb, mrb_symbol(mems[i]), &len);
    if (i>0) mrb_str_cat_lit(mrb, ret, ", ");
    mrb_str_cat(mrb, ret, name, len);
    mrb_str_cat_lit(mrb, ret, "=");
    mrb_str_cat_str(mrb, ret, mrb_inspect(mrb, mrb_ary_ref(mrb, self, i)));
    mrb_gc_arena_restore(mrb, ai);
  }
  mrb_str_cat_lit(mrb, ret, ">");
  mrb_str_ptr(ret)->c = mrb->string_class;

  return ret;
}

/*
 *  A `Struct` is a convenient way to bundle a number of
 *  attributes together, using accessor methods, without having to write
 *  an explicit class.
 *
 *  The `Struct` class is a generator of specific classes,
 *  each one of which is defined to hold a set of variables and their
 *  accessors. In these examples, we'll call the generated class
 *  "*Customer*Class," and we'll show an example instance of that
 *  class as "*Customer*Inst."
 *
 *  In the descriptions that follow, the parameter *symbol* refers
 *  to a symbol, which is either a quoted string or a
 *  `Symbol` (such as `:name`).
 */
/* ---------------------------*/
static const mrb_mt_entry struct_rom_entries[] = {
  MRB_MT_ENTRY(mrb_struct_equal,      MRB_OPSYM(eq), MRB_ARGS_REQ(1)),  /* 15.2.18.4.1  */
  MRB_MT_ENTRY(mrb_struct_aref,       MRB_OPSYM(aref), MRB_ARGS_REQ(1)),  /* 15.2.18.4.2  */
  MRB_MT_ENTRY(mrb_struct_aset,       MRB_OPSYM(aset), MRB_ARGS_REQ(2)),  /* 15.2.18.4.3  */
  MRB_MT_ENTRY(mrb_struct_members,    MRB_SYM(members),      MRB_ARGS_NONE()),  /* 15.2.18.4.6  */
  MRB_MT_ENTRY(mrb_struct_initialize, MRB_SYM(initialize), MRB_ARGS_ANY()),  /* 15.2.18.4.8  */
  MRB_MT_ENTRY(mrb_struct_init_copy, MRB_SYM(initialize_copy), MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),  /* 15.2.18.4.9  */
  MRB_MT_ENTRY(mrb_struct_eql,        MRB_SYM_Q(eql), MRB_ARGS_REQ(1)),  /* 15.2.18.4.12(x)  */
  MRB_MT_ENTRY(mrb_struct_hash,       MRB_SYM(hash),         MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_struct_to_s,       MRB_SYM(to_s),         MRB_ARGS_NONE()),  /* 15.2.18.4.11(x) */
  MRB_MT_ENTRY(mrb_struct_to_s,       MRB_SYM(inspect),      MRB_ARGS_NONE()),  /* 15.2.18.4.10(x) */
  MRB_MT_ENTRY(mrb_struct_len,        MRB_SYM(size),         MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_struct_len,        MRB_SYM(length),       MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_struct_to_a,       MRB_SYM(to_a),         MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_struct_to_a,       MRB_SYM(values),       MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_struct_to_h,       MRB_SYM(__to_h),       MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_struct_dig,        MRB_SYM(dig),          MRB_ARGS_REQ(1)|MRB_ARGS_REST()),
  MRB_MT_ENTRY(mrb_struct_to_a,       MRB_SYM(deconstruct),  MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_struct_deconstruct_keys, MRB_SYM(deconstruct_keys), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(mrb_struct_values_at,  MRB_SYM(values_at), MRB_ARGS_ANY()),
};

void
mrb_mruby_struct_gem_init(mrb_state* mrb)
{
  struct RClass *st = mrb_define_class_id(mrb, MRB_SYM(Struct),  mrb->object_class);
  MRB_SET_INSTANCE_TT(st, MRB_TT_STRUCT);
  MRB_UNDEF_ALLOCATOR(st);

  mrb_define_class_method_id(mrb, st, MRB_SYM(new), mrb_struct_s_def, MRB_ARGS_ANY());  /* 15.2.18.3.1  */

  MRB_MT_INIT_ROM(mrb, st, struct_rom_entries);
}

void
mrb_mruby_struct_gem_final(mrb_state* mrb)
{
}
