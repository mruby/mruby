/*
** class.c - Class class
**
** See Copyright Notice in mruby.h
*/

#include <mruby.h>
#include <mruby/array.h>
#include <mruby/hash.h>
#include <mruby/class.h>
#include <mruby/numeric.h>
#include <mruby/proc.h>
#include <mruby/string.h>
#include <mruby/variable.h>
#include <mruby/error.h>
#include <mruby/data.h>
#include <mruby/istruct.h>
#include <mruby/opcode.h>
#include <mruby/internal.h>

/* mrb_mt_tbl, union mrb_mt_ptr, mrb_mt_entry defined in internal.h */
#define MT_PROTECTED MRB_METHOD_PROTECTED_FL
#define MT_VDEFAULT MRB_METHOD_VDEFAULT_FL
#define MT_VMASK MRB_METHOD_VISIBILITY_MASK

#define MRB_MT_FLAG_BITS (MRB_MT_READONLY_BIT | MRB_MT_FROZEN_BIT)
#define MT_ALLOC(t)      ((t)->alloc & ~MRB_MT_FLAG_BITS)
#define mt_readonly_p(t) ((t)->alloc & MRB_MT_READONLY_BIT)
#define mt_frozen_p(t)   ((t)->alloc & MRB_MT_FROZEN_BIT)

/* Allocates or grows the method table to exactly new_alloc entries */
static void
mt_grow(mrb_state *mrb, mrb_mt_tbl *t, int new_alloc)
{
  t->ptr = (mrb_mt_entry*)mrb_realloc(mrb, t->ptr,
                                       new_alloc * sizeof(mrb_mt_entry));
  t->alloc = (t->alloc & MRB_MT_FLAG_BITS) | new_alloc;
}

/* Creates a new empty method table */
static mrb_mt_tbl*
mt_new(mrb_state *mrb)
{
  mrb_mt_tbl *t;

  t = (mrb_mt_tbl*)mrb_malloc(mrb, sizeof(mrb_mt_tbl));
  t->size = 0;
  t->alloc = 0;
  t->ptr = NULL;
  t->next = NULL;

  return t;
}

/* Inserts or updates an entry in the method table (linear scan) */
static void
mt_put(mrb_state *mrb, mrb_mt_tbl *t, mrb_sym sym, uint32_t flags, union mrb_mt_ptr ptrval)
{
  mrb_mt_entry *entries = t->ptr;

  /* Linear scan for existing key */
  for (int i = 0; i < t->size; i++) {
    if (entries[i].key == sym) {
      entries[i].flags = flags;
      entries[i].val = ptrval;
      return;
    }
  }

  /* Not found — append to end */
  if (MT_ALLOC(t) == 0) {
    mt_grow(mrb, t, 8);
  }
  else if (t->size == MT_ALLOC(t)) {
    mt_grow(mrb, t, MT_ALLOC(t) * 2);
  }
  entries = t->ptr;
  entries[t->size].key = sym;
  entries[t->size].flags = flags;
  entries[t->size].val = ptrval;
  t->size++;
}

/* Retrieves a value from the method table (walks chain, linear scan).
   Returns TRUE if found, FALSE if not found.
   On success, *pp and *fp are set. */
static mrb_bool
mt_get(mrb_state *mrb, mrb_mt_tbl *t, mrb_sym sym, union mrb_mt_ptr *pp, uint32_t *fp)
{
  while (t) {
    mrb_mt_entry *entries = t->ptr;
    for (int i = 0; i < t->size; i++) {
      if (entries[i].key == sym) {
        if (MRB_MT_REMOVED_P(entries[i])) return FALSE;
        *pp = entries[i].val;
        *fp = entries[i].flags;
        return TRUE;
      }
    }
    t = t->next;
  }
  return FALSE;
}

/* Deletes an entry from the method table (swap with last) */
static mrb_bool
mt_del(mrb_state *mrb, mrb_mt_tbl *t, mrb_sym sym)
{
  if (!t || t->size == 0) return FALSE;

  mrb_mt_entry *entries = t->ptr;
  for (int i = 0; i < t->size; i++) {
    if (entries[i].key == sym) {
      t->size--;
      if (i < t->size) {
        entries[i] = entries[t->size];
      }
      return TRUE;
    }
  }
  return FALSE;
}

/* Checks if any layer in the chain contains the given symbol */
static mrb_bool
mt_chain_has(mrb_mt_tbl *t, mrb_sym sym)
{
  while (t) {
    mrb_mt_entry *entries = t->ptr;
    for (int i = 0; i < t->size; i++) {
      if (entries[i].key == sym) return TRUE;
    }
    t = t->next;
  }
  return FALSE;
}

/* Creates a copy of the method table */
static mrb_mt_tbl*
mt_copy(mrb_state *mrb, mrb_mt_tbl *t)
{
  if (!t) return NULL;
  if (mt_readonly_p(t)) {
    /* source is ROM — new class gets empty mutable top + shared ROM chain */
    if (t->size == 0 && !t->next) return NULL;
    mrb_mt_tbl *t2 = mt_new(mrb);
    t2->next = t;
    return t2;
  }
  if (t->size == 0 && !t->next) return NULL;
  mrb_mt_tbl *t2 = mt_new(mrb);
  if (t->size > 0) {
    mt_grow(mrb, t2, t->size);
    memcpy(t2->ptr, t->ptr, t->size * sizeof(mrb_mt_entry));
    t2->size = t->size;
  }
  t2->next = t->next;  /* share ROM chain */
  return t2;
}

/* Frees memory of the method table (mutable layers only).
   Stops at the first readonly (ROM) layer; ROM wrappers are
   shared (by iclasses, dup, etc.) and freed via mrb->rom_mt
   at state close. */
static void
mt_free(mrb_state *mrb, mrb_mt_tbl *t)
{
  while (t && !mt_readonly_p(t)) {
    mrb_mt_tbl *next = t->next;
    mrb_free(mrb, t->ptr);
    mrb_free(mrb, t);
    t = next;
  }
}

/* Allocates a per-state ROM wrapper for the const entries array
   and pushes it onto the class's method table chain.
   The wrapper is also registered in mrb->rom_mt for cleanup
   at mrb_close, since ROM layers are shared and must not be
   freed by mt_free during normal GC. */
void
mrb_mt_init_rom(mrb_state *mrb, struct RClass *c,
                const mrb_mt_entry *entries, int size)
{
  /* register for cleanup at mrb_close, before the wrapper is allocated:
     if that raises, the node is all there is, and mrb_close frees it */
  struct mrb_mt_rom_list *node =
    (struct mrb_mt_rom_list*)mrb_malloc(mrb, sizeof(struct mrb_mt_rom_list));
  node->tbl = NULL;
  node->next = mrb->rom_mt;
  mrb->rom_mt = node;

  mrb_mt_tbl *rom = (mrb_mt_tbl*)mrb_malloc(mrb, sizeof(mrb_mt_tbl));
  rom->size = size;
  rom->alloc = size | MRB_MT_READONLY_BIT;
  rom->ptr = (mrb_mt_entry*)entries;
  node->tbl = rom;

  /* push ROM layer */
  mrb_mt_tbl *t = c->mt;
  if (!t || mt_readonly_p(t)) {
    rom->next = t;
    c->mt = rom;
  }
  else {
    /* freeze mutable top, insert ROM behind it;
     * c->mt must not change because iclasses (module inclusion)
     * hold a copy of the mt pointer */
    t->alloc |= MRB_MT_FROZEN_BIT;
    rom->next = t->next;
    t->next = rom;
  }
}

/* Creates a method value structure from flags and pointer */
static inline mrb_method_t
create_method_value(mrb_state *mrb, uint32_t flags, union mrb_mt_ptr val)
{
  mrb_method_t m = { flags, { val.proc } };
  return m;
}

/* Iterates over methods in a class's method table with callback function */
MRB_API void
mrb_mt_foreach(mrb_state *mrb, struct RClass *c, mrb_mt_foreach_func *fn, void *p)
{
  mrb_mt_tbl *t = c->mt;
  if (!t) return;

  /* fast path: single layer */
  if (!t->next) {
    mrb_mt_entry *entries = t->ptr;
    for (int i = 0; i < t->size; i++) {
      if (MRB_MT_REMOVED_P(entries[i])) continue;
      if (fn(mrb, entries[i].key,
             create_method_value(mrb, entries[i].flags, entries[i].val), p) != 0)
        return;
    }
    return;
  }

  /* multi-layer: iterate each layer, skip if shadowed by a higher one */
  for (mrb_mt_tbl *layer = t; layer; layer = layer->next) {
    mrb_mt_entry *entries = layer->ptr;
    for (int i = 0; i < layer->size; i++) {
      if (MRB_MT_REMOVED_P(entries[i])) continue;
      mrb_sym sym = entries[i].key;
      /* check if shadowed by a higher layer */
      if (layer != t) {
        mrb_bool shadowed = FALSE;
        for (mrb_mt_tbl *upper = t; upper != layer; upper = upper->next) {
          mrb_mt_entry *up = upper->ptr;
          for (int j = 0; j < upper->size; j++) {
            if (up[j].key == sym) {
              shadowed = TRUE;
              break;
            }
          }
          if (shadowed) break;
        }
        if (shadowed) continue;
      }
      if (fn(mrb, sym, create_method_value(mrb, entries[i].flags, entries[i].val), p) != 0)
        return;
    }
  }
}

/* Marks method table entries for garbage collection */
size_t
mrb_gc_mark_mt(mrb_state *mrb, struct RClass *c)
{
  size_t children = 0;
  for (mrb_mt_tbl *t = c->mt; t; t = t->next) {
    if (mt_readonly_p(t)) continue; /* ROM layers need no GC marking */
    if (t->size == 0) continue;
    mrb_mt_entry *entries = t->ptr;
    for (int i = 0; i < t->size; i++) {
      if (entries[i].key != 0 && (entries[i].flags & MRB_MT_FUNC) == 0) {
        mrb_gc_mark(mrb, (struct RBasic*)entries[i].val.proc);
      }
    }
    children += (size_t)t->size;
  }
  return children;
}

/* Returns memory size of class method table (mutable layers only) */
size_t
mrb_class_mt_memsize(mrb_state *mrb, struct RClass *c)
{
  size_t total = 0;
  for (mrb_mt_tbl *h = c->mt; h && !mt_readonly_p(h); h = h->next)
    total += sizeof(mrb_mt_tbl) + (size_t)MT_ALLOC(h) * sizeof(mrb_mt_entry);
  return total;
}

/* Frees mutable layers of the class method table for GC.
   ROM layers are left intact (freed via mrb->rom_mt at close). */
void
mrb_gc_free_mt(mrb_state *mrb, struct RClass *c)
{
  if (c->mt) mt_free(mrb, c->mt);
}

/* Sets the name of a class within an outer namespace */
void
mrb_class_name_class(mrb_state *mrb, struct RClass *outer, struct RClass *c, mrb_sym id)
{
  mrb_value name;
  mrb_sym nsym = MRB_SYM(__classname__);

  if (mrb_obj_iv_defined(mrb, (struct RObject*)c, nsym)) return;
  if (outer == NULL || outer == mrb->object_class) {
    name = mrb_symbol_value(id);
  }
  else {
    name = mrb_class_path(mrb, outer);
    /* unnamed outer class, or one whose own outer is: its path is a
       temporary one until that class is named */
    if (mrb_nil_p(name) || RSTRING_PTR(name)[0] == '#') {
      if (outer != mrb->object_class && outer != c) {
        mrb_obj_iv_set_force(mrb, (struct RObject*)c, MRB_SYM(__outer__),
                             mrb_obj_value(outer));
      }
      return;
    }
    else {
      mrb_int len;
      const char *n = mrb_sym_name_len(mrb, id, &len);

      mrb_str_cat_lit(mrb, name, "::");
      mrb_str_cat(mrb, name, n, len);
    }
  }
  mrb_obj_iv_set_force(mrb, (struct RObject*)c, nsym, name);
}

/* Checks if a name is a valid constant name */
mrb_bool
mrb_const_name_p(mrb_state *mrb, const char *name, mrb_int len)
{
  return len > 0 && ISUPPER(name[0]) && mrb_ident_p(name+1, len-1);
}

/* Sets up a class by defining it as a constant in the outer namespace */
static void
setup_class(mrb_state *mrb, struct RClass *outer, struct RClass *c, mrb_sym id)
{
  mrb_const_set(mrb, mrb_obj_value(outer), id, mrb_obj_value(c));
}

#define make_metaclass(mrb, c) prepare_singleton_class((mrb), (struct RBasic*)(c))

/* Prepares and creates a singleton class for an object */
static void
prepare_singleton_class(mrb_state *mrb, struct RBasic *o)
{
  struct RClass *c;

  mrb_assert(o->c);
  if (o->c->tt == MRB_TT_SCLASS) return;
  struct RClass *sc = MRB_OBJ_ALLOC(mrb, MRB_TT_SCLASS, mrb->class_class);
  sc->flags |= MRB_FL_CLASS_IS_INHERITED;
  sc->mt = NULL;
  sc->iv = NULL;
  if (o->tt == MRB_TT_CLASS) {
    c = (struct RClass*)o;
    if (!c->super) {
      sc->super = mrb->class_class;
    }
    else {
      sc->super = c->super->c;
    }
  }
  else if (o->tt == MRB_TT_SCLASS) {
    c = (struct RClass*)o;
    while (c->super->tt == MRB_TT_ICLASS)
      c = c->super;
    make_metaclass(mrb, c->super);
    sc->super = c->super->c;
  }
  else {
    sc->super = o->c;
    prepare_singleton_class(mrb, (struct RBasic*)sc);
  }
  sc->flags |= sc->super->flags & MRB_FL_CLASS_EQ_DEFINED;
  o->c = sc;
  mrb_field_write_barrier(mrb, (struct RBasic*)o, (struct RBasic*)sc);
  mrb_obj_iv_set(mrb, (struct RObject*)sc, MRB_SYM(__attached__), mrb_obj_value(o));
  sc->frozen = o->frozen;
}

/* Returns a string representation of a class name */
static mrb_value
class_name_str(mrb_state *mrb, struct RClass* c)
{
  mrb_value path = mrb_class_path(mrb, c);
  if (mrb_nil_p(path)) {
    path = c->tt == MRB_TT_MODULE ? mrb_str_new_lit(mrb, "#<Module:") :
                                    mrb_str_new_lit(mrb, "#<Class:");
    mrb_str_cat_str(mrb, path, mrb_ptr_to_str(mrb, c));
    mrb_str_cat_lit(mrb, path, ">");
  }
  return path;
}

/* Gets a class from a constant symbol, ensuring it's a class */
static struct RClass*
class_from_sym(mrb_state *mrb, struct RClass *klass, mrb_sym id)
{
  mrb_value c = mrb_const_get(mrb, mrb_obj_value(klass), id);

  mrb_check_type(mrb, c, MRB_TT_CLASS);
  return mrb_class_ptr(c);
}

/* Gets a module from a constant symbol, ensuring it's a module */
static struct RClass*
module_from_sym(mrb_state *mrb, struct RClass *klass, mrb_sym id)
{
  mrb_value c = mrb_const_get(mrb, mrb_obj_value(klass), id);

  mrb_check_type(mrb, c, MRB_TT_MODULE);
  return mrb_class_ptr(c);
}

/* Checks if an object is a class or module */
static mrb_bool
class_ptr_p(mrb_value obj)
{
  switch (mrb_type(obj)) {
  case MRB_TT_CLASS:
  case MRB_TT_SCLASS:
  case MRB_TT_MODULE:
    return TRUE;
  default:
    return FALSE;
  }
}

/* Checks if object is class/module and raises TypeError if not */
static void
check_if_class_or_module(mrb_state *mrb, mrb_value obj)
{
  if (!class_ptr_p(obj)) {
    mrb_raisef(mrb, E_TYPE_ERROR, "%!v is not a class/module", obj);
  }
}

/* Defines a new module or returns existing one */
static struct RClass*
define_module(mrb_state *mrb, mrb_sym name, struct RClass *outer)
{
  if (mrb_const_defined_at(mrb, mrb_obj_value(outer), name)) {
    return module_from_sym(mrb, outer, name);
  }
  struct RClass *m = mrb_module_new(mrb);
  setup_class(mrb, outer, m, name);

  return m;
}

/*
 * Defines a new module in the top-level scope (Object) using a symbol for the name.
 *
 * @param mrb The mruby state.
 * @param name The symbol representing the name of the module to define.
 * @return A pointer to the newly defined or existing RClass structure for the module.
 * @sideeffect Creates a new module or returns an existing one if already defined.
 *             The module is set as a constant in Object.
 */
MRB_API struct RClass*
mrb_define_module_id(mrb_state *mrb, mrb_sym name)
{
  return define_module(mrb, name, mrb->object_class);
}

/*
 * Defines a new module in the top-level scope (Object).
 *
 * @param mrb The mruby state.
 * @param name The name of the module to define.
 * @return A pointer to the newly defined or existing RClass structure for the module.
 * @sideeffect Creates a new module or returns an existing one if already defined.
 *             The module is set as a constant in Object.
 */
MRB_API struct RClass*
mrb_define_module(mrb_state *mrb, const char *name)
{
  return define_module(mrb, mrb_intern_cstr(mrb, name), mrb->object_class);
}

struct RClass*
mrb_vm_define_module(mrb_state *mrb, mrb_value outer, mrb_sym id)
{
  check_if_class_or_module(mrb, outer);
  /* `module X` with an autoload pending for X loads it first, as in CRuby */
  mrb_value old;
  if (mrb_const_lookup_at(mrb, mrb_class_ptr(outer), id, &old, TRUE)) {
    if (!mrb_module_p(old)) {
      mrb_raisef(mrb, E_TYPE_ERROR, "%!v is not a module", old);
    }
    return mrb_class_ptr(old);
  }
  struct RClass *m = mrb_module_new(mrb);
  setup_class(mrb, mrb_class_ptr(outer), m, id);
  return m;
}

/*
 * Defines a new module under the given outer module/class using a symbol for the name.
 *
 * @param mrb The mruby state.
 * @param outer A pointer to the RClass structure of the outer module/class.
 * @param name The symbol representing the name of the module to define.
 * @return A pointer to the newly defined or existing RClass structure for the module.
 * @sideeffect Creates a new module or returns an existing one if already defined under `outer`.
 *             The module is set as a constant in `outer`.
 */
MRB_API struct RClass*
mrb_define_module_under_id(mrb_state *mrb, struct RClass *outer, mrb_sym name)
{
  struct RClass * c = define_module(mrb, name, outer);

  setup_class(mrb, outer, c, name);
  return c;
}

/*
 * Defines a new module under the given outer module/class using a C string for the name.
 *
 * @param mrb The mruby state.
 * @param outer A pointer to the RClass structure of the outer module/class.
 * @param name The C string representing the name of the module to define.
 * @return A pointer to the newly defined or existing RClass structure for the module.
 * @sideeffect Creates a new module or returns an existing one if already defined under `outer`.
 *             The module is set as a constant in `outer`.
 */
MRB_API struct RClass*
mrb_define_module_under(mrb_state *mrb, struct RClass *outer, const char *name)
{
  mrb_sym id = mrb_intern_cstr(mrb, name);
  struct RClass * c = define_module(mrb, id, outer);

  setup_class(mrb, outer, c, id);
  return c;
}

static struct RClass*
find_origin(struct RClass *c)
{
  MRB_CLASS_ORIGIN(c);
  return c;
}

static struct RClass*
define_class(mrb_state *mrb, mrb_sym name, struct RClass *super, struct RClass *outer)
{
  struct RClass * c;

  if (mrb_const_defined_at(mrb, mrb_obj_value(outer), name)) {
    c = class_from_sym(mrb, outer, name);
    MRB_CLASS_ORIGIN(c);
    if (super && mrb_class_real(c->super) != super) {
      mrb_raisef(mrb, E_TYPE_ERROR, "superclass mismatch for Class %n (%C not %C)",
                 name, c->super, super);
    }
    return c;
  }

  c = mrb_class_new(mrb, super);
  setup_class(mrb, outer, c, name);

  return c;
}

/*
 * Defines a new class in the top-level scope (Object) using a symbol for the name.
 *
 * @param mrb The mruby state.
 * @param name The symbol representing the name of the class to define.
 * @param super A pointer to the RClass structure of the superclass.
 *              If NULL, Object is assumed as the superclass, and a warning is issued.
 * @return A pointer to the newly defined or existing RClass structure for the class.
 * @sideeffect Creates a new class or returns an existing one if already defined.
 *             The class is set as a constant in Object.
 *             Issues a warning if `super` is NULL.
 */
MRB_API struct RClass*
mrb_define_class_id(mrb_state *mrb, mrb_sym name, struct RClass *super)
{
  if (!super) {
    mrb_warn(mrb, "no super class for '%n', Object assumed", name);
  }
  return define_class(mrb, name, super, mrb->object_class);
}

/*
 * Defines a new class in the top-level scope (Object).
 *
 * @param mrb The mruby state.
 * @param name The name of the class to define.
 * @param super A pointer to the RClass structure of the superclass.
 *              If NULL, Object is assumed as the superclass.
 * @return A pointer to the newly defined or existing RClass structure for the class.
 * @sideeffect Creates a new class or returns an existing one if already defined.
 *             The class is set as a constant in Object.
 */
MRB_API struct RClass*
mrb_define_class(mrb_state *mrb, const char *name, struct RClass *super)
{
  return mrb_define_class_id(mrb, mrb_intern_cstr(mrb, name), super);
}

static mrb_value mrb_do_nothing(mrb_state *mrb, mrb_value);
#ifndef MRB_NO_METHOD_CACHE
static void mc_clear_by_id(mrb_state *mrb, mrb_sym mid);
#else
#define mc_clear(mrb)
#define mc_clear_by_id(mrb,mid)
#endif

static void
mrb_class_inherited(mrb_state *mrb, struct RClass *super, struct RClass *klass)
{

  if (!super)
    super = mrb->object_class;
  super->flags |= MRB_FL_CLASS_IS_INHERITED;

  mrb_value s = mrb_obj_value(super);
  mrb_sym mid = MRB_SYM(inherited);

  if (!mrb_func_basic_p(mrb, s, mid, mrb_do_nothing)) {
    mrb_value c = mrb_obj_value(klass);
    mrb_funcall_argv(mrb, s, mid, 1, &c);
  }
}

struct RClass*
mrb_vm_define_class(mrb_state *mrb, mrb_value outer, mrb_value super, mrb_sym id)
{
  struct RClass *s;
  struct RClass *c;

  if (!mrb_nil_p(super)) {
    if (!mrb_class_p(super)) {
      mrb_raisef(mrb, E_TYPE_ERROR, "superclass must be a Class (%!v given)", super);
    }
    s = mrb_class_ptr(super);
  }
  else {
    s = NULL;
  }
  check_if_class_or_module(mrb, outer);
  mrb_value old;
  if (mrb_const_lookup_at(mrb, mrb_class_ptr(outer), id, &old, TRUE)) {
    if (!mrb_class_p(old)) {
      mrb_raisef(mrb, E_TYPE_ERROR, "%!v is not a class", old);
    }
    c = mrb_class_ptr(old);
    if (s) {
      /* check super class */
      if (mrb_class_real(c->super) != s) {
        mrb_raisef(mrb, E_TYPE_ERROR, "superclass mismatch for %v", old);
      }
    }
    return c;
  }
  c = mrb_class_new(mrb, s);
  setup_class(mrb, mrb_class_ptr(outer), c, id);
  mrb_class_inherited(mrb, mrb_class_real(c->super), c);

  return c;
}

/*
 * Checks if a class is defined in the top-level scope (Object).
 *
 * @param mrb The mruby state.
 * @param name The name of the class to check.
 * @return TRUE if the class is defined, FALSE otherwise.
 *         Returns FALSE if the name is not a valid symbol.
 */
MRB_API mrb_bool
mrb_class_defined(mrb_state *mrb, const char *name)
{
  mrb_sym sym = mrb_intern_check_cstr(mrb, name);
  if (!sym) return FALSE;
  return mrb_const_defined(mrb, mrb_obj_value(mrb->object_class), sym);
}

/*
 * Checks if a class is defined in the top-level scope (Object) using a symbol for the name.
 *
 * @param mrb The mruby state.
 * @param name The symbol representing the name of the class to check.
 * @return TRUE if the class is defined, FALSE otherwise.
 */
MRB_API mrb_bool
mrb_class_defined_id(mrb_state *mrb, mrb_sym name)
{
  return mrb_const_defined(mrb, mrb_obj_value(mrb->object_class), name);
}

/*
 * Checks if a class is defined under the given outer module/class.
 *
 * @param mrb The mruby state.
 * @param outer A pointer to the RClass structure of the outer module/class.
 * @param name The name of the class to check.
 * @return TRUE if the class is defined under `outer`, FALSE otherwise.
 *         Returns FALSE if the name is not a valid symbol.
 */
MRB_API mrb_bool
mrb_class_defined_under(mrb_state *mrb, struct RClass *outer, const char *name)
{
  mrb_sym sym = mrb_intern_check_cstr(mrb, name);
  if (!sym) return FALSE;
  return mrb_const_defined_at(mrb, mrb_obj_value(outer), sym);
}

/*
 * Checks if a class is defined under the given outer module/class using a symbol for the name.
 *
 * @param mrb The mruby state.
 * @param outer A pointer to the RClass structure of the outer module/class.
 * @param name The symbol representing the name of the class to check.
 * @return TRUE if the class is defined under `outer`, FALSE otherwise.
 */
MRB_API mrb_bool
mrb_class_defined_under_id(mrb_state *mrb, struct RClass *outer, mrb_sym name)
{
  return mrb_const_defined_at(mrb, mrb_obj_value(outer), name);
}

/*
 * Retrieves a class defined under an outer module/class.
 *
 * @param mrb The mruby state.
 * @param outer A pointer to the RClass structure of the outer module/class.
 *              If NULL, Object is assumed.
 * @param name The name of the class to retrieve.
 * @return A pointer to the RClass structure of the found class.
 * @raise TypeError if the constant found is not a class.
 * @raise NameError if the constant is not found.
 */
MRB_API struct RClass*
mrb_class_get_under(mrb_state *mrb, struct RClass *outer, const char *name)
{
  return class_from_sym(mrb, outer, mrb_intern_cstr(mrb, name));
}

/*
 * Retrieves a class defined under an outer module/class using a symbol for the name.
 *
 * @param mrb The mruby state.
 * @param outer A pointer to the RClass structure of the outer module/class.
 *              If NULL, Object is assumed.
 * @param name The symbol representing the name of the class to retrieve.
 * @return A pointer to the RClass structure of the found class.
 * @raise TypeError if the constant found is not a class.
 * @raise NameError if the constant is not found.
 */
MRB_API struct RClass*
mrb_class_get_under_id(mrb_state *mrb, struct RClass *outer, mrb_sym name)
{
  return class_from_sym(mrb, outer, name);
}

/*
 * Retrieves a class defined in the top-level scope (Object).
 *
 * @param mrb The mruby state.
 * @param name The name of the class to retrieve.
 * @return A pointer to the RClass structure of the found class.
 * @raise TypeError if the constant found is not a class.
 * @raise NameError if the constant is not found.
 */
MRB_API struct RClass*
mrb_class_get(mrb_state *mrb, const char *name)
{
  return mrb_class_get_under(mrb, mrb->object_class, name);
}

/*
 * Retrieves a class defined in the top-level scope (Object) using a symbol for the name.
 *
 * @param mrb The mruby state.
 * @param name The symbol representing the name of the class to retrieve.
 * @return A pointer to the RClass structure of the found class.
 * @raise TypeError if the constant found is not a class.
 * @raise NameError if the constant is not found.
 */
MRB_API struct RClass*
mrb_class_get_id(mrb_state *mrb, mrb_sym name)
{
  return mrb_class_get_under_id(mrb, mrb->object_class, name);
}

/*
 * Retrieves an exception class by its symbol name.
 * This function specifically searches for exception classes.
 *
 * @param mrb The mruby state.
 * @param name The symbol representing the name of the exception class.
 * @return A pointer to the RClass structure of the found exception class.
 * @raise TypeError if the constant found is not a class.
 * @raise NameError if the constant is not found.
 * @raise Exception if the found class is not an exception (does not inherit from E_EXCEPTION).
 * @raise Exception if the exception system is corrupted.
 */
MRB_API struct RClass*
mrb_exc_get_id(mrb_state *mrb, mrb_sym name)
{
  mrb_value c = mrb_exc_const_get(mrb, name);

  if (!mrb_class_p(c)) {
    mrb_raise(mrb, E_EXCEPTION, "exception corrupted");
  }

  struct RClass *exc = mrb_class_ptr(c);
  for (struct RClass *e = exc; e; e = e->super) {
    if (e == E_EXCEPTION)
      return exc;
  }
  mrb_raise(mrb, E_EXCEPTION, "non-exception raised");
  /* not reached */
  return NULL;
}

/*
 * Retrieves a module defined under an outer module/class.
 *
 * @param mrb The mruby state.
 * @param outer A pointer to the RClass structure of the outer module/class.
 * @param name The name of the module to retrieve.
 * @return A pointer to the RClass structure of the found module.
 * @raise TypeError if the constant found is not a module.
 * @raise NameError if the constant is not found.
 */
MRB_API struct RClass*
mrb_module_get_under(mrb_state *mrb, struct RClass *outer, const char *name)
{
  return module_from_sym(mrb, outer, mrb_intern_cstr(mrb, name));
}

/*
 * Retrieves a module defined under an outer module/class using a symbol for the name.
 *
 * @param mrb The mruby state.
 * @param outer A pointer to the RClass structure of the outer module/class.
 * @param name The symbol representing the name of the module to retrieve.
 * @return A pointer to the RClass structure of the found module.
 * @raise TypeError if the constant found is not a module.
 * @raise NameError if the constant is not found.
 */
MRB_API struct RClass*
mrb_module_get_under_id(mrb_state *mrb, struct RClass *outer, mrb_sym name)
{
  return module_from_sym(mrb, outer, name);
}

/*
 * Retrieves a module defined in the top-level scope (Object).
 *
 * @param mrb The mruby state.
 * @param name The name of the module to retrieve.
 * @return A pointer to the RClass structure of the found module.
 * @raise TypeError if the constant found is not a module.
 * @raise NameError if the constant is not found.
 */
MRB_API struct RClass*
mrb_module_get(mrb_state *mrb, const char *name)
{
  return mrb_module_get_under(mrb, mrb->object_class, name);
}

/*
 * Retrieves a module defined in the top-level scope (Object) using a symbol for the name.
 *
 * @param mrb The mruby state.
 * @param name The symbol representing the name of the module to retrieve.
 * @return A pointer to the RClass structure of the found module.
 * @raise TypeError if the constant found is not a module.
 * @raise NameError if the constant is not found.
 */
MRB_API struct RClass*
mrb_module_get_id(mrb_state *mrb, mrb_sym name)
{
  return mrb_module_get_under_id(mrb, mrb->object_class, name);
}

/*
 * Defines a class under the namespace of outer.
 *
 * @param mrb The mruby state.
 * @param outer A pointer to the RClass structure of the outer module/class.
 * @param name The symbol representing the name of the class to define.
 * @param super A pointer to the RClass structure of the superclass.
 *              If NULL, Object is assumed as the superclass.
 * @return A pointer to the newly defined or existing RClass structure for the class.
 * @raise TypeError if a constant with the same name exists but is not a class.
 * @raise NameError if the class is already defined but with a different superclass.
 * @sideeffect Creates a new class or returns an existing one if compatible.
 *             The class is set as a constant in `outer`.
 *             If a class with the same name is already defined and its superclass
 *             matches `super`, the existing class is returned.
 */
MRB_API struct RClass*
mrb_define_class_under_id(mrb_state *mrb, struct RClass *outer, mrb_sym name, struct RClass *super)
{
  struct RClass * c;

#if 0  /* Warning is disabled by default, but can be enabled for debugging. */
  if (!super) {
    /* Emits a warning if no superclass is provided, assuming Object. */
    mrb_warn(mrb, "no super class for '%C::%n', Object assumed", outer, name);
  }
#endif
  c = define_class(mrb, name, super, outer);
  setup_class(mrb, outer, c, name); /* This sets the constant in outer */
  return c;
}

/*
 * Defines a class under the namespace of outer using a C string for the name.
 *
 * @param mrb The mruby state.
 * @param outer A pointer to the RClass structure of the outer module/class.
 * @param name The C string representing the name of the class to define.
 * @param super A pointer to the RClass structure of the superclass.
 *              If NULL, Object is assumed as the superclass.
 * @return A pointer to the newly defined or existing RClass structure for the class.
 * @raise TypeError if a constant with the same name exists but is not a class.
 * @raise NameError if the class is already defined but with a different superclass.
 * @sideeffect Creates a new class or returns an existing one if compatible.
 *             The class is set as a constant in `outer`.
 */
MRB_API struct RClass*
mrb_define_class_under(mrb_state *mrb, struct RClass *outer, const char *name, struct RClass *super)
{
  return mrb_define_class_under_id(mrb, outer, mrb_intern_cstr(mrb, name), super);
}

static mrb_bool
check_visibility_break(const struct RProc *p, const struct RClass *c, mrb_callinfo *ci, struct REnv *env)
{
  if (!p || p->upper == NULL || MRB_PROC_SCOPE_P(p) || p->e.env == NULL || !MRB_PROC_ENV_P(p)) {
    return TRUE;
  }
  if (env) {
    return p->e.env->c != c || MRB_ENV_VISIBILITY_BREAK_P(env);
  }
  return mrb_vm_ci_target_class(ci) != c || MRB_CI_VISIBILITY_BREAK_P(ci);
}

/* The env a scope wrote its visibility to, following p->upper from a proc
   that has already passed check_visibility_break(): the first step that
   breaks leaves the env of the level below it, which is the scope's own. */
static struct REnv*
find_visibility_env(const struct RProc *p, const struct RClass *c)
{
  for (;;) {
    struct REnv *env = p->e.env;
    p = p->upper;
    if (check_visibility_break(p, c, NULL, env)) {
      return env;
    }
  }
}

static void
find_visibility_scope(mrb_state *mrb, const struct RClass *c, int n, mrb_callinfo **cp, struct REnv **ep)
{
  const struct mrb_context *ec = mrb->c;
  mrb_callinfo *ci = ec->ci - n;
  const struct RProc *p = ci->proc;

  if (c == NULL) c = mrb_vm_ci_target_class(ci);

  if (check_visibility_break(p, c, ci, NULL)) {
    *ep = (ci->u.env && ci->u.env->tt == MRB_TT_ENV) ? ci->u.env : NULL;
    *cp = ci;
    return;
  }

  *ep = find_visibility_env(p, c);
  *cp = NULL;
}

/* The visibility a method made by a call from Ruby takes, read from the
   frame the C function was called from.  A call written in the body of the
   class it defines on takes the visibility written there, as a `def` in
   that body would; a call on another class, or from inside a method, makes
   a public method.  The receiver has to be both the self and the class of
   that frame, the way CRuby's `rb_vm_cref_in_context()` answers for
   `define_method` and `rb_attr()`.  The body of a `class << self` is such
   a body for its singleton class. */
static int
caller_scope_visibility(mrb_state *mrb, struct RClass *c, mrb_bool *modfunc)
{
  const struct mrb_context *ec = mrb->c;
  mrb_callinfo *ci = ec->ci - 1;

  *modfunc = FALSE;
  if (ci < ec->cibase) return MRB_METHOD_PUBLIC_FL;
  if (mrb_vm_ci_target_class(ci) != c) return MRB_METHOD_PUBLIC_FL;
  mrb_value self = ci->stack[0];
  if (!(mrb_class_p(self) || mrb_module_p(self) || mrb_sclass_p(self)) || mrb_class_ptr(self) != c) {
    return MRB_METHOD_PUBLIC_FL;
  }

  struct REnv *e;
  find_visibility_scope(mrb, c, 1, &ci, &e);
  mrb_assert(ci || e);
  *modfunc = e ? MRB_ENV_MODFUNC_P(e) : MRB_CI_MODFUNC_P(ci);
  return (int)((e ? MRB_ENV_VISIBILITY(e) : MRB_CI_VISIBILITY(ci)) << 25);
}

/* Gives the current frame the visibility of the scope `p` was compiled
   against. `eval` on a string wants this: the string runs in that scope, so a
   `def` in it takes the visibility written there, while the frame goes on
   breaking the scope so that a `private` written inside the string stops at
   the end of it, the way CRuby's copy of the caller's cref does. A proc that
   captured no env was compiled against no Ruby scope and has none to lend. */
/* The scope an eval string starts at.  find_visibility_env() answers the env
   of the frame the string runs in, which is the class body itself where the
   `eval` was written there.  Called from inside a method it is the method's
   frame, whose visibility is the default: a `def` keeps a scope for what is
   written in it but no env to write a visibility to, so the scope the string
   starts at is the body the `def` was written in, one step further up.  The
   env found is the body's own and is read now rather than copied at `def`,
   which is what makes a `private` written after the `def` reach it, as
   CRuby's cref does. */
static struct REnv*
find_eval_visibility_env(const struct RProc *p, const struct RClass *c)
{
  struct REnv *env = MRB_PROC_ENV(p);

  for (const struct RProc *up = p->upper; up; up = up->upper) {
    struct REnv *e = MRB_PROC_ENV(up);
    if (e == NULL) continue;            /* a `def`, which keeps none */
    if (e->c != c) break;               /* another class's scope */
    env = e;
    if (MRB_PROC_SCOPE_P(up)) break;    /* the body the `def` was written in */
    if (MRB_ENV_VISIBILITY_BREAK_P(e)) break;
  }
  return env;
}

void
mrb_vm_ci_inherit_visibility(mrb_state *mrb, const struct RProc *p)
{
  mrb_callinfo *ci = mrb->c->ci;

  if (MRB_PROC_ENV(p) == NULL) return;
  struct REnv *e = find_eval_visibility_env(p, mrb_vm_ci_target_class(ci));
  MRB_CI_SET_VISIBILITY(ci, MRB_ENV_VISIBILITY(e));
  if (MRB_ENV_MODFUNC_P(e)) {
    MRB_CI_SET_MODFUNC(ci);
  }
  else {
    MRB_CI_CLEAR_MODFUNC(ci);
  }
}

/*
 * Defines a method with raw mrb_method_t structure.
 * This is a low-level function for method definition.
 *
 * @param mrb The mruby state.
 * @param c The class/module in which to define the method.
 * @param mid The symbol ID of the method name.
 * @param m The mrb_method_t structure representing the method.
 * @sideeffect Modifies the method table of the class/module `c`.
 *             Clears the method cache for `mid`.
 *             If `mid` is `initialize`, the method is automatically set to private.
 *             If the method visibility is default, it's determined by the current scope.
 * @raise TypeError if the class/module or its attached object (for singleton classes) is frozen.
 */
/* The method table of `table`, ready to be written to: created where there is
   none, thawed where it was frozen, and given a mutable layer of its own
   where what it has is read-only. Whoever changes a method table has to come
   through here, or writes into a table that is not theirs to write.

   The frozen check runs on `frozen`, not `table`: on a prepended class the two
   differ, the origin ICLASS never carries the frozen flag, and the class the
   caller named is the one CRuby raises FrozenError on. */
static mrb_mt_tbl*
mt_writable(mrb_state *mrb, struct RClass *frozen, struct RClass *table)
{
  mrb_mt_tbl *h = table->mt;

  if (frozen->tt == MRB_TT_SCLASS && mrb_frozen_p(frozen)) {
    mrb_value v = mrb_iv_get(mrb, mrb_obj_value(frozen), MRB_SYM(__attached__));
    mrb_check_frozen_value(mrb, v);
  }
  else {
    mrb_check_frozen(mrb, frozen);
  }
  if (!h) {
    return table->mt = mt_new(mrb);
  }
  if (mt_frozen_p(h)) {
    /* unfreeze heap-allocated frozen layer to preserve table->mt pointer
     * (iclasses hold a copy of the mt pointer for included modules) */
    h->alloc &= ~MRB_MT_FROZEN_BIT;
    return h;
  }
  if (mt_readonly_p(h)) {
    /* COW: create mutable top layer, chain to ROM */
    mrb_mt_tbl *top = mt_new(mrb);
    top->next = h;
    return table->mt = top;
  }
  return h;
}

static int
eq_defined_walk(mrb_state *mrb, struct RBasic *obj, void *data)
{
  switch (obj->tt) {
  case MRB_TT_CLASS: case MRB_TT_SCLASS: case MRB_TT_MODULE: {
    struct RClass *k = (struct RClass*)obj;
    if (k->flags & MRB_FL_CLASS_EQ_DEFINED) break;
    for (struct RClass *s = k->super; s; s = s->super) {
      struct RClass *r = (s->tt == MRB_TT_ICLASS) ? s->c : s;
      if (r->flags & MRB_FL_CLASS_EQ_DEFINED) {
        k->flags |= MRB_FL_CLASS_EQ_DEFINED;
        break;
      }
    }
    break;
  }
  default:
    break;
  }
  return MRB_EACH_OBJ_OK;
}

/* `c` answers `==` by a method of its own from now on, so every class that
   has `c` among its ancestors loses the identity answer of `OP_EQ`. A class
   or singleton class made later copies the flag from its superclass and an
   includer takes it from the module, so the heap is walked only for a class
   that already has subclasses or a module that may already be included.
   `nil`, `true` and `false` are immediate, so `OP_EQ` has no class of theirs
   to read the flag from; the flag of the three is mirrored into a bit of
   `bop_redefined`, which the opcode tests for every receiver anyway. */
static void
eq_defined_mark(mrb_state *mrb, struct RClass *c)
{
  if (c->flags & MRB_FL_CLASS_EQ_DEFINED) return;
  c->flags |= MRB_FL_CLASS_EQ_DEFINED;
  if ((c->flags & MRB_FL_CLASS_IS_INHERITED) || c->tt == MRB_TT_MODULE) {
    mrb_gc_each_live_object(mrb, eq_defined_walk, NULL);
  }
  if ((mrb->nil_class->flags | mrb->true_class->flags |
       mrb->false_class->flags) & MRB_FL_CLASS_EQ_DEFINED) {
    mrb->bop_redefined |= MRB_BOP_NIL_TRUE_FALSE_EQ;
  }
}

/* module_function scope: also define a public method on the singleton
   class, so the module method (M.foo) mirrors the private instance one */
static void
define_modfunc_copy(mrb_state *mrb, struct RClass *c, mrb_sym mid, mrb_method_t m)
{
  MRB_SET_VISIBILITY_FLAGS(m.flags, MRB_METHOD_PUBLIC_FL);
  prepare_singleton_class(mrb, (struct RBasic*)c);
  mrb_define_method_raw(mrb, c->c, mid, m);
}

/* returns whether the module got a copy of the method as its module method */
static mrb_bool
define_method_raw(mrb_state *mrb, struct RClass *c, mrb_sym mid, mrb_method_t m)
{
  union mrb_mt_ptr ptr;
  /* The class the caller named, kept before the origin walk below moves `c`
     past it: the origin ICLASS never carries the frozen flag, so a frozen
     check made after the walk is a check nothing can fail. */
  struct RClass *named = c;

  MRB_CLASS_ORIGIN(c);

  mrb_mt_tbl *h = mt_writable(mrb, named, c);
  if (MRB_METHOD_PROC_P(m)) {
    struct RProc *p = (struct RProc*)MRB_METHOD_PROC(m);

    ptr.proc = p;
    if (p) {
      if (p->gc_color != MRB_GC_RED) {
        p->flags |= MRB_PROC_SCOPE;
        p->c = NULL;
        mrb_field_write_barrier(mrb, (struct RBasic*)c, (struct RBasic*)p);
        /* A proc made in a scope carries that scope's cref, which is what
           a `def` in its body adds to.  Only one made outside any scope,
           from C, has none to keep. */
        if (!MRB_PROC_ENV_P(p) && p->e.target_class == NULL) {
          MRB_PROC_SET_TARGET_CLASS(p, c);
        }
      }
      else {
        mrb_assert(mrb_frozen_p(p) && MRB_PROC_SCOPE_P(p));
        mrb_assert(p->c == NULL && p->upper == NULL && p->e.target_class == NULL);
      }
    }
  }
  else {
    ptr.func = MRB_METHOD_FUNC(m);
  }

  int flags = m.flags;
  mrb_bool modfunc = FALSE;
  if (mid == MRB_SYM(initialize) ||
      mid == MRB_SYM(initialize_copy) ||
      mid == MRB_SYM(initialize_dup) ||
      mid == MRB_SYM(initialize_clone) ||
      mid == MRB_SYM_Q(respond_to_missing)) {
    MRB_SET_VISIBILITY_FLAGS(flags, MRB_METHOD_PRIVATE_FL);
  }
  else if ((flags & MT_VMASK) == MT_VDEFAULT) {
    /* The visibility written in the scope the `def` stands in.  The body of
       a `class << self` is such a scope too: a `private` written there
       reaches the `def`s below it, the way CRuby's cref for that body does.
       Only a `def self.x` is public whatever the scope says, and the VM
       passes that as an explicit visibility instead of the default. */
    mrb_callinfo *ci;
    struct REnv *e;
    find_visibility_scope(mrb, c, 0, &ci, &e);
    mrb_assert(ci || e);
    MRB_SET_VISIBILITY_FLAGS(flags, (uint32_t)(e ? MRB_ENV_VISIBILITY(e) : MRB_CI_VISIBILITY(ci)) << 25);
    modfunc = e ? MRB_ENV_MODFUNC_P(e) : MRB_CI_MODFUNC_P(ci);
  }
  mt_put(mrb, h, mid, flags, ptr);
  if (!mrb->bootstrapping) {
    mc_clear_by_id(mrb, mid);
#ifdef MRB_USE_REFINEMENTS
    if (MRB_CLASS_REFINEMENT_P(named)) mrb_refinement_method_added(mrb, named, mid);
#endif
    mrb_builtin_op_update(mrb, mid);
    if (mid == MRB_OPSYM(eq)) eq_defined_mark(mrb, named);
  }
  if (modfunc) {
    define_modfunc_copy(mrb, named, mid, m);
  }
  return modfunc;
}

MRB_API void
mrb_define_method_raw(mrb_state *mrb, struct RClass *c, mrb_sym mid, mrb_method_t m)
{
  define_method_raw(mrb, c, mid, m);
}

/* Defines a method the way a `def` does, and announces it: through
   method_added, or singleton_method_added on a singleton class, and through
   singleton_method_added again for the copy a module_function scope makes. */
void
mrb_define_method_def(mrb_state *mrb, struct RClass *c, mrb_sym mid, mrb_method_t m)
{
  mrb_bool modfunc = define_method_raw(mrb, c, mid, m);

  mrb_method_added(mrb, c, mid);
  if (modfunc) {
    mrb_method_added(mrb, c->c, mid);
  }
}

static void
define_method_id(mrb_state *mrb, struct RClass *c, mrb_sym mid, mrb_func_t func, mrb_aspec aspec, int vis)
{
  mrb_method_t m;
  int ai = mrb_gc_arena_save(mrb);

  MRB_METHOD_FROM_FUNC(m, func);
  m.flags |= aspec;
  MRB_METHOD_SET_VISIBILITY(m, vis);
  mrb_define_method_raw(mrb, c, mid, m);
  mrb_gc_arena_restore(mrb, ai);
}

/*
 * Defines a public C function as a method for a class/module using a symbol for the name.
 *
 * @param mrb The mruby state.
 * @param c The class/module in which to define the method.
 * @param mid The symbol ID of the method name.
 * @param func The C function pointer (mrb_func_t) for the method body.
 * @param aspec The argument specification for the method (e.g., MRB_ARGS_REQ(1)).
 * @sideeffect Modifies the method table of the class/module `c`.
 *             Clears the method cache for `mid`.
 */
MRB_API void
mrb_define_method_id(mrb_state *mrb, struct RClass *c, mrb_sym mid, mrb_func_t func, mrb_aspec aspec)
{
  define_method_id(mrb, c, mid, func, aspec, MRB_METHOD_PUBLIC_FL);
}

/*
 * Defines a public C function as a method for a class/module.
 *
 * @param mrb The mruby state.
 * @param c The class/module in which to define the method.
 * @param name The C string name of the method.
 * @param func The C function pointer (mrb_func_t) for the method body.
 * @param aspec The argument specification for the method (e.g., MRB_ARGS_REQ(1)).
 * @sideeffect Modifies the method table of the class/module `c`.
 *             Interns the method name string.
 *             Clears the method cache for the interned method name.
 */
MRB_API void
mrb_define_method(mrb_state *mrb, struct RClass *c, const char *name, mrb_func_t func, mrb_aspec aspec)
{
  mrb_define_method_id(mrb, c, mrb_intern_cstr(mrb, name), func, aspec);
}

/*
 * Defines a private C function as a method for a class/module using a symbol for the name.
 *
 * @param mrb The mruby state.
 * @param c The class/module in which to define the method.
 * @param mid The symbol ID of the method name.
 * @param func The C function pointer (mrb_func_t) for the method body.
 * @param aspec The argument specification for the method (e.g., MRB_ARGS_REQ(1)).
 * @sideeffect Modifies the method table of the class/module `c`.
 *             Clears the method cache for `mid`.
 */
MRB_API void
mrb_define_private_method_id(mrb_state *mrb, struct RClass *c, mrb_sym mid, mrb_func_t func, mrb_aspec aspec)
{
  define_method_id(mrb, c, mid, func, aspec, MRB_METHOD_PRIVATE_FL);
}

/*
 * Defines a private C function as a method for a class/module.
 *
 * @param mrb The mruby state.
 * @param c The class/module in which to define the method.
 * @param name The C string name of the method.
 * @param func The C function pointer (mrb_func_t) for the method body.
 * @param aspec The argument specification for the method (e.g., MRB_ARGS_REQ(1)).
 * @sideeffect Modifies the method table of the class/module `c`.
 *             Interns the method name string.
 *             Clears the method cache for the interned method name.
 */
MRB_API void
mrb_define_private_method(mrb_state *mrb, struct RClass *c, const char *name, mrb_func_t func, mrb_aspec aspec)
{
  mrb_define_private_method_id(mrb, c, mrb_intern_cstr(mrb, name), func, aspec);
}

/*
 * Raises a NotImplementedError, typically indicating that the C function
 * called by Ruby is not implemented for the current platform or build.
 * The error message will include the name of the Ruby method that called this C function.
 *
 * @param mrb The mruby state.
 * @sideeffect Raises a NotImplementedError exception. This function does not return.
 *             The name comes from the callinfo of the frame the call is made on
 *             (e.g., "foo() function is unimplemented on this machine"). A frame
 *             that is not a method call has no name, and the message goes without
 *             one.
 */
MRB_API mrb_noreturn void
mrb_notimplement(mrb_state *mrb)
{
  mrb_callinfo *ci = mrb->c->ci;

  if (ci->mid) {
    mrb_raisef(mrb, E_NOTIMP_ERROR, "%n() function is unimplemented on this machine", ci->mid);
  }
  mrb_raise(mrb, E_NOTIMP_ERROR, "function is unimplemented on this machine");
}

/*
 * A C function suitable for use as a method body (mrb_func_t)
 * that raises a NotImplementedError.
 *
 * @param mrb The mruby state.
 * @param self The receiver of the method call (unused).
 * @return This function does not return, as it raises an exception.
 * @sideeffect Raises a NotImplementedError exception via `mrb_notimplement`.
 */
MRB_API mrb_value
mrb_notimplement_m(mrb_state *mrb, mrb_value self)
{
  mrb_notimplement(mrb);
  /* not reached */
  return mrb_nil_value();
}

static void
ensure_class_type(mrb_state *mrb, mrb_value val)
{
  if (!class_ptr_p(val)) {
    mrb_raisef(mrb, E_TYPE_ERROR, "%v is not class/module", val);
  }
}

#define to_sym(mrb, ss) mrb_obj_to_sym(mrb, ss)

/*
 * Gets the number of arguments passed to the current C function call.
 *
 * This function retrieves the argument count from the current callinfo (`ci`)
 * in the mruby state. It correctly handles the case where arguments might be
 * packed into an array by the caller (indicated by `ci->n == 15`), in which
 * case it gets the length of that array.
 *
 * @param mrb The mruby state.
 * @return The number of arguments passed to the C function.
 */
MRB_API mrb_int
mrb_get_argc(mrb_state *mrb)
{
  mrb_int argc = mrb->c->ci->n;

  if (argc == 15) {
    struct RArray *a = mrb_ary_ptr(mrb->c->ci->stack[1]);

    a->c = NULL; /* hide from ObjectSpace.each_object */
    argc = ARY_LEN(a);
  }
  return argc;
}

/*
 * Gets a pointer to the array of arguments passed to the current C function call.
 *
 * This function retrieves the arguments from the current callinfo stack.
 * It handles the case where arguments might be packed into an array
 * (when `ci->n == 15`), returning a pointer to the elements of that array.
 * Otherwise, it returns a pointer to the arguments on the stack.
 *
 * @param mrb The mruby state.
 * @return A const pointer to the array of mrb_value arguments.
 *         The caller should not modify the contents of this array.
 * @note If arguments were packed, the RArray object on stack has its class pointer
 *       temporarily set to NULL to hide it from `ObjectSpace.each_object`.
 */
MRB_API const mrb_value*
mrb_get_argv(mrb_state *mrb)
{
  mrb_int argc = mrb->c->ci->n;
  mrb_value *array_argv = mrb->c->ci->stack + 1;
  if (argc == 15) {
    struct RArray *a = mrb_ary_ptr(*array_argv);

    a->c = NULL; /* hide from ObjectSpace.each_object */
    array_argv = ARY_PTR(a);
  }
  return array_argv;
}

/*
 * Gets the first argument passed to the current C function call.
 *
 * This is a convenience function for directly accessing the first argument.
 * It handles cases where arguments might be packed into an array or
 * if the first argument is a keyword hash.
 *
 * @param mrb The mruby state.
 * @return The first mrb_value argument.
 * @raise ArgumentError if the number of positional arguments is not 1,
 *        unless there are no positional arguments but a keyword hash is present,
 *        in which case the keyword hash is returned.
 */
MRB_API mrb_value
mrb_get_arg1(mrb_state *mrb)
{
  mrb_callinfo *ci = mrb->c->ci;
  mrb_int argc = ci->n;
  mrb_value *array_argv = ci->stack + 1;
  if (argc == 15) {
    struct RArray *a = mrb_ary_ptr(*array_argv);

    argc = ARY_LEN(a);
    array_argv = ARY_PTR(a);
  }
  if (argc == 0 && ci->kw) {
    mrb_int n = ci->n;
    if (n == 15) n = 1;
    return ci->stack[n+1];      /* kwhash next to positional arguments */
  }
  if (argc != 1) {
    mrb_argnum_error(mrb, argc, 1, 1);
  }
  return array_argv[0];
}

/*
 * Checks if a block was passed to the current C function call.
 *
 * It inspects the current callinfo stack for a block argument.
 *
 * @param mrb The mruby state.
 * @return TRUE if a block is present (i.e., not nil), FALSE otherwise.
 */
MRB_API mrb_bool
mrb_block_given_p(mrb_state *mrb)
{
  mrb_callinfo *ci = mrb->c->ci;
  mrb_value b = ci->stack[mrb_ci_bidx(ci)];

  return !mrb_nil_p(b);
}

#define GET_ARG(_type) (ptr ? ((_type)(*ptr++)) : va_arg((*ap), _type))

/*
 * Per-character validation for the mrb_get_args fast path.
 * Written as a switch rather than an array-designator lookup table so
 * that the file can be compiled as C++ (array-index designators are a
 * C99-only feature).  Modern compilers typically lower this to a jump
 * table, giving the same effective O(1) behavior as the original table.
 * Returns 1 for a valid arg specifier, 2 for the separator, 0 otherwise.
 */
static inline uint8_t
fast_fmt_ok(char c)
{
  switch (c) {
#ifndef MRB_NO_FLOAT
  case 'f':
    return 1;
#endif
  case 'o': case 'S': case 'A': case 'H': case 'i': case 'b':
  case 'n': case 'z': case 'c': case 's': case 'a':
    return 1;
  case '|':
    return 2;
  default:
    return 0;
  }
}

/*
 * Fast path for simple format strings (no *, :, !, +, &, ?).
 * Handles the most common patterns directly in one pass,
 * skipping the two-pass format scanning of the general path.
 *
 * Returns -1 if the format is not eligible for fast path.
 */
static mrb_int
get_args_fast(mrb_state *mrb, const char *format, void** ptr, va_list *ap)
{
  mrb_callinfo *ci = mrb->c->ci;
  mrb_int argc = ci->n;
  const mrb_value *argv;
  mrb_int i = 0;

  /* fast path only for non-packed, non-keyword args */
  if (argc >= 15 || ci->kw) return -1;
  argv = ci->stack + 1;

  /* validate format and count args in one scan (table lookup, no switch) */
  const char *p = format;
  int req = 0, opt = 0;
  mrb_bool in_opt = FALSE;
  while (*p) {
    uint8_t v = fast_fmt_ok(*p);
    if (v == 0) return -1;  /* unsupported specifier */
    if (v == 2) { in_opt = TRUE; p++; continue; }
    if (in_opt) opt++; else req++;
    p++;
  }
  if (argc < req || argc > req + opt) {
    mrb_argnum_error(mrb, argc, req, req + opt);
  }

  /* all specifiers validated — safe to consume GET_ARG now */
  p = format;
  while (*p) {
    char c = *p++;
    if (c == '|') continue;
    if (i >= argc) {
      /* skip remaining optional args (just consume GET_ARG pointers) */
      switch (c) {
      case 's': case 'a':
        (void)GET_ARG(void*);
        (void)GET_ARG(void*);
        break;
      default:
        (void)GET_ARG(void*);
        break;
      }
      continue;
    }
    switch (c) {
    case 'o': {
      mrb_value *vp = GET_ARG(mrb_value*);
      *vp = argv[i++];
      break;
    }
    case 'S': {
      mrb_value *vp = GET_ARG(mrb_value*);
      mrb_ensure_string_type(mrb, argv[i]);
      *vp = argv[i++];
      break;
    }
    case 'A': {
      mrb_value *vp = GET_ARG(mrb_value*);
      mrb_ensure_array_type(mrb, argv[i]);
      *vp = argv[i++];
      break;
    }
    case 'H': {
      mrb_value *vp = GET_ARG(mrb_value*);
      mrb_ensure_hash_type(mrb, argv[i]);
      *vp = argv[i++];
      break;
    }
    case 'i': {
      mrb_int *ip = GET_ARG(mrb_int*);
      *ip = mrb_as_int(mrb, argv[i++]);
      break;
    }
    case 'b': {
      mrb_bool *bp = GET_ARG(mrb_bool*);
      *bp = mrb_test(argv[i++]);
      break;
    }
#ifndef MRB_NO_FLOAT
    case 'f': {
      mrb_float *fp = GET_ARG(mrb_float*);
      *fp = mrb_as_float(mrb, argv[i++]);
      /* the to_f of a Numeric runs Ruby, which may move the stack */
      argv = mrb->c->ci->stack + 1;
      break;
    }
#endif
    case 'n': {
      mrb_sym *np = GET_ARG(mrb_sym*);
      *np = to_sym(mrb, argv[i++]);
      break;
    }
    case 'z': {
      const char **zp = GET_ARG(const char**);
      mrb_ensure_string_type(mrb, argv[i]);
      *zp = RSTRING_CSTR(mrb, argv[i++]);
      break;
    }
    case 's': {
      const char **sp = GET_ARG(const char**);
      mrb_int *lp = GET_ARG(mrb_int*);
      mrb_ensure_string_type(mrb, argv[i]);
      *sp = RSTRING_PTR(argv[i]);
      *lp = RSTRING_LEN(argv[i]);
      i++;
      break;
    }
    case 'a': {
      const mrb_value **pb = GET_ARG(const mrb_value**);
      mrb_int *pl = GET_ARG(mrb_int*);
      mrb_ensure_array_type(mrb, argv[i]);
      struct RArray *a = mrb_ary_ptr(argv[i]);
      *pb = ARY_PTR(a);
      *pl = ARY_LEN(a);
      i++;
      break;
    }
    case 'c': {
      struct RClass **cp = GET_ARG(struct RClass**);
      ensure_class_type(mrb, argv[i]);
      *cp = mrb_class_ptr(argv[i++]);
      break;
    }
    default:
      return -1;  /* unknown specifier, fall back to slow path */
    }
  }
  return i;
}

static mrb_int
get_args_v(mrb_state *mrb, mrb_args_format format, void** ptr, va_list *ap)
{
  /* try fast path first */
  mrb_int fast = get_args_fast(mrb, format, ptr, ap);
  if (fast >= 0) return fast;

  const char *fmt = format;
  char c;
  mrb_int i = 0;
  mrb_callinfo *ci = mrb->c->ci;
  mrb_int argc = ci->n;
  const mrb_value *argv = ci->stack+1;
  mrb_bool argv_on_stack;
  mrb_bool opt = FALSE;
  mrb_bool opt_skip = TRUE;
  const mrb_value *pickarg = NULL; /* arguments currently being processed */
  mrb_value kdict = mrb_nil_value();
  mrb_bool reqkarg = FALSE;
  int argc_min = 0, argc_max = 0;

  while ((c = *fmt++)) {
    switch (c) {
    case '|':
      opt = TRUE;
      break;
    case '*':
      opt_skip = FALSE;
      argc_max = -1;
      if (!reqkarg) reqkarg = strchr(fmt, ':') ? TRUE : FALSE;
      goto check_exit;
    case '!':
    case '+':
      break;
    case ':':
      reqkarg = TRUE;
      /* fall through */
    case '&': case '?':
      if (opt) opt_skip = FALSE;
      break;
    default:
      if (!opt) argc_min++;
      argc_max++;
      break;
    }
  }

 check_exit:
  if (!reqkarg && ci->kw) {
    kdict = ci->stack[mrb_ci_bidx(ci)-1];
    if (mrb_hash_p(kdict) && mrb_hash_size(mrb, kdict) > 0) {
      if (argc < 14) {
        ci->n++;
        argc++;    /* include kdict in normal arguments */
      }
      else {
        /* 14+1 == 15 so pack first */
        if (argc == 14) {
          /* pack arguments and kdict */
          ci->stack[1] = mrb_ary_new_from_values(mrb, argc+1, &ci->stack[1]);
          argc = ci->n = 15;
        }
        else {
          /* push kdict to packed arguments */
          mrb_ary_push(mrb, ci->stack[1], kdict);
        }
        ci->stack[2] = ci->stack[mrb_ci_bidx(ci)];
      }
      ci->kw = FALSE;
    }
  }
  if (reqkarg && ci->kw) {
    kdict = ci->stack[mrb_ci_bidx(ci)-1];
    mrb_assert(mrb_hash_p(kdict));
  }

  argv_on_stack = argc < 15;
  if (!argv_on_stack) {
    struct RArray *a = mrb_ary_ptr(*argv);
    argv = ARY_PTR(a);
    argc = ARY_LEN(a);
    a->c = NULL; /* hide from ObjectSpace.each_object */
  }

  opt = FALSE;
  i = 0;
  while ((c = *format++)) {
    mrb_bool altmode = FALSE;
    mrb_bool needmodify = FALSE;

    for (; *format; format++) {
      switch (*format) {
      case '!':
        if (altmode) goto modifier_exit; /* not accept for multiple '!' */
        altmode = TRUE;
        break;
      case '+':
        if (needmodify) goto modifier_exit; /* not accept for multiple '+' */
        needmodify = TRUE;
        break;
      default:
        goto modifier_exit;
      }
    }

  modifier_exit:
    switch (c) {
    case '|': case '*': case '&': case '?': case ':':
      if (needmodify) {
      bad_needmodify:
        mrb_raisef(mrb, E_ARGUMENT_ERROR, "wrong `%c+` modified specifier`", c);
      }
      break;
    default:
      if (i < argc) {
        pickarg = &argv[i++];
        if (needmodify && !mrb_nil_p(*pickarg)) {
          mrb_check_frozen_value(mrb, *pickarg);
        }
      }
      else {
        if (opt) {
          pickarg = NULL;
        }
        else {
          mrb_argnum_error(mrb, argc, argc_min, argc_max);
        }
      }
      break;
    }

    switch (c) {
    case 'o':
    case 'C':
    case 'S':
    case 'A':
    case 'H':
      {
        mrb_value *p;

        p = GET_ARG(mrb_value*);
        if (pickarg) {
          if (!(altmode && mrb_nil_p(*pickarg))) {
            switch (c) {
            case 'C': ensure_class_type(mrb, *pickarg); break;
            case 'S': mrb_ensure_string_type(mrb, *pickarg); break;
            case 'A': mrb_ensure_array_type(mrb, *pickarg); break;
            case 'H': mrb_ensure_hash_type(mrb, *pickarg); break;
            }
          }
          *p = *pickarg;
        }
      }
      break;
    case 'c':
      {
        struct RClass **p;

        p = GET_ARG(struct RClass**);
        if (pickarg) {
          if (altmode && mrb_nil_p(*pickarg)) {
            *p = NULL;
          }
          else {
            ensure_class_type(mrb, *pickarg);
            *p = mrb_class_ptr(*pickarg);
          }
        }
      }
      break;
    case 's':
      {
        const char **ps = NULL;
        mrb_int *pl = NULL;

        ps = GET_ARG(const char**);
        pl = GET_ARG(mrb_int*);
        if (needmodify) goto bad_needmodify;
        if (pickarg) {
          if (altmode && mrb_nil_p(*pickarg)) {
            *ps = NULL;
            *pl = 0;
          }
          else {
            mrb_ensure_string_type(mrb, *pickarg);
            *ps = RSTRING_PTR(*pickarg);
            *pl = RSTRING_LEN(*pickarg);
          }
        }
      }
      break;
    case 'z':
      {
        const char **ps;

        ps = GET_ARG(const char**);
        if (needmodify) goto bad_needmodify;
        if (pickarg) {
          if (altmode && mrb_nil_p(*pickarg)) {
            *ps = NULL;
          }
          else {
            mrb_ensure_string_type(mrb, *pickarg);
            *ps = RSTRING_CSTR(mrb, *pickarg);
          }
        }
      }
      break;
    case 'a':
      {
        struct RArray *a;
        const mrb_value **pb;
        mrb_int *pl;

        pb = GET_ARG(const mrb_value**);
        pl = GET_ARG(mrb_int*);
        if (needmodify) goto bad_needmodify;
        if (pickarg) {
          if (altmode && mrb_nil_p(*pickarg)) {
            *pb = NULL;
            *pl = 0;
          }
          else {
            mrb_ensure_array_type(mrb, *pickarg);
            a = mrb_ary_ptr(*pickarg);
            *pb = ARY_PTR(a);
            *pl = ARY_LEN(a);
          }
        }
      }
      break;
#ifndef MRB_NO_FLOAT
    case 'f':
      {
        mrb_float *p;

        p = GET_ARG(mrb_float*);
        if (pickarg) {
          *p = mrb_as_float(mrb, *pickarg);
          /* the to_f of a Numeric runs Ruby, which may move the stack */
          ci = mrb->c->ci;
          if (argv_on_stack) argv = ci->stack + 1;
        }
      }
      break;
#endif
    case 'i':
      {
        mrb_int *p;

        p = GET_ARG(mrb_int*);
        if (pickarg) {
          *p = mrb_as_int(mrb, *pickarg);
        }
      }
      break;
    case 'b':
      {
        mrb_bool *boolp = GET_ARG(mrb_bool*);

        if (pickarg) {
          *boolp = mrb_test(*pickarg);
        }
      }
      break;
    case 'n':
      {
        mrb_sym *symp;

        symp = GET_ARG(mrb_sym*);
        if (pickarg) {
          *symp = to_sym(mrb, *pickarg);
        }
      }
      break;
    case 'd':
      {
        void** datap;
        struct mrb_data_type const* type;

        datap = GET_ARG(void**);
        type = GET_ARG(struct mrb_data_type const*);
        if (pickarg) {
          if (altmode && mrb_nil_p(*pickarg)) {
            *datap = NULL;
          }
          else {
            *datap = mrb_data_get_ptr(mrb, *pickarg, type);
          }
        }
      }
      break;

    case '&':
      {
        mrb_value *p, *bp;

        p = GET_ARG(mrb_value*);
        bp = ci->stack + mrb_ci_bidx(ci);
        if (altmode && mrb_nil_p(*bp)) {
          mrb_raise(mrb, E_ARGUMENT_ERROR, "no block given");
        }
        *p = *bp;
      }
      break;
    case '|':
      if (opt_skip && i == argc) goto finish;
      opt = TRUE;
      break;
    case '?':
      {
        mrb_bool *p;

        p = GET_ARG(mrb_bool*);
        *p = pickarg ? TRUE : FALSE;
      }
      break;

    case '*':
      {
        const mrb_value **var;
        mrb_int *pl;
        /* packed arguments are copied as well: ObjectSpace.each_object finds
           their array, and a callback could change it */
        mrb_bool nocopy = altmode;

        var = GET_ARG(const mrb_value**);
        pl = GET_ARG(mrb_int*);
        if (argc > i) {
          *pl = argc-i;
          if (*pl > 0) {
            if (nocopy) {
              *var = argv+i;
            }
            else {
              mrb_value args = mrb_ary_new_from_values(mrb, *pl, argv+i);
              RARRAY(args)->c = NULL;
              *var = RARRAY_PTR(args);
            }
          }
          i = argc;
        }
        else {
          *pl = 0;
          *var = NULL;
        }
      }
      break;

    case ':':
      {
        mrb_value ksrc = mrb_hash_p(kdict) ? kdict : mrb_hash_new(mrb);
        const mrb_kwargs *kwargs = GET_ARG(const mrb_kwargs*);
        mrb_value *rest;

        if (kwargs == NULL) {
          rest = NULL;
        }
        else {
          mrb_int kwnum = kwargs->num;
          mrb_int required = kwargs->required;
          const mrb_sym *kname = kwargs->table;
          mrb_value *values = kwargs->values;
          const mrb_int keyword_max = 40;

          mrb_assert(kwnum >= 0);
          mrb_assert(required >= 0);
          if (kwnum > keyword_max || required > kwnum) {
            mrb_raise(mrb, E_ARGUMENT_ERROR, "keyword number is too large");
          }

          for (mrb_int j = required; j > 0; j--, kname++, values++) {
            mrb_value k = mrb_symbol_value(*kname);
            if (!mrb_hash_key_p(mrb, ksrc, k)) {
              mrb_raisef(mrb, E_ARGUMENT_ERROR, "missing keyword: %!n", *kname);
            }
            /* protect before the delete: the protect can run a full GC, and
               once deleted the value is held by `values` alone */
            *values = mrb_hash_fetch(mrb, ksrc, k, mrb_nil_value());
            mrb_gc_protect(mrb, *values);
            mrb_hash_delete_key(mrb, ksrc, k);
          }

          for (mrb_int j = kwnum - required; j > 0; j--, kname++, values++) {
            mrb_value k = mrb_symbol_value(*kname);
            if (mrb_hash_key_p(mrb, ksrc, k)) {
              *values = mrb_hash_fetch(mrb, ksrc, k, mrb_nil_value());
              mrb_gc_protect(mrb, *values);
              mrb_hash_delete_key(mrb, ksrc, k);
            }
            else {
              *values = mrb_undef_value();
            }
          }

          rest = kwargs->rest;
        }

        if (rest) {
          *rest = ksrc;
        }
        else if (!mrb_hash_empty_p(mrb, ksrc)) {
          ksrc = mrb_hash_first_key(mrb, ksrc);
          mrb_raisef(mrb, E_ARGUMENT_ERROR, "unknown keyword: %!v", ksrc);
        }
      }
      break;

    default:
      mrb_raisef(mrb, E_ARGUMENT_ERROR, "invalid argument specifier %c", c);
      break;
    }
  }

  if (!c && argc > i) {
    mrb_argnum_error(mrb, argc, argc_min, argc_max);
  }

finish:
  return i;
}

/*
  retrieve arguments from mrb_state.

  mrb_get_args(mrb, format, ...)

  returns number of arguments parsed.

  format specifiers:

    string  mruby type     C type                 note
    ----------------------------------------------------------------------------------------------
    o:      Object         [mrb_value]
    C:      Class/Module   [mrb_value]            when ! follows, the value may be nil
    S:      String         [mrb_value]            when ! follows, the value may be nil
    A:      Array          [mrb_value]            when ! follows, the value may be nil
    H:      Hash           [mrb_value]            when ! follows, the value may be nil
    s:      String         [const char*,mrb_int]  Receive two arguments; s! gives (NULL,0) for nil
    z:      String         [const char*]          NUL terminated string; z! gives NULL for nil
    a:      Array          [const mrb_value*,mrb_int] Receive two arguments; a! gives (NULL,0) for nil
    c:      Class/Module   [struct RClass*]       c! gives NULL for nil
    f:      Integer/Float  [mrb_float]
    i:      Integer/Float  [mrb_int]
    b:      boolean        [mrb_bool]
    n:      String/Symbol  [mrb_sym]
    d:      data           [void*,mrb_data_type const] 2nd argument will be used to check data type so it won't be modified; when ! follows, the value may be nil
    &:      block          [mrb_value]            &! raises exception if no block given
    *:      rest argument  [const mrb_value*,mrb_int] The rest of the arguments as an array; *! avoid copy of the stack
    |:      optional                              Following arguments are optional
    ?:      optional given [mrb_bool]             true if preceding argument (optional) is given
    ':':    keyword args   [mrb_kwargs const]     Get keyword arguments

  format modifiers:

    string  note
    ----------------------------------------------------------------------------------------------
    !:      Switch to the alternate mode; The behaviour changes depending on the specifier
    +:      Request a not frozen object; However, except nil value
 */
/*
 * Retrieves and parses arguments passed to a C function based on a given format string.
 * This is the primary and most flexible way for C extensions to handle arguments
 * passed from Ruby method calls.
 *
 * @param mrb The mruby state.
 * @param format A C string that specifies the expected arguments and their types.
 *        See below for detailed format specifiers and modifiers.
 * @param ... A variable number of pointer arguments, corresponding to the types
 *        specified in the format string, where the parsed values will be stored.
 * @return The number of arguments successfully parsed and assigned from the Ruby stack
 *         to the C variables.
 * @raise ArgumentError if the passed arguments do not match the format string,
 *        if there are type mismatches, or if required arguments are missing.
 * @sideeffect Arguments from the mruby stack are converted and stored in the C variables
 *             provided via `...`. The mruby garbage collector arena might be saved
 *             and restored during this process. Keyword argument processing might
 *             involve hash duplication or key deletion.
 *
 * Format Specifiers (within the `format` string):
 *   'o': Object (expects mrb_value*)
 *   'C': Class/Module (expects mrb_value*). Use 'c' for `struct RClass*`.
 *   'S': String (expects mrb_value*)
 *   'A': Array (expects mrb_value*)
 *   'H': Hash (expects mrb_value*)
 *   's': String (expects const char**, mrb_int* for pointer and length)
 *   'z': String (expects const char** for a NUL-terminated string)
 *   'a': Array (expects const mrb_value**, mrb_int* for pointer and length)
 *   'c': Class/Module (expects struct RClass**)
 *   'f': Float (expects mrb_float*) - available if MRB_NO_FLOAT is not defined.
 *   'i': Integer (expects mrb_int*)
 *   'b': Boolean (expects mrb_bool*)
 *   'n': Symbol (expects mrb_sym*) - converts from String or Symbol argument.
 *   'd': Data (expects void**, const struct mrb_data_type*). The second argument is used
 *        for type checking and is not modified.
 *   '&': Block (expects mrb_value*) - retrieves the block passed to the method.
 *   '*': Rest arguments (expects const mrb_value**, mrb_int*) - captures all remaining
 *        positional arguments into an array.
 *   '|': Optional arguments separator. Arguments following this are optional.
 *   '?': Optional given (expects mrb_bool*) - sets to TRUE if the preceding optional
 *        argument was provided, FALSE otherwise.
 *   ':': Keyword arguments (expects const mrb_kwargs*). Used to retrieve keyword arguments.
 *        See mrb_kwargs structure for details.
 *
 * Format Modifiers (prefix the specifier, e.g., "!s" or "c!"):
 *   '!': Alternate mode. Behavior changes depending on the specifier.
 *        For example, 's!' gives (NULL, 0) for a nil string. 'c!' gives NULL for nil.
 *        '&!' raises an ArgumentError if no block is given.
 *        '*!' avoids copying the rest arguments from the stack if possible.
 *   '+': Request a modifiable (not frozen) object. Raises a FrozenError if the
 *        retrieved object is frozen (this check does not apply to nil values).
 */
MRB_API mrb_int
mrb_get_args(mrb_state *mrb, mrb_args_format format, ...)
{
  va_list ap;
  va_start(ap, format);
  mrb_int rc = get_args_v(mrb, format, NULL, &ap);
  va_end(ap);
  return rc;
}

/*
 * Retrieves and parses arguments passed to a C function according to a format string,
 * taking a `void**` array for the output variables instead of `va_list`.
 * This version is useful when the argument parsing needs to be done in a more
 * programmatic way, or when wrapping `mrb_get_args`.
 *
 * @param mrb The mruby state.
 * @param format A C string specifying the expected arguments. See `mrb_get_args`
 *        documentation for format specifiers and modifiers.
 * @param args An array of `void*` pointers to variables where the parsed arguments
 *        will be stored. The types of these variables must correspond to the
 *        specifiers in the `format` string.
 * @return The number of arguments successfully parsed and assigned.
 * @raise ArgumentError if arguments do not match the format string, or if there are
 *        type mismatches.
 * @sideeffect Arguments from the mruby stack are converted and stored in the C variables
 *             pointed to by the elements of the `args` array.
 *             (See `mrb_get_args` for more details on side effects like GC arena handling
 *             and keyword argument processing).
 */
MRB_API mrb_int
mrb_get_args_a(mrb_state *mrb, mrb_args_format format, void **args)
{
  return get_args_v(mrb, format, args, NULL);
}

static struct RClass*
boot_defclass(mrb_state *mrb, struct RClass *super, enum mrb_vtype tt)
{
  struct RClass *c = MRB_OBJ_ALLOC(mrb, MRB_TT_CLASS, mrb->class_class);
  MRB_SET_INSTANCE_TT(c, tt);

  if (super) {
    c->super = super;
    mrb_field_write_barrier(mrb, (struct RBasic*)c, (struct RBasic*)super);
    c->flags |= MRB_FL_CLASS_IS_INHERITED;
    c->flags |= super->flags & MRB_FL_CLASS_EQ_DEFINED;
  }
  else {
    // limited to cases where BasicObject class is defined during mruby initialization
    mrb_assert(mrb->object_class == NULL);
  }
  c->mt = mt_new(mrb);
  return c;
}

static void
boot_initmod(mrb_state *mrb, struct RClass *mod)
{
  if (!mod->mt) {
    mod->mt = mt_new(mrb);
  }
}

static struct RClass*
include_class_new(mrb_state *mrb, struct RClass *m, struct RClass *super)
{
  struct RClass *ic = MRB_OBJ_ALLOC(mrb, MRB_TT_ICLASS, mrb->class_class);
  if (m->tt == MRB_TT_ICLASS) {
    m = m->c;
  }
  MRB_CLASS_ORIGIN(m);
  ic->mt = m->mt;
  ic->super = super;
  if (m->tt == MRB_TT_ICLASS) {
    ic->c = m->c;
  }
  else {
    ic->c = m;
  }
  return ic;
}

static int
include_module_at(mrb_state *mrb, struct RClass *c, struct RClass *ins_pos, struct RClass *m, int search_super)
{
  struct RClass *ic;
  struct RClass *m0 = m;
  void *klass_mt = find_origin(c)->mt;
  mrb_bool prepend = c == ins_pos && (c->flags & MRB_FL_CLASS_IS_PREPENDED);

  while (m) {
    struct RClass *p = c->super;
    int original_seen = FALSE;
    int superclass_seen = FALSE;

    if (c == ins_pos) original_seen = TRUE;
    if (m->flags & MRB_FL_CLASS_IS_PREPENDED)
      goto skip;
    if (klass_mt && klass_mt == m->mt)
      return -1;

    while (p) {
      if (c == p) original_seen = TRUE;
      /* a module that is included in the class can be prepended to it too */
      if (prepend && (p->flags & MRB_FL_CLASS_IS_ORIGIN)) break;
      if (p->tt == MRB_TT_ICLASS) {
        if (p->mt == m->mt) {
          if (!superclass_seen && original_seen) {
            ins_pos = p; /* move insert point */
          }
          goto skip;
        }
      }
      else if (p->tt == MRB_TT_CLASS || p->tt == MRB_TT_SCLASS) {
        if (!search_super) break;
        superclass_seen = TRUE;
      }
      p = p->super;
    }

    ic = include_class_new(mrb, m, ins_pos->super);
    m->flags |= MRB_FL_CLASS_IS_INHERITED;
    ins_pos->super = ic;
    mrb_field_write_barrier(mrb, (struct RBasic*)ins_pos, (struct RBasic*)ic);
    ins_pos = ic;
  skip:
    m = m->super;
  }
  if (!mrb->bootstrapping) {
    mrb_method_cache_clear(mrb);
    /* An included or prepended module can carry both operators, and it is not
       one method name that changed, so recheck every slot. */
    mrb_builtin_op_update(mrb, 0);
    /* and it can carry a `==` of its own, or of a module it includes, which
       marked it in turn */
    if (m0->flags & MRB_FL_CLASS_EQ_DEFINED) eq_defined_mark(mrb, c);
  }
  return 0;
}

static int
fix_include_module(mrb_state *mrb, struct RBasic *obj, void *data)
{
  struct RClass **m = (struct RClass**)data;

  if (obj->tt == MRB_TT_ICLASS && obj->c == m[0] && !MRB_FLAG_TEST(obj, MRB_FL_CLASS_IS_ORIGIN)) {
    struct RClass *ic = (struct RClass*)obj;
    include_module_at(mrb, ic, ic, m[1], 1);
  }
  return MRB_EACH_OBJ_OK;
}

/*
 * Includes a module into a class or another module.
 * This adds the methods and constants of module `m` to class `c` (or module `c`).
 * The included module's instance methods become instance methods of `c`.
 *
 * @param mrb The mruby state.
 * @param c The target class or module into which module `m` will be included.
 * @param m The module to include. Must be a module (MRB_TT_MODULE).
 * @raise ArgumentError if `m` is not a module or if a cyclic include is detected.
 * @raise FrozenError if class/module `c` is frozen.
 * @sideeffect Modifies the ancestor chain of `c` by inserting an ICLASS (inclusion class)
 *             that references `m`'s method table.
 *             Clears the method cache.
 *             If `m` defines an `included` hook, it will be called with `c` as an argument.
 *             If `c` is a module that has itself been included in other classes/modules,
 *             this operation will also propagate the inclusion of `m` to those descendants.
 */
MRB_API void
mrb_include_module(mrb_state *mrb, struct RClass *c, struct RClass *m)
{
  mrb_check_frozen(mrb, c);
#ifdef MRB_USE_REFINEMENTS
  if (MRB_CLASS_REFINEMENT_P(m)) {
    mrb_raise(mrb, E_TYPE_ERROR, "Cannot include refinement");
  }
#endif
  if (include_module_at(mrb, c, find_origin(c), m, 1) < 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "cyclic include detected");
  }
#ifdef MRB_USE_REFINEMENTS
  mrb_refinement_ancestry_changed(mrb, c, m);
#endif
  mrb_const_cache_clear(mrb);
  if (c->tt == MRB_TT_MODULE &&
      (c->flags & (MRB_FL_CLASS_IS_INHERITED|MRB_FL_CLASS_IS_PREPENDED))) {
    struct RClass *data[2];
    data[0] = c;
    data[1] = m;
    mrb_objspace_each_objects(mrb, fix_include_module, data);
  }
}

/* look for `mod` in the modules prepended to a module, from `p` up to its origin */
static struct RClass*
find_prepended(struct RClass *p, struct RClass *mod)
{
  while (!(p->flags & MRB_FL_CLASS_IS_ORIGIN) && p->c != mod) p = p->super;
  return p;
}

static int
fix_prepend_module(mrb_state *mrb, struct RBasic *obj, void *data)
{
  struct RClass **m = (struct RClass**)data;
  struct RClass *c = (struct RClass*)obj;

  /* a singleton class has the modules of `extend` */
  if ((c->tt == MRB_TT_CLASS || c->tt == MRB_TT_MODULE || c->tt == MRB_TT_SCLASS) && c != m[0]) {
    struct RClass *ins_pos = c;
    struct RClass *q = m[0]->super;
    for (struct RClass *p = c->super; p && p->tt == MRB_TT_ICLASS; p = p->super) {
      if (p->c == m[0]) {
        include_module_at(mrb, ins_pos, ins_pos, m[1], 0);
        break;
      }
      /* go in front of the modules that were prepended to m[0] before; they
         are mostly in the same order here, so go on from the last one */
      q = find_prepended(q, p->c);
      if (q->flags & MRB_FL_CLASS_IS_ORIGIN) q = find_prepended(m[0]->super, p->c);
      if (q->flags & MRB_FL_CLASS_IS_ORIGIN) ins_pos = p;
      else q = q->super;
    }
  }
  return MRB_EACH_OBJ_OK;
}

/*
 * Prepends a module to a class or another module.
 * Methods in the prepended module `m` will override methods of the same name in `c`.
 * In the ancestor chain, the prepended module appears before the class/module itself.
 *
 * @param mrb The mruby state.
 * @param c The target class or module to which module `m` will be prepended.
 * @param m The module to prepend. Must be a module (MRB_TT_MODULE).
 * @raise ArgumentError if `m` is not a module or if a cyclic prepend is detected.
 * @raise FrozenError if class/module `c` is frozen.
 * @sideeffect Modifies the ancestor chain of `c`. If `c` hasn't been prepended before,
 *             an "origin" ICLASS is created to hold `c`'s original methods, and `c`'s
 *             method table is cleared. Then, an ICLASS for `m` is inserted above `c`.
 *             Clears the method cache.
 *             If `m` defines a `prepended` hook, it will be called with `c` as an argument.
 *             If `c` is a module that has been included/prepended elsewhere, this
 *             operation propagates the prepending of `m` to those descendants.
 */
MRB_API void
mrb_prepend_module(mrb_state *mrb, struct RClass *c, struct RClass *m)
{
  mrb_check_frozen(mrb, c);
#ifdef MRB_USE_REFINEMENTS
  if (MRB_CLASS_REFINEMENT_P(m)) {
    mrb_raise(mrb, E_TYPE_ERROR, "Cannot prepend refinement");
  }
#endif
  if (!(c->flags & MRB_FL_CLASS_IS_PREPENDED)) {
    struct RClass *origin = MRB_OBJ_ALLOC(mrb, MRB_TT_ICLASS, c);
    origin->flags |= MRB_FL_CLASS_IS_ORIGIN | MRB_FL_CLASS_IS_INHERITED;
    origin->super = c->super;
    c->super = origin;
    origin->mt = c->mt;
    c->mt = NULL;
    mrb_field_write_barrier(mrb, (struct RBasic*)c, (struct RBasic*)origin);
    c->flags |= MRB_FL_CLASS_IS_PREPENDED;
  }
  if (include_module_at(mrb, c, c, m, 0) < 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "cyclic prepend detected");
  }
#ifdef MRB_USE_REFINEMENTS
  mrb_refinement_ancestry_changed(mrb, c, m);
#endif
  mrb_const_cache_clear(mrb);
  if (c->tt == MRB_TT_MODULE &&
      (c->flags & (MRB_FL_CLASS_IS_INHERITED|MRB_FL_CLASS_IS_PREPENDED))) {
    struct RClass *data[2];
    data[0] = c;
    data[1] = m;
    mrb_objspace_each_objects(mrb, fix_prepend_module, data);
  }
}

/* The arguments of include, prepend and extend: one module at least, each
 * checked before any of them takes effect */
static mrb_int
get_module_args(mrb_state *mrb, mrb_value **argv, const char *verb)
{
  mrb_int argc;

  mrb_get_args(mrb, "*", argv, &argc);
  if (argc == 0) mrb_argnum_error(mrb, 0, 1, -1);
  for (mrb_int i = 0; i < argc; i++) {
    mrb_check_type(mrb, (*argv)[i], MRB_TT_MODULE);
#ifdef MRB_USE_REFINEMENTS
    if (MRB_CLASS_REFINEMENT_P(mrb_class_ptr((*argv)[i]))) {
      mrb_raisef(mrb, E_TYPE_ERROR, "Cannot %s refinement", verb);
    }
#else
    (void)verb;
#endif
  }
  return argc;
}

/*
 *  call-seq:
 *     mod.prepend(module, ...) -> self
 *
 *  Invokes Module.prepend_features on each parameter in reverse order.
 *
 *     module Mod
 *       def hello
 *         "Hello from Mod.\n"
 *       end
 *     end
 *
 *     class Klass
 *       def hello
 *         "Hello from Klass.\n"
 *       end
 *       prepend Mod
 *     end
 *     Klass.new.hello   #=> "Hello from Mod.\n"
 */
/* the base of append_features/prepend_features: a class, a singleton
 * class or a module */
static void
check_feature_base(mrb_state *mrb, mrb_value base)
{
  if (!mrb_class_p(base) && !mrb_sclass_p(base) && !mrb_module_p(base)) {
    mrb_raisef(mrb, E_TYPE_ERROR, "wrong argument type %C (expected Module)", mrb_obj_class(mrb, base));
  }
}

/* Module#prepend_features(base): the prepending itself, which a module
 * overrides to take part in its own prepending */
static mrb_value
mrb_mod_prepend_features(mrb_state *mrb, mrb_value mod)
{
  mrb_value base = mrb_get_arg1(mrb);
  check_feature_base(mrb, base);
  mrb_prepend_module(mrb, mrb_class_ptr(base), mrb_class_ptr(mod));
  return mod;
}

static mrb_value
mrb_mod_prepend(mrb_state *mrb, mrb_value mod)
{
  struct RClass *c = mrb_class_ptr(mod);
  mrb_value *argv;
  mrb_sym prepended = MRB_SYM(prepended);
  mrb_sym prepend_features = MRB_SYM(prepend_features);

  mrb_int argc = get_module_args(mrb, &argv, "prepend");
  while (argc--) {
    mrb_value m = argv[argc];
    if (mrb_func_basic_p(mrb, m, prepend_features, mrb_mod_prepend_features)) {
      mrb_prepend_module(mrb, c, mrb_class_ptr(m));
    }
    else {
      mrb_funcall_argv(mrb, m, prepend_features, 1, &mod);
    }
    if (!mrb_func_basic_p(mrb, m, prepended, mrb_do_nothing)) {
      mrb_funcall_argv(mrb, m, prepended, 1, &mod);
    }
  }
  return mod;
}

/*
 *  call-seq:
 *     mod.include(module, ...) -> self
 *
 *  Invokes Module.append_features on each parameter in reverse order.
 *
 *     module Mod
 *       def hello
 *         "Hello from Mod.\n"
 *       end
 *     end
 *
 *     class Klass
 *       include Mod
 *     end
 *     Klass.new.hello   #=> "Hello from Mod.\n"
 */
/* Module#append_features(base): the inclusion itself, which a module
 * overrides to take part in its own inclusion (ActiveSupport::Concern) */
static mrb_value
mrb_mod_append_features(mrb_state *mrb, mrb_value mod)
{
  mrb_value base = mrb_get_arg1(mrb);
  check_feature_base(mrb, base);
  mrb_include_module(mrb, mrb_class_ptr(base), mrb_class_ptr(mod));
  return mod;
}

static mrb_value
mrb_mod_include(mrb_state *mrb, mrb_value mod)
{
  struct RClass *c = mrb_class_ptr(mod);
  mrb_value *argv;
  mrb_sym included = MRB_SYM(included);
  mrb_sym append_features = MRB_SYM(append_features);

  mrb_int argc = get_module_args(mrb, &argv, "include");
  while (argc--) {
    mrb_value m = argv[argc];
    if (mrb_func_basic_p(mrb, m, append_features, mrb_mod_append_features)) {
      mrb_include_module(mrb, c, mrb_class_ptr(m));
    }
    else {
      mrb_funcall_argv(mrb, m, append_features, 1, &mod);
    }
    if (!mrb_func_basic_p(mrb, m, included, mrb_do_nothing)) {
      mrb_funcall_argv(mrb, m, included, 1, &mod);
    }
  }
  return mod;
}

/* 15.3.1.3.13 */
/*
 *  call-seq:
 *    obj.extend(module, ...)    -> obj
 *
 *  Adds to _obj_ the instance methods from each module given as a
 *  parameter.
 *
 *     module Mod
 *      def hello
 *         "Hello from Mod.\n"
 *      end
 *     end
 *
 *     class Klass
 *       def hello
 *         "Hello from Klass.\n"
 *       end
 *     end
 *
 *     k = Klass.new
 *     k.hello         #=> "Hello from Klass.\n"
 *     k.extend(Mod)   #=> #<Klass:0x401b3bc8>
 *     k.hello         #=> "Hello from Mod.\n"
 *
 */
/*
 * Adds the instance methods from one or more modules to the given object `obj`.
 * This is achieved by including the specified modules into `obj`'s singleton class.
 *
 * @param mrb The mruby state.
 * @param obj The object to extend.
 * @return The extended object `obj`.
 * @raise TypeError if any of the arguments passed for extension are not modules.
 * @sideeffect Modifies the singleton class of `obj`. If the singleton class doesn't exist,
 *             it is created. The given modules are included into this singleton class.
 *             If any of the included modules define an `extended` hook, it is called
 *             with `obj` as an argument.
 */
/* Module#extend_object(obj): the extension itself, which a module
 * overrides to take part in extending an object */
static mrb_value
mrb_mod_extend_object(mrb_state *mrb, mrb_value mod)
{
  mrb_value obj = mrb_get_arg1(mrb);
  mrb_value cc = mrb_singleton_class(mrb, obj);
  mrb_include_module(mrb, mrb_class_ptr(cc), mrb_class_ptr(mod));
  return obj;
}

mrb_value
mrb_obj_extend(mrb_state *mrb, mrb_value obj)
{
  mrb_value *argv;
  mrb_sym extended = MRB_SYM(extended);
  mrb_sym extend_object = MRB_SYM(extend_object);

  mrb_int argc = get_module_args(mrb, &argv, "extend object with");

  mrb_value cc = mrb_singleton_class(mrb, obj);
  while (argc--) {
    mrb_value mod = argv[argc];
    if (mrb_func_basic_p(mrb, mod, extend_object, mrb_mod_extend_object)) {
      mrb_include_module(mrb, mrb_class_ptr(cc), mrb_class_ptr(mod));
    }
    else {
      mrb_funcall_argv(mrb, mod, extend_object, 1, &obj);
    }
    if (!mrb_func_basic_p(mrb, mod, extended, mrb_do_nothing)) {
      mrb_funcall_argv(mrb, mod, extended, 1, &obj);
    }
  }
  return obj;
}

/* 15.2.2.4.28 */
/*
 *  call-seq:
 *     mod.include?(module)    -> true or false
 *
 *  Returns `true` if *module* is included in
 *  *mod* or one of *mod*'s ancestors.
 *
 *     module A
 *     end
 *     class B
 *       include A
 *     end
 *     class C < B
 *     end
 *     B.include?(A)   #=> true
 *     C.include?(A)   #=> true
 *     A.include?(A)   #=> false
 */
static mrb_value
mrb_mod_include_p(mrb_state *mrb, mrb_value mod)
{
  mrb_value mod2;
  struct RClass *c = mrb_class_ptr(mod);

  mrb_get_args(mrb, "C", &mod2);
  mrb_check_type(mrb, mod2, MRB_TT_MODULE);

  while (c) {
    if (c->tt == MRB_TT_ICLASS) {
      if (c->c == mrb_class_ptr(mod2)) return mrb_true_value();
    }
    c = c->super;
  }
  return mrb_false_value();
}

/*
 *  call-seq:
 *     mod.ancestors -> array
 *
 *  Returns a list of modules included/prepended in mod (including mod itself).
 *
 *     module Mod
 *       include Math
 *       include Comparable
 *       prepend Enumerable
 *     end
 *
 *     Mod.ancestors        #=> [Enumerable, Mod, Comparable, Math]
 *     Math.ancestors       #=> [Math]
 *     Numeric.ancestors    #=> [Numeric, Comparable]
 */
static mrb_value
mrb_mod_ancestors(mrb_state *mrb, mrb_value self)
{
  struct RClass *c = mrb_class_ptr(self);
  mrb_value result = mrb_ary_new(mrb);

  while (c) {
    if (c->tt == MRB_TT_ICLASS) {
      mrb_ary_push(mrb, result, mrb_obj_value(c->c));
    }
    else if (!(c->flags & MRB_FL_CLASS_IS_PREPENDED)) {
      mrb_ary_push(mrb, result, mrb_obj_value(c));
    }
    c = c->super;
  }

  return result;
}

static mrb_value
mrb_mod_initialize(mrb_state *mrb, mrb_value mod)
{
  mrb_value b;
  struct RClass *m = mrb_class_ptr(mod);
  boot_initmod(mrb, m); /* bootstrap a newly initialized module */
  mrb_get_args(mrb, "|&", &b);
  if (!mrb_nil_p(b)) {
    mrb_yield_with_class(mrb, b, 1, &mod, mod, m);
  }
  return mod;
}

/* A visibility written in a class body has to outlive the body: a `def` there
   keeps no visibility of its own, and an eval string run inside such a method
   reads the body's.  The body keeps it on its frame until something needs it
   later, so the frame is given an env to keep it in.  Only a visibility that
   is not the default is worth an env: a body that writes `public` where
   `public` already stands would pay for saying nothing. */
static void
vis_scope_persist(mrb_state *mrb, mrb_callinfo **cp, struct REnv **ep, uint32_t vis)
{
  if (*ep || vis == (MRB_METHOD_PUBLIC_FL >> 25)) return;
  struct REnv *e = mrb_vm_ci_env_reify(mrb, mrb->c, *cp);
  if (e == NULL) return;
  /* The frame keeps the env, and so does the proc running in it: the walk a
     `def` inside this body makes later reads procs rather than frames, and
     the frame will be gone by then. */
  struct RProc *proc = (struct RProc*)(*cp)->proc;
  if (proc && !MRB_PROC_ENV_P(proc)) {
    proc->e.env = e;
    proc->flags |= MRB_PROC_ENVSET;
    mrb_field_write_barrier(mrb, (struct RBasic*)proc, (struct RBasic*)e);
  }
  *ep = e;
  *cp = NULL;
}

/* Answers what public, private and protected answer in CRuby: nil for no
   name, the name for one, and an Array of them for more. */
static mrb_value
visibility_result(mrb_state *mrb, const mrb_value *argv, mrb_int argc)
{
  if (argc == 0) return mrb_nil_value();
  if (argc == 1) return argv[0];
  return mrb_ary_new_from_values(mrb, argc, argv);
}

/* The method `m`, found under the name `mid` in `owner`, as an entry for
   another class or another name. A method written in Ruby is wrapped in an
   alias proc, which runs it under the name and the class it was found with,
   so that a `super` in it goes on from there, not from the class that holds
   the entry. */
static mrb_method_t
method_alias(mrb_state *mrb, mrb_method_t m, mrb_sym mid, struct RClass *owner)
{
  if (MRB_METHOD_CFUNC_P(m)) return m;

  const struct RProc *p = MRB_METHOD_PROC(m);
  if (MRB_PROC_CFUNC_P(p) || MRB_PROC_ALIAS_P(p)) return m;

  struct RProc *pnew = MRB_OBJ_ALLOC(mrb, MRB_TT_PROC, mrb->proc_class);
  int vis = MRB_METHOD_VISIBILITY(m);

  pnew->body.mid = mid;
  pnew->upper = p;
  pnew->e.target_class = owner;
  pnew->flags |= MRB_PROC_ALIAS;
  MRB_METHOD_FROM_PROC(m, pnew);
  MRB_METHOD_SET_VISIBILITY(m, vis);
  return m;
}

/* Gives each named method of `c` the visibility `vis`. */
static void
mod_set_visibility(mrb_state *mrb, struct RClass *c, mrb_int argc, const mrb_value *argv, int vis)
{
  /* A visibility change writes a copy of the method into a class's own
     table, so the table it writes to has to be prepared the way defining
     one prepares it: `class << self; class << self; protected :p; end;
     end` reached mt_put() with none at all (#7293), and a frozen class
     took the change in silence.

     On a prepended class that table is the origin's, not `c`'s: `c` only
     has the prepended module in front of it, and a copy written to `c`
     would outrank the module instead of falling behind it. The search
     starts there as well: the method the module has under that name is not
     the one to change. The frozen check still runs on `c`, the class the
     caller named and the one `mrb_check_frozen()` can see the flag on. */
  struct RClass *t = c;
  MRB_CLASS_ORIGIN(t);
  mrb_mt_tbl *h = mt_writable(mrb, c, t);
  if (argc == 1 && mrb_array_p(argv[0])) {
    /* the names `attr_accessor` and its kin answer with */
    argc = RARRAY_LEN(argv[0]);
    argv = RARRAY_PTR(argv[0]);
  }
  int ai = mrb_gc_arena_save(mrb);
  for (int i=0; i<argc; i++) {
    /* a Symbol or a String, as in CRuby */
    mrb_sym mid = mrb_obj_to_sym(mrb, argv[i]);
    struct RClass *owner = t;
    mrb_method_t m = mrb_method_search_vm(mrb, &owner, mid);
    if (MRB_METHOD_UNDEF_P(m)) {
      mrb_name_error(mrb, mid, "undefined method '%n' for class %C", mid, c);
    }
    if (owner != t) {
      /* an inherited method that has the visibility already stays where it
         is, and a copy of one goes on from there in a `super` */
      if (MRB_METHOD_VISIBILITY(m) == (uint32_t)vis) continue;
      m = method_alias(mrb, m, mid, owner);
    }
    MRB_METHOD_SET_VISIBILITY(m, vis);
    union mrb_mt_ptr ptr;
    if (MRB_METHOD_PROC_P(m)) {
      struct RProc *p = (struct RProc*)MRB_METHOD_PROC(m);

      /* A method table entry is a GC field: mrb_gc_mark_mt() marks every
         non-MRB_MT_FUNC entry as a child of the class. mrb_define_method_raw()
         barriers the same kind of store; this one did not. */
      ptr.proc = p;
      if (p) {
        mrb_field_write_barrier(mrb, (struct RBasic*)t, (struct RBasic*)p);
      }
    }
    else {
      ptr.func = MRB_METHOD_FUNC(m);
    }
    mt_put(mrb, h, mid, m.flags, ptr);
    mrb_gc_arena_restore(mrb, ai);
    mc_clear_by_id(mrb, mid);
    mrb_builtin_op_update(mrb, mid);
  }
}

static mrb_value
mrb_mod_visibility(mrb_state *mrb, mrb_value mod, int vis)
{
  mrb_assert((vis&MT_VMASK)==vis);
  mrb_int argc;
  mrb_value *argv;
  struct RClass *c = mrb_class_ptr(mod);

  mrb_get_args(mrb, "*!", &argv, &argc);
  mrb_value result = visibility_result(mrb, argv, argc);
  if (argc == 0) {
    mrb_callinfo *ci;
    struct REnv *e;
    find_visibility_scope(mrb, NULL, 1, &ci, &e);
    vis_scope_persist(mrb, &ci, &e, (uint32_t)(vis >> 25));
    if (e) {
      MRB_ENV_SET_VISIBILITY(e, vis >> 25);
      MRB_ENV_CLEAR_MODFUNC(e);  /* an explicit visibility ends module_function scope */
    }
    else {
      MRB_CI_SET_VISIBILITY(ci, vis >> 25);
      MRB_CI_CLEAR_MODFUNC(ci);
    }
  }
  else {
    mod_set_visibility(mrb, c, argc, argv, vis);
  }
  return result;
}

static mrb_value
mrb_mod_public(mrb_state *mrb, mrb_value mod)
{
  return mrb_mod_visibility(mrb, mod, MRB_METHOD_PUBLIC_FL);
}

static mrb_value
mrb_mod_private(mrb_state *mrb, mrb_value mod)
{
  return mrb_mod_visibility(mrb, mod, MRB_METHOD_PRIVATE_FL);
}

static mrb_value
mrb_mod_protected(mrb_state *mrb, mrb_value mod)
{
  return mrb_mod_visibility(mrb, mod, MT_PROTECTED);
}

static mrb_value
mod_class_method_visibility(mrb_state *mrb, mrb_value mod, int vis)
{
  mrb_int argc;
  mrb_value *argv;

  mrb_get_args(mrb, "*!", &argv, &argc);
  if (argc > 0) {
    struct RClass *sc = mrb_class_ptr(mrb_singleton_class(mrb, mod));
    mod_set_visibility(mrb, sc, argc, argv, vis);
  }
  return mod;
}

/*
 * call-seq:
 *   mod.public_class_method(symbol, ...)  -> mod
 *   mod.public_class_method(array)        -> mod
 *
 * Makes the named class methods public.
 */
static mrb_value
mrb_mod_public_class_method(mrb_state *mrb, mrb_value mod)
{
  return mod_class_method_visibility(mrb, mod, MRB_METHOD_PUBLIC_FL);
}

/*
 * call-seq:
 *   mod.private_class_method(symbol, ...)  -> mod
 *   mod.private_class_method(array)        -> mod
 *
 * Makes the named class methods private, as `private_class_method :new`
 * does for a class that hands out its instances some other way.
 */
static mrb_value
mrb_mod_private_class_method(mrb_state *mrb, mrb_value mod)
{
  return mod_class_method_visibility(mrb, mod, MRB_METHOD_PRIVATE_FL);
}

/* marks each named constant of mod, which has to be mod's own */
static mrb_value
mod_const_mark(mrb_state *mrb, mrb_value mod, int flag, mrb_bool on)
{
  mrb_int argc;
  mrb_value *argv;
  struct RClass *c = mrb_class_ptr(mod);

  mrb_check_frozen(mrb, c);
  mrb_get_args(mrb, "*", &argv, &argc);
  for (mrb_int i = 0; i < argc; i++) {
    mrb_sym id = mrb_obj_to_sym(mrb, argv[i]);
    mrb_int len;
    const char *name = mrb_sym_name_len(mrb, id, &len);
    /* constants share the table with instance variables */
    if (!mrb_const_name_p(mrb, name, len) || !mrb_const_lookup_at(mrb, c, id, NULL, FALSE)) {
      mrb_name_error(mrb, id, "constant %C::%n not defined", c, id);
    }
    mrb_const_flags_set(mrb, c, id, flag, on);
  }
  return mod;
}

/*
 * call-seq:
 *   mod.private_constant(name, ...)  -> mod
 *
 * Makes the named constants of mod private: a constant path,
 * `mod::NAME`, no longer reaches them, nor does `mod.constants` list
 * them, while code inside mod reads them as before.
 *
 *   class Foo
 *     X = 1
 *     private_constant :X
 *     def self.x = X
 *   end
 *   Foo.x   #=> 1
 *   Foo::X  #=> NameError: private constant Foo::X referenced
 */
static mrb_value
mrb_mod_private_constant(mrb_state *mrb, mrb_value mod)
{
  return mod_const_mark(mrb, mod, MRB_CONST_PRIVATE, TRUE);
}

/*
 * call-seq:
 *   mod.public_constant(name, ...)  -> mod
 *
 * Makes the named constants of mod public again.
 */
static mrb_value
mrb_mod_public_constant(mrb_state *mrb, mrb_value mod)
{
  return mod_const_mark(mrb, mod, MRB_CONST_PRIVATE, FALSE);
}

/*
 * call-seq:
 *   mod.deprecate_constant(name, ...)  -> mod
 *
 * Marks the named constants of mod deprecated: reading one warns, when
 * `Warning[:deprecated]` is true (mruby-warning).
 */
static mrb_value
mrb_mod_deprecate_constant(mrb_state *mrb, mrb_value mod)
{
  return mod_const_mark(mrb, mod, MRB_CONST_DEPRECATED, TRUE);
}

static mrb_value
top_public(mrb_state *mrb, mrb_value self)
{
  return mrb_mod_visibility(mrb, mrb_obj_value(mrb->object_class), MRB_METHOD_PUBLIC_FL);
}

static mrb_value
top_private(mrb_state *mrb, mrb_value self)
{
  return mrb_mod_visibility(mrb, mrb_obj_value(mrb->object_class), MRB_METHOD_PRIVATE_FL);
}

static mrb_value
top_protected(mrb_state *mrb, mrb_value self)
{
  return mrb_mod_visibility(mrb, mrb_obj_value(mrb->object_class), MT_PROTECTED);
}

/*
 * Retrieves a pointer to the singleton class (also known as metaclass or eigenclass)
 * of a given object `v`. If the singleton class does not yet exist, it is created.
 *
 * Singleton classes are anonymous classes associated with a specific object,
 * allowing that object to have its own unique methods.
 *
 * @param mrb The mruby state.
 * @param v The `mrb_value` for which to get the singleton class.
 * @return A pointer to the `RClass` structure of the singleton class.
 *         Returns `NULL` for immediate values (e.g., Symbols, Integers,
 *         Floats if not word-boxed, C pointers) as they cannot have singleton classes.
 *         For `nil`, `true`, and `false`, it returns their respective predefined
 *         classes (`mrb->nil_class`, `mrb->true_class`, `mrb->false_class`),
 *         which effectively act as their singleton classes.
 * @sideeffect If the singleton class doesn't exist for `v` (and `v` can have one,
 *             i.e., it's not an immediate value or one of the special singletons),
 *             this function will:
 *             1. Allocate a new `RClass` of type `MRB_TT_SCLASS`.
 *             2. Set its superclass appropriately (e.g., the object's original class,
 *                or the class of the superclass for class singletons).
 *             3. Link this new singleton class to the object `v`.
 *             4. Set an internal `__attached__` instance variable on the singleton
 *                class to point back to `v`.
 *             5. The `MRB_FL_CLASS_IS_INHERITED` flag is set on the new singleton class.
 */
MRB_API struct RClass*
mrb_singleton_class_ptr(mrb_state *mrb, mrb_value v)
{
  struct RBasic *obj;

  switch (mrb_type(v)) {
  case MRB_TT_FALSE:
    if (mrb_nil_p(v))
      return mrb->nil_class;
    return mrb->false_class;
  case MRB_TT_TRUE:
    return mrb->true_class;
  case MRB_TT_CPTR:
  case MRB_TT_SYMBOL:
  case MRB_TT_INTEGER:
#ifndef MRB_NO_FLOAT
  case MRB_TT_FLOAT:
#endif
    return NULL;
  default:
    break;
  }
  obj = mrb_basic_ptr(v);
  if (obj->c == NULL) return NULL;
  prepare_singleton_class(mrb, obj);
  return obj->c;
}

/*
 * Retrieves the singleton class (also known as metaclass or eigenclass) of a given object
 * as an mrb_value. If the singleton class does not exist, it is created.
 *
 * This function is a wrapper around `mrb_singleton_class_ptr` that returns the
 * singleton class as an `mrb_value`.
 *
 * @param mrb The mruby state.
 * @param v The `mrb_value` for which to get the singleton class.
 * @return An `mrb_value` representing the singleton class.
 * @raise TypeError if `v` is an object that cannot have a singleton class
 *        (e.g., immediate values like Symbols or Integers under certain configurations,
 *        or C pointers). This exception is raised by the underlying
 *        `mrb_singleton_class_ptr` if it returns NULL.
 * @sideeffect If the singleton class doesn't exist for `v` (and `v` can have one),
 *             it will be created via `mrb_singleton_class_ptr`, which involves
 *             memory allocation and modification of the object's class pointer.
 */
MRB_API mrb_value
mrb_singleton_class(mrb_state *mrb, mrb_value v)
{
  struct RClass *c = mrb_singleton_class_ptr(mrb, v);

  if (c == NULL) {
    mrb_raise(mrb, E_TYPE_ERROR, "can't define singleton");
  }
  return mrb_obj_value(c);
}

/*
 * Defines a singleton method for a specific object `o`.
 * A singleton method is a method that belongs only to a single object,
 * not to all instances of its class. It's defined in the object's singleton class.
 *
 * @param mrb The mruby state.
 * @param o A pointer to the RObject for which the singleton method is being defined.
 * @param name The C string name of the method.
 * @param func The C function (mrb_func_t) that implements the method.
 * @param aspec The argument specification for the method (e.g., MRB_ARGS_REQ(1)).
 * @sideeffect
 *   1. Ensures that the singleton class for object `o` exists, creating it if necessary.
 *      This might involve memory allocation.
 *   2. Defines the method specified by `name`, `func`, and `aspec` into this
 *      singleton class.
 *   3. The method name `name` is interned into a symbol.
 *   4. The method cache for the newly defined method is cleared.
 * @raise TypeError if `o` is an object that cannot have a singleton class (e.g., immediate values).
 */
MRB_API void
mrb_define_singleton_method(mrb_state *mrb, struct RObject *o, const char *name, mrb_func_t func, mrb_aspec aspec)
{
  prepare_singleton_class(mrb, (struct RBasic*)o);
  mrb_define_method_id(mrb, o->c, mrb_intern_cstr(mrb, name), func, aspec);
}

/*
 * Defines a singleton method for a specific object `o` using a symbol for the method name.
 * A singleton method is a method that belongs only to a single object,
 * not to all instances of its class. It's defined in the object's singleton class.
 *
 * @param mrb The mruby state.
 * @param o A pointer to the RObject for which the singleton method is being defined.
 * @param name The symbol ID (`mrb_sym`) of the method name.
 * @param func The C function (mrb_func_t) that implements the method.
 * @param aspec The argument specification for the method (e.g., MRB_ARGS_REQ(1)).
 * @sideeffect
 *   1. Ensures that the singleton class for object `o` exists, creating it if necessary.
 *      This might involve memory allocation.
 *   2. Defines the method specified by `name`, `func`, and `aspec` into this
 *      singleton class.
 *   3. The method cache for the method `name` is cleared.
 * @raise TypeError if `o` is an object that cannot have a singleton class (e.g., immediate values).
 */
MRB_API void
mrb_define_singleton_method_id(mrb_state *mrb, struct RObject *o, mrb_sym name, mrb_func_t func, mrb_aspec aspec)
{
  prepare_singleton_class(mrb, (struct RBasic*)o);
  mrb_define_method_id(mrb, o->c, name, func, aspec);
}

/*
 * Defines a class method for a class/module `c`.
 * Class methods are effectively singleton methods defined on the class object itself.
 *
 * @param mrb The mruby state.
 * @param c The class/module (`RClass*`) for which to define the class method.
 * @param name The C string name of the class method.
 * @param func The C function (mrb_func_t) that implements the method.
 * @param aspec The argument specification for the method.
 * @sideeffect This function internally calls `mrb_define_singleton_method` on the
 *             class object `c`. This involves:
 *             1. Ensuring `c`'s singleton class exists (creating it if needed).
 *             2. Defining the method in `c`'s singleton class.
 *             3. Interning the `name` string.
 *             4. Clearing the relevant method cache.
 * @raise TypeError if `c` itself is an object that cannot have a singleton class (highly unlikely for RClass).
 */
MRB_API void
mrb_define_class_method(mrb_state *mrb, struct RClass *c, const char *name, mrb_func_t func, mrb_aspec aspec)
{
  mrb_define_singleton_method(mrb, (struct RObject*)c, name, func, aspec);
}

/*
 * Defines a class method for a class/module `c` using a symbol for the method name.
 * Class methods are effectively singleton methods defined on the class object itself.
 *
 * @param mrb The mruby state.
 * @param c The class/module (`RClass*`) for which to define the class method.
 * @param name The symbol ID (`mrb_sym`) of the class method name.
 * @param func The C function (mrb_func_t) that implements the method.
 * @param aspec The argument specification for the method.
 * @sideeffect This function internally calls `mrb_define_singleton_method_id` on the
 *             class object `c`. This involves:
 *             1. Ensuring `c`'s singleton class exists (creating it if needed).
 *             2. Defining the method in `c`'s singleton class.
 *             3. Clearing the relevant method cache.
 * @raise TypeError if `c` itself is an object that cannot have a singleton class (highly unlikely for RClass).
 */
MRB_API void
mrb_define_class_method_id(mrb_state *mrb, struct RClass *c, mrb_sym name, mrb_func_t func, mrb_aspec aspec)
{
  mrb_define_singleton_method_id(mrb, (struct RObject*)c, name, func, aspec);
}

/*
 * Defines a module function for a module `c` using a symbol for the name.
 * A module function is a shorthand for defining a method that is both a
 * public class method (callable on the module itself) and a private
 * instance method (callable within the context of classes that include the module).
 *
 * @param mrb The mruby state.
 * @param c The module (`RClass*` where `c->tt` should be `MRB_TT_MODULE`)
 *          for which to define the module function.
 * @param name The symbol ID (`mrb_sym`) of the module function name.
 * @param func The C function (mrb_func_t) that implements the function.
 * @param aspec The argument specification for the function.
 * @sideeffect
 *   1. Defines a public class method on `c` with the given `name`, `func`, and `aspec`.
 *      This involves creating/accessing `c`'s singleton class.
 *   2. Defines a private instance method on `c` with the same `name`, `func`, and `aspec`.
 *   3. Clears the method cache for `name` in both contexts.
 */
MRB_API void
mrb_define_module_function_id(mrb_state *mrb, struct RClass *c, mrb_sym name, mrb_func_t func, mrb_aspec aspec)
{
  mrb_define_class_method_id(mrb, c, name, func, aspec);
  mrb_define_private_method_id(mrb, c, name, func, aspec);
}

/*
 * Defines a module function for a module `c` using a C string for the name.
 * A module function is a shorthand for defining a method that is both a
 * public class method (callable on the module itself) and a private
 * instance method (callable within the context of classes that include the module).
 *
 * @param mrb The mruby state.
 * @param c The module (`RClass*` where `c->tt` should be `MRB_TT_MODULE`)
 *          for which to define the module function.
 * @param name The C string name of the module function. This name will be interned.
 * @param func The C function (mrb_func_t) that implements the function.
 * @param aspec The argument specification for the function.
 * @sideeffect
 *   1. Interns the `name` string to a symbol.
 *   2. Calls `mrb_define_module_function_id` with the interned symbol, which in turn:
 *      a. Defines a public class method on `c`.
 *      b. Defines a private instance method on `c`.
 *   3. Clears the method cache for the method name in both contexts.
 */
MRB_API void
mrb_define_module_function(mrb_state *mrb, struct RClass *c, const char *name, mrb_func_t func, mrb_aspec aspec)
{
  mrb_define_module_function_id(mrb, c, mrb_intern_cstr(mrb, name), func, aspec);
}

#ifndef MRB_NO_METHOD_CACHE
/* clear whole method cache table */
MRB_API void
mrb_method_cache_clear(mrb_state *mrb)
{
  static const struct mrb_cache_entry ce_zero ={0};

  for (int i=0; i<MRB_METHOD_CACHE_SIZE; i++) {
    mrb->cache[i] = ce_zero;
  }
}

/* clear method cache for a class */
void
mrb_mc_clear_by_class(mrb_state *mrb, struct RClass *c)
{
  struct mrb_cache_entry *mc = mrb->cache;

  for (int i=0; i<MRB_METHOD_CACHE_SIZE; mc++,i++) {
    if (mc->c == c || mc->c0 == c) {
      /* the whole entry: its method may be freed once the class is */
      static const struct mrb_cache_entry ce_zero = {0};
      *mc = ce_zero;
    }
  }
}

static void
mc_clear_by_id(mrb_state *mrb, mrb_sym id)
{
  struct mrb_cache_entry *mc = mrb->cache;

  for (int i=0; i<MRB_METHOD_CACHE_SIZE; mc++,i++) {
    if (mc->mid == id) {
      static const struct mrb_cache_entry ce_zero = {0};
      *mc = ce_zero;
    }
  }
}
#endif // MRB_NO_METHOD_CACHE

/*
 * Guards for the inline index opcodes.
 *
 * `OP_GETIDX`, `OP_GETIDX0` and `OP_SETIDX` implement `[]` and `[]=` for an
 * Array, Hash or String receiver in C, without a method lookup, and `OP_ADD`
 * does the same for `+` on a String receiver.  They may only
 * do so while those classes still carry the builtin the opcode reimplements,
 * so each (class, operator) pair keeps a slot in `mrb->idx_class` that holds
 * the class while that is true and NULL once it is not.  The opcodes compare
 * the receiver's class against the slot instead of against the core class, so
 * a disarmed slot sends the operator like any other method and the check costs
 * nothing while nothing is redefined.
 *
 * Validity is the resolved method itself, not merely "was `[]` assigned to":
 * a slot is armed while `mid` resolves, from the core class, to exactly the
 * `mrb_method_t` recorded at startup.  That covers `def`, `alias_method`,
 * `undef_method`, `remove_method`, visibility changes and `prepend` without
 * enumerating them, re-arms when an override is aliased back away, and stays
 * armed when an unrelated module is included.
 */

static struct RClass*
idx_op_class(mrb_state *mrb, int slot)
{
  switch (slot) {
  case MRB_IDX_OP_ARY_AREF:  case MRB_IDX_OP_ARY_ASET:  return mrb->array_class;
  case MRB_IDX_OP_HASH_AREF: case MRB_IDX_OP_HASH_ASET: return mrb->hash_class;
  default:                                              return mrb->string_class;
  }
}

static mrb_sym
idx_op_mid(int slot)
{
  if (slot == MRB_IDX_OP_STR_ADD) return MRB_OPSYM(add);
  if (slot == MRB_IDX_OP_STR_EQ) return MRB_OPSYM(eq);
  return slot < MRB_IDX_OP_ARY_ASET ? MRB_OPSYM(aref) : MRB_OPSYM(aset);
}

static void
idx_op_refresh(mrb_state *mrb, int slot)
{
  /* A slot that startup never armed (the builtin was already gone, or the
     state failed to initialize) stays off; there is nothing to compare to. */
  if (mrb->idx_builtin[slot].as.func == NULL) return;
#ifdef MRB_USE_REFINEMENTS
  /* A refinement of the operator is invisible to the resolution below, and
     may be active for any caller: the opcode may not answer for it. */
  if (mrb->idx_refined & (1u << slot)) {
    mrb->idx_class[slot] = NULL;
    return;
  }
#endif

  struct RClass *c = idx_op_class(mrb, slot);
  struct RClass *base = c;
  mrb_method_t m = mrb_vm_find_method(mrb, c, &c, idx_op_mid(slot));
  mrb->idx_class[slot] =
    (m.flags == mrb->idx_builtin[slot].flags &&
     m.as.func == mrb->idx_builtin[slot].as.func) ? base : NULL;
}

/* Records what the operator resolves to now as the implementation the opcode
   may answer for, and arms the slot.  Only a C function qualifies: anything
   else means the operator was replaced by something the opcode cannot stand
   in for. */
static void
idx_op_arm(mrb_state *mrb, int slot)
{
  struct RClass *c = idx_op_class(mrb, slot);
  struct RClass *base = c;
  mrb_method_t m = mrb_vm_find_method(mrb, c, &c, idx_op_mid(slot));

  if (MRB_METHOD_UNDEF_P(m) || !MRB_METHOD_FUNC_P(m)) return;
  mrb->idx_builtin[slot] = m;
#ifdef MRB_USE_REFINEMENTS
  /* a refinement of the operator stays invisible to the resolution above;
     see idx_op_refresh() */
  if (mrb->idx_refined & (1u << slot)) {
    mrb->idx_class[slot] = NULL;
    return;
  }
#endif
  mrb->idx_class[slot] = base;
}

/* Arms `slot` for an implementation installed over the builtin.
 *
 * CALLER'S PROMISE: for every argument form the opcode answers itself, the
 * method now holding the name produces what the builtin produced.  The opcode
 * will not consult it, so a form where the two disagree would be answered by
 * the builtin and the override silently skipped, which is the defect the slots
 * exist to prevent.  A method that only widens the operator to an argument
 * type the opcode does not answer -- `String#[]` taking a Regexp, which
 * `vm_op_getidx()` sends rather than answering -- can make the promise; one
 * that changes an answer for an Integer, String or Range index cannot.
 *
 * Only the method standing now is recorded, so a later redefinition disarms
 * the slot as it always did.
 */
void
mrb_idx_op_rearm(mrb_state *mrb, enum mrb_idx_op_slot slot)
{
  idx_op_arm(mrb, (int)slot);
}

/*
 * Guards for the arithmetic and comparison opcodes.
 *
 * `OP_ADD`, `OP_LT`, `OP_EQ` and their kin answer an operator from C for an
 * Integer, Float or Symbol receiver.  Those are immediate values whose type
 * tag names the class, so there is no class pointer for a slot to disarm as
 * `idx_class` does; each (class, operator) pair owns a bit of
 * `mrb->bop_redefined` instead, clear while the operator still resolves to the
 * builtin recorded in `mrb->bop_builtin` and set once it does not.  Validity
 * is judged exactly as for the index slots above.
 *
 * `nil`, `true` and `false` are immediate too, but their classes are ordinary
 * heap ones, so `eq_defined_mark()` above records a `==` of their own as it
 * does for any other class and mirrors the flag into
 * `MRB_BOP_NIL_TRUE_FALSE_EQ`, the one bit past the slots.  Nothing here
 * arms or rechecks it.
 */

static const mrb_sym bop_mids[MRB_BOP_COUNT] = {
  MRB_OPSYM(add), MRB_OPSYM(sub), MRB_OPSYM(mul), MRB_OPSYM(div),
  MRB_OPSYM(eq), MRB_OPSYM(lt), MRB_OPSYM(le), MRB_OPSYM(gt), MRB_OPSYM(ge),
};

/* NULL for a slot the build has no class for. */
static struct RClass*
bop_class(mrb_state *mrb, int slot)
{
  if (slot < MRB_BOP_COUNT) return mrb->integer_class;
  if (slot == MRB_BOP_SYMBOL_EQ_SLOT) return mrb->symbol_class;
#ifdef MRB_NO_FLOAT
  return NULL;
#else
  return mrb->float_class;
#endif
}

static mrb_sym
bop_mid(int slot)
{
  return slot == MRB_BOP_SYMBOL_EQ_SLOT ? MRB_OPSYM(eq) : bop_mids[slot % MRB_BOP_COUNT];
}

static void
bop_refresh(mrb_state *mrb, int slot)
{
  const mrb_method_t *builtin = &mrb->bop_builtin[slot];

  if (builtin->as.func == NULL) return;
#ifdef MRB_USE_REFINEMENTS
  if (mrb->bop_refined & (1u << slot)) {
    mrb->bop_redefined |= 1u << slot;
    return;
  }
#endif

  struct RClass *c = bop_class(mrb, slot);
  mrb_method_t m = mrb_vm_find_method(mrb, c, &c, bop_mid(slot));
  if (m.flags == builtin->flags && m.as.func == builtin->as.func) {
    mrb->bop_redefined &= ~(1u << slot);
  }
  else {
    mrb->bop_redefined |= 1u << slot;
  }
}

static void
bop_arm(mrb_state *mrb, int slot)
{
  struct RClass *c = bop_class(mrb, slot);

  /* A slot the build has no class for keeps its bit clear: nothing can
     redefine what does not exist, and a bit set here would never let the
     Integer and Float bits of an operator read clear as a pair. */
  if (c == NULL) return;
  mrb->bop_redefined |= 1u << slot;
  mrb_method_t m = mrb_vm_find_method(mrb, c, &c, bop_mid(slot));
  if (MRB_METHOD_UNDEF_P(m) || !MRB_METHOD_FUNC_P(m)) return;
  mrb->bop_builtin[slot] = m;
  mrb->bop_redefined &= ~(1u << slot);
}

/* Records the builtin operators of each core class and arms their slots.
   Called once, after core initialization has installed them. */
void
mrb_builtin_op_init(mrb_state *mrb)
{
  for (int slot = 0; slot < MRB_IDX_OP_SLOT_COUNT; slot++) {
    idx_op_arm(mrb, slot);
  }
  for (int slot = 0; slot < MRB_BOP_SLOT_COUNT; slot++) {
    bop_arm(mrb, slot);
  }
}

/* Rechecks the slots that `mid` can affect.  Call after any change to a method
   table that could change what a guarded operator resolves to; pass 0 for
   `mid` when the change is not tied to one name, as module inclusion is not. */
void
mrb_builtin_op_update(mrb_state *mrb, mrb_sym mid)
{
  if (mrb->bootstrapping) return;
  for (int slot = 0; slot < MRB_IDX_OP_SLOT_COUNT; slot++) {
    if (mid == 0 || mid == idx_op_mid(slot)) idx_op_refresh(mrb, slot);
  }
  for (int slot = 0; slot < MRB_BOP_SLOT_COUNT; slot++) {
    if (mid == 0 || mid == bop_mid(slot)) bop_refresh(mrb, slot);
  }
}

#ifdef MRB_USE_REFINEMENTS
/* Whether `target` is `c` or stands in `c`'s ancestry. */
static mrb_bool
class_inherits_p(struct RClass *c, struct RClass *target)
{
  while (c) {
    if (c == target) return TRUE;
    if (c->tt == MRB_TT_ICLASS && c->c == target) return TRUE;
    c = c->super;
  }
  return FALSE;
}

/* The bit of `mrb->refined_mids` a name maps to.  The id is folded first:
   an inline symbol keeps its characters from bit 2 up and its low bits
   clear, so read raw every short name would share one bit. */
static inline uint32_t
refined_mid_bit(mrb_sym mid)
{
  uint32_t h = (uint32_t)mid;
  h ^= h >> 16;
  h *= 0x45d9f3bu;
  h ^= h >> 13;
  return h & 255;
}

/* The slot mask a refined class keeps under `name`; none yet reads 0. */
static uint32_t
refined_slot_bits(mrb_state *mrb, mrb_value target, mrb_sym name)
{
  mrb_value v = mrb_iv_get(mrb, target, name);
  return mrb_nil_p(v) ? 0 : (uint32_t)mrb_integer(v);
}

/* Marks as refined every guarded slot in `idx_bits`/`bop_bits` whose class
   is `target` or inherits it; answers whether any mask changed. */
static mrb_bool
refined_slots_arm(mrb_state *mrb, struct RClass *target, uint32_t idx_bits, uint32_t bop_bits)
{
  uint32_t idx0 = mrb->idx_refined, bop0 = mrb->bop_refined;

  for (int slot = 0; slot < MRB_IDX_OP_SLOT_COUNT; slot++) {
    if ((idx_bits & (1u << slot)) && class_inherits_p(idx_op_class(mrb, slot), target)) {
      mrb->idx_refined |= 1u << slot;
    }
  }
  for (int slot = 0; slot < MRB_BOP_SLOT_COUNT; slot++) {
    struct RClass *c = bop_class(mrb, slot);
    if (c && (bop_bits & (1u << slot)) && class_inherits_p(c, target)) {
      mrb->bop_refined |= 1u << slot;
    }
  }
  return idx0 != mrb->idx_refined || bop0 != mrb->bop_refined;
}

/* Records that `mid` was defined (or undefined) into `refinement`.  A guarded
   operator slot whose class the refinement's target sits over is disarmed
   for good, since the slot cannot know which callers see the refinement;
   CRuby disables its `opt_plus` and kin the same way. */
void
mrb_refinement_method_added(mrb_state *mrb, struct RClass *refinement, mrb_sym mid)
{
  struct RClass *target = refinement->super;

  uint32_t bit = refined_mid_bit(mid);
  mrb->refined_mids[bit >> 6] |= (uint64_t)1 << (bit & 63);
  if (target == NULL) return;
  /* The slots the name can stand for are kept on the target as well, since
     a module refined now may be included into a guarded class later; see
     mrb_refinement_ancestry_changed(). */
  mrb_value tv = mrb_obj_value(target);
  uint32_t idx_bits = refined_slot_bits(mrb, tv, MRB_SYM(__idx_refined__));
  uint32_t bop_bits = refined_slot_bits(mrb, tv, MRB_SYM(__bop_refined__));
  for (int slot = 0; slot < MRB_IDX_OP_SLOT_COUNT; slot++) {
    if (mid == idx_op_mid(slot)) idx_bits |= 1u << slot;
  }
  for (int slot = 0; slot < MRB_BOP_SLOT_COUNT; slot++) {
    if (mid == bop_mid(slot)) bop_bits |= 1u << slot;
  }
  mrb_iv_set(mrb, tv, MRB_SYM(__idx_refined__), mrb_int_value(mrb, idx_bits));
  mrb_iv_set(mrb, tv, MRB_SYM(__bop_refined__), mrb_int_value(mrb, bop_bits));
  refined_slots_arm(mrb, target, idx_bits, bop_bits);
  if (mid == MRB_OPSYM(eq)) eq_defined_mark(mrb, target);
}

/* Called once `m` has been included into or prepended to `c`: a guarded
   class that now inherits a refined module takes on the slots that
   module's refinements redefine, which were recorded on the module. */
void
mrb_refinement_ancestry_changed(mrb_state *mrb, struct RClass *c, struct RClass *m)
{
  mrb_bool changed = FALSE;

  for (; m; m = m->super) {
    struct RClass *k = (m->tt == MRB_TT_ICLASS) ? m->c : m;
    if (!(k->flags & MRB_FL_CLASS_IS_REFINED)) continue;
    mrb_value kv = mrb_obj_value(k);
    uint32_t idx_bits = refined_slot_bits(mrb, kv, MRB_SYM(__idx_refined__));
    uint32_t bop_bits = refined_slot_bits(mrb, kv, MRB_SYM(__bop_refined__));
    if (idx_bits || bop_bits) changed |= refined_slots_arm(mrb, c, idx_bits, bop_bits);
  }
  if (changed) mrb_builtin_op_update(mrb, 0);
}

mrb_bool
mrb_refined_mid_p(mrb_state *mrb, mrb_sym mid)
{
  uint32_t bit = refined_mid_bit(mid);
  return (mrb->refined_mids[bit >> 6] & ((uint64_t)1 << (bit & 63))) != 0;
}
#endif

mrb_method_t
mrb_vm_find_method(mrb_state *mrb, struct RClass *c, struct RClass **cp, mrb_sym mid)
{
  mrb_method_t m;
#ifndef MRB_NO_METHOD_CACHE
  /* A cleared entry has a NULL class, so a search from none (`super` in a
     BasicObject method) would find one, and the method it held. */
  if (c == NULL) {
    MRB_METHOD_FROM_PROC(m, NULL);
    return m;
  }
  struct RClass *oc = c;
  int h = mrb_int_hash_func(mrb, ((intptr_t)oc >> 4) ^ mid) & (MRB_METHOD_CACHE_SIZE/2-1);
  struct mrb_cache_entry *mc = &mrb->cache[h * 2];

  /* check way 0 */
  if (mc->c == c && mc->mid == mid) {
    *cp = mc->c0;
    m.flags = mc->flags;
    m.as.proc = mc->as.proc;
    return m;
  }
  /* check way 1 */
  mc++;
  if (mc->c == c && mc->mid == mid) {
    *cp = mc->c0;
    m.flags = mc->flags;
    m.as.proc = mc->as.proc;
    return m;
  }
#endif

  while (c) {
    mrb_mt_tbl *h = c->mt;

    if (h) {
      union mrb_mt_ptr ptr;
      uint32_t flags;
      if (mt_get(mrb, h, mid, &ptr, &flags)) {
        if (ptr.proc == 0) break;
        *cp = c;
        m = create_method_value(mrb, flags, ptr);
#ifndef MRB_NO_METHOD_CACHE
        mc--;  /* back to way 0 */
        if (mc->c != NULL)
          mc[1] = mc[0];  /* demote way 0, evicting the older way 1 */
        mc->c = oc;
        mc->c0 = c;
        mc->mid = mid;
        mc->flags = m.flags;
        mc->as.proc = m.as.proc;
#endif
        return m;
      }
    }
    c = c->super;
  }
  MRB_METHOD_FROM_PROC(m, NULL);
  return m;                  /* no method */
}

#ifdef MRB_USE_REFINEMENTS
/* The refinements in `scope` (an Array, most recently activated first) that
   target `key`, asked in order for `mid`.  The refinement the caller is
   already running in, `exclude`, is passed over: a `super` written in a
   refined method reaches the method under it and not itself. */
static mrb_bool
refined_mt_get(mrb_state *mrb, struct RArray *scope, struct RClass *key, mrb_sym mid,
               struct RClass *exclude, struct RClass **rp, union mrb_mt_ptr *ptr, uint32_t *flags)
{
  const mrb_value *e = ARY_PTR(scope);
  mrb_int len = ARY_LEN(scope);

  for (mrb_int i = 0; i < len; i++) {
    struct RClass *r = mrb_class_ptr(e[i]);
    if (r == exclude || r->super != key || r->mt == NULL) continue;
    if (mt_get(mrb, r->mt, mid, ptr, flags)) {
      *rp = r;
      return TRUE;
    }
  }
  return FALSE;
}

/* mrb_vm_find_method() as seen from a scope with refinements active.  Each
   class on the chain is asked for its refinements in `scope` before its own
   table, and the origin of a prepended class is passed over since the class
   itself was asked already.  The method cache is neither read nor written:
   what it holds is what the chain answers with no scope, and that stays
   right for every send made outside one. */
mrb_method_t
mrb_vm_find_refined_method(mrb_state *mrb, struct RArray *scope, struct RClass *c, struct RClass **cp, mrb_sym mid, struct RClass *exclude)
{
  mrb_method_t m;
  union mrb_mt_ptr ptr;
  uint32_t flags;

  while (c) {
    struct RClass *key = c;
    if (c->tt == MRB_TT_ICLASS) {
      key = (c->flags & MRB_FL_CLASS_IS_ORIGIN) ? NULL : c->c;
    }
    if (key && (key->flags & MRB_FL_CLASS_IS_REFINED)) {
      struct RClass *r;
      if (refined_mt_get(mrb, scope, key, mid, exclude, &r, &ptr, &flags)) {
        if (ptr.proc == 0) break;    /* undefined within the scope */
        *cp = r;
        return create_method_value(mrb, flags, ptr);
      }
    }
    mrb_mt_tbl *h = c->mt;
    if (h && mt_get(mrb, h, mid, &ptr, &flags)) {
      if (ptr.proc == 0) break;
      *cp = c;
      return create_method_value(mrb, flags, ptr);
    }
    c = c->super;
  }
  MRB_METHOD_FROM_PROC(m, NULL);
  return m;
}

/* The lookup a send from a frame carrying `scope` makes: the refined walk
   when the scope may hold the name, the cached one otherwise. */
mrb_method_t
mrb_vm_find_method_in_scope(mrb_state *mrb, struct RArray *scope, struct RClass *c, struct RClass **cp, mrb_sym mid)
{
  if (scope && mrb_refined_mid_p(mrb, mid)) {
    return mrb_vm_find_refined_method(mrb, scope, c, cp, mid, NULL);
  }
  return mrb_vm_find_method(mrb, c, cp, mid);
}
#endif

/*
 * Searches for a method in the method table of a class and its ancestors
 * within the context of the current virtual machine.
 * This function is primarily used internally by the VM and dispatch mechanism.
 *
 * @param mrb The mruby state.
 * @param cp  A pointer to a pointer to the class (`RClass*`) from which to start
 *            the method search. On successful find, the `RClass*` pointed to by `cp`
 *            is updated to the class where the method was actually found.
 * @param mid The symbol ID of the method name to search for.
 * @return An `mrb_method_t` structure representing the found method.
 *         If the method is not found or is undefined, the returned `mrb_method_t`
 *         will have its `proc` field set to NULL (use `MRB_METHOD_UNDEF_P` to check).
 * @sideeffect If the method is found and method caching is enabled (i.e.,
 *             `MRB_NO_METHOD_CACHE` is not defined), this function will update
 *             the VM's method cache with the found method for the original class
 *             in `*cp` and the method ID `mid`.
 */
MRB_API mrb_method_t
mrb_method_search_vm(mrb_state *mrb, struct RClass **cp, mrb_sym mid)
{
  return mrb_vm_find_method(mrb, *cp, cp, mid);
}

/*
 * Searches for a method in a class `c` and its ancestors.
 * This is a higher-level wrapper around `mrb_method_search_vm`.
 *
 * @param mrb The mruby state.
 * @param c The class (`RClass*`) in which to start the search.
 * @param mid The symbol ID (`mrb_sym`) of the method name.
 * @return An `mrb_method_t` structure for the found method.
 * @raise NameError if the method specified by `mid` is not found or is undefined
 *        in class `c` or its ancestors.
 * @sideeffect May update the method cache if the method is found (via the
 *             internal call to `mrb_method_search_vm`).
 */
MRB_API mrb_method_t
mrb_method_search(mrb_state *mrb, struct RClass *c, mrb_sym mid)
{
  mrb_method_t m;

  m = mrb_method_search_vm(mrb, &c, mid);
  if (MRB_METHOD_UNDEF_P(m)) {
    mrb_name_error(mrb, mid, "undefined method '%n' for class %C", mid, c);
  }
  return m;
}

#define ONSTACK_ALLOC_MAX 32

static mrb_sym
prepare_name_common(mrb_state *mrb, mrb_sym sym, const char *prefix, const char *suffix)
{
  char onstack[ONSTACK_ALLOC_MAX];
  mrb_int sym_len;
  const char *sym_str = mrb_sym_name_len(mrb, sym, &sym_len);
  size_t prefix_len = prefix ? strlen(prefix) : 0;
  size_t suffix_len = suffix ? strlen(suffix) : 0;
  size_t name_len = sym_len + prefix_len + suffix_len;
  char *buf = name_len > sizeof(onstack) ? (char*)mrb_alloca(mrb, name_len) : onstack;
  char *p = buf;

  if (prefix_len > 0) {
    memcpy(p, prefix, prefix_len);
    p += prefix_len;
  }

  memcpy(p, sym_str, sym_len);
  p += sym_len;

  if (suffix_len > 0) {
    memcpy(p, suffix, suffix_len);
  }

  return mrb_intern(mrb, buf, name_len);
}

static mrb_value
prepare_ivar_name(mrb_state *mrb, mrb_sym sym)
{
  sym = prepare_name_common(mrb, sym, "@", NULL);
  mrb_iv_name_sym_check(mrb, sym);
  return mrb_symbol_value(sym);
}

static mrb_sym
prepare_writer_name(mrb_state *mrb, mrb_sym sym)
{
  return prepare_name_common(mrb, sym, NULL, "=");
}

/* Defines the accessors named and answers their names, reader before
   writer for each name, so that `private attr_accessor :a` can pass them on
   the way CRuby's answer can. */
static mrb_value
mod_attr_define(mrb_state *mrb, mrb_value mod, mrb_bool reader, mrb_bool writer)
{
  struct RClass *c = mrb_class_ptr(mod);
  const mrb_value *argv;
  mrb_int argc;

  mrb_get_args(mrb, "*", &argv, &argc);

  /* An accessor made in a module_function scope is private and gets no
     module method copy, as CRuby's `rb_attr()` makes it. */
  mrb_bool modfunc;
  int vis = caller_scope_visibility(mrb, c, &modfunc);

  mrb_value names = mrb_ary_new_capa(mrb, argc * (reader + writer));
  int ai = mrb_gc_arena_save(mrb);
  for (int i=0; i<argc; i++) {
    mrb_sym sym = to_sym(mrb, argv[i]);
    mrb_int at = RARRAY_LEN(names);
    /* A symbol made from a String is held by nothing else yet, and each name
       that is made from it can start a symbol GC. The same goes for the name
       of the instance variable, until a proc has it. */
    mrb_ary_push(mrb, names, mrb_symbol_value(sym));
    mrb_value ivar = prepare_ivar_name(mrb, sym);
    mrb_ary_push(mrb, names, ivar);
    for (int w = 0; w < 2; w++) {
      if (!(w ? writer : reader)) continue;
      mrb_sym mid = w ? prepare_writer_name(mrb, sym) : sym;
      mrb_ary_set(mrb, names, at++, mrb_symbol_value(mid));
      struct RProc *p = mrb_proc_new_cfunc_with_env(mrb, w ? mrb_attr_writer : mrb_attr_reader, 1, &ivar);
      mrb_proc_set_cfunc_aspec(p, w ? MRB_ARGS_REQ(1) : MRB_ARGS_NONE());
      mrb_method_t m;
      MRB_METHOD_FROM_PROC(m, p);
      MRB_METHOD_SET_VISIBILITY(m, vis);
      mrb_define_method_raw(mrb, c, mid, m);
      mrb_method_added(mrb, c, mid);
    }
    mrb_ary_resize(mrb, names, at);
    mrb_gc_arena_restore(mrb, ai);
  }
  return names;
}

mrb_value
mrb_attr_reader(mrb_state *mrb, mrb_value obj)
{
  mrb_value name = mrb_proc_cfunc_env_get(mrb, 0);
  return mrb_iv_get(mrb, obj, to_sym(mrb, name));
}

static mrb_value
mrb_mod_attr_reader(mrb_state *mrb, mrb_value mod)
{
  return mod_attr_define(mrb, mod, TRUE, FALSE);
}

mrb_value
mrb_attr_writer(mrb_state *mrb, mrb_value obj)
{
  mrb_value name = mrb_proc_cfunc_env_get(mrb, 0);
  mrb_value val = mrb_get_arg1(mrb);

  mrb_iv_set(mrb, obj, to_sym(mrb, name), val);
  return val;
}

static mrb_value
mrb_mod_attr_writer(mrb_state *mrb, mrb_value mod)
{
  return mod_attr_define(mrb, mod, FALSE, TRUE);
}

static mrb_value
mrb_mod_attr_accessor(mrb_state *mrb, mrb_value mod)
{
  return mod_attr_define(mrb, mod, TRUE, TRUE);
}

static mrb_value
mrb_instance_alloc(mrb_state *mrb, mrb_value cv)
{
  struct RClass *c = mrb_class_ptr(cv);
  enum mrb_vtype ttype = MRB_INSTANCE_TT(c);

  if (c->tt == MRB_TT_SCLASS)
    mrb_raise(mrb, E_TYPE_ERROR, "can't create instance of singleton class");

  if (c == mrb->nil_class || c == mrb->false_class) {
    mrb_assert(ttype == 0);
  }
  else if (ttype == 0) {
    ttype = MRB_TT_OBJECT;
  }
  if (MRB_UNDEF_ALLOCATOR_P(c)) {
    mrb_raisef(mrb, E_TYPE_ERROR, "allocator undefined for %v", cv);
  }
  if (ttype <= MRB_TT_CPTR) {
    mrb_raisef(mrb, E_TYPE_ERROR, "can't create instance of %v", cv);
  }

  struct RObject *o = (struct RObject*)mrb_obj_alloc(mrb, ttype, c);
  if (ttype == MRB_TT_STRING) {
    /* an empty embedded string, so the pointer of an instance that
       initialize never filled is the embedded buffer, not NULL */
    RSTR_SET_TYPE((struct RString*)o, EMBED);
  }
  else if (ttype == MRB_TT_MODULE) {
    /* an include class shares the method table its module has when it is
       included, so there has to be one even if initialize never gets to
       Module#initialize */
    boot_initmod(mrb, (struct RClass*)o);
  }
  return mrb_obj_value(o);
}

/*
 *  call-seq:
 *     class.new(args, ...)    ->  obj
 *
 *  Creates a new object of *class*'s class, then
 *  invokes that object's `initialize` method,
 *  passing it *args*. This is the method that ends
 *  up getting called whenever an object is constructed using
 *  `.new`.
 *
 */

mrb_value
mrb_instance_new(mrb_state *mrb, mrb_value cv)
{
  const mrb_value *argv;
  mrb_int argc;
  mrb_value blk;

  mrb_get_args(mrb, "*!&", &argv, &argc, &blk);
  mrb_value obj = mrb_instance_alloc(mrb, cv);
  mrb_sym init = MRB_SYM(initialize);
  if (!mrb_func_basic_p(mrb, obj, init, mrb_do_nothing)) {
    mrb_funcall_with_block(mrb, obj, init, argc, argv, blk);
  }
  return obj;
}

/*
 * Creates a new instance of class `c` and initializes it by calling its `initialize` method.
 *
 * This function first allocates a new object of the given class `c`.
 * Then, it calls the `initialize` method on this new object, passing
 * `argc` and `argv` as arguments. If the `initialize` method is not
 * explicitly defined or is the default (empty) one, it is not called.
 *
 * @param mrb The mruby state.
 * @param c A pointer to the `RClass` structure of the class to instantiate.
 * @param argc The number of arguments to pass to the `initialize` method.
 * @param argv A pointer to an array of `mrb_value` arguments for `initialize`.
 * @return The newly created and initialized `mrb_value` object.
 * @raise TypeError if `c` is a singleton class, or if its allocator is undefined,
 *                  or if it's a built-in type that cannot be instantiated this way
 *                  (e.g., `MRB_TT_CPTR`). This check occurs in `mrb_instance_alloc`.
 * @sideeffect
 *   1. Allocates a new object on the mruby heap.
 *   2. Calls the `initialize` method of the new object if it's a user-defined one.
 *      This `initialize` call can have arbitrary side effects.
 */
MRB_API mrb_value
mrb_obj_new(mrb_state *mrb, struct RClass *c, mrb_int argc, const mrb_value *argv)
{
  mrb_value obj = mrb_instance_alloc(mrb, mrb_obj_value(c));
  mrb_sym mid = MRB_SYM(initialize);

  if (!mrb_func_basic_p(mrb, obj, mid, mrb_do_nothing)) {
    mrb_funcall_argv(mrb, obj, mid, argc, argv);
  }
  return obj;
}

static mrb_value
mrb_class_initialize(mrb_state *mrb, mrb_value obj)
{
  struct RClass *c = mrb_class_ptr(obj);

  mrb_value a, b;
  mrb_get_args(mrb, "|C&", &a, &b);
  if (!mrb_nil_p(b)) {
    mrb_yield_with_class(mrb, b, 1, &obj, obj, c);
  }
  return obj;
}

static mrb_value
mrb_class_new_class(mrb_state *mrb, mrb_value cv)
{
  mrb_value super, blk;
  mrb_int n = mrb_get_args(mrb, "|C&", &super, &blk);

  if (n == 0) {
    super = mrb_obj_value(mrb->object_class);
  }
  mrb_value new_class = mrb_obj_value(mrb_class_new(mrb, mrb_class_ptr(super)));
  mrb_class_inherited(mrb, mrb_class_ptr(super), mrb_class_ptr(new_class));
  mrb_sym mid = MRB_SYM(initialize);
  if (mrb_func_basic_p(mrb, new_class, mid, mrb_class_initialize)) {
    mrb_class_initialize(mrb, new_class);
  }
  else {
    mrb_funcall_with_block(mrb, new_class, mid, n, &super, blk);
  }
  return new_class;
}

static mrb_value
mrb_class_superclass(mrb_state *mrb, mrb_value klass)
{
  struct RClass *c = mrb_class_ptr(klass);

  c = find_origin(c)->super;
  while (c && c->tt == MRB_TT_ICLASS) {
    c = find_origin(c)->super;
  }
  if (!c) return mrb_nil_value();
  return mrb_obj_value(c);
}

static mrb_value
mrb_do_nothing(mrb_state *mrb, mrb_value cv)
{
  return mrb_nil_value();
}

static mrb_value
mrb_bob_not(mrb_state *mrb, mrb_value cv)
{
  return mrb_bool_value(!mrb_test(cv));
}

/* 15.3.1.3.1  */
/* 15.3.1.3.10 */
/* 15.3.1.3.11 */
/*
 *  call-seq:
 *     obj == other        -> true or false
 *     obj.equal?(other)   -> true or false
 *     obj.eql?(other)     -> true or false
 *
 *  Equality---At the `Object` level, `==` returns
 *  `true` only if *obj* and *other* are the
 *  same object. Typically, this method is overridden in descendant
 *  classes to provide class-specific meaning.
 *
 *  Unlike `==`, the `equal?` method should never be
 *  overridden by subclasses: it is used to determine object identity
 *  (that is, `a.equal?(b)` iff `a` is the same
 *  object as `b`).
 *
 *  The `eql?` method returns `true` if
 *  *obj* and *anObject* have the same value. Used by
 *  `Hash` to test members for equality.  For objects of
 *  class `Object`, `eql?` is synonymous with
 *  `==`. Subclasses normally continue this tradition, but
 *  there are exceptions. `Numeric` types, for example,
 *  perform type conversion across `==`, but not across
 *  `eql?`, so:
 *
 *     1 == 1.0     #=> true
 *     1.eql? 1.0   #=> false
 */
mrb_value
mrb_obj_equal_m(mrb_state *mrb, mrb_value self)
{
  mrb_value arg = mrb_get_arg1(mrb);

  return mrb_bool_value(mrb_obj_equal(mrb, self, arg));
}

/*
 * Checks if instances of a class `c` (or its ancestors) respond to a given method.
 *
 * This function searches for the method `mid` in the method table of class `c`
 * and its ancestor classes and included modules.
 *
 * @param mrb The mruby state.
 * @param c The `RClass*` representing the class of the object.
 * @param mid The symbol ID (`mrb_sym`) of the method name.
 * @return `TRUE` if an object of class `c` would respond to the method `mid`
 *         (i.e., the method is found, not undefined, and not standing for a
 *         feature this build does not have). `FALSE` otherwise.
 * @sideeffect May update the method cache if the method is found (due to the
 *             internal call to `mrb_method_search_vm`).
 */
MRB_API mrb_bool
mrb_obj_respond_to(mrb_state *mrb, struct RClass* c, mrb_sym mid)
{
  mrb_method_t m = mrb_method_search_vm(mrb, &c, mid);

  if (MRB_METHOD_UNDEF_P(m) || MRB_METHOD_NOTIMPL_P(m)) {
    return FALSE;
  }
  return TRUE;
}

/*
 * Checks if a given mruby object `obj` responds to a method specified by `mid`.
 *
 * This function first determines the class of `obj` and then calls
 * `mrb_obj_respond_to` to perform the method lookup.
 *
 * @param mrb The mruby state.
 * @param obj The `mrb_value` object to check.
 * @param mid The symbol ID (`mrb_sym`) of the method name.
 * @return `TRUE` if the object `obj` responds to the method `mid`, `FALSE` otherwise.
 * @sideeffect This function calls `mrb_class(mrb, obj)` which might have side effects
 *             if `obj` is a proxy object or has unusual class resolution.
 *             It also has the side effects of `mrb_obj_respond_to` (e.g., method
 *             cache updates).
 */
MRB_API mrb_bool
mrb_respond_to(mrb_state *mrb, mrb_value obj, mrb_sym mid)
{
  return mrb_obj_respond_to(mrb, mrb_class(mrb, obj), mid);
}

/*
 * Returns the name (path) of a class or module `c`.
 *
 * If the class/module has a cached name (typically set when it's assigned to a
 * constant), that name is returned.
 * For top-level classes/modules, this is their direct name.
 * For nested classes/modules, it's the fully qualified name (e.g., `Outer::Inner`).
 * If no name is cached (e.g., for anonymous classes/modules), this function
 * attempts to find or construct a path representation (e.g., `#<Class:0xPTR>`).
 *
 * @param mrb The mruby state.
 * @param c The `RClass*` structure of the class or module.
 * @return An `mrb_value` (String) representing the path of the class/module.
 *         - If a name is cached as a symbol (toplevel), it returns the symbol's string representation.
 *         - If a name is cached as a string (nested), it returns a duplicate of that string.
 *         - If no name is cached, it calls `mrb_class_find_path` to get or construct one.
 *         The returned string is suitable for modification by the caller as it's either
 *         a new string or a duplicate of an internal one.
 * @sideeffect May allocate a new string on the mruby heap if duplication or construction
 *             of the path string is necessary.
 */
MRB_API mrb_value
mrb_class_path(mrb_state *mrb, struct RClass *c)
{
  mrb_sym nsym = MRB_SYM(__classname__);
  mrb_value path = mrb_obj_iv_get(mrb, (struct RObject*)c, nsym);

  if (mrb_nil_p(path)) {
    /* no name (yet) */
    return mrb_class_find_path(mrb, c);
  }
  else if (mrb_symbol_p(path)) {
    /* toplevel class/module */
    return mrb_sym_str(mrb, mrb_symbol(path));
  }
  return mrb_str_dup(mrb, path);
}

/*
 * Returns the "real" class of a given class pointer `cl`.
 *
 * The "real" class is the underlying, non-singleton, non-iclass `RClass`.
 * This function traverses up the superclass chain, skipping any `MRB_TT_SCLASS`
 * (singleton class) or `MRB_TT_ICLASS` (module inclusion class / i-class)
 * encountered, until it finds an `RClass` that is a `MRB_TT_CLASS` or
 * `MRB_TT_MODULE`.
 *
 * @param cl A pointer to an `RClass` structure.
 * @return A pointer to the "real" `RClass` structure.
 *         Returns `NULL` if the input `cl` is `NULL` or if the superclass
 *         chain leads to `NULL` before a real class is found (which typically
 *         should not happen for valid class structures).
 */
MRB_API struct RClass*
mrb_class_real(struct RClass* cl)
{
  if (cl == 0) return NULL;
  while ((cl->tt == MRB_TT_SCLASS) || (cl->tt == MRB_TT_ICLASS)) {
    cl = cl->super;
    if (cl == 0) return NULL;
  }
  return cl;
}

/*
 * Returns the name of a class/module `c` as a C string.
 *
 * This function provides a C string representation of the class/module name.
 * It typically calls `mrb_class_path` internally and then returns a pointer
 * to the string data of the resulting `mrb_value`.
 *
 * @param mrb The mruby state.
 * @param c The `RClass*` structure of the class or module.
 * @return A `const char*` pointing to the name of the class/module.
 *         This could be the class name, a fully qualified name for nested
 *         modules/classes, or a representation like "#<Class:0xPTR>" for
 *         anonymous ones. Returns `NULL` if `c` is `NULL`.
 * @sideeffect This function may allocate memory on the mruby heap if `mrb_class_path`
 *             needs to construct the name string (e.g., for anonymous classes or
 *             if the name is not cached). The returned pointer is to the internal
 *             buffer of an `mrb_value` string; its validity is tied to the lifetime
 *             of that string value, which is subject to garbage collection unless
 *             explicitly protected.
 */
MRB_API const char*
mrb_class_name(mrb_state *mrb, struct RClass* c)
{
  if (c == NULL) return NULL;

  /* the name may share the buffer of a longer one, that of a class inside `c`,
     and is then not terminated where it ends */
  mrb_value name = class_name_str(mrb, c);
  if (RSTR_SHARED_P(mrb_str_ptr(name))) {
    name = mrb_str_new(mrb, RSTRING_PTR(name), RSTRING_LEN(name));
  }
  return RSTRING_PTR(name);
}

/*
 * Returns the class name of a given mruby object `obj` as a C string.
 *
 * This function first retrieves the class of the object using `mrb_obj_class`
 * (which gets the "real" class, traversing SCLASS/ICLASS), and then
 * gets the name of that class using `mrb_class_name`.
 *
 * @param mrb The mruby state.
 * @param obj The `mrb_value` object whose class name is to be retrieved.
 * @return A `const char*` pointing to the name of the object's class.
 *         See `mrb_class_name` for details on the format of the name.
 * @sideeffect This function has the combined side effects of `mrb_obj_class`
 *             and `mrb_class_name`. This may include memory allocation on the
 *             mruby heap for constructing the class name string or for class
 *             structure creation if the object's class or metaclass components
 *             are not yet fully initialized. The lifetime of the returned pointer
 *             is tied to the underlying string `mrb_value`.
 */
MRB_API const char*
mrb_obj_classname(mrb_state *mrb, mrb_value obj)
{
  return mrb_class_name(mrb, mrb_obj_class(mrb, obj));
}

/*
 * Ensures a class can be derived from super.
 *
 * \param super a reference to an object.
 * \exception TypeError if \a super is not a Class or \a super is a singleton class.
 */
static void
mrb_check_inheritable(mrb_state *mrb, struct RClass *super)
{
  if (super->tt != MRB_TT_CLASS) {
    mrb_raisef(mrb, E_TYPE_ERROR, "superclass must be a Class (%C given)", super);
  }
  if (super->tt == MRB_TT_SCLASS) {
    mrb_raise(mrb, E_TYPE_ERROR, "can't make subclass of singleton class");
  }
  if (super == mrb->class_class) {
    mrb_raise(mrb, E_TYPE_ERROR, "can't make subclass of Class");
  }
}

/*
 * Creates a new, unnamed class.
 *
 * This function is the core mechanism for creating new classes in mruby.
 * The created class will not have a name (i.e., it's anonymous) until it is
 * assigned to a constant.
 *
 * @param mrb The mruby state.
 * @param super A pointer to the `RClass` structure of the superclass.
 *              If `super` is `NULL`, `Object` (mrb->object_class) will be used
 *              as the superclass by default (though `boot_defclass` handles this).
 * @return A pointer to the `RClass` structure of the newly created class.
 * @raise TypeError if `super` is not a valid class to inherit from (e.g., it's a
 *                  singleton class, or it's the `Class` class itself).
 *                  This check is performed by `mrb_check_inheritable`.
 * @sideeffect
 *   1. Allocates a new `RClass` object on the mruby heap.
 *   2. Initializes its method table (`mt`).
 *   3. Sets its superclass to the provided `super` (or `Object` if `super` is `NULL`).
 *   4. Copies instance type information (`MRB_INSTANCE_TT`) and the
 *      `MRB_FL_UNDEF_ALLOCATE` flag from the superclass if `super` is provided.
 *   5. Creates and attaches a metaclass (singleton class) to the new class.
 */
MRB_API struct RClass*
mrb_class_new(mrb_state *mrb, struct RClass *super)
{
  if (super) {
    mrb_check_inheritable(mrb, super);
  }
  else {
    super = mrb->object_class;
  }

  struct RClass *c = boot_defclass(mrb, super, MRB_INSTANCE_TT(super));
  c->flags |= super->flags & MRB_FL_UNDEF_ALLOCATE;
  make_metaclass(mrb, c);

  return c;
}

/*
 * Creates a new, unnamed module.
 *
 * This function is the core mechanism for creating new modules in mruby.
 * The created module will not have a name (i.e., it's anonymous) until it is
 * assigned to a constant.
 *
 * @param mrb The mruby state.
 * @return A pointer to the `RClass` structure of the newly created module.
 *         The `tt` field of this `RClass` will be `MRB_TT_MODULE`.
 * @sideeffect
 *   1. Allocates a new `RClass` object on the mruby heap.
 *   2. Sets its class to `mrb->module_class`.
 *   3. Initializes its method table (`mt`).
 */
MRB_API struct RClass*
mrb_module_new(mrb_state *mrb)
{
  struct RClass *m = MRB_OBJ_ALLOC(mrb, MRB_TT_MODULE, mrb->module_class);
  boot_initmod(mrb, m);
  return m;
}

/*
 *  call-seq:
 *     obj.class    => class
 *
 *  Returns the class of *obj*, now preferred over
 *  `Object#type`, as an object's type in Ruby is only
 *  loosely tied to that object's class. This method must always be
 *  called with an explicit receiver, as `class` is also a
 *  reserved word in Ruby.
 *
 *     1.class      #=> Integer
 *     self.class   #=> Object
 */

/*
 * Returns the "real" class of an object.
 * This is the preferred way to get the class of an object in C extension code.
 * It correctly handles various mruby internal object structures by first calling
 * `mrb_class` (which gets the direct class, potentially a singleton or i-class)
 * and then `mrb_class_real` to resolve it to the actual user-facing class.
 *
 * @param mrb The mruby state.
 * @param obj The `mrb_value` object whose class is to be retrieved.
 * @return A pointer to the `RClass` structure of the object's "real" class.
 *         For example, for an instance of a regular class, it returns the class itself.
 *         For an instance of a class that includes modules, it still returns the class itself,
 *         not the i-classes. For a class object, it returns `Class`.
 * @sideeffect This function itself has minimal side effects, but the underlying
 *             `mrb_class` and `mrb_class_real` might perform lookups or traversals.
 */
MRB_API struct RClass*
mrb_obj_class(mrb_state *mrb, mrb_value obj)
{
  return mrb_class_real(mrb_class(mrb, obj));
}

/*
 * Defines an alias for an existing method within a class or module `c`.
 * The new method `a` will be an alias of the old method `b`.
 *
 * @param mrb The mruby state.
 * @param c The class or module (`RClass*`) in which to define the alias.
 * @param a The symbol ID (`mrb_sym`) for the new method name (the alias).
 * @param b The symbol ID (`mrb_sym`) for the original method name to be aliased.
 * @return This function does not return a value.
 * @raise NameError if the original method `b` is not found in class `c` or its ancestors.
 * @sideeffect
 *   1. Searches for the original method `b` in class `c` and its ancestors.
 *   2. If `b` is found:
 *      a. If `b` is a C function (`MRB_METHOD_CFUNC_P` is true), or if `b` is already
 *         an alias proc (`MRB_PROC_ALIAS_P` is true for the proc body), the method `m`
 *         (representing `b`) is directly used for the new alias `a`.
 *      b. If `b` is a Ruby-defined method (a non-CFUNC, non-alias `RProc`), a new `RProc`
 *         of type `MRB_PROC_ALIAS` is created. This new proc stores the original
 *         method's symbol `b`, its `RProc` as its `upper`, and the class `b` was
 *         found in as its target class, where a `super` in it continues. This ensures that
 *         the alias `a` continues to point to the definition of `b` at the time of
 *         aliasing, even if `b` is later redefined. The visibility of `b` is copied
 *         to this new alias proc.
 *      c. The method (either the original `m` or the new alias proc) is then defined
 *         in class `c` under the new name `a` using `mrb_define_method_raw`.
 *   3. The method cache for the new alias name `a` is cleared.
 *   4. If `a` and `b` are the same, the function does nothing and returns early.
 */
MRB_API void
mrb_alias_method(mrb_state *mrb, struct RClass *c, mrb_sym a, mrb_sym b)
{
  if (a == b) return;
  struct RClass *owner = c;
  mrb_method_t m = mrb_method_search_vm(mrb, &owner, b);
  if (MRB_METHOD_UNDEF_P(m)) {
    mrb_name_error(mrb, b, "undefined method '%n' for class %C", b, c);
  }
  mrb_define_method_raw(mrb, c, a, method_alias(mrb, m, b, owner));
}

/*
 * Defines an alias for an existing method within a class or module `klass`.
 * This version takes C string names for both the new alias and the original method.
 *
 * @param mrb The mruby state.
 * @param klass The class or module (`RClass*`) in which to define the alias.
 * @param name1 The C string for the new method name (the alias).
 * @param name2 The C string for the original method name to be aliased.
 * @return This function does not return a value.
 * @raise NameError if the original method `name2` (after being interned) is not found.
 * @sideeffect
 *   1. Interns both `name1` and `name2` to get their `mrb_sym` IDs.
 *   2. Calls `mrb_alias_method` with the class `klass` and the obtained symbols.
 *   (See `mrb_alias_method` for further side effects like method table modification
 *   and cache clearing).
 */
MRB_API void
mrb_define_alias(mrb_state *mrb, struct RClass *klass, const char *name1, const char *name2)
{
  mrb_alias_method(mrb, klass, mrb_intern_cstr(mrb, name1), mrb_intern_cstr(mrb, name2));
}

/*
 * Defines an alias for an existing method within a class or module `klass`,
 * using symbol IDs for both names.
 *
 * This function is a direct call to `mrb_alias_method`.
 *
 * @param mrb The mruby state.
 * @param klass The class or module (`RClass*`) in which to define the alias.
 * @param a The symbol ID (`mrb_sym`) for the new method name (the alias).
 * @param b The symbol ID (`mrb_sym`) for the original method name to be aliased.
 * @return This function does not return a value.
 * @raise NameError if the original method `b` is not found in `klass` or its ancestors.
 * @sideeffect Calls `mrb_alias_method`, which modifies the method table of `klass`
 *             and clears the method cache for the new alias `a`.
 *             (See `mrb_alias_method` for more detailed side effects).
 */
MRB_API void
mrb_define_alias_id(mrb_state *mrb, struct RClass *klass, mrb_sym a, mrb_sym b)
{
  mrb_alias_method(mrb, klass, a, b);
}

/*
 * call-seq:
 *   mod.to_s   -> string
 *
 * Return a string representing this module or class. For basic
 * classes and modules, this is the name. For singletons, we
 * show information on the thing we're attached to as well.
 */

mrb_value
mrb_mod_to_s(mrb_state *mrb, mrb_value klass)
{
  if (mrb_sclass_p(klass)) {
    mrb_value v = mrb_iv_get(mrb, klass, MRB_SYM(__attached__));
    mrb_value str = mrb_str_new_lit(mrb, "#<Class:");

    if (class_ptr_p(v)) {
      /* the class's inspect must not reach the string under construction */
      mrb_str_ptr(str)->c = NULL; /* hide from ObjectSpace.each_object */
      mrb_str_cat_str(mrb, str, mrb_inspect(mrb, v));
      mrb_str_ptr(str)->c = mrb->string_class;
    }
    else {
      mrb_str_cat_str(mrb, str, mrb_any_to_s(mrb, v));
    }
    return mrb_str_cat_lit(mrb, str, ">");
  }
#ifdef MRB_USE_REFINEMENTS
  else if (MRB_CLASS_REFINEMENT_P(mrb_class_ptr(klass))) {
    struct RClass *r = mrb_class_ptr(klass);
    mrb_value str = mrb_str_new_lit(mrb, "#<refinement:");
    mrb_value owner = mrb_iv_get(mrb, klass, MRB_SYM(__defined_at__));

    mrb_str_ptr(str)->c = NULL; /* hide from ObjectSpace.each_object */
    mrb_str_cat_str(mrb, str, mrb_inspect(mrb, mrb_obj_value(r->super)));
    mrb_str_cat_lit(mrb, str, "@");
    mrb_str_cat_str(mrb, str, mrb_inspect(mrb, owner));
    mrb_str_ptr(str)->c = mrb->string_class;
    return mrb_str_cat_lit(mrb, str, ">");
  }
#endif
  else {
    return class_name_str(mrb, mrb_class_ptr(klass));
  }
}

static mrb_value
mrb_mod_alias(mrb_state *mrb, mrb_value mod)
{
  struct RClass *c = mrb_class_ptr(mod);
  mrb_sym new_name, old_name;

  mrb_get_args(mrb, "nn", &new_name, &old_name);
  mrb_alias_method(mrb, c, new_name, old_name);
  mrb_method_added(mrb, c, new_name);
  /* the new name, as CRuby answers since 3.0 */
  return mrb_symbol_value(new_name);
}

static void
undef_method(mrb_state *mrb, struct RClass *c, mrb_sym a)
{
  mrb_sym undefined;
  mrb_value recv;
  mrb_method_t m;

  MRB_METHOD_FROM_PROC(m, NULL);
  mrb_define_method_raw(mrb, c, a, m);
  if (c->tt == MRB_TT_SCLASS) {
    undefined = MRB_SYM(singleton_method_undefined);
    recv = mrb_iv_get(mrb, mrb_obj_value(c), MRB_SYM(__attached__));
  }
  else {
    undefined = MRB_SYM(method_undefined);
    recv = mrb_obj_value(c);
  }
  if (!mrb_func_basic_p(mrb, recv, undefined, mrb_do_nothing)) {
    mrb_value sym = mrb_symbol_value(a);
    mrb_funcall_argv(mrb, recv, undefined, 1, &sym);
  }
}

/*
 * Undefines a method specified by symbol `a` in class/module `c`.
 *
 * This action prevents objects of class `c` (or classes including module `c`)
 * from responding to the method `a`. If the method was inherited, the version
 * in the superclass will no longer be accessible through `c`.
 * A special "undefined" entry is added to `c`'s method table for `a`.
 *
 * @param mrb The mruby state.
 * @param c The class or module (`RClass*`) in which to undefine the method.
 * @param a The symbol ID (`mrb_sym`) of the method to undefine.
 * @return This function does not return a value.
 * @raise NameError if the method `a` is not defined in `c` or its ancestors.
 *        A method that is defined but unimplemented on this machine can be
 *        undefined like any other, so the check here asks whether the method
 *        exists, not whether `c` responds to it.
 * @sideeffect
 *   1. Modifies the method table of `c` by adding an entry that marks `a` as undefined.
 *   2. Triggers `method_undefined` (for regular classes/modules) or
 *      `singleton_method_undefined` (for singleton classes) callbacks on `c`
 *      or its attached object, if these hooks are defined.
 *   3. Clears the method cache for the method symbol `a`.
 */
MRB_API void
mrb_undef_method_id(mrb_state *mrb, struct RClass *c, mrb_sym a)
{
  struct RClass *found = c;
  mrb_method_t m = mrb_method_search_vm(mrb, &found, a);
  if (MRB_METHOD_UNDEF_P(m)) {
    mrb_name_error(mrb, a, "undefined method '%n' for class '%C'", a, c);
  }
  undef_method(mrb, c, a);
}

/*
 * Undefines a method specified by a C string `name` in class/module `c`.
 *
 * This function interns the C string `name` to a symbol and then calls
 * `mrb_undef_method_id` to perform the undefinition.
 *
 * @param mrb The mruby state.
 * @param c The class or module (`RClass*`) in which to undefine the method.
 * @param name The C string name of the method to undefine.
 * @return This function does not return a value.
 * @raise NameError if the method `name` (after interned to a symbol) is not
 *        defined in `c` or its ancestors.
 * @sideeffect
 *   1. Interns the `name` string.
 *   2. All side effects of `mrb_undef_method_id` apply (method table modification,
 *      callback triggering, cache clearing).
 */
MRB_API void
mrb_undef_method(mrb_state *mrb, struct RClass *c, const char *name)
{
  undef_method(mrb, c, mrb_intern_cstr(mrb, name));
}

/*
 * Undefines a class method specified by symbol `name` for class/module `c`.
 *
 * Class methods are singleton methods of the class object. This function
 * retrieves the singleton class of `c` and then undefines the method there.
 *
 * @param mrb The mruby state.
 * @param c The class or module (`RClass*`) whose class method is to be undefined.
 * @param name The symbol ID (`mrb_sym`) of the class method to undefine.
 * @return This function does not return a value.
 * @raise TypeError if `c` cannot have a singleton class (e.g., if it's an
 *        immediate value, though highly unlikely for an `RClass*`).
 * @raise NameError if the class method `name` is not defined on `c`.
 * @sideeffect
 *   1. Retrieves or creates the singleton class of `c`.
 *   2. All side effects of `mrb_undef_method_id` apply to this singleton class
 *      (method table modification, callback triggering, cache clearing).
 */
MRB_API void
mrb_undef_class_method_id(mrb_state *mrb, struct RClass *c, mrb_sym name)
{
  mrb_undef_method_id(mrb,  mrb_class_ptr(mrb_singleton_class(mrb, mrb_obj_value(c))), name);
}

/*
 * Undefines a class method specified by a C string `name` for class/module `c`.
 *
 * This function interns the C string `name` to a symbol and then calls
 * `mrb_undef_class_method_id` (which undefines the method on `c`'s singleton class).
 *
 * @param mrb The mruby state.
 * @param c The class or module (`RClass*`) whose class method is to be undefined.
 * @param name The C string name of the class method to undefine.
 * @return This function does not return a value.
 * @raise TypeError if `c` cannot have a singleton class.
 * @raise NameError if the class method `name` (after interned) is not defined on `c`.
 * @sideeffect
 *   1. Interns the `name` string.
 *   2. Retrieves or creates the singleton class of `c`.
 *   3. All side effects of `mrb_undef_method_id` apply to this singleton class.
 */
MRB_API void
mrb_undef_class_method(mrb_state *mrb, struct RClass *c, const char *name)
{
  mrb_undef_method(mrb,  mrb_class_ptr(mrb_singleton_class(mrb, mrb_obj_value(c))), name);
}

/*
 * Removes a method specified by symbol `mid` directly from class/module `c0`.
 *
 * Unlike `mrb_undef_method_id`, this function only removes the method definition
 * from the specified class/module `c0`. If the method is defined in an ancestor,
 * that inherited method will become active after the removal from `c0`.
 *
 * @param mrb The mruby state.
 * @param c0 The class or module (`RClass*`) from which to remove the method.
 *           The method is removed from the "origin" of this class if it's an ICLASS/SCLASS.
 * @param mid The symbol ID (`mrb_sym`) of the method to remove.
 * @return This function does not return a value.
 * @raise NameError if the method `mid` is not defined directly in the method
 *        table of `c0` (or its origin).
 * @sideeffect
 *   1. Removes the method entry for `mid` from `c0`'s (or its origin's) method table.
 *   2. Triggers `method_removed` (for regular classes/modules) or
 *      `singleton_method_removed` (for singleton classes) callbacks on `c0`
 *      or its attached object, if these hooks are defined.
 *   3. Clears the method cache for the method symbol `mid`.
 */
MRB_API void
mrb_remove_method(mrb_state *mrb, struct RClass *c0, mrb_sym mid)
{
  struct RClass *c = c0;
  mrb_bool found = FALSE;

  MRB_CLASS_ORIGIN(c);
  mrb_mt_tbl *h = c->mt;
  union mrb_mt_ptr ptr;
  uint32_t flags;
  /* `undef_method` leaves an entry without a method, which has to stay */
  if (mt_get(mrb, h, mid, &ptr, &flags) && ptr.proc) {
    found = mt_del(mrb, h, mid);
    /* insert removed tombstone to block ROM chain lookup */
    if (h->next && mt_chain_has(h->next, mid)) {
      union mrb_mt_ptr tombstone;
      tombstone.func = NULL;
      found = TRUE;
      if (mt_frozen_p(h)) {
        h->alloc &= ~MRB_MT_FROZEN_BIT;
      }
      else if (mt_readonly_p(h)) {
        mrb_mt_tbl *top = mt_new(mrb);
        top->next = h;
        h = c->mt = top;
      }
      mt_put(mrb, h, mid, MRB_MT_FUNC, tombstone);
    }
  }
  if (!found) {
    mrb_name_error(mrb, mid, "method '%n' not defined in %C", mid, c);
  }
  mc_clear_by_id(mrb, mid);
  mrb_builtin_op_update(mrb, mid);
  if (c0->tt == MRB_TT_SCLASS) {
    mrb_sym cb = MRB_SYM(singleton_method_removed);
    mrb_value recv = mrb_iv_get(mrb, mrb_obj_value(c0), MRB_SYM(__attached__));
    if (!mrb_func_basic_p(mrb, recv, cb, mrb_do_nothing)) {
      mrb_value sym = mrb_symbol_value(mid);
      mrb_funcall_argv(mrb, recv, cb, 1, &sym);
    }
  }
  else {
    mrb_sym cb = MRB_SYM(method_removed);
    mrb_value recv = mrb_obj_value(c0);
    if (!mrb_func_basic_p(mrb, recv, cb, mrb_do_nothing)) {
      mrb_value sym = mrb_symbol_value(mid);
      mrb_funcall_argv(mrb, recv, cb, 1, &sym);
    }
  }
}

static mrb_value
mrb_mod_undef(mrb_state *mrb, mrb_value mod)
{
  struct RClass *c = mrb_class_ptr(mod);
  mrb_int argc;
  const mrb_value *argv;

  mrb_get_args(mrb, "*", &argv, &argc);
  while (argc--) {
    mrb_undef_method_id(mrb, c, to_sym(mrb, *argv));
    argv++;
  }
  return mod;
}

static void
check_const_name_sym(mrb_state *mrb, mrb_sym id)
{
  mrb_int len;
  const char *name = mrb_sym_name_len(mrb, id, &len);
  if (!mrb_const_name_p(mrb, name, len)) {
    mrb_name_error(mrb, id, "wrong constant name %n", id);
  }
}

/* Whether mod finds id on its way to Object, where mrb_const_get() stops for
   a class (C::String is no constant), or anywhere for a module. */
static mrb_bool
const_short_of_object_p(mrb_state *mrb, mrb_value mod, mrb_sym id)
{
  if (mrb_type(mod) == MRB_TT_MODULE) return mrb_const_defined(mrb, mod, id);
  for (struct RClass *c = mrb_class_ptr(mod); c && c != mrb->object_class; c = c->super) {
    if (mrb_const_defined_at(mrb, mrb_obj_value(c), id)) return TRUE;
  }
  return FALSE;
}

/* Whether Object is where const_get finds id: a module looks there, and a
   class with Object among its ancestors does, as in CRuby, for a lone name or
   the first name of a path. A later name does not: "M::String" is no more
   String than M::String is. */
static mrb_bool
const_in_object_p(mrb_state *mrb, mrb_value mod, mrb_sym id, mrb_bool top)
{
  if (!top || const_short_of_object_p(mrb, mod, id)) return FALSE;
  if (mrb_type(mod) != MRB_TT_MODULE) {
    struct RClass *c = mrb_class_ptr(mod);
    while (c && c != mrb->object_class) c = c->super;
    if (!c) return FALSE;
  }
  return mrb_const_defined_at(mrb, mrb_obj_value(mrb->object_class), id);
}

static mrb_bool
const_defined_sym(mrb_state *mrb, mrb_value mod, mrb_sym id, mrb_bool inherit, mrb_bool top)
{
  check_const_name_sym(mrb, id);
  if (!inherit) return mrb_const_lookup_at(mrb, mrb_class_ptr(mod), id, NULL, FALSE);
  return mrb_const_defined(mrb, mod, id) || const_in_object_p(mrb, mod, id, top);
}

/* The constant id of mod, looked up in mod's ancestors and const_in_object_p()
   when inherit, in mod's own table otherwise; const_missing when there is none,
   either way. */
static mrb_value
const_get_sym(mrb_state *mrb, mrb_value mod, mrb_sym id, mrb_bool inherit, mrb_bool top)
{
  check_const_name_sym(mrb, id);
  if (inherit) {
    if (const_in_object_p(mrb, mod, id, top)) {
      return mrb_const_get(mrb, mrb_obj_value(mrb->object_class), id);
    }
    return mrb_const_get(mrb, mod, id);
  }
  mrb_value v;
  if (mrb_const_lookup_at(mrb, mrb_class_ptr(mod), id, &v, TRUE)) return v;
  mrb_value name = mrb_symbol_value(id);
  return mrb_funcall_argv(mrb, mod, MRB_SYM(const_missing), 1, &name);
}

/* Module#const_defined?; mruby-metaprog's const_source_location shares the
   lookup, so a module that redefines const_defined? cannot change it */
mrb_value
mrb_mod_const_defined(mrb_state *mrb, mrb_value mod)
{
  mrb_value path;
  mrb_bool inherit = TRUE;

  mrb_get_args(mrb, "o|b", &path, &inherit);
  if (mrb_symbol_p(path)) {
    return mrb_bool_value(const_defined_sym(mrb, mod, mrb_symbol(path), inherit, TRUE));
  }

  /* class path string: "A::B::C", or "::A::B" from Object */
  mrb_ensure_string_type(mrb, path);
  /* const_missing and autoload run Ruby, which can change the string under
     ptr, and reach a copy through ObjectSpace: walk a frozen copy */
  path = mrb_str_dup_frozen(mrb, path);

  char *ptr = RSTRING_PTR(path);
  mrb_int len = RSTRING_LEN(path);
  mrb_int off = 0;

  if (len >= 2 && ptr[0] == ':' && ptr[1] == ':') {
    mod = mrb_obj_value(mrb->object_class);
    off = 2;
  }
  if (off == len) {
    mrb_name_error(mrb, mrb_intern_str(mrb, path), "wrong constant name '%v'", path);
  }
  for (;;) {
    mrb_int end = mrb_str_index_lit(mrb, path, "::", off);
    if (end == -1) end = len;
    mrb_sym id = mrb_intern(mrb, ptr+off, end-off);
    if (end != len && end + 2 == len) { /* trailing "::" */
      mrb_name_error(mrb, id, "wrong constant name '%v'", path);
    }
    if (!const_defined_sym(mrb, mod, id, inherit, off == 0)) return mrb_false_value();
    if (end == len) return mrb_true_value();
    mod = const_get_sym(mrb, mod, id, inherit, off == 0);
    off = end + 2;
    if (!mrb_class_p(mod) && !mrb_module_p(mod)) {
      mrb_raisef(mrb, E_TYPE_ERROR, "%v does not refer to class/module", path);
    }
  }
}

static mrb_value
mrb_mod_const_get(mrb_state *mrb, mrb_value mod)
{
  mrb_value path;
  mrb_bool inherit = TRUE;

  mrb_get_args(mrb, "o|b", &path, &inherit);
  if (mrb_symbol_p(path)) {
    /* const get with symbol */
    return const_get_sym(mrb, mod, mrb_symbol(path), inherit, TRUE);
  }

  /* const get with class path string */
  mrb_ensure_string_type(mrb, path);
  /* const_missing and autoload run Ruby, which can change the string under
     ptr, and reach a copy through ObjectSpace: walk a frozen copy */
  path = mrb_str_dup_frozen(mrb, path);

  char *ptr = RSTRING_PTR(path);
  mrb_int len = RSTRING_LEN(path);
  mrb_int off = 0;

  if (len >= 2 && ptr[0] == ':' && ptr[1] == ':') {
    mod = mrb_obj_value(mrb->object_class);
    off = 2;
  }
  if (off == len) {
    mrb_name_error(mrb, mrb_intern_str(mrb, path), "wrong constant name '%v'", path);
  }

  /* each step's module is held here alone once a hook drops the constant
     that named it: kept on the arena while the next step runs Ruby */
  int ai = mrb_gc_arena_save(mrb);
  while (off < len) {
    mrb_int end = mrb_str_index_lit(mrb, path, "::", off);
    if (end == -1) end = len;
    mrb_sym id = mrb_intern(mrb, ptr+off, end-off);
    if (end != len && end + 2 == len) { /* trailing "::" */
      mrb_name_error(mrb, id, "wrong constant name '%v'", path);
    }
    mod = const_get_sym(mrb, mod, id, inherit, off == 0);
    mrb_gc_arena_restore(mrb, ai);
    mrb_gc_protect(mrb, mod);
    if (end == len)
      off = end;
    else {
      off = end + 2;
      if (!mrb_class_p(mod) && !mrb_module_p(mod) && !mrb_sclass_p(mod)) {
        mrb_raisef(mrb, E_TYPE_ERROR, "%v does not refer to class/module", path);
      }
    }
  }

  return mod;
}

static mrb_value
mrb_mod_const_set(mrb_state *mrb, mrb_value mod)
{
  mrb_sym id;
  mrb_value value;

  mrb_get_args(mrb, "no", &id, &value);
  check_const_name_sym(mrb, id);
  mrb_const_set(mrb, mod, id, value);
  return value;
}

static mrb_value
mrb_mod_remove_const(mrb_state *mrb, mrb_value mod)
{
  mrb_sym id;

  mrb_get_args(mrb, "n", &id);
  check_const_name_sym(mrb, id);

  mrb_value val = mrb_iv_remove(mrb, mod, id);
  if (mrb_undef_p(val)) {
    mrb_name_error(mrb, id, "constant %n not defined", id);
  }
  /* a constant set again under the name starts with no marks */
  mrb_const_flags_set(mrb, mrb_class_ptr(mod), id, MRB_CONST_PRIVATE|MRB_CONST_DEPRECATED, FALSE);
  /* a site that read the constant must not go on answering it */
  mrb_const_cache_clear(mrb);
  /* a pending autoload goes with nothing to show for it */
  if (mrb_autoload_p(val)) return mrb_nil_value();
  return val;
}

/*
 *  call-seq:
 *     mod.autoload(const, path)   -> nil
 *
 *  Registers `path` to be required, with Kernel#require, the first time
 *  `const` is looked up in `mod`.  A constant already defined is left
 *  alone.
 *
 *     module A
 *       autoload :B, "a/b"
 *     end
 *     A::B   # requires "a/b" first
 */
static mrb_value
mrb_mod_autoload(mrb_state *mrb, mrb_value mod)
{
  mrb_sym id;
  mrb_value path;

  mrb_get_args(mrb, "nS", &id, &path);
  mrb_int len;
  const char *name = mrb_sym_name_len(mrb, id, &len);
  if (!mrb_const_name_p(mrb, name, len)) {
    mrb_name_error(mrb, id, "autoload must be constant name: %n", id);
  }
  if (RSTRING_LEN(path) == 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "empty feature name");
  }
  mrb_check_frozen(mrb, mrb_obj_ptr(mod));
  mrb_autoload_define(mrb, mrb_class_ptr(mod), id, path);
  return mrb_nil_value();
}

/*
 *  call-seq:
 *     mod.autoload?(const, inherit = true)   -> String or nil
 *
 *  Returns the path registered with Module#autoload for `const` in `mod`,
 *  or in its ancestors when `inherit`, while it is still to be loaded; nil
 *  otherwise.
 */
static mrb_value
mrb_mod_autoload_p(mrb_state *mrb, mrb_value mod)
{
  mrb_sym id;
  mrb_bool inherit = TRUE;

  mrb_get_args(mrb, "n|b", &id, &inherit);
  return mrb_autoload_path(mrb, mrb_class_ptr(mod), id, inherit);
}

mrb_value
mrb_const_missing(mrb_state *mrb, mrb_value mod, mrb_sym sym)
{
  if (mrb_class_real(mrb_class_ptr(mod)) != mrb->object_class) {
    mrb_name_error_recv(mrb, sym, mod, "uninitialized constant %v::%n", mod, sym);
  }
  else {
    mrb_name_error_recv(mrb, sym, mod, "uninitialized constant %n", sym);
  }
  /* not reached */
  return mrb_nil_value();
}

mrb_value
mrb_mod_const_missing(mrb_state *mrb, mrb_value mod)
{
  mrb_sym sym;

  mrb_get_args(mrb, "n", &sym);
  mrb->c->ci->mid = 0;
  return mrb_const_missing(mrb, mod, sym);
}

/* The visibility of the method `mod` answers `name` with, or -1 when there is
   none to answer with.  `mrb_obj_respond_to` answers for any method it finds,
   so the search is made here to weigh the visibility the listing reports on.
   With `inherit` false the method has to be `mod`'s own: the walk starts at
   the origin, past the modules prepended in front of it, and a method found
   further up is not counted.  The arguments are read here so that the four
   methods built on this (`method_defined?` and the three in mruby-metaprog)
   read them the same way. */
int
mrb_mod_method_visibility(mrb_state *mrb, mrb_value mod)
{
  mrb_sym id;
  mrb_bool inherit = TRUE;

  mrb_get_args(mrb, "n|b", &id, &inherit);
  struct RClass *c = mrb_class_ptr(mod);
  if (!inherit) MRB_CLASS_ORIGIN(c);
  struct RClass *found = c;
  mrb_method_t m = mrb_method_search_vm(mrb, &found, id);
  if (MRB_METHOD_UNDEF_P(m) || MRB_METHOD_NOTIMPL_P(m)) return -1;
  if (!inherit && found != c) return -1;
  return MRB_METHOD_VISIBILITY(m);
}

/* 15.2.2.4.34 */
/*
 *  call-seq:
 *     mod.method_defined?(symbol, inherit=true)    -> true or false
 *
 *  Returns `true` if the named method is defined by
 *  _mod_.  If _inherit_ is set, the lookup will also search _mod_'s
 *  ancestors. Public and protected methods are matched.
 *
 *     module A
 *       def method1()  end
 *     end
 *     class B
 *       def method2()  end
 *     end
 *     class C < B
 *       include A
 *       def method3()  end
 *     end
 *
 *     A.method_defined? :method1           #=> true
 *     C.method_defined? "method1"          #=> true
 *     C.method_defined? "method2"          #=> true
 *     C.method_defined? "method2", true    #=> true
 *     C.method_defined? "method2", false   #=> false
 *     C.method_defined? "method3"          #=> true
 *     C.method_defined? "method4"          #=> false
 */

static mrb_value
mrb_mod_method_defined(mrb_state *mrb, mrb_value mod)
{
  int vis = mrb_mod_method_visibility(mrb, mod);
  return mrb_bool_value(vis == MRB_METHOD_PUBLIC_FL || vis == MRB_METHOD_PROTECTED_FL);
}

void
mrb_method_added(mrb_state *mrb, struct RClass *c, mrb_sym mid)
{
  mrb_sym added;
  mrb_value recv = mrb_obj_value(c);

  if (c->tt == MRB_TT_SCLASS) {
    added = MRB_SYM(singleton_method_added);
    recv = mrb_iv_get(mrb, recv, MRB_SYM(__attached__));
  }
  else {
    added = MRB_SYM(method_added);
  }
  if (!mrb_func_basic_p(mrb, recv, added, mrb_do_nothing)) {
    mrb_value sym = mrb_symbol_value(mid);
    mrb_funcall_argv(mrb, recv, added, 1, &sym);
  }
}

/* The body Module#define_method is given, as a method body: the Proc
   argument or the block, copied and made strict. */
static struct RProc*
define_method_proc(mrb_state *mrb, mrb_sym *mid)
{
  mrb_value proc = mrb_undef_value();
  mrb_value blk;

  mrb_get_args(mrb, "n|o&", mid, &proc, &blk);
  switch (mrb_type(proc)) {
    case MRB_TT_PROC:
      blk = proc;
      break;
    case MRB_TT_UNDEF:
      /* ignored */
      break;
    default:
      mrb_raisef(mrb, E_TYPE_ERROR, "wrong argument type %T (expected Proc)", proc);
      break;
  }
  if (mrb_nil_p(blk)) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "no block given");
  }
#ifdef MRB_USE_REFINEMENTS
  /* refused as CRuby refuses it, where a method made from such a proc would
     drop its refinements; the copy below would keep them, but the two agree
     on what a program may write */
  if (mrb_proc_refined_p(mrb, mrb_proc_ptr(blk))) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "can't define a method from a Proc with refinements");
  }
#endif
  struct RProc *p = MRB_OBJ_ALLOC(mrb, MRB_TT_PROC, mrb->proc_class);
  mrb_proc_copy(mrb, p, mrb_proc_ptr(blk));
  p->flags |= MRB_PROC_STRICT;
  return p;
}

/* Defines `m` as `mid` on `c` the way Module#define_method does once it has
   a body: with the visibility the caller's scope gives it, so that a
   `private` or `module_function` written in the class body reaches it as it
   would a `def` there, and announced through method_added. */
void
mrb_mod_define_method_scoped(mrb_state *mrb, struct RClass *c, mrb_sym mid, mrb_method_t m)
{
  mrb_bool modfunc;
  int vis = caller_scope_visibility(mrb, c, &modfunc);

  MRB_METHOD_SET_VISIBILITY(m, vis);
  mrb_define_method_raw(mrb, c, mid, m);
  mrb_method_added(mrb, c, mid);
  if (modfunc) {
    /* the copy is made of what the name now resolves to, as the copy
       `module_function :name` makes is */
    define_modfunc_copy(mrb, c, mid, mrb_method_search(mrb, c, mid));
    mrb_method_added(mrb, c->c, mid);
  }
}

mrb_value
mrb_mod_define_method_m(mrb_state *mrb, struct RClass *c)
{
  mrb_sym mid;
  struct RProc *p = define_method_proc(mrb, &mid);
  mrb_method_t m;

  MRB_METHOD_FROM_PROC(m, p);
  mrb_mod_define_method_scoped(mrb, c, mid, m);
  return mrb_symbol_value(mid);
}

static mrb_value
mod_define_method(mrb_state *mrb, mrb_value self)
{
  return mrb_mod_define_method_m(mrb, mrb_class_ptr(self));
}

static mrb_value
top_define_method(mrb_state *mrb, mrb_value self)
{
  mrb_sym mid;
  struct RProc *p = define_method_proc(mrb, &mid);
  mrb_method_t m;

  MRB_METHOD_FROM_PROC(m, p);
  MRB_METHOD_SET_VISIBILITY(m, MRB_METHOD_PRIVATE_FL);
  mrb_define_method_raw(mrb, mrb->object_class, mid, m);
  mrb_method_added(mrb, mrb->object_class, mid);
  return mrb_symbol_value(mid);
}

mrb_value
mrb_mod_eqq(mrb_state *mrb, mrb_value mod)
{
  mrb_value obj = mrb_get_arg1(mrb);
  mrb_bool eqq = mrb_obj_is_kind_of(mrb, obj, mrb_class_ptr(mod));

  return mrb_bool_value(eqq);
}

static int
share_svar_i(mrb_state *mrb, mrb_sym mid, mrb_method_t m, void *data)
{
  if (MRB_METHOD_PROC_P(m) && !MRB_METHOD_UNDEF_P(m)) {
    struct RProc *p = (struct RProc*)MRB_METHOD_PROC(m);
    if (!MRB_PROC_CFUNC_P(p) && !MRB_PROC_ALIAS_P(p)) p->flags |= MRB_PROC_SHARE_SVAR;
  }
  return 0;
}

/* For mrblib. The methods the module has so far take the special variables,
   `$~` that is, of their caller, as the C functions of CRuby do. */
static mrb_value
mrb_mod_share_svar(mrb_state *mrb, mrb_value mod)
{
  mrb_mt_foreach(mrb, mrb_class_ptr(mod), share_svar_i, NULL);
  return mrb_nil_value();
}

static mrb_value
mrb_mod_module_function(mrb_state *mrb, mrb_value mod)
{
  const mrb_value *argv;
  mrb_int argc;

  mrb_check_type(mrb, mod, MRB_TT_MODULE);

  mrb_get_args(mrb, "*", &argv, &argc);
  if (argc == 0) {
    /* toggle mode: subsequent defs become private instance + public module
       methods. Mark the enclosing scope; mrb_define_method_raw acts on it. */
    mrb_callinfo *ci;
    struct REnv *e;
    find_visibility_scope(mrb, NULL, 1, &ci, &e);
    vis_scope_persist(mrb, &ci, &e, MRB_METHOD_PRIVATE_FL >> 25);
    if (e) {
      MRB_ENV_SET_VISIBILITY(e, MRB_METHOD_PRIVATE_FL >> 25);
      MRB_ENV_SET_MODFUNC(e);
    }
    else {
      MRB_CI_SET_VISIBILITY(ci, MRB_METHOD_PRIVATE_FL >> 25);
      MRB_CI_SET_MODFUNC(ci);
    }
    return mrb_nil_value();
  }

  struct RClass *rclass = mrb_class_ptr(mod);
  int ai = mrb_gc_arena_save(mrb);
  for (int i=0; i<argc; i++) {
    /* a Symbol or a String, as in CRuby */
    mrb_sym mid = mrb_obj_to_sym(mrb, argv[i]);
    mrb_method_t m = mrb_method_search(mrb, rclass, mid);

    prepare_singleton_class(mrb, (struct RBasic*)rclass);
    MRB_METHOD_SET_VISIBILITY(m, MRB_METHOD_PUBLIC_FL);
    mrb_define_method_raw(mrb, rclass->c, mid, m);
    /* the instance method copy turns private, as the no-argument form does */
    MRB_METHOD_SET_VISIBILITY(m, MRB_METHOD_PRIVATE_FL);
    mrb_define_method_raw(mrb, rclass, mid, m);
    mrb_method_added(mrb, rclass->c, mid);
    mrb_gc_arena_restore(mrb, ai);
  }

  return visibility_result(mrb, argv, argc);
}

/* `copy` is the object the cloned singleton class is for */
static struct RClass*
mrb_singleton_class_clone(mrb_state *mrb, mrb_value obj, mrb_value copy)
{
  struct RClass *klass = mrb_basic_ptr(obj)->c;

  if (klass->tt != MRB_TT_SCLASS)
    return klass;
  else {
    /* copy singleton(unnamed) class */
    struct RClass *clone = (struct RClass*)mrb_obj_alloc(mrb, klass->tt, mrb->class_class);

    switch (mrb_type(obj)) {
    case MRB_TT_CLASS:
    case MRB_TT_SCLASS:
      break;
    default:
      clone->c = mrb_singleton_class_clone(mrb, mrb_obj_value(klass), mrb_obj_value(clone));
      break;
    }
    clone->super = klass->super;
    if (klass->iv) {
      mrb_iv_copy(mrb, mrb_obj_value(clone), mrb_obj_value(klass));
      mrb_const_flags_copy(mrb, clone, klass);
      mrb_obj_iv_set(mrb, (struct RObject*)clone, MRB_SYM(__attached__), copy);
    }
    if (klass->mt) {
      clone->mt = mt_copy(mrb, klass->mt);
    }
    else {
      clone->mt = mt_new(mrb);
    }
    clone->tt = MRB_TT_SCLASS;
    return clone;
  }
}

static void
copy_class(mrb_state *mrb, mrb_value dst, mrb_value src)
{
  struct RClass *dc = mrb_class_ptr(dst);
  struct RClass *sc = mrb_class_ptr(src);
  /* if the origin is not the same as the class, then the origin and
     the current class need to be copied */
  if (sc->flags & MRB_FL_CLASS_IS_PREPENDED) {
    struct RClass *c0 = sc->super;
    struct RClass *c1 = dc;

    /* copy prepended iclasses */
    while (!(c0->flags & MRB_FL_CLASS_IS_ORIGIN)) {
      c1->super = mrb_class_ptr(mrb_obj_dup(mrb, mrb_obj_value(c0)));
      c1 = c1->super;
      c0 = c0->super;
    }
    c1->super = mrb_class_ptr(mrb_obj_dup(mrb, mrb_obj_value(c0)));
    c1->super->flags |= MRB_FL_CLASS_IS_ORIGIN;
  }
  if (sc->mt) {
    if (sc->tt == MRB_TT_ICLASS && !(sc->flags & MRB_FL_CLASS_IS_ORIGIN)) {
      dc->mt = sc->mt;
    }
    else {
      dc->mt = mt_copy(mrb, sc->mt);
    }
  }
  dc->super = sc->super;
  dc->flags = sc->flags;
  dc->frozen = 0;
}

/* 15.3.1.3.16 */
mrb_value mrb_obj_init_copy(mrb_state *mrb, mrb_value self);
mrb_value mrb_obj_init_dup(mrb_state *mrb, mrb_value self);
mrb_value mrb_obj_init_clone(mrb_state *mrb, mrb_value self);

static void
init_copy(mrb_state *mrb, mrb_value dest, mrb_value obj, mrb_sym hook, mrb_func_t basic, mrb_value freeze)
{
  mrb_assert((mrb_type(dest) == mrb_type(obj)));
  switch (mrb_unboxed_type(obj)) {
    case MRB_TT_ICLASS:
      copy_class(mrb, dest, obj);
      return;
    case MRB_TT_CLASS:
    case MRB_TT_MODULE:
      copy_class(mrb, dest, obj);
      mrb_iv_copy(mrb, dest, obj);
      mrb_const_flags_copy(mrb, mrb_class_ptr(dest), mrb_class_ptr(obj));
      mrb_iv_remove(mrb, dest, MRB_SYM(__classname__));
      break;
    case MRB_TT_OBJECT:
    case MRB_TT_SCLASS:
    case MRB_TT_HASH:
    case MRB_TT_CDATA:
      mrb_iv_copy(mrb, dest, obj);
      break;
    case MRB_TT_EXCEPTION:
      {
        struct RException *d = mrb_exc_ptr(dest);
        struct RException *s = mrb_exc_ptr(obj);

        mrb_iv_copy(mrb, dest, obj);
        /* the message and the backtrace live outside the instance variables */
        d->mesg = s->mesg;
        d->backtrace = s->backtrace;
        if (d->mesg) mrb_field_write_barrier(mrb, (struct RBasic*)d, d->mesg);
        if (d->backtrace) mrb_field_write_barrier(mrb, (struct RBasic*)d, d->backtrace);
      }
      break;
    case MRB_TT_ISTRUCT:
      mrb_istruct_copy(dest, obj);
      break;
    default:
      break;
  }
  if (!mrb_obj_iv_slot_p(mrb_unboxed_type(obj))) {
    /* a String, Array, Range, ... keeps its instance variables in a side
       table; the copy takes them as an Object's copy does */
    mrb_iv_copy(mrb, dest, obj);
  }
  /* `hook` is initialize_dup or initialize_clone. Kernel's calls
     initialize_copy; it is passed over when nothing overrides it. `freeze`
     is the keyword to hand to the hook, or nil for none. */
  if (!mrb_func_basic_p(mrb, dest, hook, basic)) {
    if (mrb_nil_p(freeze)) {
      mrb_funcall_argv(mrb, dest, hook, 1, &obj);
    }
    else {
      mrb_value kdict = mrb_hash_new_capa(mrb, 1);
      mrb_hash_set(mrb, kdict, mrb_symbol_value(MRB_SYM(freeze)), freeze);
      mrb_funcall_kw(mrb, dest, hook, 1, &obj, kdict);
    }
  }
  else if (!mrb_func_basic_p(mrb, dest, MRB_SYM(initialize_copy), mrb_obj_init_copy)) {
    mrb_funcall_argv(mrb, dest, MRB_SYM(initialize_copy), 1, &obj);
  }
}

/* A number is its own copy. One that does not fit in an mrb_value is boxed in
   an object, but that must not make a difference. */
static mrb_bool
copy_is_self_p(mrb_value obj)
{
  switch (mrb_type(obj)) {
  case MRB_TT_INTEGER:
  case MRB_TT_FLOAT:
  case MRB_TT_BIGINT:
  case MRB_TT_RATIONAL:
  case MRB_TT_COMPLEX:
    return TRUE;
  default:
    return mrb_immediate_p(obj);
  }
}

/* A module's dup keeps its singleton methods, as clone does. They are given
   to the copy here, and not before the hooks are called, so that dup does not
   run a hook which is itself a singleton method of the original. */
static mrb_value
mrb_mod_init_copy(mrb_state *mrb, mrb_value self)
{
  mrb_value orig = mrb_get_arg1(mrb);
  mrb_obj_init_copy(mrb, self);
  if (mrb_obj_equal(mrb, self, orig)) return self;

  struct RBasic *p = mrb_basic_ptr(self);
  if (p->c->tt != MRB_TT_SCLASS) {
    mrb_check_frozen(mrb, p);
    p->c = mrb_singleton_class_clone(mrb, orig, self);
    mrb_field_write_barrier(mrb, p, (struct RBasic*)p->c);
  }
  return self;
}

static mrb_value
obj_clone(mrb_state *mrb, mrb_value self, mrb_value freeze)
{
  if (copy_is_self_p(self)) {
    if (mrb_false_p(freeze)) {
      mrb_raisef(mrb, E_ARGUMENT_ERROR, "can't unfreeze %T", self);
    }
    return self;
  }
  if (mrb_sclass_p(self)) {
    mrb_raise(mrb, E_TYPE_ERROR, "can't clone singleton class");
  }
  struct RObject *p = (struct RObject*)mrb_obj_alloc(mrb, mrb_unboxed_type(self), mrb_obj_class(mrb, self));
  p->c = mrb_singleton_class_clone(mrb, self, mrb_obj_value(p));
  mrb_field_write_barrier(mrb, (struct RBasic*)p, (struct RBasic*)p->c);

  mrb_value clone = mrb_obj_value(p);
  init_copy(mrb, clone, self, MRB_SYM(initialize_clone), mrb_obj_init_clone, freeze);
  /* the hook may have frozen the copy itself */
  if (mrb_nil_p(freeze) ? mrb_obj_ptr(self)->frozen : mrb_true_p(freeze)) {
    /* with its singleton class */
    mrb_obj_freeze(mrb, clone);
  }

  return clone;
}

/* `freeze:` of clone and initialize_clone is true, false or nil, or not given */
void
mrb_clone_freeze_check(mrb_state *mrb, mrb_value freeze)
{
  if (mrb_undef_p(freeze) || mrb_nil_p(freeze) || mrb_true_p(freeze) || mrb_false_p(freeze)) return;
  mrb_raisef(mrb, E_ARGUMENT_ERROR, "unexpected value for freeze: %T", freeze);
}

/* 15.3.1.3.8  */
/*
 *  call-seq:
 *     obj.clone(freeze: nil) -> an_object
 *
 *  Produces a shallow copy of *obj*---the instance variables of
 *  *obj* are copied, but not the objects they reference. Copies
 *  the frozen state of *obj*, unless `freeze:` is true or false,
 *  which makes a copy that is frozen or not. See also the discussion
 *  under `Object#dup`.
 *
 *     class Klass
 *        attr_accessor :str
 *     end
 *     s1 = Klass.new      #=> #<Klass:0x401b3a38>
 *     s1.str = "Hello"    #=> "Hello"
 *     s2 = s1.clone       #=> #<Klass:0x401b3998 @str="Hello">
 *     s2.str[1,4] = "i"   #=> "i"
 *     s1.inspect          #=> "#<Klass:0x401b3a38 @str=\"Hi\">"
 *     s2.inspect          #=> "#<Klass:0x401b3998 @str=\"Hi\">"
 *
 *  This method may have class-specific behavior.  If so, that
 *  behavior will be documented under the #`initialize_copy` method of
 *  the class.
 *
 *  Some Class(True False Nil Symbol Integer Float) Object  cannot clone.
 */
mrb_value
mrb_obj_clone_m(mrb_state *mrb, mrb_value self)
{
  mrb_value freeze = mrb_nil_value();
  if (mrb->c->ci->kw || mrb_get_argc(mrb) > 0) {
    mrb_sym name = MRB_SYM(freeze);
    const mrb_kwargs kw = {1, 0, &name, &freeze, NULL};
    mrb_get_args(mrb, ":", &kw);
    mrb_clone_freeze_check(mrb, freeze);
    if (mrb_undef_p(freeze)) freeze = mrb_nil_value();
  }
  return obj_clone(mrb, self, freeze);
}

/*
 * Creates a shallow copy of the given object `self`.
 *
 * This function performs a shallow copy, meaning instance variables are copied,
 * but the objects they refer to are not duplicated. The frozen state of the
 * original object is also copied to the clone. If the object has a singleton
 * class, that singleton class is also cloned and associated with the new object.
 * After the new object is created and its basic state is copied, its
 * `initialize_copy` method is called with the original object as an argument,
 * allowing for class-specific adjustments to the cloning process.
 *
 * @param mrb The mruby state.
 * @param self The `mrb_value` object to clone.
 * @return A new `mrb_value` which is a clone of `self`.
 * @raise TypeError if `self` is an immediate value (e.g., Fixnum, Symbol in some
 *                  configurations) or if `self` is a singleton class itself, as these
 *                  cannot be cloned.
 * @sideeffect
 *   1. Allocates a new object on the mruby heap.
 *   2. Copies instance variables from `self` to the new object.
 *   3. If `self` has a singleton class, it is cloned and assigned to the new object.
 *      This involves further allocations and setup for the new singleton class.
 *   4. The `frozen` state of `self` is propagated to the clone.
 *   5. Calls the `initialize_copy` method on the newly created clone, passing `self`
 *      as an argument. This method can have arbitrary side effects.
 */
MRB_API mrb_value
mrb_obj_clone(mrb_state *mrb, mrb_value self)
{
  return obj_clone(mrb, self, mrb_nil_value());
}

/* 15.3.1.3.9  */
/*
 *  call-seq:
 *     obj.dup -> an_object
 *
 *  Produces a shallow copy of *obj*---the instance variables of
 *  *obj* are copied, but not the objects they reference.
 *  `dup` copies the frozen state of *obj*. See also
 *  the discussion under `Object#clone`. In general,
 *  `clone` and `dup` may have different semantics
 *  in descendant classes. While `clone` is used to duplicate
 *  an object, including its internal state, `dup` typically
 *  uses the class of the descendant object to create the new instance.
 *
 *  This method may have class-specific behavior.  If so, that
 *  behavior will be documented under the #`initialize_copy` method of
 *  the class.
 */

/*
 * Creates a shallow copy of the given object `obj`.
 *
 * This function performs a shallow copy, meaning instance variables are copied,
 * but the objects they refer to are not duplicated. Unlike `mrb_obj_clone`,
 * `mrb_obj_dup` does *not* copy the frozen state of the original object; the
 * duplicated object is always unfrozen. Also, it does not copy the singleton class.
 * After the new object is created and its basic state is copied, its
 * `initialize_copy` method is called with the original object as an argument.
 *
 * @param mrb The mruby state.
 * @param obj The `mrb_value` object to duplicate.
 * @return A new `mrb_value` which is a duplicate of `obj`.
 * @raise TypeError if `obj` is an immediate value (e.g., Fixnum, Symbol in some
 *                  configurations) or if `obj` is a singleton class itself, as these
 *                  cannot be duplicated.
 * @sideeffect
 *   1. Allocates a new object on the mruby heap with the same class as `obj`.
 *   2. Copies instance variables from `obj` to the new object.
 *   3. The new object is *not* frozen, regardless of `obj`'s frozen state.
 *   4. The singleton class of `obj` (if any) is *not* copied.
 *   5. Calls the `initialize_copy` method on the newly created duplicate, passing `obj`
 *      as an argument. This method can have arbitrary side effects.
 */
MRB_API mrb_value
mrb_obj_dup(mrb_state *mrb, mrb_value obj)
{
  if (copy_is_self_p(obj)) {
    return obj;
  }
  if (mrb_sclass_p(obj)) {
    mrb_raise(mrb, E_TYPE_ERROR, "can't dup singleton class");
  }

  struct RBasic *p = mrb_obj_alloc(mrb, mrb_type(obj), mrb_obj_class(mrb, obj));
  mrb_value dup = mrb_obj_value(p);
  init_copy(mrb, dup, obj, MRB_SYM(initialize_dup), mrb_obj_init_dup, mrb_nil_value());

  return dup;
}

/* implementation of __id__ */
mrb_value mrb_obj_id_m(mrb_state *mrb, mrb_value self);

mrb_noreturn void
mrb_method_missing(mrb_state *mrb, mrb_sym name, mrb_value self, mrb_value args)
{
  mrb_no_method_error_recv(mrb, name, self, args, "undefined method '%n' for %T", name, self);
}

/* 15.3.1.3.30 */
/*
 *  call-seq:
 *     obj.method_missing(symbol [, *args] )   -> result
 *
 *  Invoked by Ruby when *obj* is sent a message it cannot handle.
 *  *symbol* is the symbol for the method called, and *args*
 *  are any arguments that were passed to it. By default, the interpreter
 *  raises an error when this method is called. However, it is possible
 *  to override the method to provide more dynamic behavior.
 *  If it is decided that a particular method should not be handled, then
 *  *super* should be called, so that ancestors can pick up the
 *  missing method.
 *  The example below creates
 *  a class `Roman`, which responds to methods with names
 *  consisting of roman numerals, returning the corresponding integer
 *  values.
 *
 *     class Roman
 *       def romanToInt(str)
 *         # ...
 *       end
 *       def method_missing(sym)
 *         str = sym.to_s
 *         romanToInt(str)
 *       end
 *     end
 *
 *     r = Roman.new
 *     r.iv      #=> 4
 *     r.xxiii   #=> 23
 *     r.mm      #=> 2000
 */
mrb_value
mrb_obj_missing(mrb_state *mrb, mrb_value mod)
{
  mrb_sym name;
  const mrb_value *a;
  mrb_int alen;

  mrb->c->ci->mid = 0;
  mrb_get_args(mrb, "n*!", &name, &a, &alen);
  mrb_value args = mrb_ary_new_from_values(mrb, alen, a);

  /* A `method_missing` that calls `super` may have been given a method that
     is there, but that its visibility keeps out of reach. */
  struct RClass *c = mrb_class(mrb, mod);
  mrb_method_t m = mrb_vm_find_method(mrb, c, &c, name);
  if (!MRB_METHOD_UNDEF_P(m) && MRB_METHOD_VISIBILITY(m) != MRB_METHOD_PUBLIC_FL) {
    mrb_no_method_error_recv(mrb, name, mod, args, "%s method '%n' called for %T",
                             (m.flags & MRB_METHOD_PRIVATE_FL) ? "private" : "protected", name, mod);
  }
  mrb_method_missing(mrb, name, mod, args);
  /* not reached */
  return mrb_nil_value();
}

static mrb_value
inspect_main(mrb_state *mrb, mrb_value mod)
{
  return mrb_str_new_lit(mrb, "main");
}

static const mrb_code new_iseq[] = {
  OP_ENTER, 0x0, 0x10, 0x3,  // 000 OP_ENTER     0:0:1:0:0:1:1
  OP_SSEND, 4, 0, 0,         // 004 OP_SSEND     R4  :allocate  n=0
  OP_MOVE, 0, 4,             // 008 OP_MOVE      R0  R4
  OP_MOVE, 4, 3,             // 011 OP_MOVE      R4  R3         ; &
  OP_MOVE, 3, 2,             // 014 OP_MOVE      R3  R2         ; **
  OP_MOVE, 2, 1,             // 017 OP_MOVE      R2  R1         ; *
  OP_SSENDB, 1, 1, 255,      // 020 OP_SSENDB    R1  :initialize n=*|nk=*
  OP_RETURN, 0               // 024 OP_RETURN    R0
};

MRB_PRESYM_DEFINE_VAR_AND_INITER(new_syms, 2, MRB_SYM(allocate), MRB_SYM(initialize))

static const mrb_irep new_irep = {
  4, 6, 0, MRB_IREP_STATIC,
  new_iseq, NULL, new_syms, NULL, NULL, NULL,
  sizeof(new_iseq), 0, 2, 0, 0,
};

mrb_alignas(8)
static const struct RProc new_proc = {
  NULL, MRB_TT_PROC, MRB_GC_RED, MRB_OBJ_IS_FROZEN, MRB_PROC_SCOPE | MRB_PROC_STRICT,
  { &new_irep }, NULL, { NULL }
};

static void
init_class_new(mrb_state *mrb, struct RClass *cls)
{
  mrb_method_t m;

  MRB_PRESYM_INIT_SYMBOLS(mrb, new_syms);
  MRB_METHOD_FROM_PROC(m, &new_proc);
  mrb_define_method_raw(mrb, cls, MRB_SYM(new), m);
}

static const mrb_code neq_iseq[] = {
  OP_ENTER, 0x4, 0, 0,       // 000 OP_ENTER     1:0:0:0:0:0:0
  OP_EQ, 0,                  // 004 OP_EQ        R0  (R1)
  OP_JMPNOT, 0, 0, 5,        // 006 OP_JMPNOT    R0  015
  OP_LOADFALSE, 0,               // 010 OP_LOADFALSE     R0  (false)
  OP_JMP, 0, 2,              // 012 OP_JMP       017
  OP_LOADTRUE, 0,               // 015 OP_LOADTRUE     R0  (true)
  OP_RETURN, 0               // 017 OP_RETURN    R0
};

static const mrb_irep neq_irep = {
  4, 6, 0, MRB_IREP_STATIC,
  neq_iseq, NULL, NULL, NULL, NULL, NULL,
  sizeof(neq_iseq), 0, 2, 0, 0,
};

mrb_alignas(8)
static const struct RProc neq_proc = {
  NULL, MRB_TT_PROC, MRB_GC_RED, MRB_OBJ_IS_FROZEN, MRB_PROC_SCOPE | MRB_PROC_STRICT,
  { &neq_irep }, NULL, { NULL }
};

/* ---------------------------*/
static const mrb_mt_entry bob_rom_entries[] = {
  MRB_MT_ENTRY(mrb_obj_equal_m,       MRB_OPSYM(eq),                       MRB_ARGS_REQ(1)),                                   /* 15.3.1.3.1  */
  MRB_MT_ENTRY(mrb_bob_not,           MRB_OPSYM(not),                      MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_obj_id_m,          MRB_SYM(__id__),                     MRB_ARGS_NONE()),                                   /* 15.3.1.3.4  */
  MRB_MT_ENTRY(mrb_f_send,            MRB_SYM(__send__),                   MRB_ARGS_REQ(1)|MRB_ARGS_REST()|MRB_ARGS_BLOCK()),  /* 15.3.1.3.5  */
  MRB_MT_ENTRY(mrb_f_public_send,     MRB_SYM(__public_send),              MRB_ARGS_REQ(1)|MRB_ARGS_REST()|MRB_ARGS_BLOCK()),  /* internal: what &:sym calls */
  MRB_MT_ENTRY(mrb_obj_equal_m,       MRB_SYM_Q(equal),                    MRB_ARGS_REQ(1)),                                   /* 15.3.1.3.11 */
  MRB_MT_ENTRY(mrb_do_nothing,        MRB_SYM(initialize),                 MRB_ARGS_NONE() | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_obj_instance_eval, MRB_SYM(instance_eval),              MRB_ARGS_OPT(1)|MRB_ARGS_BLOCK()),                  /* 15.3.1.3.18 */
  MRB_MT_ENTRY(mrb_obj_missing,       MRB_SYM(method_missing),             MRB_ARGS_ANY() | MRB_MT_PRIVATE),                   /* 15.3.1.3.30 */
  MRB_MT_ENTRY(mrb_do_nothing,        MRB_SYM(singleton_method_added),     MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_do_nothing,        MRB_SYM(singleton_method_removed),   MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_do_nothing,        MRB_SYM(singleton_method_undefined), MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
};

static const mrb_mt_entry cls_rom_entries[] = {
  MRB_MT_ENTRY(mrb_instance_alloc,   MRB_SYM(allocate),   MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_do_nothing,       MRB_SYM(inherited),  MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_class_initialize, MRB_SYM(initialize), MRB_ARGS_OPT(1) | MRB_MT_PRIVATE),  /* 15.2.3.3.1 */
  MRB_MT_ENTRY(mrb_class_superclass, MRB_SYM(superclass), MRB_ARGS_NONE()),                   /* 15.2.3.3.4 */
};

static const mrb_mt_entry mod_rom_entries[] = {
  MRB_MT_ENTRY(mrb_mod_eqq,             MRB_OPSYM(eqq),            MRB_ARGS_REQ(1)),                   /* 15.2.2.4.7 */
  MRB_MT_ENTRY(mrb_mod_alias,           MRB_SYM(alias_method),     MRB_ARGS_ANY()),                    /* 15.2.2.4.8 */
  MRB_MT_ENTRY(mrb_mod_ancestors,       MRB_SYM(ancestors),        MRB_ARGS_NONE()),                   /* 15.2.2.4.9 */
  MRB_MT_ENTRY(mrb_mod_attr_accessor,   MRB_SYM(attr_accessor),    MRB_ARGS_ANY()),                    /* 15.2.2.4.12 */
  MRB_MT_ENTRY(mrb_mod_attr_reader,     MRB_SYM(attr_reader),      MRB_ARGS_ANY()),                    /* 15.2.2.4.13 */
  MRB_MT_ENTRY(mrb_mod_attr_writer,     MRB_SYM(attr_writer),      MRB_ARGS_ANY()),                    /* 15.2.2.4.14 */
  MRB_MT_ENTRY(mrb_mod_autoload,        MRB_SYM(autoload),         MRB_ARGS_REQ(2)),
  MRB_MT_ENTRY(mrb_mod_autoload_p,      MRB_SYM_Q(autoload),       MRB_ARGS_ARG(1,1)),
  MRB_MT_ENTRY(mrb_mod_module_eval,     MRB_SYM(class_eval),       MRB_ARGS_ANY()),                    /* 15.2.2.4.15 */
  MRB_MT_ENTRY(mrb_do_nothing,          MRB_SYM(const_added),      MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_mod_const_defined,   MRB_SYM_Q(const_defined),  MRB_ARGS_ARG(1,1)),                 /* 15.2.2.4.20 */
  MRB_MT_ENTRY(mrb_mod_const_get,       MRB_SYM(const_get),        MRB_ARGS_ARG(1,1)),                 /* 15.2.2.4.21 */
  MRB_MT_ENTRY(mrb_mod_const_missing,   MRB_SYM(const_missing),    MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(mrb_mod_const_set,       MRB_SYM(const_set),        MRB_ARGS_REQ(2)),                   /* 15.2.2.4.23 */
  MRB_MT_ENTRY(mod_define_method,       MRB_SYM(define_method),    MRB_ARGS_ARG(1,1)),
  MRB_MT_ENTRY(mrb_mod_deprecate_constant, MRB_SYM(deprecate_constant), MRB_ARGS_ANY()),
  MRB_MT_ENTRY(mrb_mod_init_copy,       MRB_SYM(initialize_copy),  MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_do_nothing,          MRB_SYM(extended),         MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),  /* 15.2.2.4.26 */
  MRB_MT_ENTRY(mrb_mod_extend_object,   MRB_SYM(extend_object),    MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_mod_append_features, MRB_SYM(append_features),  MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_mod_prepend_features, MRB_SYM(prepend_features), MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_mod_include,         MRB_SYM(include),          MRB_ARGS_REQ(1)|MRB_ARGS_REST()),  /* 15.2.2.4.27 */
  MRB_MT_ENTRY(mrb_mod_include_p,       MRB_SYM_Q(include),        MRB_ARGS_REQ(1)),                   /* 15.2.2.4.28 */
  MRB_MT_ENTRY(mrb_do_nothing,          MRB_SYM(included),         MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),  /* 15.2.2.4.29 */
  MRB_MT_ENTRY(mrb_mod_initialize,      MRB_SYM(initialize),       MRB_ARGS_NONE() | MRB_MT_PRIVATE),  /* 15.2.2.4.31 */
  MRB_MT_ENTRY(mrb_mod_to_s,            MRB_SYM(inspect),          MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_do_nothing,          MRB_SYM(method_added),     MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_do_nothing,          MRB_SYM(method_removed),   MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_mod_method_defined,  MRB_SYM_Q(method_defined), MRB_ARGS_ARG(1,1)),                 /* 15.2.2.4.34 */
  MRB_MT_ENTRY(mrb_do_nothing,          MRB_SYM(method_undefined), MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_mod_module_eval,     MRB_SYM(module_eval),      MRB_ARGS_ANY()),                    /* 15.2.2.4.35 */
  MRB_MT_ENTRY(mrb_mod_module_function, MRB_SYM(module_function),  MRB_ARGS_ANY() | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_mod_prepend,         MRB_SYM(prepend),          MRB_ARGS_REQ(1)|MRB_ARGS_REST()),
  MRB_MT_ENTRY(mrb_do_nothing,          MRB_SYM(prepended),        MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),
  MRB_MT_ENTRY(mrb_mod_private,         MRB_SYM(private),          MRB_ARGS_ANY() | MRB_MT_PRIVATE),   /* 15.2.2.4.36 */
  MRB_MT_ENTRY(mrb_mod_private_class_method, MRB_SYM(private_class_method), MRB_ARGS_ANY()),
  MRB_MT_ENTRY(mrb_mod_private_constant, MRB_SYM(private_constant), MRB_ARGS_ANY()),
  MRB_MT_ENTRY(mrb_mod_protected,       MRB_SYM(protected),        MRB_ARGS_ANY() | MRB_MT_PRIVATE),   /* 15.2.2.4.37 */
  MRB_MT_ENTRY(mrb_mod_public,          MRB_SYM(public),           MRB_ARGS_ANY() | MRB_MT_PRIVATE),   /* 15.2.2.4.38 */
  MRB_MT_ENTRY(mrb_mod_public_class_method, MRB_SYM(public_class_method), MRB_ARGS_ANY()),
  MRB_MT_ENTRY(mrb_mod_public_constant, MRB_SYM(public_constant), MRB_ARGS_ANY()),
  MRB_MT_ENTRY(mrb_mod_remove_const,    MRB_SYM(remove_const),     MRB_ARGS_REQ(1) | MRB_MT_PRIVATE),  /* 15.2.2.4.40 */
  MRB_MT_ENTRY(mrb_mod_share_svar,      MRB_SYM(__share_svar),     MRB_ARGS_NONE() | MRB_MT_PRIVATE),   /* internal */
  MRB_MT_ENTRY(mrb_mod_to_s,            MRB_SYM(to_s),             MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_mod_undef,           MRB_SYM(undef_method),     MRB_ARGS_ANY()),                    /* 15.2.2.4.41 */
};

void
mrb_init_class(mrb_state *mrb)
{
  struct RClass *bob;           /* BasicObject */
  struct RClass *obj;           /* Object */
  struct RClass *mod;           /* Module */
  struct RClass *cls;           /* Class */

  /* boot class hierarchy */
  bob = boot_defclass(mrb, 0, MRB_TT_OBJECT);
  obj = boot_defclass(mrb, bob, MRB_TT_OBJECT); mrb->object_class = obj;
  mod = boot_defclass(mrb, obj, MRB_TT_MODULE); mrb->module_class = mod;/* obj -> mod */
  cls = boot_defclass(mrb, mod, MRB_TT_CLASS);  mrb->class_class = cls; /* obj -> cls */

  /* fix-up loose ends */
  bob->c = obj->c = mod->c = cls->c = cls;
  make_metaclass(mrb, bob);
  make_metaclass(mrb, obj);
  make_metaclass(mrb, mod);
  make_metaclass(mrb, cls);

  /* name basic classes */
  mrb_define_const_id(mrb, bob, MRB_SYM(BasicObject), mrb_obj_value(bob));
  mrb_define_const_id(mrb, obj, MRB_SYM(BasicObject), mrb_obj_value(bob));
  mrb_define_const_id(mrb, obj, MRB_SYM(Object),      mrb_obj_value(obj));
  mrb_define_const_id(mrb, obj, MRB_SYM(Module),      mrb_obj_value(mod));
  mrb_define_const_id(mrb, obj, MRB_SYM(Class),       mrb_obj_value(cls));

  /* name each classes */
  mrb_class_name_class(mrb, NULL, bob, MRB_SYM(BasicObject));
  mrb_class_name_class(mrb, NULL, obj, MRB_SYM(Object)); /* 15.2.1 */
  mrb_class_name_class(mrb, NULL, mod, MRB_SYM(Module)); /* 15.2.2 */
  mrb_class_name_class(mrb, NULL, cls, MRB_SYM(Class));  /* 15.2.3 */

  MRB_MT_INIT_ROM(mrb, bob, bob_rom_entries);

  mrb_method_t m;
  MRB_METHOD_FROM_PROC(m, &neq_proc);
  mrb_define_method_raw(mrb, bob, MRB_OPSYM(neq), m);

  mrb_define_class_method_id(mrb, cls, MRB_SYM(new),                       mrb_class_new_class,      MRB_ARGS_OPT(1)|MRB_ARGS_BLOCK());
  MRB_MT_INIT_ROM(mrb, cls, cls_rom_entries);

  init_class_new(mrb, cls);

  MRB_MT_INIT_ROM(mrb, mod, mod_rom_entries);
  mrb_define_alias_id(mrb, mod, MRB_SYM(attr), MRB_SYM(attr_reader));                                                  /* 15.2.2.4.11 */

  mrb_undef_method_id(mrb, cls, MRB_SYM(module_function));

  mrb->top_self = MRB_OBJ_ALLOC(mrb, MRB_TT_OBJECT, mrb->object_class);
  mrb_define_singleton_method_id(mrb, mrb->top_self, MRB_SYM(inspect), inspect_main, MRB_ARGS_NONE());
  mrb_define_singleton_method_id(mrb, mrb->top_self, MRB_SYM(to_s), inspect_main, MRB_ARGS_NONE());
  mrb_define_singleton_method_id(mrb, mrb->top_self, MRB_SYM(define_method), top_define_method, MRB_ARGS_ARG(1,1));
  mrb_define_singleton_method_id(mrb, mrb->top_self, MRB_SYM(public), top_public, MRB_ARGS_ANY());
  mrb_define_singleton_method_id(mrb, mrb->top_self, MRB_SYM(private), top_private, MRB_ARGS_ANY());
  mrb_define_singleton_method_id(mrb, mrb->top_self, MRB_SYM(protected), top_protected, MRB_ARGS_ANY());
}
