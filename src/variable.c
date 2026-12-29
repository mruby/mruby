/*
** variable.c - mruby variables
**
** See Copyright Notice in mruby.h
*/

#include <mruby.h>
#include <mruby/array.h>
#include <mruby/class.h>
#include <mruby/data.h>
#include <mruby/debug.h>
#include <mruby/error.h>
#include <mruby/hash.h>
#include <mruby/proc.h>
#include <mruby/string.h>
#include <mruby/variable.h>
#include <mruby/khash.h>
#include <mruby/internal.h>

/* Instance variable table structure */
typedef struct iv_tbl {
  int size, alloc;
  mrb_value *ptr;
} iv_tbl;



/* Creates the instance variable table. */
static iv_tbl*
iv_new(mrb_state *mrb)
{
  iv_tbl *t;

  t = (iv_tbl*)mrb_malloc(mrb, sizeof(iv_tbl));
  t->size = 0;
  t->alloc = 0;
  t->ptr = NULL;

  return t;
}

static void iv_put(mrb_state *mrb, iv_tbl *t, mrb_sym sym, mrb_value val);

#define IV_INITIAL_SIZE 2

static void
iv_rehash(mrb_state *mrb, iv_tbl *t)
{
  int old_alloc = t->alloc;
  int new_alloc = old_alloc > 0 ? old_alloc << 1 : IV_INITIAL_SIZE;

  if (old_alloc == 0) {
    /* first-time init */
    t->ptr = (mrb_value*)mrb_calloc(mrb, new_alloc, sizeof(mrb_value)+sizeof(mrb_sym));
    t->alloc = new_alloc;
    return;
  }

  /* realloc may extend in place, avoiding malloc+memcpy+free */
  size_t new_size = (size_t)new_alloc * (sizeof(mrb_value) + sizeof(mrb_sym));
  t->ptr = (mrb_value*)mrb_realloc(mrb, t->ptr, new_size);

  /* move keys from old position to new position */
  mrb_sym *old_keys = (mrb_sym*)&t->ptr[old_alloc];
  mrb_sym *new_keys = (mrb_sym*)&t->ptr[new_alloc];
  memmove(new_keys, old_keys, sizeof(mrb_sym) * t->size);

  /* clear extended value region (where old keys were + new slots) */
  memset(&t->ptr[old_alloc], 0, sizeof(mrb_value) * (new_alloc - old_alloc));

  /* clear extended key region */
  memset(&new_keys[t->size], 0, sizeof(mrb_sym) * (new_alloc - t->size));

  t->alloc = new_alloc;
}

/* Branch-free binary search helper: returns the index where `target` should be inserted/found. */
static inline int
iv_bsearch_idx(mrb_sym *keys, int size, mrb_sym target) {
  if (size == 0) return 0;
  int n = size;
  mrb_sym *p = keys;
  /* While more than one element remains, halve the range each iteration */
  while (n > 1) {
    int half = n >> 1;
    MRB_MEM_PREFETCH(p + (half >> 1));
    MRB_MEM_PREFETCH(p + half + (half >> 1));
    mrb_sym mid_sym = p[half];
    /*
     * Update pointer p without a branch:
     * If mid_sym < target, move p forward by half; otherwise keep p unchanged.
     * Compiler will emit a CMOV or equivalent.
     */
    p = (mid_sym < target) ? p + half : p;
    n -= half;
  }
  /* Final adjustment: if the remaining element is still less than target, advance by one */
  return (int)(p - keys) + (p[0] < target);
}

/* Set (insert or update) the value for `sym` in the instance variable table using branch-free search. */
static void
iv_put(mrb_state *mrb, iv_tbl *t, mrb_sym sym, mrb_value val)
{
  /* If table is uninitialized, allocate and initialize */
  if (t->alloc == 0) {
    iv_rehash(mrb, t);
  }

  /* Obtain pointers to keys and values arrays */
  mrb_sym   *keys = (mrb_sym*)&t->ptr[t->alloc];
  mrb_value *vals =  t->ptr;

  /* Determine insertion/update index:
   * If table has entries, use branch-free search; otherwise index = 0.
   */
  int lo = iv_bsearch_idx(keys, t->size, sym);

  /* If the key already exists, update its value and return */
  if (lo < t->size && keys[lo] == sym) {
    vals[lo] = val;
    return;
  }

  /* Grow table if full, then recompute position */
  if (t->size == t->alloc) {
    iv_rehash(mrb, t);
    keys = (mrb_sym*)&t->ptr[t->alloc];
    vals =  t->ptr;
    lo = iv_bsearch_idx(keys, t->size, sym);
  }

  /* Shift existing entries right to make room at index lo */
  int move_count = t->size - lo;
  if (move_count > 0) {
    memmove(&keys[lo + 1], &keys[lo],     move_count * sizeof(mrb_sym));
    memmove(&vals[lo + 1], &vals[lo],     move_count * sizeof(mrb_value));
  }

  /* Insert the new key and value */
  keys[lo] = sym;
  vals[lo] = val;
  t->size++;
}

/* Get a value for `sym` from the instance variable table using branch-free search. */
static int
iv_get(mrb_state *mrb, iv_tbl *t, mrb_sym sym, mrb_value *vp)
{
  /* Return 0 if table is null, uninitialized, or empty */
  if (t == NULL || t->alloc == 0 || t->size == 0) return 0;

  mrb_sym   *keys = (mrb_sym*)&t->ptr[t->alloc];
  mrb_value *vals =  t->ptr;

  /* Find index in a branch-free manner */
  int lo = iv_bsearch_idx(keys, t->size, sym);

  /* If found, store value (if vp provided) and return 1-based position */
  if (lo < t->size && keys[lo] == sym) {
    if (vp) *vp = vals[lo];
    return lo + 1;
  }

  /* Not found */
  return 0;
}

/* Delete the entry for `sym` from the instance variable table using branch-free search. */
static mrb_bool
iv_del(mrb_state *mrb, iv_tbl *t, mrb_sym sym, mrb_value *vp)
{
  /* Return FALSE if table is null, uninitialized, or empty */
  if (t == NULL || t->alloc == 0 || t->size == 0) return FALSE;

  mrb_sym   *keys = (mrb_sym*)&t->ptr[t->alloc];
  mrb_value *vals =  t->ptr;

  /* Find index in a branch-free manner */
  int lo = iv_bsearch_idx(keys, t->size, sym);

  /* If found, optionally return value and shift entries left to delete */
  if (lo < t->size && keys[lo] == sym) {
    if (vp) *vp = vals[lo];
    int move_count = t->size - lo - 1;
    if (move_count > 0) {
      memmove(&keys[lo],     &keys[lo + 1],     move_count * sizeof(mrb_sym));
      memmove(&vals[lo],     &vals[lo + 1],     move_count * sizeof(mrb_value));
    }
    t->size--;
    return TRUE;
  }

  /* Not found */
  return FALSE;
}

/* Iterates over the instance variable table. */
static void
iv_foreach(mrb_state *mrb, iv_tbl *t, mrb_iv_foreach_func *func, void *p)
{
  if (t == NULL || t->alloc == 0 || t->size == 0) return;
  for (int i = 0; i < t->size; i++) {
    mrb_sym   *keys = (mrb_sym*)&t->ptr[t->alloc];
    mrb_value *vals = t->ptr;
    if ((*func)(mrb, keys[i], vals[i], p) != 0) return;
  }
}

/* Get the size of the instance variable table. */
static size_t
iv_size(mrb_state *mrb, iv_tbl *t)
{
  return t ? t->size : 0;
}

/* Copy the sorted table */
static iv_tbl*
iv_copy(mrb_state *mrb, iv_tbl *t)
{
  if (t == NULL || t->alloc == 0 || t->size == 0) return NULL;

  /* create new table and mirror alloc/size */
  iv_tbl *t2 = iv_new(mrb);
  t2->alloc = t->alloc;
  t2->size  = t->size;

  /* allocate the same block shape */
  t2->ptr = (mrb_value*)mrb_calloc(mrb, t2->alloc, sizeof(mrb_value)+sizeof(mrb_sym));

  /* copy values[0...size] and keys[0...size] */
  memcpy(t2->ptr, t->ptr, sizeof(mrb_value)*t2->size);
  memcpy(&t2->ptr[t2->alloc], &t->ptr[t->alloc], sizeof(mrb_sym)*t2->size);

  return t2;
}

/* Free memory of the instance variable table. */
static void
iv_free(mrb_state *mrb, iv_tbl *t)
{
  mrb_free(mrb, t->ptr);
  mrb_free(mrb, t);
}

/*
 * Object Shape (Hidden Class) storage. The mrb_iv_shape / mrb_shaped_iv
 * structures and the mrb_shape_lookup index lookup live in
 * mruby/internal.h so the VM can inline the shaped OP_GETIV/OP_SETIV
 * fast path; the tree construction and the slow paths stay here.
 */

/* Create the empty root shape */
static mrb_iv_shape*
shape_root(mrb_state *mrb)
{
  mrb_iv_shape *s = (mrb_iv_shape*)mrb_calloc(mrb, 1, sizeof(mrb_iv_shape));
  return s;
}

/* Find a child shape with the given edge sym */
static mrb_iv_shape*
shape_find_child(mrb_iv_shape *shape, mrb_sym sym)
{
  mrb_iv_shape *c = shape->children;
  while (c) {
    if (c->edge == sym) return c;
    c = c->sibling;
  }
  return NULL;
}

/* Find or create a child shape for adding sym */
static mrb_iv_shape*
shape_transition(mrb_state *mrb, mrb_iv_shape *shape, mrb_sym sym)
{
  mrb_iv_shape *child = shape_find_child(shape, sym);
  if (child) return child;

  /* create new child shape */
  child = (mrb_iv_shape*)mrb_malloc(mrb, sizeof(mrb_iv_shape));
  child->parent = shape;
  child->children = NULL;
  child->sibling = shape->children;
  child->edge = sym;
  child->count = shape->count + 1;
  shape->children = child;
  return child;
}

/* Recursively free all shapes in the tree */
static void
shape_free_tree(mrb_state *mrb, mrb_iv_shape *shape)
{
  mrb_iv_shape *c = shape->children;
  while (c) {
    mrb_iv_shape *next = c->sibling;
    shape_free_tree(mrb, c);
    c = next;
  }
  mrb_free(mrb, shape);
}

/* Allocate a mrb_shaped_iv with room for count values */
static mrb_shaped_iv*
shaped_iv_alloc(mrb_state *mrb, mrb_iv_shape *shape)
{
  size_t sz = offsetof(mrb_shaped_iv, values) +
              sizeof(mrb_value) * shape->count;
  mrb_shaped_iv *siv = (mrb_shaped_iv*)mrb_malloc(mrb, sz);
  siv->shape = shape;
  return siv;
}

/* Convert a shaped object back to traditional iv_tbl (de-shape) */
static void
shaped_to_iv_tbl(mrb_state *mrb, struct RObject *obj)
{
  mrb_shaped_iv *siv = (mrb_shaped_iv*)obj->iv;
  iv_tbl *t = NULL;

  if (siv) {
    mrb_iv_shape *shape = siv->shape;

    if (shape->count > 0) {
      /* reconstruct keys from parent chain */
      mrb_sym keys[MRB_SHAPE_MAX_IVS];
      mrb_iv_shape *s = shape;
      while (s->count > 0) {
        keys[s->count - 1] = s->edge;
        s = s->parent;
      }

      t = iv_new(mrb);
      for (int i = 0; i < shape->count; i++) {
        if (!mrb_undef_p(siv->values[i])) {
          iv_put(mrb, t, keys[i], siv->values[i]);
        }
      }
    }
    mrb_free(mrb, siv);
  }
  obj->iv = t;
  obj->flags &= ~MRB_FL_OBJ_SHAPED;
}

/* --- Shaped IV operations --- */

static void
shaped_iv_set(mrb_state *mrb, struct RObject *obj, mrb_sym sym, mrb_value v)
{
  mrb_shaped_iv *siv = (mrb_shaped_iv*)obj->iv;
  mrb_iv_shape *shape = siv ? siv->shape : mrb->root_shape;

  /* check if sym already exists in current shape */
  int idx = mrb_shape_lookup(mrb, shape, sym);
  if (idx >= 0) {
    siv->values[idx] = v;
    return;
  }

  /* transition to new shape */
  mrb_iv_shape *new_shape = shape_transition(mrb, shape, sym);

  /* de-shape if too many IVs */
  if (new_shape->count > MRB_SHAPE_MAX_IVS) {
    shaped_to_iv_tbl(mrb, obj);
    if (!obj->iv) {
      obj->iv = iv_new(mrb);
    }
    iv_put(mrb, obj->iv, sym, v);
    return;
  }

  /* allocate new shaped_iv with room for new shape */
  mrb_shaped_iv *new_siv = shaped_iv_alloc(mrb, new_shape);

  /* copy old values (they are a prefix) */
  if (siv) {
    memcpy(new_siv->values, siv->values,
           sizeof(mrb_value) * shape->count);
    mrb_free(mrb, siv);
  }
  /* new IV goes in the last slot */
  new_siv->values[new_shape->count - 1] = v;

  obj->iv = (iv_tbl*)new_siv;
}

static mrb_value
shaped_iv_get(mrb_state *mrb, struct RObject *obj, mrb_sym sym)
{
  mrb_shaped_iv *siv = (mrb_shaped_iv*)obj->iv;
  if (!siv) return mrb_nil_value();
  int idx = mrb_shape_lookup(mrb, siv->shape, sym);
  if (idx >= 0 && !mrb_undef_p(siv->values[idx]))
    return siv->values[idx];
  return mrb_nil_value();
}

static mrb_bool
shaped_iv_defined(mrb_state *mrb, struct RObject *obj, mrb_sym sym)
{
  mrb_shaped_iv *siv = (mrb_shaped_iv*)obj->iv;
  if (!siv) return FALSE;
  int idx = mrb_shape_lookup(mrb, siv->shape, sym);
  if (idx >= 0 && !mrb_undef_p(siv->values[idx]))
    return TRUE;
  return FALSE;
}

static void
shaped_iv_foreach(mrb_state *mrb, struct RObject *obj,
                  mrb_iv_foreach_func *func, void *p)
{
  mrb_shaped_iv *siv = (mrb_shaped_iv*)obj->iv;
  if (!siv) return;
  mrb_iv_shape *shape = siv->shape;
  int count = shape->count;
  if (count == 0) return;

  /* reconstruct keys from parent chain: the shape tree is never freed while
     the VM is alive (mrb_free_shape() tears it all down at shutdown), and
     nothing here calls back into Ruby, so this part cannot be invalidated
     by what follows. */
  mrb_sym keys[MRB_SHAPE_MAX_IVS];
  mrb_iv_shape *s = shape;
  while (s->count > 0) {
    keys[s->count - 1] = s->edge;
    s = s->parent;
  }

  /* `func` can run arbitrary Ruby: mrb_obj_inspect() dispatches to a
     user-defined #inspect on each value, which can add or remove an
     instance variable on `obj` itself. Either one frees this `siv` out
     from under the loop, growing it (shaped_iv_set(), a wider block, the
     old one freed) or de-shaping it (shaped_to_iv_tbl(), called from
     mrb_iv_remove(), to a plain iv_tbl). Reading `siv->values[i]` again
     for the next key is then a use-after-free (GHSA-j6fq-xj4w-877x).
     `obj->iv` names whichever block is current, so unchanged since the
     loop started is exactly "nothing freed this one yet": the fast path
     below stays in one comparison's reach of what the loop cost before
     this fix, and only a key affected by a mutating callback pays for
     mrb_obj_iv_get()/_defined() re-deriving it from the object's current
     representation, shaped or not. */
  const iv_tbl *orig = obj->iv;
  for (int i = 0; i < count; i++) {
    if (obj->iv == orig) {
      if (!mrb_undef_p(siv->values[i])) {
        if ((*func)(mrb, keys[i], siv->values[i], p) != 0) return;
      }
    }
    else if (mrb_obj_iv_defined(mrb, obj, keys[i])) {
      mrb_value v = mrb_obj_iv_get(mrb, obj, keys[i]);
      if ((*func)(mrb, keys[i], v, p) != 0) return;
    }
  }
}

static size_t
shaped_iv_mark(mrb_state *mrb, struct RObject *obj)
{
  mrb_shaped_iv *siv = (mrb_shaped_iv*)obj->iv;
  if (!siv) return 0;
  mrb_iv_shape *shape = siv->shape;
  for (int i = 0; i < shape->count; i++) {
    if (!mrb_undef_p(siv->values[i])) {
      mrb_gc_mark_value(mrb, siv->values[i]);
    }
  }
  return shape->count;
}

static void
shaped_iv_free(mrb_state *mrb, struct RObject *obj)
{
  if (obj->iv) {
    mrb_free(mrb, obj->iv);
  }
}

static void
shaped_iv_copy(mrb_state *mrb, struct RObject *dst, struct RObject *src)
{
  mrb_shaped_iv *ssiv = (mrb_shaped_iv*)src->iv;
  if (!ssiv) {
    dst->iv = NULL;
    return;
  }
  mrb_iv_shape *shape = ssiv->shape;
  mrb_shaped_iv *dsiv = shaped_iv_alloc(mrb, shape);
  memcpy(dsiv->values, ssiv->values, sizeof(mrb_value) * shape->count);
  dst->iv = (iv_tbl*)dsiv;
}

/* Public init/free for shape tree (called from state.c) */
void
mrb_init_shape(mrb_state *mrb)
{
  mrb->root_shape = shape_root(mrb);
}

void
mrb_free_shape(mrb_state *mrb)
{
  if (mrb->root_shape) {
    shape_free_tree(mrb, mrb->root_shape);
    mrb->root_shape = NULL;
  }
}

static int
iv_mark_i(mrb_state *mrb, mrb_sym sym, mrb_value v, void *p)
{
  mrb_gc_mark_value(mrb, v);
  return 0;
}

static void
mark_tbl(mrb_state *mrb, iv_tbl *t)
{
  iv_foreach(mrb, t, iv_mark_i, 0);
}

void
mrb_gc_mark_gv(mrb_state *mrb)
{
  mark_tbl(mrb, mrb->globals);
}

void
mrb_gc_free_gv(mrb_state *mrb)
{
  if (mrb->globals) {
    iv_free(mrb, mrb->globals);
    mrb->globals = NULL;
  }
}

size_t
mrb_gc_mark_iv(mrb_state *mrb, struct RObject *obj)
{
  if (MRB_OBJ_SHAPED_P(obj)) {
    return shaped_iv_mark(mrb, obj);
  }
  mark_tbl(mrb, obj->iv);
  return iv_size(mrb, obj->iv);
}

void
mrb_gc_free_iv(mrb_state *mrb, struct RObject *obj)
{
  if (MRB_OBJ_SHAPED_P(obj)) {
    shaped_iv_free(mrb, obj);
    return;
  }
  if (obj->iv) {
    iv_free(mrb, obj->iv);
  }
}

mrb_value
mrb_vm_special_get(mrb_state *mrb, mrb_sym i)
{
  return mrb_fixnum_value(0);
}

void
mrb_vm_special_set(mrb_state *mrb, mrb_sym i, mrb_value v)
{
}

static mrb_bool
obj_iv_p(mrb_value obj)
{
  return mrb_obj_iv_slot_p(mrb_unboxed_type(obj));
}

/* Instance variables of objects whose struct has no iv slot: a String or
   Array subclass with an attribute is common. Rather than an iv slot in every
   such struct, a side table keyed by the object holds an iv_tbl per object
   that was given one. The table comes into being with the first such ivar.
   An object with an entry has MRB_FL_HAS_GIV set, so the GC looks up only
   those; a Proc has no bit to spare, so every Proc is looked up once a Proc
   has been given one. An entry goes with its object (mrb_gc_free_giv). Keys
   are object pointers the hash never dereferences. */
#define giv_hash_func(mrb,key) mrb_int_hash_func(mrb, (intptr_t)(key) >> 4)
#define giv_hash_equal(mrb,a,b) ((a) == (b))
KHASH_DECLARE(giv, struct RBasic*, iv_tbl*, TRUE)
KHASH_DEFINE(giv, struct RBasic*, iv_tbl*, TRUE, giv_hash_func, giv_hash_equal)

static iv_tbl*
giv_new_tbl(mrb_state *mrb, iv_tbl *unused)
{
  (void)unused;
  return iv_new(mrb);
}

/* Gives `key` an entry holding the table `make(mrb, src)` builds.

   Any allocation may run the GC (every one does under MRB_GC_STRESS), and
   the GC reads this hash: the mark looks up each slotless object's entry,
   and the sweep deletes the entries of the objects it frees. So the entry
   is published holding NULL, which every reader takes for "no ivars",
   before the table is built; and the slot is looked up again afterwards,
   because a sweep's deletion can move the entries of a small table. An
   allocation failure leaves the NULL entry, which goes with its object. */
static iv_tbl*
giv_store(mrb_state *mrb, struct RBasic *key, iv_tbl *(*make)(mrb_state*, iv_tbl*), iv_tbl *src)
{
  kh_giv_t *h = mrb->giv;
  khiter_t k = kh_put(giv, mrb, h, key);
  kh_value(giv, h, k) = NULL;
  if (key->tt == MRB_TT_PROC) mrb->gc.giv_proc = TRUE;
  else key->flags |= MRB_FL_HAS_GIV;
  iv_tbl *t = make(mrb, src);
  k = kh_get(giv, mrb, h, key);
  mrb_assert(k != kh_end(h));
  kh_value(giv, h, k) = t;
  return t;
}

static iv_tbl*
giv_tbl(mrb_state *mrb, mrb_value obj, mrb_bool create)
{
  kh_giv_t *h = mrb->giv;
  struct RBasic *key = mrb_basic_ptr(obj);

  if (!create && !mrb_gc_giv_p(mrb, key)) return NULL;
  if (!h) {
    if (!create) return NULL;
    h = mrb->giv = kh_init(giv, mrb);
  }
  khiter_t k = kh_get(giv, mrb, h, key);
  if (k != kh_end(h)) {
    /* an entry left NULL by a failed allocation gets its table now */
    iv_tbl *t = kh_value(giv, h, k);
    if (t || !create) return t;
  }
  else if (!create) return NULL;
  return giv_store(mrb, key, giv_new_tbl, NULL);
}

/* An object that can hold instance variables in the side table. A Range or a
   number is frozen and an internal type is out of reach, so none of them need
   one. */
static mrb_bool
giv_obj_p(mrb_value obj)
{
  if (mrb_immediate_p(obj)) return FALSE;
  switch (mrb_unboxed_type(obj)) {
    case MRB_TT_STRING:
    case MRB_TT_ARRAY:
    case MRB_TT_STRUCT:
    case MRB_TT_SET:
    case MRB_TT_FIBER:
    case MRB_TT_ISTRUCT:
    case MRB_TT_PROC:
      return TRUE;
    default:
      return FALSE;
  }
}

size_t
mrb_gc_mark_giv(mrb_state *mrb, struct RBasic *obj)
{
  iv_tbl *t = giv_tbl(mrb, mrb_obj_value(obj), FALSE);
  if (!t) return 0;
  mark_tbl(mrb, t);
  return iv_size(mrb, t);
}

void
mrb_gc_free_giv(mrb_state *mrb, struct RBasic *obj)
{
  kh_giv_t *h = mrb->giv;
  khiter_t k = kh_get(giv, mrb, h, obj);
  if (k == kh_end(h)) return;
  if (kh_value(giv, h, k)) iv_free(mrb, kh_value(giv, h, k));
  kh_del(giv, mrb, h, k);
  if (obj->tt != MRB_TT_PROC) obj->flags &= ~MRB_FL_HAS_GIV;
}

void
mrb_gc_free_giv_all(mrb_state *mrb)
{
  kh_giv_t *h = mrb->giv;
  if (!h) return;
  mrb->giv = NULL;
  for (khiter_t k = kh_begin(h); k != kh_end(h); k++) {
    if (kh_exist(giv, h, k) && kh_value(giv, h, k)) iv_free(mrb, kh_value(giv, h, k));
  }
  kh_destroy(giv, mrb, h);
}

static iv_tbl*
class_iv_ptr(struct RClass *c)
{
  return c->tt == MRB_TT_ICLASS ? c->c->iv : c->iv;
}

/*
 * Retrieves an instance variable from an object.
 *
 * Args:
 *   mrb: The mruby state.
 *   obj: The object from which to retrieve the instance variable.
 *   sym: The symbol representing the name of the instance variable.
 *
 * Returns:
 *   The value of the instance variable, or mrb_nil_value() if the
 *   instance variable is not defined.
 */
MRB_API mrb_value
mrb_obj_iv_get(mrb_state *mrb, struct RObject *obj, mrb_sym sym)
{
  if (MRB_OBJ_SHAPED_P(obj)) {
    return shaped_iv_get(mrb, obj, sym);
  }

  mrb_value v;
  if (obj->iv && iv_get(mrb, obj->iv, sym, &v))
    return v;
  return mrb_nil_value();
}

/*
 * Retrieves an instance variable from an mrb_value.
 *
 * This function is a wrapper around mrb_obj_iv_get. It checks if the
 * given mrb_value is an object that can have instance variables before
 * attempting to retrieve the variable.
 *
 * Args:
 *   mrb: The mruby state.
 *   obj: The mrb_value from which to retrieve the instance variable.
 *   sym: The symbol representing the name of the instance variable.
 *
 * Returns:
 *   The value of the instance variable, or mrb_nil_value() if the
 *   instance variable is not defined or if the object cannot have
 *   instance variables.
 */
MRB_API mrb_value
mrb_iv_get(mrb_state *mrb, mrb_value obj, mrb_sym sym)
{
  if (obj_iv_p(obj)) {
    return mrb_obj_iv_get(mrb, mrb_obj_ptr(obj), sym);
  }
  if (mrb->giv && giv_obj_p(obj)) {
    iv_tbl *t = giv_tbl(mrb, obj, FALSE);
    mrb_value v;
    if (t && iv_get(mrb, t, sym, &v)) return v;
  }
  return mrb_nil_value();
}

static inline mrb_bool
namespace_p(enum mrb_vtype tt)
{
  return tt == MRB_TT_CLASS || tt == MRB_TT_MODULE ? TRUE : FALSE;
}

static inline void
assign_class_name(mrb_state *mrb, struct RObject *obj, mrb_sym sym, mrb_value v)
{
  if (namespace_p(mrb_type(v))) {
    struct RObject *c = mrb_obj_ptr(v);
    const char *name = mrb_sym_name_len(mrb, sym, NULL);
    if (obj != c && name && ISUPPER(name[0])) {
      mrb_sym id_classname = MRB_SYM(__classname__);
      mrb_value o = mrb_obj_iv_get(mrb, c, id_classname);

      if (mrb_nil_p(o)) {
        mrb_sym id_outer = MRB_SYM(__outer__);
        o = mrb_obj_iv_get(mrb, c, id_outer);

        if (mrb_nil_p(o)) {
          if ((struct RClass*)obj == mrb->object_class) {
            mrb_obj_iv_set_force(mrb, c, id_classname, mrb_symbol_value(sym));
          }
          else {
            mrb_obj_iv_set_force(mrb, c, id_outer, mrb_obj_value(obj));
          }
        }
      }
    }
  }
}

void
mrb_obj_iv_set_force(mrb_state *mrb, struct RObject *obj, mrb_sym sym, mrb_value v)
{
  if (namespace_p(obj->tt)) {
    assign_class_name(mrb, obj, sym, v);
  }
  if (MRB_OBJ_SHAPED_P(obj)) {
    shaped_iv_set(mrb, obj, sym, v);
    mrb_field_write_barrier_value(mrb, (struct RBasic*)obj, v);
    return;
  }
  if (!obj->iv) {
    obj->iv = iv_new(mrb);
  }
  iv_put(mrb, obj->iv, sym, v);
  mrb_field_write_barrier_value(mrb, (struct RBasic*)obj, v);
}

/*
 * Sets an instance variable on an object.
 *
 * This function checks if the object is frozen before setting the variable.
 * It then calls mrb_obj_iv_set_force to actually set the variable.
 *
 * Args:
 *   mrb: The mruby state.
 *   obj: The object on which to set the instance variable.
 *   sym: The symbol representing the name of the instance variable.
 *   v:   The value to set for the instance variable.
 */
MRB_API void
mrb_obj_iv_set(mrb_state *mrb, struct RObject *obj, mrb_sym sym, mrb_value v)
{
  mrb_check_frozen(mrb, obj);
  mrb_obj_iv_set_force(mrb, obj, sym, v);
}

/*
 * Iterates over the instance variables of an object.
 *
 * This function calls the provided callback function for each instance
 * variable in the object.
 *
 * Args:
 *   mrb:  The mruby state.
 *   obj:  The mrb_value whose instance variables to iterate over.
 *   func: The callback function to call for each instance variable.
 *         The function should take mrb_state*, mrb_sym, mrb_value, and void*
 *         as arguments and return an int. If the callback returns a non-zero
 *         value, iteration stops.
 *   p:    A pointer to user data that will be passed to the callback function.
 */
MRB_API void
mrb_iv_foreach(mrb_state *mrb, mrb_value obj, mrb_iv_foreach_func *func, void *p)
{
  if (!obj_iv_p(obj)) {
    if (mrb->giv && giv_obj_p(obj)) {
      iv_tbl *t = giv_tbl(mrb, obj, FALSE);
      if (t) iv_foreach(mrb, t, func, p);
    }
    return;
  }
  if (MRB_OBJ_SHAPED_P(mrb_obj_ptr(obj))) {
    shaped_iv_foreach(mrb, mrb_obj_ptr(obj), func, p);
    return;
  }
  iv_foreach(mrb, mrb_obj_ptr(obj)->iv, func, p);
}

/*
 * Sets an instance variable on an mrb_value.
 *
 * This function is a wrapper around mrb_obj_iv_set. It checks if the
 * given mrb_value is an object that can have instance variables before
 * attempting to set the variable. If the object cannot have instance
 * variables, it raises an E_ARGUMENT_ERROR.
 *
 * Args:
 *   mrb: The mruby state.
 *   obj: The mrb_value on which to set the instance variable.
 *   sym: The symbol representing the name of the instance variable.
 *   v:   The value to set for the instance variable.
 *
 * Raises:
 *   E_ARGUMENT_ERROR: If the object cannot have instance variables.
 */
MRB_API void
mrb_iv_set(mrb_state *mrb, mrb_value obj, mrb_sym sym, mrb_value v)
{
  if (obj_iv_p(obj)) {
    mrb_obj_iv_set(mrb, mrb_obj_ptr(obj), sym, v);
  }
  else if (giv_obj_p(obj)) {
    mrb_check_frozen(mrb, mrb_basic_ptr(obj));
    iv_put(mrb, giv_tbl(mrb, obj, TRUE), sym, v);
    mrb_field_write_barrier_value(mrb, mrb_basic_ptr(obj), v);
  }
  else {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "cannot set instance variable");
  }
}

/*
 * Checks if an instance variable is defined on an object.
 *
 * Args:
 *   mrb: The mruby state.
 *   obj: The object to check.
 *   sym: The symbol representing the name of the instance variable.
 *
 * Returns:
 *   TRUE if the instance variable is defined, FALSE otherwise.
 */
MRB_API mrb_bool
mrb_obj_iv_defined(mrb_state *mrb, struct RObject *obj, mrb_sym sym)
{
  if (MRB_OBJ_SHAPED_P(obj)) {
    return shaped_iv_defined(mrb, obj, sym);
  }

  iv_tbl *t = obj->iv;
  if (t && iv_get(mrb, t, sym, NULL)) return TRUE;
  return FALSE;
}

/*
 * Checks if an instance variable is defined on an mrb_value.
 *
 * This function is a wrapper around mrb_obj_iv_defined. It checks if the
 * given mrb_value is an object that can have instance variables before
 * attempting to check for the variable.
 *
 * Args:
 *   mrb: The mruby state.
 *   obj: The mrb_value to check.
 *   sym: The symbol representing the name of the instance variable.
 *
 * Returns:
 *   TRUE if the instance variable is defined and the object can have
 *   instance variables, FALSE otherwise.
 */
MRB_API mrb_bool
mrb_iv_defined(mrb_state *mrb, mrb_value obj, mrb_sym sym)
{
  if (!obj_iv_p(obj)) {
    if (mrb->giv && giv_obj_p(obj)) {
      iv_tbl *t = giv_tbl(mrb, obj, FALSE);
      return t && iv_get(mrb, t, sym, NULL);
    }
    return FALSE;
  }
  return mrb_obj_iv_defined(mrb, mrb_obj_ptr(obj), sym);
}

/*
 * Checks if a symbol is a valid instance variable name.
 *
 * A valid instance variable name must:
 *   - Be at least 2 characters long.
 *   - Start with '@'.
 *   - Not have a digit as the second character.
 *   - The rest of the name must be a valid identifier.
 *
 * Args:
 *   mrb:     The mruby state.
 *   iv_name: The symbol to check.
 *
 * Returns:
 *   TRUE if the symbol is a valid instance variable name, FALSE otherwise.
 */
MRB_API mrb_bool
mrb_iv_name_sym_p(mrb_state *mrb, mrb_sym iv_name)
{
  mrb_int len;
  const char *s = mrb_sym_name_len(mrb, iv_name, &len);

  if (len < 2) return FALSE;
  if (s[0] != '@') return FALSE;
  if (ISDIGIT(s[1])) return FALSE;
  return mrb_ident_p(s+1, len-1);
}

/*
 * Checks if a symbol is a valid instance variable name and raises a
 * name error if it's not.
 *
 * Args:
 *   mrb:     The mruby state.
 *   iv_name: The symbol to check.
 *
 * Raises:
 *   E_NAME_ERROR: If the symbol is not a valid instance variable name.
 */
MRB_API void
mrb_iv_name_sym_check(mrb_state *mrb, mrb_sym iv_name)
{
  if (!mrb_iv_name_sym_p(mrb, iv_name)) {
    mrb_name_error(mrb, iv_name, "'%n' is not allowed as an instance variable name", iv_name);
  }
}

/*
 * Copies instance variables from one object to another.
 *
 * If the destination object already has instance variables, they are freed
 * before copying.
 *
 * Args:
 *   mrb:  The mruby state.
 *   dest: The destination object (mrb_value).
 *   src:  The source object (mrb_value).
 */
MRB_API void
mrb_iv_copy(mrb_state *mrb, mrb_value dest, mrb_value src)
{
  if (!obj_iv_p(src)) {
    /* a slotless type: dest, of the same type, takes a copy of src's side
       table entry in place of its own, if either has one */
    if (!mrb->giv || !giv_obj_p(src)) return;
    if (mrb_gc_giv_p(mrb, mrb_basic_ptr(dest))) {
      mrb_gc_free_giv(mrb, mrb_basic_ptr(dest));
    }
    iv_tbl *t = giv_tbl(mrb, src, FALSE);
    if (t && t->size > 0) {
      /* src stays reachable from the caller, so the values the copy
         holds stay alive while it is being made */
      giv_store(mrb, mrb_basic_ptr(dest), iv_copy, t);
      mrb_write_barrier(mrb, mrb_basic_ptr(dest));
    }
    return;
  }

  struct RObject *d = mrb_obj_ptr(dest);
  struct RObject *s = mrb_obj_ptr(src);

  /* free dest's existing IVs */
  if (MRB_OBJ_SHAPED_P(d)) {
    shaped_iv_free(mrb, d);
    d->iv = NULL;
  }
  else if (d->iv) {
    iv_free(mrb, d->iv);
    d->iv = NULL;
  }

  if (MRB_OBJ_SHAPED_P(s) && MRB_OBJ_SHAPED_P(d)) {
    /* both shaped: share shape, memcpy values */
    if (s->iv) {
      mrb_write_barrier(mrb, (struct RBasic*)d);
      shaped_iv_copy(mrb, d, s);
    }
  }
  else if (MRB_OBJ_SHAPED_P(s)) {
    /* src shaped, dest unshaped: convert src to iv_tbl copy */
    mrb_shaped_iv *ssiv = (mrb_shaped_iv*)s->iv;
    if (ssiv) {
      mrb_iv_shape *shape = ssiv->shape;
      if (shape->count > 0) {
        mrb_sym keys[MRB_SHAPE_MAX_IVS];
        mrb_iv_shape *sh = shape;
        while (sh->count > 0) {
          keys[sh->count - 1] = sh->edge;
          sh = sh->parent;
        }
        iv_tbl *t = iv_new(mrb);
        for (int i = 0; i < shape->count; i++) {
          if (!mrb_undef_p(ssiv->values[i])) {
            iv_put(mrb, t, keys[i], ssiv->values[i]);
          }
        }
        mrb_write_barrier(mrb, (struct RBasic*)d);
        d->iv = t;
      }
    }
  }
  else {
    /* both unshaped or dest shaped but src unshaped */
    if (MRB_OBJ_SHAPED_P(d)) {
      d->flags &= ~MRB_FL_OBJ_SHAPED;
    }
    if (s->iv) {
      mrb_write_barrier(mrb, (struct RBasic*)d);
      d->iv = iv_copy(mrb, s->iv);
    }
  }
}

/*
 * Removes an instance variable from an object.
 *
 * Args:
 *   mrb: The mruby state.
 *   obj: The object (mrb_value) from which to remove the instance variable.
 *   sym: The symbol representing the name of the instance variable.
 *
 * Returns:
 *   The value of the removed instance variable, or mrb_undef_value() if
 *   the instance variable was not defined or if the object cannot have
 *   instance variables.
 */
MRB_API mrb_value
mrb_iv_remove(mrb_state *mrb, mrb_value obj, mrb_sym sym)
{
  if (!obj_iv_p(obj)) {
    if (mrb->giv && giv_obj_p(obj)) {
      mrb_check_frozen(mrb, mrb_basic_ptr(obj));
      iv_tbl *t = giv_tbl(mrb, obj, FALSE);
      mrb_value val;
      if (t && iv_del(mrb, t, sym, &val)) return val;
    }
    return mrb_undef_value();
  }
  if (obj_iv_p(obj)) {
    struct RObject *o = mrb_obj_ptr(obj);
    mrb_check_frozen(mrb, o);

    if (MRB_OBJ_SHAPED_P(o)) {
      mrb_shaped_iv *siv = (mrb_shaped_iv*)o->iv;
      if (siv) {
        int idx = mrb_shape_lookup(mrb, siv->shape, sym);
        if (idx >= 0 && !mrb_undef_p(siv->values[idx])) {
          mrb_value val = siv->values[idx];
          /* de-shape, then remove the key */
          shaped_to_iv_tbl(mrb, o);
          iv_del(mrb, o->iv, sym, NULL);
          return val;
        }
      }
      return mrb_undef_value();
    }

    iv_tbl *t = o->iv;
    mrb_value val;
    if (iv_del(mrb, t, sym, &val)) {
      return val;
    }
  }
  return mrb_undef_value();
}

static int
iv_i(mrb_state *mrb, mrb_sym sym, mrb_value v, void *p)
{
  mrb_value ary = *(mrb_value*)p;
  mrb_int len;
  const char* s = mrb_sym_name_len(mrb, sym, &len);

  if (len > 1 && s[0] == '@' && s[1] != '@') {
    mrb_ary_push(mrb, ary, mrb_symbol_value(sym));
  }
  return 0;
}

/* 15.3.1.3.23 */
/*
 *  call-seq:
 *     obj.instance_variables    -> array
 *
 *  Returns an array of instance variable names for the receiver. Note
 *  that simply defining an accessor does not create the corresponding
 *  instance variable.
 *
 *     class Fred
 *       attr_accessor :a1
 *       def initialize
 *         @iv = 3
 *       end
 *     end
 *     Fred.new.instance_variables   #=> [:@iv]
 */
mrb_value
mrb_obj_instance_variables(mrb_state *mrb, mrb_value self)
{
  mrb_value ary = mrb_ary_new(mrb);

  if (obj_iv_p(self)) {
    struct RObject *obj = mrb_obj_ptr(self);
    if (MRB_OBJ_SHAPED_P(obj)) {
      shaped_iv_foreach(mrb, obj, iv_i, &ary);
    }
    else {
      iv_foreach(mrb, obj->iv, iv_i, &ary);
    }
  }
  else if (mrb->giv && giv_obj_p(self)) {
    iv_tbl *t = giv_tbl(mrb, self, FALSE);
    if (t) iv_foreach(mrb, t, iv_i, &ary);
  }
  return ary;
}

static int
cv_i(mrb_state *mrb, mrb_sym sym, mrb_value v, void *p)
{
  mrb_value ary = *(mrb_value*)p;
  mrb_int len;
  const char* s = mrb_sym_name_len(mrb, sym, &len);

  if (len > 2 && s[0] == '@' && s[1] == '@') {
    mrb_int alen = RARRAY_LEN(ary);
    for (mrb_int i=0; i<alen; i++) {
      if (mrb_symbol(RARRAY_PTR(ary)[i]) == sym) return 0;
    }
    mrb_ary_push(mrb, ary, mrb_symbol_value(sym));
  }
  return 0;
}

/* 15.2.2.4.19 */
/*
 *  call-seq:
 *     mod.class_variables(inherit=true)   -> array
 *
 *  Returns an array of the names of class variables in *mod*.
 *
 *     class One
 *       @@var1 = 1
 *     end
 *     class Two < One
 *       @@var2 = 2
 *     end
 *     One.class_variables   #=> [:@@var1]
 *     Two.class_variables   #=> [:@@var2]
 */
mrb_value
mrb_mod_class_variables(mrb_state *mrb, mrb_value mod)
{
  mrb_bool inherit = TRUE;

  mrb_get_args(mrb, "|b", &inherit);
  mrb_value ary = mrb_ary_new(mrb);
  struct RClass *c = mrb_class_ptr(mod);
  while (c) {
    iv_foreach(mrb, class_iv_ptr(c), cv_i, &ary);
    if (!inherit) break;
    c = c->super;
  }
  return ary;
}

mrb_value
mrb_mod_cv_get(mrb_state *mrb, struct RClass *c, mrb_sym sym)
{
  struct RClass * cls = c;
  mrb_value v = mrb_nil_value();
  mrb_bool given = FALSE;

  while (c) {
    if (iv_get(mrb, class_iv_ptr(c), sym, &v)) {
      given = TRUE;
    }
    c = c->super;
  }
  if (given) return v;
  if (cls->tt == MRB_TT_SCLASS) {
    mrb_value klass = mrb_obj_iv_get(mrb, (struct RObject*)cls, MRB_SYM(__attached__));

    c = mrb_class_ptr(klass);
    if (c->tt == MRB_TT_CLASS || c->tt == MRB_TT_MODULE) {
      given = FALSE;
      while (c) {
        if (iv_get(mrb, class_iv_ptr(c), sym, &v)) {
          given = TRUE;
        }
        c = c->super;
      }
      if (given) return v;
    }
  }
  mrb_name_error(mrb, sym, "uninitialized class variable %n in %C", sym, cls);
  /* not reached */
  return mrb_nil_value();
}

/*
 * Retrieves a class variable from a module or class.
 *
 * This function is a wrapper around mrb_mod_cv_get.
 *
 * Args:
 *   mrb: The mruby state.
 *   mod: The module or class (mrb_value) from which to retrieve the class variable.
 *   sym: The symbol representing the name of the class variable.
 *
 * Returns:
 *   The value of the class variable.
 *
 * Raises:
 *   E_NAME_ERROR: If the class variable is not defined.
 */
MRB_API mrb_value
mrb_cv_get(mrb_state *mrb, mrb_value mod, mrb_sym sym)
{
  return mrb_mod_cv_get(mrb, mrb_class_ptr(mod), sym);
}

/*
 * Sets a class variable in a module or class.
 *
 * This function searches for the class variable in the superclass chain.
 * If found, it updates the value in the class where it's defined.
 * Otherwise, it sets the variable in the given class `c`.
 *
 * Args:
 *   mrb: The mruby state.
 *   c:   The class or module (struct RClass*) in which to set the class variable.
 *   sym: The symbol representing the name of the class variable.
 *   v:   The value to set for the class variable.
 */
MRB_API void
mrb_mod_cv_set(mrb_state *mrb, struct RClass *c, mrb_sym sym, mrb_value v)
{
  struct RClass * cls = c;

  while (c) {
    iv_tbl *t = class_iv_ptr(c);
    int pos = iv_get(mrb, t, sym, NULL);

    if (pos) {
      mrb_check_frozen(mrb, c);
      t->ptr[pos-1] = v;        /* iv_get returns pos+1 to put */
      mrb_field_write_barrier_value(mrb, (struct RBasic*)c, v);
      return;
    }
    c = c->super;
  }

  if (cls->tt == MRB_TT_SCLASS) {
    mrb_value klass = mrb_obj_iv_get(mrb, (struct RObject*)cls, MRB_SYM(__attached__));

    switch (mrb_type(klass)) {
    case MRB_TT_CLASS:
    case MRB_TT_MODULE:
    case MRB_TT_SCLASS:
      c = mrb_class_ptr(klass);
      break;
    default:
      c = cls;
      break;
    }
  }
  else if (cls->tt == MRB_TT_ICLASS) {
    c = cls->c;
  }
  else {
    c = cls;
  }

  mrb_check_frozen(mrb, c);
  if (!c->iv) {
    c->iv = iv_new(mrb);
  }

  iv_put(mrb, c->iv, sym, v);
  mrb_field_write_barrier_value(mrb, (struct RBasic*)c, v);
}

/*
 * Sets a class variable in a module or class.
 *
 * This function is a wrapper around mrb_mod_cv_set.
 *
 * Args:
 *   mrb: The mruby state.
 *   mod: The module or class (mrb_value) in which to set the class variable.
 *   sym: The symbol representing the name of the class variable.
 *   v:   The value to set for the class variable.
 */
MRB_API void
mrb_cv_set(mrb_state *mrb, mrb_value mod, mrb_sym sym, mrb_value v)
{
  mrb_mod_cv_set(mrb, mrb_class_ptr(mod), sym, v);
}

/*
 * Checks if a class variable is defined in a module or class or its ancestors.
 *
 * Args:
 *   mrb: The mruby state.
 *   c:   The class or module (struct RClass*) to check.
 *   sym: The symbol representing the name of the class variable.
 *
 * Returns:
 *   TRUE if the class variable is defined, FALSE otherwise.
 */
mrb_bool
mrb_mod_cv_defined(mrb_state *mrb, struct RClass * c, mrb_sym sym)
{
  while (c) {
    iv_tbl *t = class_iv_ptr(c);
    if (iv_get(mrb, t, sym, NULL)) return TRUE;
    c = c->super;
  }

  return FALSE;
}

/*
 * Checks if a class variable is defined in a module or class or its ancestors.
 *
 * This function is a wrapper around mrb_mod_cv_defined.
 *
 * Args:
 *   mrb: The mruby state.
 *   mod: The module or class (mrb_value) to check.
 *   sym: The symbol representing the name of the class variable.
 *
 * Returns:
 *   TRUE if the class variable is defined, FALSE otherwise.
 */
MRB_API mrb_bool
mrb_cv_defined(mrb_state *mrb, mrb_value mod, mrb_sym sym)
{
  return mrb_mod_cv_defined(mrb, mrb_class_ptr(mod), sym);
}

/* The class a class variable written in the scope of `p` is read from: the
   nearest cref on the `upper` chain, as mrb_vm_cref_class() finds it, with a
   singleton class passed over.  A block is not a cref and carries the class
   of the frame it was made in, which is the receiver's class where that
   frame was given one to run under, as a `Class.new` or `class_eval` block
   is; the variable is read from the scope the block was written in, as
   under the cref CRuby skips.  A method written in such a block carries the
   given class for a `def` and is passed over the same way.  Off the end of
   the chain the variable is read from `Object`, as at the top level. */
static struct RClass*
cv_scope_class(mrb_state *mrb, const struct RProc *p)
{
  for (; p && !MRB_PROC_CFUNC_P(p); p = p->upper) {
    if (!MRB_PROC_CREF_P(p) || MRB_PROC_GIVEN_P(p)) continue;
    struct RClass *c = MRB_PROC_TARGET_CLASS(p);
    if (c && c->tt != MRB_TT_SCLASS) return c;
  }
  return mrb->object_class;
}

mrb_value
mrb_vm_cv_get(mrb_state *mrb, mrb_sym sym)
{
  return mrb_mod_cv_get(mrb, cv_scope_class(mrb, mrb->c->ci->proc), sym);
}

/* Non-raising class-variable lookup for `defined?(@@v)`. Resolves the class
   from the given lexical scope's proc (the caller's, via ci[-1]), mirroring
   mrb_vm_cv_get's class selection. */
mrb_bool
mrb_vm_cv_defined_p(mrb_state *mrb, const struct RProc *proc, mrb_sym sym)
{
  return mrb_mod_cv_defined(mrb, cv_scope_class(mrb, proc), sym);
}

void
mrb_vm_cv_set(mrb_state *mrb, mrb_sym sym, mrb_value v)
{
  mrb_mod_cv_set(mrb, cv_scope_class(mrb, mrb->c->ci->proc), sym, v);
}

static void
mod_const_check(mrb_state *mrb, mrb_value mod)
{
  switch (mrb_type(mod)) {
  case MRB_TT_CLASS:
  case MRB_TT_MODULE:
  case MRB_TT_SCLASS:
    break;
  default:
    mrb_raise(mrb, E_TYPE_ERROR, "constant look-up for non class/module");
    break;
  }
}

/* A pending autoload, held behind a sentinel stored as the constant
 * itself, the way a virtual global is: the name is defined and listed, it
 * shadows the same name further out on the lookup path, and the first
 * lookup that reaches it requires the file and reads the constant again.
 * While the file is loading, and once it is in without defining the name,
 * the constant is not there and the lookup goes on past it, as in CRuby.
 * The sentinel never leaks into Ruby as the constant's value. */
struct autoload {
  mrb_bool loading;
  mrb_int len;
  char path[];
};

static void
autoload_free(mrb_state *mrb, void *p)
{
  mrb_free(mrb, p);
}

static const mrb_data_type autoload_type = { "autoload", autoload_free };

static struct autoload*
autoload_check(mrb_value v)
{
  if (mrb_data_p(v) && DATA_TYPE(v) == &autoload_type) {
    return (struct autoload*)DATA_PTR(v);
  }
  return NULL;
}

static mrb_value
autoload_require(mrb_state *mrb, void *path)
{
  return mrb_funcall_argv(mrb, mrb_top_self(mrb), MRB_SYM(require), 1, (mrb_value*)path);
}

/* Require the file of the autoload `marker` for `c::sym`. The autoload is
   spent once the file is in, defined or not; one whose file raised stays,
   to be tried again. */
static void
autoload_load(mrb_state *mrb, struct RClass *c, mrb_sym sym, mrb_value marker)
{
  struct autoload *al = (struct autoload*)DATA_PTR(marker);
  /* the file may also drop the last reference to `c`, which the caller's
     walk goes on using after this returns: left on the arena below `ai` */
  mrb_gc_protect(mrb, mrb_obj_value(c));
  int ai = mrb_gc_arena_save(mrb);
  mrb_bool error;

  /* mruby has no require of its own: name what is missing rather than
     fail on a method the program never called; the autoload stays */
  mrb_value top = mrb_top_self(mrb);
  if (!mrb_obj_respond_to(mrb, mrb_class(mrb, top), MRB_SYM(require))) {
    mrb_raisef(mrb, E_NOTIMP_ERROR,
               "autoload of %C::%n needs Kernel#require to load \"%s\"",
               c, sym, al->path);
  }

  /* the file may replace the constant, and with it the last reference */
  mrb_gc_protect(mrb, marker);
  mrb_value path = mrb_str_new(mrb, al->path, al->len);
  al->loading = TRUE;
  mrb_value result = mrb_protect_error(mrb, autoload_require, &path, &error);
  al->loading = FALSE;
  if (error) {
    mrb_gc_arena_restore(mrb, ai);
    mrb_exc_raise(mrb, result);
  }

  /* straight from the table: `c` may be an iclass or frozen */
  iv_tbl *t = class_iv_ptr(c);
  mrb_value v;
  if (iv_get(mrb, t, sym, &v) && mrb_obj_eq(mrb, v, marker)) {
    iv_del(mrb, t, sym, NULL);
    mrb_const_cache_clear(mrb);
  }
  mrb_gc_arena_restore(mrb, ai);
}

/* Look `sym` up in the table of `c` alone. With `load`, a pending autoload
   is loaded and the constant read again; without, it is found as it is,
   for `defined?` and const_defined?. An autoload whose file is loading is
   not found either way, nor is a name the file only autoloads anew. */
static mrb_bool
const_lookup(mrb_state *mrb, struct RClass *c, mrb_sym sym, mrb_value *vp, mrb_bool load)
{
  mrb_value v;

  if (!iv_get(mrb, class_iv_ptr(c), sym, &v)) return FALSE;
  struct autoload *al = mrb->autoload_used ? autoload_check(v) : NULL;
  if (al) {
    if (al->loading) return FALSE;
    if (load) {
      autoload_load(mrb, c, sym, v);
      if (!iv_get(mrb, class_iv_ptr(c), sym, &v)) return FALSE;
      if (autoload_check(v)) return FALSE;
    }
  }
  if (vp) *vp = v;
  return TRUE;
}

mrb_bool
mrb_const_lookup_at(mrb_state *mrb, struct RClass *c, mrb_sym sym, mrb_value *vp, mrb_bool load)
{
  return const_lookup(mrb, c, sym, vp, load);
}

/* Register `path` to be required the first time `c::sym` is looked up.
   A constant already defined is left alone; a pending autoload is
   replaced. */
void
mrb_autoload_define(mrb_state *mrb, struct RClass *c, mrb_sym sym, mrb_value path)
{
  mrb_value v;

  if (iv_get(mrb, class_iv_ptr(c), sym, &v) && !autoload_check(v)) return;

  mrb_int len = RSTRING_LEN(path);
  /* classless, as the virtual global's sentinel is, for the same reason */
  struct RData *d = mrb_data_object_alloc(mrb, NULL, NULL, &autoload_type);
  struct autoload *al = (struct autoload*)mrb_malloc(mrb, sizeof(struct autoload) + len + 1);
  al->loading = FALSE;
  al->len = len;
  memcpy(al->path, RSTRING_PTR(path), len);
  al->path[len] = '\0';
  d->data = al;
  mrb->autoload_used = TRUE;
  mrb_obj_iv_set(mrb, (struct RObject*)c, sym, mrb_obj_value(d));
  mrb_const_cache_clear(mrb);

  mrb_value name = mrb_symbol_value(sym);
  mrb_funcall_argv(mrb, mrb_obj_value(c), MRB_SYM(const_added), 1, &name);
}

/* The path of the autoload pending for `sym` in `c`, or with `inherit` in
   its ancestors too, as Module#autoload? answers: nil when the constant is
   defined first, or its file is loading. */
mrb_value
mrb_autoload_path(mrb_state *mrb, struct RClass *c, mrb_sym sym, mrb_bool inherit)
{
  struct RClass *base = c;
  mrb_value v;

  for (; c; c = c->super) {
    /* as const_get_nohook() goes */
    if (c != base && MRB_FLAG_TEST(c, MRB_FL_CLASS_IS_PREPENDED)) continue;
    if (iv_get(mrb, class_iv_ptr(c), sym, &v)) {
      struct autoload *al = autoload_check(v);
      if (!al || al->loading) break;
      return mrb_str_new(mrb, al->path, al->len);
    }
    if (!inherit) break;
  }
  return mrb_nil_value();
}

mrb_bool
mrb_autoload_p(mrb_value v)
{
  return autoload_check(v) != NULL;
}

/* Module#private_constant and #deprecate_constant mark a constant in a
   Hash its module keeps under a name no Ruby code reaches, and
   MRB_FL_CLASS_CONST_FLAGS on the module tells a lookup to look there. */

/* the module that holds the constants `c` is searched for */
static struct RClass*
const_owner(struct RClass *c)
{
  return c->tt == MRB_TT_ICLASS ? c->c : c;
}

int
mrb_const_flags(mrb_state *mrb, struct RClass *c, mrb_sym sym)
{
  mrb_value h;

  c = const_owner(c);
  if (!MRB_FLAG_TEST(c, MRB_FL_CLASS_CONST_FLAGS)) return 0;
  if (!iv_get(mrb, c->iv, MRB_SYM(__const_flags__), &h) || !mrb_hash_p(h)) return 0;
  mrb_value v = mrb_hash_fetch(mrb, h, mrb_symbol_value(sym), mrb_fixnum_value(0));
  return mrb_integer_p(v) ? (int)mrb_integer(v) : 0;
}

/* turns `flag` of the constant `sym` of `c` on or off */
void
mrb_const_flags_set(mrb_state *mrb, struct RClass *c, mrb_sym sym, int flag, mrb_bool on)
{
  mrb_value h;
  int fl = mrb_const_flags(mrb, c, sym);

  if (on ? (fl & flag) == flag : (fl & flag) == 0) return;
  if (!iv_get(mrb, c->iv, MRB_SYM(__const_flags__), &h) || !mrb_hash_p(h)) {
    h = mrb_hash_new(mrb);
    mrb_obj_iv_set(mrb, (struct RObject*)c, MRB_SYM(__const_flags__), h);
  }
  fl = on ? fl | flag : fl & ~flag;
  if (fl) mrb_hash_set(mrb, h, mrb_symbol_value(sym), mrb_fixnum_value(fl));
  else mrb_hash_delete_key(mrb, h, mrb_symbol_value(sym));
  c->flags |= MRB_FL_CLASS_CONST_FLAGS;
  /* a constant read through the cache would not be warned of */
  mrb_const_cache_clear(mrb);
}

/* a copy of a module takes its own copy of the marks */
void
mrb_const_flags_copy(mrb_state *mrb, struct RClass *dst, struct RClass *src)
{
  mrb_value h;

  if (!MRB_FLAG_TEST(src, MRB_FL_CLASS_CONST_FLAGS)) return;
  if (!iv_get(mrb, src->iv, MRB_SYM(__const_flags__), &h) || !mrb_hash_p(h)) return;
  mrb_obj_iv_set(mrb, (struct RObject*)dst, MRB_SYM(__const_flags__), mrb_hash_dup(mrb, h));
  dst->flags |= MRB_FL_CLASS_CONST_FLAGS;
}

/* The file and line of the Ruby code running, as a warning starts with */
static mrb_value
const_warn_location(mrb_state *mrb)
{
  for (mrb_callinfo *ci = mrb->c->ci; ci >= mrb->c->cibase; ci--) {
    if (!ci->proc || MRB_PROC_CFUNC_P(ci->proc) || !ci->pc) continue;
    const mrb_irep *irep = ci->proc->body.irep;
    if (!irep || !irep->debug_info) continue;
    uint32_t idx = (uint32_t)(ci->pc - irep->iseq - 1);
    const char *file = mrb_debug_get_filename(mrb, irep, idx);
    int32_t line = mrb_debug_get_line(mrb, irep, idx);
    if (file && line >= 0) return mrb_format(mrb, "%s:%d: ", file, (int)line);
  }
  return mrb_str_new(mrb, NULL, 0);
}

/* A constant `c::sym` has been read: if it is deprecated, warn, when
   Warning (from mruby-warning) says to for :deprecated, as CRuby does, and
   answer TRUE, so the read is not cached and the next warns too. funcall
   takes no keyword arguments, so Warning.warn is not given `category:`. */
static mrb_bool
const_warn_deprecated(mrb_state *mrb, struct RClass *c, mrb_sym sym, mrb_value v)
{
  c = const_owner(c);
  if (!(mrb_const_flags(mrb, c, sym) & MRB_CONST_DEPRECATED)) return FALSE;
  /* Warning may remove the constant, and v is then the caller's alone;
     so may be the class, which a constant path walk holds in a C local */
  mrb_gc_protect(mrb, v);
  mrb_gc_protect(mrb, mrb_obj_value(c));
  mrb_value w;
  /* a read does not load Warning, nor see an autoload of it */
  if (!const_lookup(mrb, mrb->object_class, MRB_SYM(Warning), &w, FALSE) || autoload_check(w)) return TRUE;
  mrb_value cat = mrb_symbol_value(MRB_SYM(deprecated));
  if (!mrb_respond_to(mrb, w, MRB_OPSYM(aref))) return TRUE;
  if (!mrb_test(mrb_funcall_argv(mrb, w, MRB_OPSYM(aref), 1, &cat))) return TRUE;

  mrb_value msg = const_warn_location(mrb);
  if (c == mrb->object_class) {
    mrb_str_cat_str(mrb, msg, mrb_format(mrb, "warning: constant ::%n is deprecated\n", sym));
  }
  else {
    mrb_str_cat_str(mrb, msg, mrb_format(mrb, "warning: constant %C::%n is deprecated\n", c, sym));
  }
  mrb_funcall_argv(mrb, w, MRB_SYM(warn), 1, &msg);
  return TRUE;
}

static mrb_value
const_get_nohook(mrb_state *mrb, struct RClass *base, mrb_sym sym, mrb_bool skip, mrb_bool load, struct RClass **ownerp)
{
  struct RClass *c = base, *start = skip ? NULL : base;
  mrb_value v;
  mrb_bool retry = FALSE;

  /* if skip then skip the current class (already searched) */
  if (skip) c = c->super;
L_RETRY:
  while (c) {
    /* The constants of the class the search starts from come before the
       ones of the modules prepended to it, and are not looked at again at
       its origin. For a class further up they come after, at its origin. */
    if ((c == start || (!MRB_FLAG_TEST(c, MRB_FL_CLASS_IS_PREPENDED) && const_owner(c) != start)) &&
        const_lookup(mrb, c, sym, &v, load)) {
      if (ownerp) *ownerp = c;
      return v;
    }
    c = c->super;
    if (!skip && c == mrb->object_class) break;
  }
  if (!retry && base->tt == MRB_TT_MODULE && skip) {
    c = start = mrb->object_class;
    retry = TRUE;
    goto L_RETRY;
  }
  return mrb_undef_value();
}

static mrb_value
const_missing(mrb_state *mrb, struct RClass *base, mrb_sym sym)
{
  mrb_value mod = mrb_obj_value(base);
  if (mrb_func_basic_p(mrb, mod, MRB_SYM(const_missing), mrb_mod_const_missing)) {
    return mrb_const_missing(mrb, mod, sym);
  }
  mrb_value name = mrb_symbol_value(sym);
  return mrb_funcall_argv(mrb, mod, MRB_SYM(const_missing), 1, &name);
}

/* *cachep, unless NULL, is cleared when the constant is deprecated, or
   when const_missing answers for it: the hook is called for each read, as
   in CRuby, and what it gives is not the constant */
static mrb_value
const_get(mrb_state *mrb, struct RClass *base, mrb_sym sym, mrb_bool skip, mrb_bool *cachep)
{
  struct RClass *owner;
  mrb_value v = const_get_nohook(mrb, base, sym, skip, TRUE, &owner);

  /* call const_missing hook */
  if (mrb_undef_p(v)) {
    if (cachep) *cachep = FALSE;
    return const_missing(mrb, base, sym);
  }
  if (const_warn_deprecated(mrb, owner, sym, v) && cachep) *cachep = FALSE;
  return v;
}

/* `mod::sym`, a constant path read: a private constant is not there to it,
   and const_missing is called as for one missing; the default one says it
   is private. */
mrb_value
mrb_vm_const_get_path(mrb_state *mrb, mrb_value mod, mrb_sym sym)
{
  struct RClass *owner;

  mod_const_check(mrb, mod);
  struct RClass *base = mrb_class_ptr(mod);
  mrb_value v = const_get_nohook(mrb, base, sym, FALSE, TRUE, &owner);
  if (mrb_undef_p(v)) return const_missing(mrb, base, sym);
  if (mrb_const_flags(mrb, owner, sym) & MRB_CONST_PRIVATE) {
    if (mrb_func_basic_p(mrb, mod, MRB_SYM(const_missing), mrb_mod_const_missing)) {
      mrb_name_error(mrb, sym, "private constant %C::%n referenced", const_owner(owner), sym);
    }
    return const_missing(mrb, base, sym);
  }
  const_warn_deprecated(mrb, owner, sym, v);
  return v;
}

mrb_value
mrb_exc_const_get(mrb_state *mrb, mrb_sym sym)
{
  return const_get_nohook(mrb, mrb->object_class, sym, FALSE, TRUE, NULL);
}

/*
 * Retrieves a constant from a module or class.
 *
 * It first checks if `mod` is a class or module, then calls the
 * internal `const_get` function to retrieve the constant.
 * This function will also call the `const_missing` hook if the
 * constant is not found.
 *
 * Args:
 *   mrb: The mruby state.
 *   mod: The module or class (mrb_value) from which to retrieve the constant.
 *   sym: The symbol representing the name of the constant.
 *
 * Returns:
 *   The value of the constant.
 *
 * Raises:
 *   E_TYPE_ERROR: If `mod` is not a class or module.
 *   E_NAME_ERROR: If the constant is not defined and `const_missing` is not defined or also raises an error.
 */
MRB_API mrb_value
mrb_const_get(mrb_state *mrb, mrb_value mod, mrb_sym sym)
{
  mod_const_check(mrb, mod);
  return const_get(mrb, mrb_class_ptr(mod), sym, FALSE, NULL);
}

static struct RClass*
proc_class(mrb_state *mrb, const struct RProc *proc)
{
  struct RClass *c = MRB_PROC_TARGET_CLASS(proc);
  return c ? c : mrb->object_class;
}

/* Whether a proc on the `upper` chain is a lexical scope of its own for
   the constant walk, the way a cref is in CRuby. A class or method body
   is one. A block is not: it runs in the class scope of the proc it was
   written in, so its class is the class around it, and it adds nothing.
   A proc given a class of its own, an eval string under a receiver,
   is a scope, as its cref is in CRuby. The caller leaves out the proc
   with no `upper`, the top level: it is not a scope of its own, and
   its class is reached through the ancestors after the lexical scopes,
   so that a superclass wins over a top-level constant.  A method written
   in a block given a class carries that class for a `def` in its body and
   is not a scope for the walk, as the cref CRuby pushes for such a block
   is skipped: the class the block was given is not where a constant in
   the method is read from. */
static mrb_bool
lexical_scope_p(mrb_state *mrb, const struct RProc *proc)
{
  if (MRB_PROC_GIVEN_P(proc)) return FALSE;
  if (MRB_PROC_SCOPE_P(proc)) return TRUE;
  return proc_class(mrb, proc) != proc_class(mrb, proc->upper);
}

/* the constant `sym` a lexical read finds; *cachep is cleared when it is
   deprecated, so that each read warns, or when const_missing gives it */
mrb_value
mrb_vm_const_get(mrb_state *mrb, mrb_sym sym, mrb_bool *cachep)
{
  const struct RProc *proc = mrb->c->ci->proc;
  struct RClass *c = mrb_vm_cref_class(mrb, mrb->c->ci), *c2;

  if (!c) c = mrb->object_class;
  mrb_value v;

  if (const_lookup(mrb, c, sym, &v, TRUE)) {
    if (const_warn_deprecated(mrb, c, sym, v)) *cachep = FALSE;
    return v;
  }
  for (proc = proc->upper; proc && proc->upper; proc = proc->upper) {
    if (!lexical_scope_p(mrb, proc)) continue;
    c2 = proc_class(mrb, proc);
    if (const_lookup(mrb, c2, sym, &v, TRUE)) {
      if (const_warn_deprecated(mrb, c2, sym, v)) *cachep = FALSE;
      return v;
    }
  }
  if (c->tt == MRB_TT_SCLASS) {
    v = const_get_nohook(mrb, c, sym, TRUE, TRUE, &c2);
    if (!mrb_undef_p(v)) {
      if (const_warn_deprecated(mrb, c2, sym, v)) *cachep = FALSE;
      return v;
    }

    mrb_value klass;
    for (c2 = c; c2 && c2->tt == MRB_TT_SCLASS; c2 = mrb_class_ptr(klass)) {
      if (!iv_get(mrb, class_iv_ptr(c2), MRB_SYM(__attached__), &klass)) {
        c2 = NULL;
        break;
      }
    }
    if (c2 && (c2->tt == MRB_TT_CLASS || c2->tt == MRB_TT_MODULE)) c = c2;
  }
  return const_get(mrb, c, sym, TRUE, cachep);
}

/* Non-raising lexical constant lookup for `defined?`. Mirrors the search
   order of mrb_vm_const_get but takes the lexical scope's proc as an argument
   (the caller's, via ci[-1]) and returns the value or undef, without invoking
   const_missing or raising. A pending autoload is loaded with `load`, and is
   returned as it is without: `defined?(A)` is "constant" with A's file still
   out, `defined?(A::B)` needs A itself. */
mrb_value
mrb_vm_const_get_noraise(mrb_state *mrb, mrb_callinfo *ci, mrb_sym sym, mrb_bool load)
{
  const struct RProc *proc = ci->proc;
  struct RClass *c = mrb_vm_cref_class(mrb, ci), *c2;

  if (!c) c = mrb->object_class;
  mrb_value v;

  if (const_lookup(mrb, c, sym, &v, load)) return v;
  for (proc = proc->upper; proc && proc->upper; proc = proc->upper) {
    if (!lexical_scope_p(mrb, proc)) continue;
    c2 = proc_class(mrb, proc);
    if (const_lookup(mrb, c2, sym, &v, load)) return v;
  }
  if (c->tt == MRB_TT_SCLASS) {
    v = const_get_nohook(mrb, c, sym, TRUE, load, NULL);
    if (!mrb_undef_p(v)) return v;

    mrb_value klass;
    for (c2 = c; c2 && c2->tt == MRB_TT_SCLASS; c2 = mrb_class_ptr(klass)) {
      if (!iv_get(mrb, class_iv_ptr(c2), MRB_SYM(__attached__), &klass)) {
        c2 = NULL;
        break;
      }
    }
    if (c2 && (c2->tt == MRB_TT_CLASS || c2->tt == MRB_TT_MODULE)) c = c2;
  }
  return const_get_nohook(mrb, c, sym, TRUE, load, NULL);
}

mrb_bool
mrb_vm_const_defined_p(mrb_state *mrb, mrb_callinfo *ci, mrb_sym sym)
{
  return !mrb_undef_p(mrb_vm_const_get_noraise(mrb, ci, sym, FALSE));
}

/* The lookup a constant path read makes from a module, `Mod::NAME`, without
   its hooks: the value, or undef where the name is missing, with no
   const_missing call and nothing raised.  A constant Object holds is out of
   reach from any other module here, as it is for the read, and so is a
   private constant. A pending autoload is loaded with `load`, as for
   mrb_vm_const_get_noraise(). */
mrb_value
mrb_const_get_noraise(mrb_state *mrb, struct RClass *mod, mrb_sym sym, mrb_bool load)
{
  struct RClass *owner;
  mrb_value v = const_get_nohook(mrb, mod, sym, FALSE, load, &owner);
  if (!mrb_undef_p(v) && (mrb_const_flags(mrb, owner, sym) & MRB_CONST_PRIVATE)) {
    return mrb_undef_value();
  }
  return v;
}

/*
 * Sets a constant in a module or class.
 *
 * It first checks if `mod` is a class or module.
 * If the value `v` being set is a class or module, it calls
 * `mrb_class_name_class` to set up the class/module name.
 * Then, it sets the constant using `mrb_obj_iv_set` and calls
 * the `const_added` hook.
 *
 * Args:
 *   mrb: The mruby state.
 *   mod: The module or class (mrb_value) in which to set the constant.
 *   sym: The symbol representing the name of the constant.
 *   v:   The value to set for the constant.
 *
 * Raises:
 *   E_TYPE_ERROR: If `mod` is not a class or module.
 */
#ifndef MRB_NO_CONST_CACHE
void
mrb_const_cache_clear(mrb_state *mrb)
{
  struct mrb_const_cache_entry *cc = mrb->const_cache;

  for (int i=0; i<MRB_CONST_CACHE_SIZE; cc++,i++) {
    cc->irep = NULL;
  }
}

/* The class an entry of the cache made in the frame is for. The body of a
   `class << obj` can be run for one object after the other, and the constants
   that the same code reads are not the same then. NULL outside of such a body,
   where the entry is for each frame of the irep, as in CRuby. */
struct RClass*
mrb_const_cache_scope(mrb_state *mrb, mrb_callinfo *ci)
{
  for (const struct RProc *p = ci->proc; p && !MRB_PROC_CFUNC_P(p); p = p->upper) {
    if (!MRB_PROC_CREF_P(p) || MRB_PROC_GIVEN_P(p)) continue;
    const struct RClass *c = MRB_PROC_TARGET_CLASS(p);
    if (c && c->tt == MRB_TT_SCLASS) return mrb_vm_cref_class(mrb, ci);
  }
  return NULL;
}

/* Forget the entries for a class before it is freed, for the same reason as
   those of an irep below. */
void
mrb_const_cache_forget_class(mrb_state *mrb, const struct RClass *c)
{
  struct mrb_const_cache_entry *cc = mrb->const_cache;

  for (int i=0; i<MRB_CONST_CACHE_SIZE; cc++,i++) {
    if (cc->scope == c) cc->irep = NULL;
  }
}

/* Forget the entries of one irep before its memory is freed. The cache is
   keyed by the irep's address, so the next irep allocated at that address
   would otherwise inherit answers resolved in another scope. */
void
mrb_const_cache_forget_irep(mrb_state *mrb, const mrb_irep *irep)
{
  struct mrb_const_cache_entry *cc = mrb->const_cache;

  for (int i=0; i<MRB_CONST_CACHE_SIZE; cc++,i++) {
    if (cc->irep == irep) cc->irep = NULL;
  }
}
#endif

MRB_API void
mrb_const_set(mrb_state *mrb, mrb_value mod, mrb_sym sym, mrb_value v)
{
  mod_const_check(mrb, mod);
  if (mrb_type(v) == MRB_TT_CLASS || mrb_type(v) == MRB_TT_MODULE) {
    mrb_class_name_class(mrb, mrb_class_ptr(mod), mrb_class_ptr(v), sym);
  }
  mrb_obj_iv_set(mrb, mrb_obj_ptr(mod), sym, v);
  mrb_const_cache_clear(mrb);

  if (!mrb->bootstrapping) {
    mrb_value name = mrb_symbol_value(sym);
    mrb_funcall_argv(mrb, mod, MRB_SYM(const_added), 1, &name);
  }
}

/*
 * Removes a constant from a module or class.
 *
 * It first checks if `mod` is a class or module, then removes the
 * constant using `mrb_iv_remove`.
 *
 * Args:
 *   mrb: The mruby state.
 *   mod: The module or class (mrb_value) from which to remove the constant.
 *   sym: The symbol representing the name of the constant.
 *
 * Raises:
 *   E_TYPE_ERROR: If `mod` is not a class or module.
 */
MRB_API void
mrb_const_remove(mrb_state *mrb, mrb_value mod, mrb_sym sym)
{
  mod_const_check(mrb, mod);
  mrb_iv_remove(mrb, mod, sym);
  mrb_const_flags_set(mrb, mrb_class_ptr(mod), sym, MRB_CONST_PRIVATE|MRB_CONST_DEPRECATED, FALSE);
  mrb_const_cache_clear(mrb);
}

/*
 * Defines a constant in a module or class using a symbol for the name.
 *
 * This is a direct way to set a constant without triggering `const_added` hook.
 *
 * Args:
 *   mrb:  The mruby state.
 *   mod:  The module or class (struct RClass*) in which to define the constant.
 *   name: The symbol representing the name of the constant.
 *   v:    The value to set for the constant.
 */
MRB_API void
mrb_define_const_id(mrb_state *mrb, struct RClass *mod, mrb_sym name, mrb_value v)
{
  mrb_obj_iv_set(mrb, (struct RObject*)mod, name, v);
  mrb_const_cache_clear(mrb);
}

/*
 * Defines a constant in a module or class using a C string for the name.
 *
 * This is a direct way to set a constant without triggering `const_added` hook.
 * The C string name is interned into a symbol.
 *
 * Args:
 *   mrb:  The mruby state.
 *   mod:  The module or class (struct RClass*) in which to define the constant.
 *   name: The C string representing the name of the constant.
 *   v:    The value to set for the constant.
 */
MRB_API void
mrb_define_const(mrb_state *mrb, struct RClass *mod, const char *name, mrb_value v)
{
  mrb_obj_iv_set(mrb, (struct RObject*)mod, mrb_intern_cstr(mrb, name), v);
}

/*
 * Defines a global constant.
 *
 * Global constants are defined in the `Object` class.
 * This function is a convenience wrapper around `mrb_define_const`.
 *
 * Args:
 *   mrb:  The mruby state.
 *   name: The C string representing the name of the global constant.
 *   val:  The value to set for the global constant.
 */
MRB_API void
mrb_define_global_const(mrb_state *mrb, const char *name, mrb_value val)
{
  mrb_define_const(mrb, mrb->object_class, name, val);
}

struct const_i_arg {
  struct RClass *c;
  mrb_value ary;
};

/* a private constant is not listed */
static int
const_i(mrb_state *mrb, mrb_sym sym, mrb_value v, void *p)
{
  struct const_i_arg *arg = (struct const_i_arg*)p;
  mrb_value ary = arg->ary;
  mrb_int len;
  const char* s = mrb_sym_name_len(mrb, sym, &len);

  if (len >= 1 && ISUPPER(s[0]) && !(mrb_const_flags(mrb, arg->c, sym) & MRB_CONST_PRIVATE)) {
    mrb_int i, alen = RARRAY_LEN(ary);

    for (i=0; i<alen; i++) {
      if (mrb_symbol(RARRAY_PTR(ary)[i]) == sym)
        break;
    }
    if (i==alen) {
      mrb_ary_push(mrb, ary, mrb_symbol_value(sym));
    }
  }
  return 0;
}

mrb_value
mrb_mod_const_at(mrb_state *mrb, struct RClass *c, mrb_value ary)
{
  struct const_i_arg arg = { c, ary };
  iv_foreach(mrb, class_iv_ptr(c), const_i, &arg);
  return ary;
}

/* 15.2.2.4.24 */
/*
 *  call-seq:
 *     mod.constants    -> array
 *
 *  Returns an array of all names of constants defined in the receiver.
 */
mrb_value
mrb_mod_constants(mrb_state *mrb, mrb_value mod)
{
  mrb_bool inherit = TRUE;
  struct RClass *c = mrb_class_ptr(mod);

  mrb_get_args(mrb, "|b", &inherit);
  mrb_value ary = mrb_ary_new(mrb);
  while (c) {
    mrb_mod_const_at(mrb, c, ary);
    if (!inherit) break;
    c = c->super;
    if (c == mrb->object_class) break;
  }
  return ary;
}

/* A virtual global's dispatch table, held behind a sentinel stored in the
 * globals table itself: the name stays defined and listed, marking is the
 * table's ordinary marking, and an ordinary global pays one type test on
 * access. What the sentinel must never do is leak into Ruby as the
 * variable's value, which is what the dispatch in mrb_gv_get()/mrb_gv_set()
 * guarantees. */
struct gv_virtual {
  mrb_value (*get)(mrb_state *mrb);
  void (*set)(mrb_state *mrb, mrb_value v);
};

static void
gv_virtual_free(mrb_state *mrb, void *p)
{
  mrb_free(mrb, p);
}

static const mrb_data_type gv_virtual_type = { "gv_virtual", gv_virtual_free };

static const struct gv_virtual*
gv_virtual_check(mrb_value v)
{
  if (mrb_data_p(v) && DATA_TYPE(v) == &gv_virtual_type) {
    return (const struct gv_virtual*)DATA_PTR(v);
  }
  return NULL;
}

/*
 * Registers `sym` as a virtual global variable dispatching to `get` and
 * `set`. See <mruby/variable.h>.
 */
MRB_API void
mrb_gv_define_virtual(mrb_state *mrb, mrb_sym sym, mrb_value (*get)(mrb_state*), void (*set)(mrb_state*, mrb_value))
{
  /* classless, the way struct RSvar is: an internal object with no class
     is what mruby-objectspace's each_object filter hides, so the sentinel
     cannot be fished out of the heap and stored where the dispatch below
     would mistake it for a second virtual variable */
  struct RData *d = mrb_data_object_alloc(mrb, NULL, NULL, &gv_virtual_type);
  struct gv_virtual *vt = (struct gv_virtual*)mrb_malloc(mrb, sizeof(struct gv_virtual));

  vt->get = get;
  vt->set = set;
  d->data = vt;
  if (!mrb->globals) {
    mrb->globals = iv_new(mrb);
  }
  iv_put(mrb, mrb->globals, sym, mrb_obj_value(d));
}

/*
 * Retrieves a global variable.
 *
 * Args:
 *   mrb: The mruby state.
 *   sym: The symbol representing the name of the global variable.
 *
 * Returns:
 *   The value of the global variable, or mrb_nil_value() if the
 *   global variable is not defined.
 */
MRB_API mrb_value
mrb_gv_get(mrb_state *mrb, mrb_sym sym)
{
  mrb_value v;

  if (iv_get(mrb, mrb->globals, sym, &v)) {
    const struct gv_virtual *vt = gv_virtual_check(v);
    if (vt) return vt->get(mrb);
    return v;
  }
  return mrb_nil_value();
}

/* Whether a global variable has been assigned, for `defined?($g)`. */
mrb_bool
mrb_gv_defined(mrb_state *mrb, mrb_sym sym)
{
  mrb_value v;
  return iv_get(mrb, mrb->globals, sym, &v) != 0;
}

/* iv_put() for the globals table: an ordinary name already present is
 * stored in place off the one search above, a fresh name falls through
 * to iv_put(), and a virtual name is never overwritten, its dispatch
 * pair handed back instead for the caller to route the value through. */
static const struct gv_virtual*
gv_put(mrb_state *mrb, iv_tbl *t, mrb_sym sym, mrb_value val)
{
  if (t->alloc == 0) {
    iv_rehash(mrb, t);
  }

  mrb_sym   *keys = (mrb_sym*)&t->ptr[t->alloc];
  mrb_value *vals =  t->ptr;
  int lo = iv_bsearch_idx(keys, t->size, sym);

  if (lo < t->size && keys[lo] == sym) {
    const struct gv_virtual *vt = gv_virtual_check(vals[lo]);
    if (vt) return vt;
    vals[lo] = val;
    return NULL;
  }
  iv_put(mrb, t, sym, val);
  return NULL;
}

/*
 * Sets a global variable.
 *
 * If the global variable table (`mrb->globals`) does not exist, it is created.
 *
 * Args:
 *   mrb: The mruby state.
 *   sym: The symbol representing the name of the global variable.
 *   v:   The value to set for the global variable.
 */
MRB_API void
mrb_gv_set(mrb_state *mrb, mrb_sym sym, mrb_value v)
{
  if (!mrb->globals) {
    mrb->globals = iv_new(mrb);
  }
  const struct gv_virtual *vt = gv_put(mrb, mrb->globals, sym, v);
  if (vt) {
    vt->set(mrb, v);
  }
}

/*
 * Removes a global variable.
 *
 * Args:
 *   mrb: The mruby state.
 *   sym: The symbol representing the name of the global variable to remove.
 */
MRB_API void
mrb_gv_remove(mrb_state *mrb, mrb_sym sym)
{
  iv_del(mrb, mrb->globals, sym, NULL);
}

static int
gv_i(mrb_state *mrb, mrb_sym sym, mrb_value v, void *p)
{
  mrb_value ary = *(mrb_value*)p;
  mrb_ary_push(mrb, ary, mrb_symbol_value(sym));
  return 0;
}

/* Iterate over the global variable table.
 *
 * `mrb_iv_foreach` only reaches the instance variables of an object; the
 * globals live in `mrb->globals`, a table of their own that nothing outside
 * this file can name. Symbol GC needs to walk it to keep the names of live
 * globals from being swept.
 */
void
mrb_gv_foreach(mrb_state *mrb, mrb_iv_foreach_func *func, void *p)
{
  iv_foreach(mrb, mrb->globals, func, p);
}

/* 15.3.1.2.4  */
/* 15.3.1.3.14 */
/*
 *  call-seq:
 *     global_variables    -> array
 *
 *  Returns an array of the names of global variables.
 *
 *     global_variables.grep /std/   #=> [:$stdin, :$stdout, :$stderr]
 */
mrb_value
mrb_f_global_variables(mrb_state *mrb, mrb_value self)
{
  iv_tbl *t = mrb->globals;
  mrb_value ary = mrb_ary_new(mrb);

  iv_foreach(mrb, t, gv_i, &ary);
  return ary;
}

static mrb_bool
const_defined_0(mrb_state *mrb, mrb_value mod, mrb_sym id, mrb_bool exclude, mrb_bool recurse)
{
  struct RClass *klass = mrb_class_ptr(mod);
  struct RClass *tmp;
  mrb_bool mod_retry = FALSE;

  tmp = klass;
retry:
  while (tmp) {
    if (const_lookup(mrb, tmp, id, NULL, FALSE)) {
      return TRUE;
    }
    if (!recurse && (klass != mrb->object_class)) break;
    tmp = tmp->super;
  }
  if (!exclude && !mod_retry && (klass->tt == MRB_TT_MODULE)) {
    mod_retry = TRUE;
    tmp = mrb->object_class;
    goto retry;
  }
  return FALSE;
}

/*
 * Checks if a constant is defined in a module or class or its ancestors.
 *
 * This function calls `const_defined_0` with `recurse = TRUE`, meaning
 * it will search the superclass chain.
 *
 * Args:
 *   mrb: The mruby state.
 *   mod: The module or class (mrb_value) to check.
 *   id:  The symbol representing the name of the constant.
 *
 * Returns:
 *   TRUE if the constant is defined, FALSE otherwise.
 */
MRB_API mrb_bool
mrb_const_defined(mrb_state *mrb, mrb_value mod, mrb_sym id)
{
  return const_defined_0(mrb, mod, id, TRUE, TRUE);
}

/*
 * Checks if a constant is defined directly in a module or class.
 *
 * This function calls `const_defined_0` with `recurse = FALSE`, meaning
 * it will only search the given module/class, not its ancestors.
 *
 * Args:
 *   mrb: The mruby state.
 *   mod: The module or class (mrb_value) to check.
 *   id:  The symbol representing the name of the constant.
 *
 * Returns:
 *   TRUE if the constant is defined directly in the module/class, FALSE otherwise.
 */
MRB_API mrb_bool
mrb_const_defined_at(mrb_state *mrb, mrb_value mod, mrb_sym id)
{
  return const_defined_0(mrb, mod, id, TRUE, FALSE);
}

/*
 * Retrieves an attribute (instance variable) from an object.
 *
 * This function is a simple wrapper around `mrb_iv_get`.
 *
 * Args:
 *   mrb: The mruby state.
 *   obj: The object (mrb_value) from which to retrieve the attribute.
 *   id:  The symbol representing the name of the attribute (instance variable).
 *
 * Returns:
 *   The value of the attribute, or mrb_nil_value() if not defined.
 */
MRB_API mrb_value
mrb_attr_get(mrb_state *mrb, mrb_value obj, mrb_sym id)
{
  return mrb_iv_get(mrb, obj, id);
}

struct csym_arg {
  struct RClass *c;
  mrb_sym sym;
};

static int
csym_i(mrb_state *mrb, mrb_sym sym, mrb_value v, void *p)
{
  struct csym_arg *a = (struct csym_arg*)p;
  struct RClass *c = a->c;

  if (mrb_type(v) == c->tt && mrb_class_ptr(v) == c) {
    a->sym = sym;
    return 1;     /* stop iteration */
  }
  return 0;
}

static mrb_sym
find_class_sym(mrb_state *mrb, struct RClass *outer, struct RClass *c)
{
  struct csym_arg arg;

  if (!outer) return 0;
  if (outer == c) return 0;
  arg.c = c;
  arg.sym = 0;
  iv_foreach(mrb, class_iv_ptr(outer), csym_i, &arg);
  return arg.sym;
}

MRB_API struct RClass*
mrb_class_outer(mrb_state *mrb, struct RClass *c)
{
  mrb_value ov = mrb_obj_iv_get(mrb, (struct RObject*)c, MRB_SYM(__outer__));
  if (mrb_nil_p(ov)) return NULL;
  switch (mrb_type(ov)) {
  case MRB_TT_CLASS:
  case MRB_TT_MODULE:
    return mrb_class_ptr(ov);
  default:
    break;
  }
  return NULL;
}

static mrb_bool
detect_outer_loop(mrb_state *mrb, struct RClass *c)
{
  struct RClass *t = c;         /* tortoise */
  struct RClass *h = c;         /* hare */

  for (;;) {
    if (h == NULL) return FALSE;
    h = mrb_class_outer(mrb, h);
    if (h == NULL) return FALSE;
    h = mrb_class_outer(mrb, h);
    t = mrb_class_outer(mrb, t);
    if (t == h) return TRUE;
  }
}

mrb_value
mrb_class_find_path(mrb_state *mrb, struct RClass *c)
{
  if (detect_outer_loop(mrb, c)) return mrb_nil_value();
  struct RClass *outer = mrb_class_outer(mrb, c);
  if (outer == NULL) return mrb_nil_value();

  mrb_sym name = find_class_sym(mrb, outer, c);
  if (name == 0) return mrb_nil_value();

  mrb_value path = mrb_str_new_capa(mrb, 40);
  const char *cname = mrb_class_name(mrb, outer);
  mrb_str_cat_cstr(mrb, path, cname);
  mrb_str_cat_cstr(mrb, path, "::");

  mrb_int len;
  const char *str = mrb_sym_name_len(mrb, name, &len);
  mrb_str_cat(mrb, path, str, len);
  if (RSTRING_PTR(path)[0] != '#') {
    iv_del(mrb, c->iv, MRB_SYM(__outer__), NULL);
    iv_put(mrb, c->iv, MRB_SYM(__classname__), path);
    mrb_field_write_barrier_value(mrb, (struct RBasic*)c, path);
    path = mrb_str_dup(mrb, path);
  }
  return path;
}

size_t
mrb_obj_iv_tbl_memsize(mrb_value obj)
{
  struct RObject *o = mrb_obj_ptr(obj);
  if (MRB_OBJ_SHAPED_P(o)) {
    mrb_shaped_iv *siv = (mrb_shaped_iv*)o->iv;
    if (!siv) return 0;
    return offsetof(mrb_shaped_iv, values) +
           sizeof(mrb_value) * siv->shape->count;
  }
  iv_tbl *t = o->iv;
  if (t == NULL) return 0;
  return sizeof(iv_tbl) + t->alloc*(sizeof(mrb_value)+sizeof(mrb_sym));
}

#define identchar(c) (ISALNUM(c) || (c) == '_' || !ISASCII(c))

mrb_bool
mrb_ident_p(const char *s, mrb_int len)
{
  for (mrb_int i = 0; i < len; i++) {
    if (!identchar(s[i])) return FALSE;
  }
  return TRUE;
}
