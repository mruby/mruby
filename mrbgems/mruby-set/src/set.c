/*
** set.c - Set class
**
** See Copyright Notice in mruby.h
*/

#include <mruby.h>
#include <mruby/array.h>
#include <mruby/class.h>
#include <mruby/hash.h>
#include <mruby/string.h>
#include <mruby/variable.h>
#include <mruby/proc.h>
#include <mruby/data.h>
#include <mruby/internal.h>
#include <mruby/error.h>
#include <string.h>

/* Hash and equality functions for mrb_value keys. #hash and #eql? can raise,
   so nothing may be left halfway where one of these is called. What they leave
   in the arena is released: a rebuild calls them for every element. */
static inline uint32_t
kset_hash_value(mrb_state *mrb, mrb_value key)
{
  int ai = mrb_gc_arena_save(mrb);
  uint32_t code = (uint32_t)mrb_obj_hash_code(mrb, key);
  mrb_gc_arena_restore(mrb, ai);
  return code;
}

/* Compare common key types directly in C, mirroring Hash's obj_eql, so an
   ordinary Set never re-enters the VM for #eql?. Returns FALSE for the others,
   which are for kset_call_eql() to compare. */
static inline mrb_bool
kset_equal_builtin(mrb_state *mrb, mrb_value a, mrb_value b, mrb_bool *eq)
{
  switch (mrb_type(a)) {
  case MRB_TT_STRING:
    *eq = mrb_str_equal(mrb, a, b);
    return TRUE;
  case MRB_TT_SYMBOL:
    *eq = mrb_symbol_p(b) && mrb_symbol(a) == mrb_symbol(b);
    return TRUE;
  case MRB_TT_INTEGER:
    *eq = mrb_integer_p(b) && mrb_integer(a) == mrb_integer(b);
    return TRUE;
#ifndef MRB_NO_FLOAT
  case MRB_TT_FLOAT:
    *eq = mrb_float_p(b) && mrb_float(a) == mrb_float(b);
    return TRUE;
#endif
  default:
    return FALSE;
  }
}

static mrb_bool
kset_call_eql(mrb_state *mrb, mrb_value a, mrb_value b)
{
  int ai = mrb_gc_arena_save(mrb);
  /* the call may delete a from the set, and what is there after it is
     compared with a */
  mrb_gc_protect(mrb, a);
  mrb_bool eql = mrb_eql(mrb, a, b);
  mrb_gc_arena_restore(mrb, ai);
  return eql;
}

#define GOLDEN_RATIO_PRIME 0x9e3779b97f4a7c15ULL

/* The hash function of a Set that compares by identity, which calls nothing */
static inline uint32_t
kset_hash_identity(mrb_value key)
{
  /* the object, as mrb_obj_eq() tells objects apart; an id is an address
     more often than not, whose low bits say little */
  return (uint32_t)(((uint64_t)mrb_obj_id(key) * GOLDEN_RATIO_PRIME) >> 32);
}

/*
 * The table of a Set. The elements are in an array, in the order they were
 * added, and an open addressing index of their positions follows it:
 *
 *   [keys: kset_capa(n_buckets)] [used: uint32_t] [first: uint32_t] [index: n_buckets]
 *
 * `used` is the number of the keys taken. A deleted element leaves undef in
 * its place, which is not used again before the table is rebuilt. `first` is
 * the position of the first key that is not deleted, so that a set emptied from
 * the front is not searched for it each time. An index
 * entry is the position of a key plus one, or zero for an empty one, in the
 * smallest type that has room for them. That of a deleted element stays, so
 * that a probe goes on over it. There are thus as many entries taken as there
 * are keys, and kset_capa() keeps some empty for a probe to stop at.
 *
 * A set of a few elements has no index (n_buckets is 0) and no deleted keys;
 * it is searched in order.
 */
typedef uint32_t kset_iter_t;

typedef struct kset {
  void *data;
  uint32_t n_buckets;   /* number of index entries (power of 2) */
  uint32_t size;        /* number of elements */
} kset_t;

#define KSET_SMALL_LIMIT 4
#define KSET_MIN_BUCKETS 8

/* the number of keys a table has room for: 87.5% of the index */
#define kset_capa(n_buckets) ((n_buckets) - ((n_buckets)>>3))

#define kset_small_p(s) ((s)->n_buckets == 0)
#define kset_keys(s) ((mrb_value*)(s)->data)
#define kset_used(s) (*(uint32_t*)(kset_keys(s) + kset_capa((s)->n_buckets)))
#define kset_first(s) ((&kset_used(s))[1])
#define kset_index(s) ((void*)(&kset_used(s) + 2))
#define kset_size(s) ((s)->size)
#define kset_key(s, k) (kset_keys(s)[k])
#define kset_exist(s, k) (!mrb_undef_p(kset_key(s, k)))
#define kset_begin(s) (kset_small_p(s) ? 0 : kset_first(s))
#define kset_end(s) (kset_small_p(s) ? (s)->size : kset_used(s))
#define kset_is_end(s, k) ((k) >= kset_end(s))

#define KSET_FOREACH(s, k) \
  for (kset_iter_t k = kset_begin(s); !kset_is_end(s, k); k++) \
    if (kset_exist(s, k))

/* Helper macros for set state checking */
#define kset_is_uninitialized(s) ((s)->data == NULL)
#define kset_is_empty(s) (kset_is_uninitialized(s) || kset_size(s) == 0)

/*
 * #hash and #eql? can change the very set they are called for. Where that made
 * a new table, the one being searched is gone, so the search is given up, the
 * way Hash does with H_CHECK_MODIFIED. The address alone is not enough: the
 * allocator can hand a smaller table back at the address the old one had.
 */
#define KSET_CHECK_MODIFIED(mrb, s, data0, n0) \
  do { \
    if ((s)->data != (data0) || (s)->n_buckets != (n0)) \
      mrb_raise((mrb), E_RUNTIME_ERROR, "hash table modified during callback"); \
  } while (0)

static inline size_t
kset_index_size(uint32_t n_buckets)
{
  if (n_buckets <= UINT8_MAX+1) return n_buckets;
  if (n_buckets <= UINT16_MAX+1) return (size_t)n_buckets * sizeof(uint16_t);
  return (size_t)n_buckets * sizeof(uint32_t);
}

static inline uint32_t
kset_index_get(const kset_t *set, uint32_t i)
{
  const void *index = kset_index(set);
  if (set->n_buckets <= UINT8_MAX+1) return ((const uint8_t*)index)[i];
  if (set->n_buckets <= UINT16_MAX+1) return ((const uint16_t*)index)[i];
  return ((const uint32_t*)index)[i];
}

static inline void
kset_index_set(kset_t *set, uint32_t i, uint32_t v)
{
  void *index = kset_index(set);
  if (set->n_buckets <= UINT8_MAX+1) ((uint8_t*)index)[i] = (uint8_t)v;
  else if (set->n_buckets <= UINT16_MAX+1) ((uint16_t*)index)[i] = (uint16_t)v;
  else ((uint32_t*)index)[i] = v;
}

/* The size of the memory a table takes */
static size_t
kset_data_size(uint32_t n_buckets)
{
  if (n_buckets == 0) return sizeof(mrb_value) * KSET_SMALL_LIMIT;
  return sizeof(mrb_value) * kset_capa(n_buckets) + sizeof(uint32_t) * 2 + kset_index_size(n_buckets);
}

static void
kset_clear(kset_t *set)
{
  set->size = 0;
  if (!kset_small_p(set)) {
    kset_used(set) = kset_first(set) = 0;
    memset(kset_index(set), 0, kset_index_size(set->n_buckets));
  }
}

/* Give a set an empty table with room for size elements */
static void
kset_init_data(mrb_state *mrb, kset_t *set, uint32_t size)
{
  uint32_t n_buckets = 0;
  if (size > KSET_SMALL_LIMIT) {
    n_buckets = KSET_MIN_BUCKETS;
    while (kset_capa(n_buckets) < size) n_buckets *= 2;
  }
  set->data = mrb_malloc(mrb, kset_data_size(n_buckets));
  set->n_buckets = n_buckets;
  kset_clear(set);
}

static void
kset_destroy_data(mrb_state *mrb, kset_t *set)
{
  mrb_free(mrb, set->data);
  set->data = NULL;
}

/* Make dst a copy of src, which has a table */
static void
kset_replace(mrb_state *mrb, kset_t *dst, const kset_t *src)
{
  size_t size = kset_data_size(src->n_buckets);
  void *data = mrb_malloc(mrb, size);
  if (kset_small_p(src)) size = sizeof(mrb_value) * src->size;
  memcpy(data, src->data, size);
  mrb_free(mrb, dst->data);
  dst->data = data;
  dst->n_buckets = src->n_buckets;
  dst->size = src->size;
}

/* Embedded set structure in RSet - exactly 3 pointers */
struct RSet {
  MRB_OBJECT_HEADER;
  kset_t set; /* Embedded directly, not a pointer */
};

mrb_static_assert_object_size(struct RSet);

#define mrb_set_ptr(o) ((struct RSet*)mrb_obj_ptr(o))

/* Get pointer to embedded set */
static kset_t*
set_get_kset(mrb_state *mrb, mrb_value self)
{
  mrb_check_type(mrb, self, MRB_TT_SET);
  return &mrb_set_ptr(self)->set;
}

/* The set of self for a method that changes it, which a frozen Set refuses */
static kset_t*
set_get_kset_mut(mrb_state *mrb, mrb_value self)
{
  kset_t *set = set_get_kset(mrb, self);
  mrb_check_frozen_value(mrb, self);
  return set;
}

/* Get RSet pointer from embedded kset_t pointer */
#define kset_to_rset(kset) ((struct RBasic*)((char*)(kset) - offsetof(struct RSet, set)))

/* Flag of a Set that compares its elements by identity */
#define MRB_SET_COMPARE_BY_IDENTITY (1 << 0)
#define kset_identity_p(s) ((mrb_bool)((kset_to_rset(s)->flags & MRB_SET_COMPARE_BY_IDENTITY) != 0))

static kset_iter_t kset_put2(mrb_state *mrb, kset_t *set, mrb_value key, int *ret);
#define kset_put(mrb, s, k) kset_put2(mrb, s, k, NULL)

/* Move the elements to a new table with room for size of them, which compares
   by identity or not. That calls #hash and #eql?, which can raise. Until it is
   done the new table belongs to a Set of its own, which the GC marks, and frees
   when the move is given up. */
static void
kset_rebuild(mrb_state *mrb, kset_t *set, uint32_t size, mrb_bool identity)
{
  void *data = set->data;
  uint32_t n_buckets = set->n_buckets, size0 = set->size;
  int ai = mrb_gc_arena_save(mrb);
  struct RSet *to = MRB_OBJ_ALLOC(mrb, MRB_TT_SET, NULL);
  int ai2 = mrb_gc_arena_save(mrb);

  if (identity) to->flags |= MRB_SET_COMPARE_BY_IDENTITY;
  kset_init_data(mrb, &to->set, size);
  KSET_FOREACH(set, k) {
    mrb_value key = kset_key(set, k);
    mrb_gc_protect(mrb, key);
    kset_put(mrb, &to->set, key);
    mrb_field_write_barrier_value(mrb, (struct RBasic*)to, key);
    if (set->data != data || set->n_buckets != n_buckets || set->size != size0) {
      mrb_raise(mrb, E_RUNTIME_ERROR, "hash table modified during callback");
    }
    mrb_gc_arena_restore(mrb, ai2);
  }
  *set = to->set;
  to->set.data = NULL;
  mrb_free(mrb, data);
  if (identity) kset_to_rset(set)->flags |= MRB_SET_COMPARE_BY_IDENTITY;
  else kset_to_rset(set)->flags &= ~MRB_SET_COMPARE_BY_IDENTITY;
  mrb_gc_arena_restore(mrb, ai);
}

/* Whether the element at k is the same as key. Sets *moved where the comparison
   put another element there; one that is only deleted is not the same. */
static inline mrb_bool
kset_equal_at(mrb_state *mrb, kset_t *set, kset_iter_t k, mrb_value key, mrb_bool *moved)
{
  mrb_value elem = kset_key(set, k);
  mrb_bool eq;

  if (kset_identity_p(set)) return mrb_obj_eq(mrb, elem, key);
  if (kset_equal_builtin(mrb, elem, key, &eq)) return eq;

  void *data = set->data;
  uint32_t n_buckets = set->n_buckets;
  eq = kset_call_eql(mrb, elem, key);
  KSET_CHECK_MODIFIED(mrb, set, data, n_buckets);
  if (kset_is_end(set, k)) {
    *moved = TRUE;
    return FALSE;
  }
  if (!kset_exist(set, k)) return FALSE;
  *moved = !mrb_obj_eq(mrb, kset_key(set, k), elem);
  return eq && !*moved;
}

/* kset_find() without starting again: returns FALSE where it has to */
static inline mrb_bool
kset_search(mrb_state *mrb, kset_t *set, mrb_value key, kset_iter_t *kp, uint32_t *bucket)
{
  mrb_bool moved = FALSE;

  if (kset_small_p(set)) {
    kset_iter_t k;
    for (k = 0; k < set->size; k++) {
      if (kset_equal_at(mrb, set, k, key, &moved)) break;
      if (moved) return FALSE;
    }
    *kp = k;
    return TRUE;
  }

  uint32_t i, step = 0, v;
  if (kset_identity_p(set)) {
    i = kset_hash_identity(key);
  }
  else {
    void *data = set->data;
    uint32_t n_buckets = set->n_buckets;
    i = kset_hash_value(mrb, key);
    KSET_CHECK_MODIFIED(mrb, set, data, n_buckets);
  }
  uint32_t mask = set->n_buckets - 1;
  i &= mask;
  while ((v = kset_index_get(set, i)) != 0) {
    if (kset_exist(set, v-1)) {
      if (kset_equal_at(mrb, set, v-1, key, &moved)) {
        *kp = v-1;
        return TRUE;
      }
      if (moved) return FALSE;
    }
    i = (i + ++step) & mask;
  }
  *kp = kset_end(set);
  *bucket = i;
  return TRUE;
}

/* Look for key. Returns its position, or kset_end() where it is not in the set;
   *bucket is then the empty index entry the search stopped at.

   A comparison can delete elements, the one it is made with too. Where others
   have moved to its place by that, the search starts again. It does so for a
   smaller set each time, and so comes to an end; a set that did not get smaller
   had its elements replaced, which is refused as a new table is. */
static kset_iter_t
kset_find(mrb_state *mrb, kset_t *set, mrb_value key, uint32_t *bucket)
{
  for (;;) {
    uint32_t size = set->size;
    kset_iter_t k;
    if (kset_search(mrb, set, key, &k, bucket)) return k;
    if (set->size >= size) {
      mrb_raise(mrb, E_RUNTIME_ERROR, "hash table modified during callback");
    }
  }
}

static kset_iter_t
kset_get(mrb_state *mrb, kset_t *set, mrb_value key)
{
  uint32_t bucket;
  return kset_find(mrb, set, key, &bucket);
}

/* Add key behind the others unless it is there; *ret tells if it was added */
static kset_iter_t
kset_put2(mrb_state *mrb, kset_t *set, mrb_value key, int *ret)
{
  for (;;) {
    uint32_t bucket = 0;
    kset_iter_t k = kset_find(mrb, set, key, &bucket);
    if (!kset_is_end(set, k)) {
      if (ret) *ret = 0;
      return k;
    }
    if (k < (kset_small_p(set) ? KSET_SMALL_LIMIT : kset_capa(set->n_buckets))) {
      kset_key(set, k) = key;
      if (!kset_small_p(set)) {
        kset_index_set(set, bucket, k+1);
        kset_used(set) = k+1;
      }
      set->size++;
      if (ret) *ret = 1;
      return k;
    }
    /* No room. Elements added and deleted in turn use up the keys, however few
       there are at a time: where enough are deleted, a table of the same size
       will do. */
    uint32_t n = set->n_buckets;
    kset_rebuild(mrb, set, k - set->size >= n/4 && n > 0 ? k : k+1, kset_identity_p(set));
  }
}

/* Delete the element at k, which there is one at */
static void
kset_del(kset_t *set, kset_iter_t k)
{
  mrb_value *keys = kset_keys(set);
  set->size--;
  if (kset_small_p(set)) {
    for (; k < set->size; k++) keys[k] = keys[k+1];
  }
  else {
    keys[k] = mrb_undef_value();
    if (k == kset_first(set)) {
      do k++; while (!kset_is_end(set, k) && !kset_exist(set, k));
      kset_first(set) = k;
    }
  }
}

/* Make a set compare by identity, or by #eql? again. The table is a new one
   where it has elements, so that an operation whose callback comes here
   finds it modified (see KSET_CHECK_MODIFIED). */
static void
kset_compare_as(mrb_state *mrb, kset_t *set, mrb_bool identity)
{
  if (identity == kset_identity_p(set)) return;
  if (!kset_is_uninitialized(set) && (set->n_buckets > 0 || set->size > 0)) {
    kset_rebuild(mrb, set, kset_small_p(set) ? set->size : kset_capa(set->n_buckets), identity);
  }
  else if (identity) kset_to_rset(set)->flags |= MRB_SET_COMPARE_BY_IDENTITY;
  else kset_to_rset(set)->flags &= ~MRB_SET_COMPARE_BY_IDENTITY;
}

/* A new empty Set of class c. The initialize of a subclass may not call super,
   which leaves the table to be made here. */
static mrb_value
set_new(mrb_state *mrb, struct RClass *c)
{
  mrb_value obj = mrb_obj_new(mrb, c, 0, NULL);
  kset_t *set = set_get_kset(mrb, obj);
  if (kset_is_uninitialized(set)) kset_init_data(mrb, set, 0);
  return obj;
}

/* A new empty Set of the class of self that compares as self does */
static mrb_value
set_new_like(mrb_state *mrb, mrb_value self)
{
  mrb_value obj = set_new(mrb, mrb_obj_class(mrb, self));
  kset_compare_as(mrb, set_get_kset(mrb, obj), kset_identity_p(set_get_kset(mrb, self)));
  return obj;
}

/* Copy all elements from src to dst (merge operation). Adding one may call
   the #hash of others, as dst grows, which can empty src: each is kept on the
   arena while it is added. */
static void
kset_copy_merge(mrb_state *mrb, kset_t *dst, kset_t *src)
{
  /* going through a set while adding to it might not end: a NaN is not found */
  if (dst != src && !kset_is_empty(src)) {
    struct RBasic *dst_obj = kset_to_rset(dst);
    int ai = mrb_gc_arena_save(mrb);
    KSET_FOREACH(src, k) {
      mrb_value key = kset_key(src, k);
      mrb_gc_protect(mrb, key);
      kset_put(mrb, dst, key);
      mrb_field_write_barrier_value(mrb, dst_obj, key);
      mrb_gc_arena_restore(mrb, ai);
    }
  }
}

/* Helper function to ensure set is initialized */
static void
set_ensure_initialized(mrb_state *mrb, kset_t *set)
{
  if (kset_is_uninitialized(set)) {
    mrb_raise(mrb, E_RUNTIME_ERROR, "uninitialized Set");
  }
}

/* Mark function for Set instances */
size_t
mrb_gc_mark_set(mrb_state *mrb, struct RBasic *obj)
{
  struct RSet *s = (struct RSet*)obj;
  kset_t *set = &s->set;
  if (kset_is_empty(set)) return 0;

  KSET_FOREACH(set, k) {
    mrb_gc_mark_value(mrb, kset_key(set, k));
  }
  return set->size;
}

void
mrb_set_foreach(mrb_state *mrb, struct RBasic *obj, void (*func)(mrb_state*, mrb_value, void*), void *data)
{
  struct RSet *s = (struct RSet*)obj;
  kset_t *set = &s->set;
  if (kset_is_empty(set)) return;

  KSET_FOREACH(set, k) {
    func(mrb, kset_key(set, k), data);
  }
}

void
mrb_gc_free_set(mrb_state *mrb, struct RBasic *obj)
{
  struct RSet *s = (struct RSet*)obj;
  kset_destroy_data(mrb, &s->set);
}

size_t
mrb_set_memsize(mrb_value set)
{
  size_t size = sizeof(struct RSet);
  struct RSet *s = mrb_set_ptr(set);
  kset_t *kset = &s->set;
  if (kset->data && kset->n_buckets > 0) {
    size += kset_data_size(kset->n_buckets);
  }
  return size;
}

/* Helper function to check if a value is a Set and return a boolean result */
static mrb_bool
set_is_set(mrb_value obj)
{
  return mrb_type(obj) == MRB_TT_SET;
}

/* Helper function to check if a value is a Set and raise an error if not */
static void
set_check_type(mrb_state *mrb, mrb_value obj)
{
  if (!set_is_set(obj)) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "value must be a set");
  }
}

static mrb_value
set_init(mrb_state *mrb, mrb_value self)
{
  kset_t *set = set_get_kset_mut(mrb, self);
  if (!kset_is_uninitialized(set)) {
    mrb_raise(mrb, E_RUNTIME_ERROR, "already initialized set");
  }
  kset_init_data(mrb, set, 0);
  return self;
}

/*
 * call-seq:
 *   set.initialize_copy(orig)
  * Copy constructor.
 */
static mrb_value
set_init_copy(mrb_state *mrb, mrb_value self)
{
  mrb_value orig = mrb_get_arg1(mrb);

  mrb_check_frozen_value(mrb, self);
  if (mrb_type(orig) != MRB_TT_SET) {
    mrb_raise(mrb, E_TYPE_ERROR, "initialize_copy should take a Set object");
  }
  if (mrb_obj_class(mrb, self) != mrb_obj_class(mrb, orig)) {
    mrb_raise(mrb, E_TYPE_ERROR, "initialize_copy should take same class object");
  }

  kset_t *orig_set = set_get_kset(mrb, orig);
  set_ensure_initialized(mrb, orig_set);

  kset_t *self_set = set_get_kset(mrb, self);
  mrb_bool identity = kset_identity_p(orig_set);
  if (self_set != orig_set) kset_replace(mrb, self_set, orig_set);
  /* the table is hashed the way of the original */
  if (identity) mrb_basic_ptr(self)->flags |= MRB_SET_COMPARE_BY_IDENTITY;
  else mrb_basic_ptr(self)->flags &= ~MRB_SET_COMPARE_BY_IDENTITY;
  /* the elements came in by a copy, past the barrier on each insert */
  mrb_write_barrier(mrb, mrb_basic_ptr(self));

  return self;
}

/*
 * call-seq:
 *   set.size -> integer
 *   set.length -> integer
 *
 * Returns the number of elements.
 */
static mrb_value
set_size(mrb_state *mrb, mrb_value self)
{
  kset_t *set = set_get_kset(mrb, self);
  if (kset_is_empty(set)) return mrb_fixnum_value(0);
  return mrb_fixnum_value(kset_size(set));
}

/*
 * call-seq:
 *   set.empty? -> true or false
 *
 * Returns true if the set contains no elements.
 */
static mrb_value
set_empty_p(mrb_state *mrb, mrb_value self)
{
  kset_t *set = set_get_kset(mrb, self);
  return mrb_bool_value(kset_is_empty(set));
}

/*
 * call-seq:
 *   set.clear -> self
 *
 * Removes all elements and returns self.
 */
static mrb_value
set_clear(mrb_state *mrb, mrb_value self)
{
  kset_t *set = set_get_kset_mut(mrb, self);
  if (!kset_is_empty(set)) {
    kset_clear(set);
  }
  return self;
}

/*
 * call-seq:
 *   set.to_a -> array
 *
 * Converts the set to an array.
 */
static mrb_value
set_to_a(mrb_state *mrb, mrb_value self)
{
  kset_t *set = set_get_kset(mrb, self);

  if (kset_is_empty(set)) return mrb_ary_new(mrb);

  mrb_value ary = mrb_ary_new_capa(mrb, kset_size(set));

  int ai = mrb_gc_arena_save(mrb);
  KSET_FOREACH(set, k) {
    mrb_ary_push(mrb, ary, kset_key(set, k));
    mrb_gc_arena_restore(mrb, ai);
  }

  return ary;
}

/* internal method: whether #each, and #to_a that it goes over, are the ones of
   Set, as this method is */
static mrb_value
set_core_each_p(mrb_state *mrb, mrb_value self)
{
  struct RClass *each = mrb_class(mrb, self), *to_a = each;
  mrb_method_search_vm(mrb, &each, MRB_SYM(each));
  mrb_method_search_vm(mrb, &to_a, MRB_SYM(to_a));
  return mrb_bool_value(each == to_a && each == mrb->c->ci->u.target_class);
}

/* internal method: the first element, without a copy of all */
static mrb_value
set_core_first(mrb_state *mrb, mrb_value self)
{
  kset_t *set = set_get_kset(mrb, self);
  if (!kset_is_empty(set)) {
    KSET_FOREACH(set, k) return kset_key(set, k);
  }
  return mrb_nil_value();
}

/*
 * call-seq:
 *   set.include?(object) -> true or false
 *   set.member?(object) -> true or false
 *   set === object -> true or false
 *
 * Returns true if the set contains the given object.
 */
static mrb_value
set_include_p(mrb_state *mrb, mrb_value self)
{
  mrb_value obj = mrb_get_arg1(mrb);
  kset_t *set = set_get_kset(mrb, self);
  if (kset_is_empty(set)) return mrb_false_value();

  return mrb_bool_value(!kset_is_end(set, kset_get(mrb, set, obj)));
}

/*
 * call-seq:
 *   set.add(object) -> self
 *   set << object -> self
 *
 * Adds the given object to the set and returns self.
 */
static mrb_value
set_add(mrb_state *mrb, mrb_value self)
{
  mrb_value obj = mrb_get_arg1(mrb);
  kset_t *set = set_get_kset_mut(mrb, self);
  set_ensure_initialized(mrb, set);

  kset_put(mrb, set, obj);
  mrb_field_write_barrier_value(mrb, kset_to_rset(set), obj);
  return self;
}

/*
 * call-seq:
 *   set.add?(object) -> self or nil
 *
 * Adds the given object to the set and returns self. If the object is already
 * in the set, returns nil.
 */
static mrb_value
set_add_p(mrb_state *mrb, mrb_value self)
{
  mrb_value obj = mrb_get_arg1(mrb);
  kset_t *set = set_get_kset(mrb, self);
  /* as CRuby, a frozen set answers an element it holds without refusing */
  if (mrb_frozen_p(mrb_obj_ptr(self))) {
    if (!kset_is_empty(set) && !kset_is_end(set, kset_get(mrb, set, obj))) {
      return mrb_nil_value();
    }
    mrb_check_frozen_value(mrb, self);
  }
  set_ensure_initialized(mrb, set);

  int ret;
  kset_put2(mrb, set, obj, &ret);
  mrb_field_write_barrier_value(mrb, kset_to_rset(set), obj);
  return (ret == 0) ? mrb_nil_value() : self;
}

/*
 * call-seq:
 *   set.delete(object) -> self
 *
 * Deletes the given object from the set and returns self.
 */
static mrb_value
set_delete(mrb_state *mrb, mrb_value self)
{
  mrb_value obj = mrb_get_arg1(mrb);
  kset_t *set = set_get_kset_mut(mrb, self);
  if (kset_is_empty(set)) return self;

  kset_iter_t k = kset_get(mrb, set, obj);
  if (!kset_is_end(set, k)) {
    kset_del(set, k);
  }
  return self;
}

/*
 * call-seq:
 *   set.delete?(object) -> self or nil
 *
 * Deletes the given object from the set and returns self. If the object is not
 * in the set, returns nil.
 */
static mrb_value
set_delete_p(mrb_state *mrb, mrb_value self)
{
  mrb_value obj = mrb_get_arg1(mrb);
  kset_t *set = set_get_kset(mrb, self);
  if (kset_is_empty(set)) return mrb_nil_value();

  kset_iter_t k = kset_get(mrb, set, obj);
  if (!kset_is_end(set, k)) {
    /* only a set that holds obj changes, and only then does a frozen one refuse */
    mrb_check_frozen_value(mrb, self);
    kset_del(set, k);
    return self;
  }
  else {
    return mrb_nil_value();
  }
}

/*
 * Core implementation of Set-to-Set merge (mutating version)
 * This is an internal method that will be called from Ruby
 */
static mrb_value
set_core_merge(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);

  if (!set_is_set(other)) {
    return mrb_false_value();
  }

  kset_t *self_set = set_get_kset_mut(mrb, self);
  kset_t *other_set = set_get_kset(mrb, other);

  set_ensure_initialized(mrb, self_set);
  if (!kset_is_empty(other_set)) {
    kset_copy_merge(mrb, self_set, other_set);
  }

  return mrb_true_value();
}

/*
 * Core implementation of Set-to-Set subtraction (mutating version)
 * This is an internal method that will be called from Ruby
 */
static mrb_value
set_core_subtract(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);

  if (!set_is_set(other)) {
    return mrb_false_value();
  }

  kset_t *self_set = set_get_kset_mut(mrb, self);
  if (kset_is_empty(self_set)) return mrb_true_value();

  kset_t *other_set = set_get_kset(mrb, other);
  if (kset_is_empty(other_set)) return mrb_true_value();

  if (mrb_obj_equal(mrb, self, other)) {
    /* the loop below would delete from the table it walks */
    kset_clear(self_set);
    return mrb_true_value();
  }

  /* Remove all elements that are in other set */
  KSET_FOREACH(other_set, k) {
    mrb_value key = kset_key(other_set, k);
    kset_iter_t self_k = kset_get(mrb, self_set, key);
    if (!kset_is_end(self_set, self_k)) {
      kset_del(self_set, self_k);
    }
  }

  return mrb_true_value();
}

/*
 * Core implementation of Set-to-Set union
 * This is an internal method that will be called from Ruby
 */
static mrb_value
set_core_union(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);

  if (!set_is_set(other)) {
    return mrb_nil_value();
  }

  /* Create a new set by duplicating self */
  mrb_value result = mrb_obj_dup(mrb, self);
  kset_t *result_set = set_get_kset(mrb, result);
  if (kset_is_uninitialized(result_set)) {
    /* If self is empty, initialize the set */
    kset_init_data(mrb, result_set, 0);
  }

  /* Add all elements from other set */
  kset_t *other_set = set_get_kset(mrb, other);
  if (!kset_is_uninitialized(other_set)) {
    kset_copy_merge(mrb, result_set, other_set);
  }

  return result;
}

/*
 * Core implementation of Set-to-Set difference
 * This is an internal method that will be called from Ruby
 */
static mrb_value
set_core_difference(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);

  if (!set_is_set(other)) {
    return mrb_nil_value();
  }

  /* Create a new set by duplicating self */
  mrb_value result = mrb_obj_dup(mrb, self);
  kset_t *result_set = set_get_kset(mrb, result);
  if (kset_is_uninitialized(result_set)) {
    /* If self is empty, return an empty set */
    return result;
  }

  /* Remove all elements that are in other set */
  kset_t *other_set = set_get_kset(mrb, other);
  if (!kset_is_uninitialized(other_set)) {
    KSET_FOREACH(other_set, k) {
      mrb_value key = kset_key(other_set, k);
      kset_iter_t result_k = kset_get(mrb, result_set, key);
      if (!kset_is_end(result_set, result_k)) {
        kset_del(result_set, result_k);
      }
    }
  }

  return result;
}


/*
 * Core implementation of Set-to-Set intersection
 * This is an internal method that will be called from Ruby
 */
static mrb_value
set_core_intersection(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);

  if (!set_is_set(other)) {
    return mrb_nil_value();
  }

  /* Create a new empty set of the same class as self */
  mrb_value result = set_new_like(mrb, self);
  kset_t *result_set = set_get_kset(mrb, result);

  kset_t *self_set = set_get_kset(mrb, self);
  if (kset_is_uninitialized(self_set)) return result;

  kset_t *other_set = set_get_kset(mrb, other);
  if (kset_is_uninitialized(other_set)) return result;

  /* Go through the smaller set, whose order the result has, as in CRuby */
  kset_t *from = other_set, *in = self_set;
  if (kset_size(self_set) < kset_size(other_set)) {
    from = self_set;
    in = other_set;
  }

  /* The lookup can run #hash and #eql?, which may drop the key from the set
     it was read from; the arena holds it until it is in the result. */
  int ai = mrb_gc_arena_save(mrb);
  KSET_FOREACH(from, k) {
    mrb_value key = kset_key(from, k);
    mrb_gc_protect(mrb, key);
    if (!kset_is_end(in, kset_get(mrb, in, key))) {
      kset_put(mrb, result_set, key);
      mrb_field_write_barrier_value(mrb, kset_to_rset(result_set), key);
    }
    mrb_gc_arena_restore(mrb, ai);
  }

  return result;
}


/*
 * Core implementation of Set-to-Set XOR (symmetric difference)
 * This is an internal method that will be called from Ruby
 */
static mrb_value
set_core_xor(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);

  if (!set_is_set(other)) {
    return mrb_nil_value();
  }

  /* each lookup below goes by the set it is made in, so the two have to
     compare alike; the caller makes such a set out of other */
  if (kset_identity_p(set_get_kset(mrb, self)) != kset_identity_p(set_get_kset(mrb, other))) {
    return mrb_nil_value();
  }

  mrb_value result = set_new_like(mrb, self);
  kset_t *result_set = set_get_kset(mrb, result);
  kset_t *self_set, *other_set;

  self_set = set_get_kset(mrb, self);
  other_set = set_get_kset(mrb, other);

  /* Handle empty sets */
  if (kset_is_empty(self_set)) {
    if (!kset_is_empty(other_set)) {
      kset_copy_merge(mrb, result_set, other_set);
    }
    return result;
  }
  if (kset_is_empty(other_set)) {
    kset_replace(mrb, result_set, self_set);
    /* a subclass's initialize can run GC and leave the result old */
    mrb_write_barrier(mrb, mrb_basic_ptr(result));
    return result;
  }

  /* Add elements from self that are not in other. As in
     set_core_intersection(), the arena holds each key across its lookup. */
  int ai = mrb_gc_arena_save(mrb);
  KSET_FOREACH(self_set, k) {
    mrb_value key = kset_key(self_set, k);
    mrb_gc_protect(mrb, key);
    kset_iter_t other_k = kset_get(mrb, other_set, key);

    /* Add to result if not in other */
    if (kset_is_end(other_set, other_k)) {
      kset_put(mrb, result_set, key);
      mrb_field_write_barrier_value(mrb, kset_to_rset(result_set), key);
    }
    mrb_gc_arena_restore(mrb, ai);
  }

  /* Add elements from other that are not in self */
  KSET_FOREACH(other_set, k) {
    mrb_value key = kset_key(other_set, k);
    mrb_gc_protect(mrb, key);
    kset_iter_t self_k = kset_get(mrb, self_set, key);

    /* Add to result if not in self */
    if (kset_is_end(self_set, self_k)) {
      kset_put(mrb, result_set, key);
      mrb_field_write_barrier_value(mrb, kset_to_rset(result_set), key);
    }
    mrb_gc_arena_restore(mrb, ai);
  }

  return result;
}

/*
 * call-seq:
 *   set == other -> true or false
 *
 * Returns true if two sets are equal.
 */
/*
 * call-seq:
 *   set.eql?(other) -> true or false
 *
 * Returns true if two sets are equal.
 */
static mrb_value
set_equal(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);

  /* Fast path: same object */
  if (mrb_obj_equal(mrb, self, other)) {
    return mrb_true_value();
  }

  /* Only compare with other Set objects */
  if (!set_is_set(other)) {
    return mrb_false_value();
  }

  kset_t *self_set = set_get_kset(mrb, self);
  kset_t *other_set = set_get_kset(mrb, other);

  /* Fast path: both empty */
  if (kset_is_empty(self_set) && kset_is_empty(other_set)) {
    return mrb_true_value();
  }

  /* Fast path: different sizes */
  if (kset_size(self_set) != kset_size(other_set)) {
    return mrb_false_value();
  }

  /* One compares by identity and the other does not */
  if (kset_identity_p(self_set) != kset_identity_p(other_set)) {
    return mrb_false_value();
  }

  /* Compare elements: iterate through the smaller hash for efficiency */
  int ai = mrb_gc_arena_save(mrb);
  KSET_FOREACH(self_set, k) {
    kset_iter_t k2 = kset_get(mrb, other_set, kset_key(self_set, k));
    if (kset_is_end(other_set, k2)) {
      return mrb_false_value(); /* Element in self not found in other */
    }
    mrb_gc_arena_restore(mrb, ai);
  }

  return mrb_true_value();
}

/*
 * call-seq:
 *   set.hash -> integer
 *
 * Compute a hash-code for this set.
 * Uses an improved hash algorithm for better distribution.
 */
static mrb_value
set_hash_m(mrb_state *mrb, mrb_value self)
{
  kset_t *set = set_get_kset(mrb, self);

  /* Use order-independent hash algorithm for sets */
  uint64_t hash = 0; /* Start with zero for XOR accumulation */

  /* Include the size of the set in the hash */
  size_t size = kset_size(set);
  hash ^= size * GOLDEN_RATIO_PRIME;

  if (MRB_RECURSIVE_UNARY_P(mrb, MRB_SYM(hash), self)) {
    return mrb_fixnum_value((mrb_int)hash);
  }

  if (!kset_is_uninitialized(set) && size > 0) {
    /* Process each element - order independent using XOR */
    int ai = mrb_gc_arena_save(mrb);
    KSET_FOREACH(set, k) {
      /* Get element's hash code */
      uint32_t elem_hash = (uint32_t)mrb_obj_hash_code(mrb, kset_key(set, k));

      /* XOR is commutative, so order doesn't matter */
      hash ^= elem_hash * GOLDEN_RATIO_PRIME;

      mrb_gc_arena_restore(mrb, ai);
    }
  }

  /* Final mixing to improve distribution */
  hash ^= hash >> 32;

  return mrb_fixnum_value((mrb_int)hash);
}

/*
 * call-seq:
 *   set.superset?(other) -> true or false
 *   set >= other -> true or false
 *
 * Returns true if the set is a superset of the given set.
 */
static mrb_value
set_superset_p(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);

  /* Check if other is a Set */
  set_check_type(mrb, other);

  kset_t *self_set = set_get_kset(mrb, self);
  kset_t *other_set = set_get_kset(mrb, other);

  /* Handle empty sets */
  if (kset_is_empty(other_set)) {
    return mrb_true_value(); /* Empty set is a subset of any set */
  }

  if (kset_is_uninitialized(self_set)) {
    return mrb_false_value(); /* Empty set is not a superset of a non-empty set */
  }

  /* Check size first - a superset must be at least as large as the subset */
  if (kset_size(self_set) < kset_size(other_set)) {
    return mrb_false_value();
  }

  /* Check if all elements in other are in self */
  int ai = mrb_gc_arena_save(mrb);
  KSET_FOREACH(other_set, k) {
    kset_iter_t self_k = kset_get(mrb, self_set, kset_key(other_set, k));
    if (kset_is_end(self_set, self_k)) {
      return mrb_false_value(); /* Element in other not found in self */
    }
    mrb_gc_arena_restore(mrb, ai);
  }

  return mrb_true_value();
}

/*
 * call-seq:
 *   set.proper_superset?(other) -> true or false
 *   set > other -> true or false
 *
 * Returns true if the set is a proper superset of the given set.
 */
static mrb_value
set_proper_superset_p(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);

  /* Check if other is a Set */
  set_check_type(mrb, other);

  kset_t *self_set = set_get_kset(mrb, self);
  kset_t *other_set = set_get_kset(mrb, other);

  /* Handle empty sets */
  if (kset_is_empty(other_set)) {
    /* Empty set is a proper subset of any non-empty set */
    return !kset_is_empty(self_set) ? mrb_true_value() : mrb_false_value();
  }

  if (kset_is_uninitialized(self_set)) {
    return mrb_false_value(); /* Empty set is not a proper superset of any set */
  }

  /* For a proper superset, self must be strictly larger than other */
  if (kset_size(self_set) <= kset_size(other_set)) {
    return mrb_false_value();
  }

  /* Check if all elements in other are in self */
  int ai = mrb_gc_arena_save(mrb);
  KSET_FOREACH(other_set, k) {
    kset_iter_t self_k = kset_get(mrb, self_set, kset_key(other_set, k));
    if (kset_is_end(self_set, self_k)) {
      return mrb_false_value(); /* Element in other not found in self */
    }
    mrb_gc_arena_restore(mrb, ai);
  }

  return mrb_true_value();
}

/*
 * call-seq:
 *   set.subset?(other) -> true or false
 *   set <= other -> true or false
 *
 * Returns true if the set is a subset of the given set.
 */
static mrb_value
set_subset_p(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);

  /* Check if other is a Set */
  set_check_type(mrb, other);

  kset_t *self_set = set_get_kset(mrb, self);
  kset_t *other_set = set_get_kset(mrb, other);

  /* Handle empty sets */
  if (kset_is_empty(self_set)) {
    return mrb_true_value(); /* Empty set is a subset of any set */
  }

  if (kset_is_uninitialized(other_set)) {
    return mrb_false_value(); /* Non-empty set is not a subset of an empty set */
  }

  /* Check size first - a subset cannot be larger than its superset */
  if (kset_size(other_set) < kset_size(self_set)) {
    return mrb_false_value();
  }

  /* Check if all elements in self are in other */
  int ai = mrb_gc_arena_save(mrb);
  KSET_FOREACH(self_set, k) {
    kset_iter_t other_k = kset_get(mrb, other_set, kset_key(self_set, k));
    if (kset_is_end(other_set, other_k)) {
      return mrb_false_value(); /* Element in self not found in other */
    }
    mrb_gc_arena_restore(mrb, ai);
  }

  return mrb_true_value();
}

/*
 * call-seq:
 *   set.proper_subset?(other) -> true or false
 *   set < other -> true or false
 *
 * Returns true if the set is a proper subset of the given set.
 */
static mrb_value
set_proper_subset_p(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);

  /* Check if other is a Set */
  set_check_type(mrb, other);

  kset_t *self_set = set_get_kset(mrb, self);
  kset_t *other_set = set_get_kset(mrb, other);

  /* Handle empty sets */
  if (kset_is_empty(self_set)) {
    /* Empty set is a proper subset of any non-empty set */
    return !kset_is_empty(other_set) ? mrb_true_value() : mrb_false_value();
  }

  if (kset_is_uninitialized(other_set)) {
    return mrb_false_value(); /* Non-empty set is not a proper subset of an empty set */
  }

  /* For a proper subset, self must be strictly smaller than other */
  if (kset_size(other_set) <= kset_size(self_set)) {
    return mrb_false_value();
  }

  /* Check if all elements in self are in other */
  int ai = mrb_gc_arena_save(mrb);
  KSET_FOREACH(self_set, k) {
    kset_iter_t other_k = kset_get(mrb, other_set, kset_key(self_set, k));
    if (kset_is_end(other_set, other_k)) {
      return mrb_false_value(); /* Element in self not found in other */
    }
    mrb_gc_arena_restore(mrb, ai);
  }

  return mrb_true_value();
}

/*
 * Core implementation of Set-to-Set intersect?
 * Returns nil if the argument is not a Set
 */
static mrb_value
set_core_intersect(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);

  if (!set_is_set(other)) {
    return mrb_nil_value();
  }

  kset_t *self_set = set_get_kset(mrb, self);
  kset_t *other_set = set_get_kset(mrb, other);

  /* Handle empty sets */
  if (kset_is_empty(self_set) || kset_is_empty(other_set)) {
    return mrb_false_value(); /* Empty sets have no elements in common */
  }

  /* Iterate through the smaller set for efficiency */
  int ai = mrb_gc_arena_save(mrb);
  if (kset_size(self_set) < kset_size(other_set)) {
    KSET_FOREACH(self_set, k) {
      kset_iter_t other_k = kset_get(mrb, other_set, kset_key(self_set, k));
      if (!kset_is_end(other_set, other_k)) {
        return mrb_true_value(); /* Found a common element */
      }
      mrb_gc_arena_restore(mrb, ai);
    }
  }
  else {
    KSET_FOREACH(other_set, k) {
      kset_iter_t self_k = kset_get(mrb, self_set, kset_key(other_set, k));
      if (!kset_is_end(self_set, self_k)) {
        return mrb_true_value(); /* Found a common element */
      }
      mrb_gc_arena_restore(mrb, ai);
    }
  }

  return mrb_false_value(); /* No common elements found */
}

/*
 * call-seq:
 *   set <=> other -> -1, 0, +1, or nil
 *
 * Compares this set with another set.
 * Returns -1 if this set is a proper subset of the other set,
 * +1 if this set is a proper superset of the other set,
 * 0 if the sets are equal,
 * or nil if the sets cannot be compared (they are neither subsets nor supersets).
 */
static mrb_value
set_cmp(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);

  if (!set_is_set(other)) {
    return mrb_nil_value();
  }

  kset_t *self_set = set_get_kset(mrb, self);
  kset_t *other_set = set_get_kset(mrb, other);

  /* Handle empty sets */
  if (kset_is_empty(self_set)) {
    if (kset_is_empty(other_set)) {
      return mrb_fixnum_value(0); /* Both empty, they're equal */
    }
    return mrb_fixnum_value(-1); /* Empty set is a proper subset of any non-empty set */
  }

  if (kset_is_empty(other_set)) {
    return mrb_fixnum_value(1); /* Any non-empty set is a proper superset of an empty set */
  }

  if (kset_size(self_set) < kset_size(other_set)) {
    /* self might be a proper subset of other */
    int ai = mrb_gc_arena_save(mrb);
    KSET_FOREACH(self_set, k) {
      kset_iter_t other_k = kset_get(mrb, other_set, kset_key(self_set, k));
      if (kset_is_end(other_set, other_k)) {
        /* Not a subset */
        return mrb_nil_value(); /* Not comparable */
      }
      mrb_gc_arena_restore(mrb, ai);
    }

    /* All elements of self are in other, and self is smaller than other */
    return mrb_fixnum_value(-1); /* self is a proper subset of other */
  }
  else if (kset_size(self_set) > kset_size(other_set)) {
    /* self might be a proper superset of other */
    int ai = mrb_gc_arena_save(mrb);
    KSET_FOREACH(other_set, k) {
      kset_iter_t self_k = kset_get(mrb, self_set, kset_key(other_set, k));
      if (kset_is_end(self_set, self_k)) {
        /* Not a superset */
        return mrb_nil_value(); /* Not comparable */
      }
      mrb_gc_arena_restore(mrb, ai);
    }

    /* All elements of other are in self, and self is larger than other */
    return mrb_fixnum_value(1); /* self is a proper superset of other */
  }
  else {
    /* Same size, check if they're equal */
    mrb_bool is_equal = TRUE;

    int ai3 = mrb_gc_arena_save(mrb);
    KSET_FOREACH(self_set, k) {
      kset_iter_t other_k = kset_get(mrb, other_set, kset_key(self_set, k));
      if (kset_is_end(other_set, other_k)) {
        is_equal = FALSE;
        break;
      }
      mrb_gc_arena_restore(mrb, ai3);
    }

    if (is_equal) {
      return mrb_fixnum_value(0); /* Sets are equal */
    }
  }

  /* Sets are not comparable */
  return mrb_nil_value();
}

/*
 * call-seq:
 *   set.join(separator = nil) -> string
 *
 * Returns a string created by converting each element of the set to a string,
 * separated by the given separator. Arrays in the set are joined as well, as
 * Array#join does.
 */
static mrb_value
set_join(mrb_state *mrb, mrb_value self)
{
  mrb_value separator = mrb_nil_value();
  mrb_get_args(mrb, "|S!", &separator);

  return mrb_ary_join(mrb, set_to_a(mrb, self), separator);
}

/*
 * call-seq:
 *   set.inspect -> string
 *   set.to_s -> string
 *
 * Returns a string representation of the set.
 * Format: Set[elem1, elem2, ...]
 */
static mrb_value
set_inspect(mrb_state *mrb, mrb_value self)
{
  struct RClass* c = mrb_obj_class(mrb, self);
  const char* classname = mrb_class_name(mrb, c);
  kset_t *set = set_get_kset(mrb, self);

  /* Handle empty set */
  if (kset_is_empty(set)) {
    return mrb_format(mrb, "%s[]", classname);
  }

  /* Handle recursive inspection */
  if (MRB_RECURSIVE_UNARY_P(mrb, MRB_SYM(inspect), self)) {
    return mrb_format(mrb, "%s[...]", classname);
  }

  /* Estimate buffer size based on set size */
  size_t size = kset_size(set);
  size_t buffer_size = 16 + strlen(classname) + (size * 8); /* Rough estimate */

  /* Create the beginning of the string with pre-allocated capacity */
  mrb_value result_str = mrb_str_new_capa(mrb, buffer_size);
  /* an element's inspect must not reach the string under construction */
  mrb_str_ptr(result_str)->c = NULL; /* hide from ObjectSpace.each_object */
  mrb_str_cat_cstr(mrb, result_str, classname);
  mrb_str_cat_lit(mrb, result_str, "[");

  /* Iterate through all elements */
  mrb_bool first = TRUE;
  int ai = mrb_gc_arena_save(mrb);
  KSET_FOREACH(set, k) {
    if (!first) {
      mrb_str_cat_lit(mrb, result_str, ", ");
    }
    else {
      first = FALSE;
    }

    mrb_value elem = kset_key(set, k);
    mrb_value entry_str = mrb_inspect(mrb, elem);
    mrb_str_cat_str(mrb, result_str, entry_str);

    mrb_gc_arena_restore(mrb, ai);
  }

  /* Add the closing part */
  mrb_str_cat_lit(mrb, result_str, "]");
  mrb_str_ptr(result_str)->c = mrb->string_class;

  return result_str;
}

/*
 * call-seq:
 *   set.reset -> self
 *
 * Resets the internal state after modification to existing elements.
 * This is necessary when the hash value of objects in the set has changed.
 * It rebuilds the hash table to ensure all elements can be found.
 */
static mrb_value
set_reset(mrb_state *mrb, mrb_value self)
{
  kset_t *set = set_get_kset_mut(mrb, self);
  if (!kset_is_empty(set)) {
    /* a table with an index even for a few elements, as making one has the
       #hash of each called */
    uint32_t size = kset_size(set);
    if (size <= KSET_SMALL_LIMIT) size = KSET_SMALL_LIMIT + 1;
    kset_rebuild(mrb, set, size, kset_identity_p(set));
  }

  return self;
}

/*
 * Make a set compare as another one does; what is not a Set leaves it as
 * it is.
 * This is an internal method that will be called from Ruby
 */
static mrb_value
set_core_compare_like(mrb_state *mrb, mrb_value self)
{
  mrb_value other = mrb_get_arg1(mrb);
  kset_t *set = set_get_kset_mut(mrb, self);

  if (set_is_set(other)) {
    kset_compare_as(mrb, set, kset_identity_p(set_get_kset(mrb, other)));
  }
  return self;
}

/*
 * call-seq:
 *   set.compare_by_identity -> self
 *
 * Makes the set compare its elements by their identity, so that two
 * elements are the same only when they are the same object.
 */
static mrb_value
set_compare_by_identity(mrb_state *mrb, mrb_value self)
{
  kset_t *set = set_get_kset(mrb, self);
  set_ensure_initialized(mrb, set);
  if (kset_identity_p(set)) return self;
  mrb_check_frozen_value(mrb, self);
  kset_compare_as(mrb, set, TRUE);
  return self;
}

/*
 * call-seq:
 *   set.compare_by_identity? -> true or false
 *
 * Returns true if the set compares its elements by their identity.
 */
static mrb_value
set_compare_by_identity_p(mrb_state *mrb, mrb_value self)
{
  return mrb_bool_value(kset_identity_p(set_get_kset(mrb, self)));
}

/*
 * call-seq:
 *   set.add_all(*objects) -> self
 *
 * Adds multiple objects to the set and returns self.
 */
static mrb_value
set_add_all(mrb_state *mrb, mrb_value self)
{
  const mrb_value *argv;
  mrb_int argc;

  mrb_get_args(mrb, "*", &argv, &argc);
  kset_t *set = set_get_kset_mut(mrb, self);
  set_ensure_initialized(mrb, set);

  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int i = 0; i < argc; i++) {
    kset_put(mrb, set, argv[i]);
    mrb_field_write_barrier_value(mrb, kset_to_rset(set), argv[i]);
    mrb_gc_arena_restore(mrb, ai);
  }

  return self;
}

/*
 * Helper function: Check if a set has any nested sets
 * Returns TRUE if nested sets found, FALSE otherwise
 */
static mrb_bool
set_has_nested_sets(mrb_state *mrb, kset_t *set)
{
  if (kset_is_empty(set)) return FALSE;

  int ai = mrb_gc_arena_save(mrb);
  KSET_FOREACH(set, k) {
    if (set_is_set(kset_key(set, k))) {
      return TRUE;
    }
    mrb_gc_arena_restore(mrb, ai);
  }
  return FALSE;
}

/*
 * Adds the elements of source, and of the sets nested in it, to target.
 *
 * Sets can nest deeper than the C stack is, so the sets to come back to are
 * kept in an array, each with the position to go on from; the limit on the
 * length of an array is one on the depth too. `active` has the
 * sets being walked, compared by identity: one met again inside itself is
 * refused, while the same set may appear in separate branches. It also keeps
 * them alive, as adding an element may call #hash, which can empty the set
 * that held them. The element itself is kept on the arena meanwhile.
 */
static void
set_do_flatten(mrb_state *mrb, kset_t *target, mrb_value source)
{
  struct RBasic *target_obj = kset_to_rset(target);
  mrb_value stack = mrb_ary_new(mrb);
  mrb_value active = set_new(mrb, mrb_class_get_id(mrb, MRB_SYM(Set)));
  kset_t *active_set = set_get_kset(mrb, active);
  kset_compare_as(mrb, active_set, TRUE);
  kset_put(mrb, active_set, source);
  mrb_field_write_barrier_value(mrb, mrb_basic_ptr(active), source);

  int ai = mrb_gc_arena_save(mrb);
  kset_iter_t k = 0;
  for (;;) {
    kset_t *set = set_get_kset(mrb, source);
    if (kset_is_uninitialized(set) || kset_is_end(set, k)) {
      if (RARRAY_LEN(stack) == 0) break;
      kset_del(active_set, kset_get(mrb, active_set, source));
      k = (kset_iter_t)mrb_integer(mrb_ary_pop(mrb, stack));
      source = mrb_ary_pop(mrb, stack);
      continue;
    }
    if (!kset_exist(set, k)) {
      k++;
      continue;
    }

    mrb_value elem = kset_key(set, k);
    k++;
    mrb_gc_protect(mrb, elem);
    if (set_is_set(elem)) {
      if (!kset_is_end(active_set, kset_get(mrb, active_set, elem))) {
        mrb_raise(mrb, E_ARGUMENT_ERROR, "tried to flatten recursive Set");
      }
      kset_put(mrb, active_set, elem);
      mrb_field_write_barrier_value(mrb, mrb_basic_ptr(active), elem);
      mrb_ary_push(mrb, stack, source);
      mrb_ary_push(mrb, stack, mrb_int_value(mrb, (mrb_int)k));
      source = elem;
      k = 0;
    }
    else {
      kset_put(mrb, target, elem);
      mrb_field_write_barrier_value(mrb, target_obj, elem);
    }
    mrb_gc_arena_restore(mrb, ai);
  }
}

/*
 * call-seq:
 *   set.flatten -> new_set
 *
 * Returns a new set that is a flattened version of this set.
 * Recursively flattens nested sets.
 */
static mrb_value
set_flatten(mrb_state *mrb, mrb_value self)
{
  kset_t *self_set = set_get_kset(mrb, self);

  /* Fast path for empty sets */
  if (kset_is_empty(self_set)) {
    return set_new_like(mrb, self);
  }

  /* Fast path: check if there are any nested sets */
  if (!set_has_nested_sets(mrb, self_set)) {
    return mrb_obj_dup(mrb, self);
  }

  /* Create a new set and flatten into it */
  mrb_value result = set_new_like(mrb, self);
  kset_t *result_set = set_get_kset(mrb, result);

  set_do_flatten(mrb, result_set, self);

  return result;
}

/*
 * call-seq:
 *   set.flatten! -> self or nil
 *
 * Replaces the contents of this set with a flattened version of itself.
 * Returns self if flattened, nil if no changes were made.
 */
static mrb_value
set_flatten_bang(mrb_state *mrb, mrb_value self)
{
  kset_t *self_set = set_get_kset(mrb, self);
  if (kset_is_empty(self_set)) {
    return mrb_nil_value(); /* No changes needed for empty set */
  }

  /* Check if there are any nested sets */
  if (!set_has_nested_sets(mrb, self_set)) {
    return mrb_nil_value(); /* No nested sets, no changes needed */
  }
  /* a frozen Set refuses only a change it would actually see */
  mrb_check_frozen_value(mrb, self);

  /* Create a temporary set to flatten into (GC-protected) */
  mrb_value temp = set_new_like(mrb, self);
  kset_t *temp_set = set_get_kset(mrb, temp);

  set_do_flatten(mrb, temp_set, self);
  /* a callback may have changed how self compares */
  kset_compare_as(mrb, temp_set, kset_identity_p(self_set));

  /* Swap the data between self and temp */
  kset_t temp_data = *self_set;
  *self_set = *temp_set;
  *temp_set = temp_data;
  /* the elements came in by the swap, past the barrier on each insert */
  mrb_write_barrier(mrb, mrb_basic_ptr(self));

  return self;
}

/*
 * call-seq:
 *   set.delete_all(*objects) -> self
 *
 * Deletes multiple objects from the set and returns self.
 */
static mrb_value
set_delete_all(mrb_state *mrb, mrb_value self)
{
  const mrb_value *argv;
  mrb_int argc;

  mrb_get_args(mrb, "*", &argv, &argc);
  kset_t *ks = set_get_kset_mut(mrb, self);
  if (kset_is_uninitialized(ks)) return self;

  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int i = 0; i < argc; i++) {
    kset_iter_t k = kset_get(mrb, ks, argv[i]);
    if (!kset_is_end(ks, k)) {
      kset_del(ks, k);
    }
    mrb_gc_arena_restore(mrb, ai);
  }

  return self;
}

/*
 * call-seq:
 *   set.include_all?(*objects) -> true or false
 *
 * Returns true if the set contains all of the given objects.
 */
static mrb_value
set_include_all_p(mrb_state *mrb, mrb_value self)
{
  const mrb_value *argv;
  mrb_int argc;

  mrb_get_args(mrb, "*", &argv, &argc);
  kset_t *ks = set_get_kset(mrb, self);
  if (kset_is_uninitialized(ks)) return mrb_false_value();

  for (mrb_int i = 0; i < argc; i++) {
    kset_iter_t k = kset_get(mrb, ks, argv[i]);
    if (kset_is_end(ks, k)) {
      return mrb_false_value();
    }
  }

  return mrb_true_value();
}

/*
 * call-seq:
 *   set.include_any?(*objects) -> true or false
 *
 * Returns true if the set contains any of the given objects.
 */
static mrb_value
set_include_any_p(mrb_state *mrb, mrb_value self)
{
  const mrb_value *argv;
  mrb_int argc;

  mrb_get_args(mrb, "*", &argv, &argc);
  kset_t *ks = set_get_kset(mrb, self);
  if (kset_is_empty(ks)) return mrb_false_value();

  for (mrb_int i = 0; i < argc; i++) {
    kset_iter_t k = kset_get(mrb, ks, argv[i]);
    if (!kset_is_end(ks, k)) {
      return mrb_true_value();
    }
  }

  return mrb_false_value();
}

/*
 * call-seq:
 *   Set[*ary] -> new_set
 *
 * Creates a new set containing the given objects.
 */
static mrb_value
set_s_create(mrb_state *mrb, mrb_value klass)
{
  const mrb_value *argv;
  mrb_int argc;

  mrb_get_args(mrb, "*", &argv, &argc);

  /* Optimized direct creation */
  mrb_value set = set_new(mrb, mrb_class_ptr(klass));
  kset_t *ks = set_get_kset(mrb, set);

  for (mrb_int i = 0; i < argc; i++) {
    kset_put(mrb, ks, argv[i]);
    mrb_field_write_barrier_value(mrb, kset_to_rset(ks), argv[i]);
  }

  return set;
}

static const mrb_mt_entry set_rom_entries[] = {
  MRB_MT_ENTRY(set_size,              MRB_SYM(size),           MRB_ARGS_NONE()),
  MRB_MT_ENTRY(set_size,              MRB_SYM(length),         MRB_ARGS_NONE()),
  MRB_MT_ENTRY(set_empty_p,           MRB_SYM_Q(empty),        MRB_ARGS_NONE()),
  MRB_MT_ENTRY(set_clear,             MRB_SYM(clear),          MRB_ARGS_NONE()),
  MRB_MT_ENTRY(set_to_a,              MRB_SYM(to_a),           MRB_ARGS_NONE()),
  MRB_MT_ENTRY(set_include_p,         MRB_SYM_Q(include), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_include_p,         MRB_SYM_Q(member), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_include_p,         MRB_OPSYM(eqq), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_add,               MRB_SYM(add), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_add,               MRB_OPSYM(lshift), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_add_p,             MRB_SYM_Q(add), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_delete,            MRB_SYM(delete), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_delete_p,          MRB_SYM_Q(delete), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_init,              MRB_SYM(__init),         MRB_ARGS_NONE()),
  MRB_MT_ENTRY(set_core_each_p,       MRB_SYM_Q(__core_each), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(set_core_first,        MRB_SYM(__first), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(set_core_merge,        MRB_SYM(__merge), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_core_subtract,     MRB_SYM(__subtract), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_core_union,        MRB_SYM(__union), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_core_difference,   MRB_SYM(__difference), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_core_intersection, MRB_SYM(__intersection), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_core_intersect,    MRB_SYM(__intersect), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_core_xor,          MRB_SYM(__xor), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_equal,             MRB_OPSYM(eq), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_hash_m,            MRB_SYM(hash),           MRB_ARGS_NONE()),
  MRB_MT_ENTRY(set_join,              MRB_SYM(join), MRB_ARGS_OPT(1)),
  MRB_MT_ENTRY(set_inspect,           MRB_SYM(inspect),        MRB_ARGS_NONE()),
  MRB_MT_ENTRY(set_inspect,           MRB_SYM(to_s),           MRB_ARGS_NONE()),
  MRB_MT_ENTRY(set_reset,             MRB_SYM(reset),          MRB_ARGS_NONE()),
  MRB_MT_ENTRY(set_core_compare_like, MRB_SYM(__compare_like), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_compare_by_identity, MRB_SYM(compare_by_identity), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(set_compare_by_identity_p, MRB_SYM_Q(compare_by_identity), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(set_add_all,           MRB_SYM(add_all), MRB_ARGS_ANY()),
  MRB_MT_ENTRY(set_delete_all,        MRB_SYM(delete_all), MRB_ARGS_ANY()),
  MRB_MT_ENTRY(set_include_all_p,     MRB_SYM_Q(include_all), MRB_ARGS_ANY()),
  MRB_MT_ENTRY(set_include_any_p,     MRB_SYM_Q(include_any), MRB_ARGS_ANY()),
  MRB_MT_ENTRY(set_superset_p,        MRB_SYM_Q(superset), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_superset_p,        MRB_OPSYM(ge), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_proper_superset_p, MRB_SYM_Q(proper_superset), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_proper_superset_p, MRB_OPSYM(gt), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_subset_p,          MRB_SYM_Q(subset), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_subset_p,          MRB_OPSYM(le), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_proper_subset_p,   MRB_SYM_Q(proper_subset), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_proper_subset_p,   MRB_OPSYM(lt), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_cmp,               MRB_OPSYM(cmp), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(set_flatten,           MRB_SYM(flatten),        MRB_ARGS_NONE()),
  MRB_MT_ENTRY(set_flatten_bang,      MRB_SYM_B(flatten),      MRB_ARGS_NONE()),
};

void
mrb_mruby_set_gem_init(mrb_state *mrb)
{
  struct RClass *set;

  set = mrb_define_class(mrb, "Set", mrb->object_class);
  MRB_SET_INSTANCE_TT(set, MRB_TT_SET);

  mrb_include_module(mrb, set, mrb_module_get(mrb, "Enumerable"));

  mrb_define_class_method(mrb, set, "[]", set_s_create, MRB_ARGS_ANY());

  mrb_define_private_method(mrb, set, "initialize_copy", set_init_copy, MRB_ARGS_REQ(1));

  MRB_MT_INIT_ROM(mrb, set, set_rom_entries);

  mrb_define_alias(mrb, set, "eql?", "==");
}

void
mrb_mruby_set_gem_final(mrb_state *mrb)
{
}
