#include <mruby.h>
#include <string.h>
#include <mruby/value.h>
#include <mruby/array.h>
#include <mruby/range.h>
#include <mruby/hash.h>
#include <mruby/data.h>
#include <mruby/class.h>
#include <mruby/numeric.h>
#include <mruby/internal.h>
#include <mruby/khash.h>
#include <mruby/error.h>

/* khash set for temporary array operations */
static inline khint_t
ary_set_hash_func(mrb_state *mrb, mrb_value key)
{
  return (khint_t)mrb_obj_hash_code(mrb, key);
}

/* The one definition of "the same element" for the operations written against
   ary_memb below. The khash callback and the walk both come through here, so
   the two kinds of path cannot drift apart the way they did when one compared
   with `==` and the other with `eql?`. */
static inline mrb_bool
ary_elem_eql(mrb_state *mrb, mrb_value a, mrb_value b)
{
  return mrb_eql(mrb, a, b);
}

static inline mrb_bool
ary_set_equal_func(mrb_state *mrb, mrb_value a, mrb_value b)
{
  return ary_elem_eql(mrb, a, b);
}

KHASH_DECLARE(ary_set, mrb_value, char, 0)
KHASH_DEFINE(ary_set, mrb_value, char, 0, ary_set_hash_func, ary_set_equal_func)

typedef khash_t(ary_set) ary_set_t;

/* Combination state structure for repeated_combination optimization */
struct mrb_combination_state {
  mrb_int *indices;
  mrb_int n, k; /* nPk, nCk */
  int mode;
};

static void
mrb_combination_state_free(mrb_state *mrb, void *ptr)
{
  struct mrb_combination_state *state = (struct mrb_combination_state*)ptr;
  if (state) {
    if (state->indices) {
      mrb_free(mrb, state->indices);
    }
    mrb_free(mrb, state);
  }
}

static struct mrb_data_type mrb_combination_state_type = {
  "CombinationState", mrb_combination_state_free
};

/*
 *  call-seq:
 *     ary.assoc(obj)   -> new_ary  or  nil
 *
 *  Searches through an array whose elements are also arrays
 *  comparing _obj_ with the first element of each contained array
 *  using obj.==.
 *  Returns the first contained array that matches (that
 *  is, the first associated array),
 *  or `nil` if no match is found.
 *  See also `Array#rassoc`.
 *
 *     s1 = [ "colors", "red", "blue", "green" ]
 *     s2 = [ "letters", "a", "b", "c" ]
 *     s3 = "foo"
 *     a  = [ s1, s2, s3 ]
 *     a.assoc("letters")  #=> [ "letters", "a", "b", "c" ]
 *     a.assoc("foo")      #=> nil
 */

static mrb_value
ary_assoc(mrb_state *mrb, mrb_value ary)
{
  mrb_value k = mrb_get_arg1(mrb);

  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int i = 0; i < RARRAY_LEN(ary); i++) {
    mrb_value v = mrb_check_array_type(mrb, RARRAY_PTR(ary)[i]);
    mrb_gc_protect(mrb, v); // v may be removed from ary by mrb_equal()
    if (!mrb_nil_p(v) && RARRAY_LEN(v) > 0 &&
        mrb_equal(mrb, RARRAY_PTR(v)[0], k))
      return v;
    mrb_gc_arena_restore(mrb, ai);
  }
  return mrb_nil_value();
}

/*
 *  call-seq:
 *     ary.rassoc(obj) -> new_ary or nil
 *
 *  Searches through the array whose elements are also arrays. Compares
 *  _obj_ with the second element of each contained array using
 *  `==`. Returns the first contained array that matches. See
 *  also `Array#assoc`.
 *
 *     a = [ [ 1, "one"], [2, "two"], [3, "three"], ["ii", "two"] ]
 *     a.rassoc("two")    #=> [2, "two"]
 *     a.rassoc("four")   #=> nil
 */

static mrb_value
ary_rassoc(mrb_state *mrb, mrb_value ary)
{
  mrb_value value = mrb_get_arg1(mrb);

  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int i = 0; i < RARRAY_LEN(ary); i++) {
    mrb_value v = RARRAY_PTR(ary)[i];
    mrb_gc_protect(mrb, v); // v may be removed from ary by mrb_equal()
    if (mrb_array_p(v) &&
        RARRAY_LEN(v) > 1 &&
        mrb_equal(mrb, RARRAY_PTR(v)[1], value))
      return v;
    mrb_gc_arena_restore(mrb, ai);
  }
  return mrb_nil_value();
}

/*
 *  call-seq:
 *     ary.at(index)   ->   obj  or nil
 *
 *  Returns the element at _index_. A
 *  negative index counts from the end of `self`.  Returns `nil`
 *  if the index is out of range. See also `Array#[]`.
 *
 *     a = [ "a", "b", "c", "d", "e" ]
 *     a.at(0)     #=> "a"
 *     a.at(-1)    #=> "e"
 */

static mrb_value
ary_at(mrb_state *mrb, mrb_value ary)
{
  mrb_int pos = mrb_as_int(mrb,  mrb_get_arg1(mrb));

  return mrb_ary_entry(ary, pos);
}

/* Helper function for values_at - returns element at index n */
static mrb_value
ary_ref(mrb_state *mrb, mrb_value ary, mrb_int n)
{
  return mrb_ary_entry(ary, n);
}

/*
 *  call-seq:
 *     ary.values_at(selector, ...)  -> new_ary
 *
 *  Returns an array containing the elements in `self` corresponding to the
 *  given `selector`(s). The selectors may be either integer indices or ranges.
 *
 *     a = %w{ a b c d e f }
 *     a.values_at(1, 3, 5)          # => ["b", "d", "f"]
 *     a.values_at(1, 3, 5, 7)       # => ["b", "d", "f", nil]
 *     a.values_at(-1, -2, -2, -7)   # => ["f", "e", "e", nil]
 *     a.values_at(4..6, 3...6)      # => ["e", "f", nil, "d", "e", "f"]
 */

static mrb_value
ary_values_at(mrb_state *mrb, mrb_value self)
{
  mrb_int argc = mrb_get_argc(mrb);
  const mrb_value *argv = mrb_get_argv(mrb);

  return mrb_get_values_at(mrb, self, RARRAY_LEN(self), argc, argv, ary_ref);
}

mrb_value mrb_ary_delete_at(mrb_state *mrb, mrb_value self);

/*
 *  call-seq:
 *     ary.slice!(index)         -> obj or nil
 *     ary.slice!(start, length) -> new_ary or nil
 *     ary.slice!(range)         -> new_ary or nil
 *
 *  Deletes the element(s) given by an `index` (optionally up to `length`
 *  elements) or by a `range`.
 *
 *  Returns the deleted object (or objects), or `nil` if the `index` is out of
 *  range.
 *
 *     a = [ "a", "b", "c" ]
 *     a.slice!(1)     #=> "b"
 *     a               #=> ["a", "c"]
 *     a.slice!(-1)    #=> "c"
 *     a               #=> ["a"]
 *     a.slice!(100)   #=> nil
 *     a               #=> ["a"]
 */

static mrb_value
ary_slice_bang(mrb_state *mrb, mrb_value self)
{
  struct RArray *a = mrb_ary_ptr(self);
  mrb_int i, len;

  mrb_ary_modify(mrb, a);

  if (mrb_get_argc(mrb) == 1) {
    mrb_value index = mrb_get_arg1(mrb);

    if (mrb_type(index) == MRB_TT_RANGE) {
      if (mrb_range_beg_len(mrb, index, &i, &len, ARY_LEN(a), TRUE) != MRB_RANGE_OK) {
        return mrb_nil_value();
      }
    }
    else {
      return mrb_ary_delete_at(mrb, self);
    }
  }
  else {
    mrb_get_args(mrb, "ii", &i, &len);
  }

  mrb_int alen = ARY_LEN(a);
  if (i < 0) i += alen;
  if (i < 0 || alen < i) return mrb_nil_value();
  if (len < 0) return mrb_nil_value();
  if (alen == i) return mrb_ary_new(mrb);
  if (len > alen - i) len = alen - i;

  mrb_value ary = mrb_ary_new_from_values(mrb, len, ARY_PTR(a) + i);

  /* refresh pointer after mrb_ary_new_from_values */
  a = mrb_ary_ptr(self);

  for (int j = i; j < alen - len; j++) {
    ARY_PTR(a)[j] = ARY_PTR(a)[j+len];
  }

  mrb_ary_resize(mrb, self, alen - len);
  return ary;
}

/*
 * Internal method: stores `elem` at `idx` as `[]=` does, but cannot be
 * overridden by a subclass.
 */
static mrb_value
ary_store(mrb_state *mrb, mrb_value self)
{
  mrb_int idx;
  mrb_value elem;

  mrb_get_args(mrb, "io", &idx, &elem);
  mrb_ary_set(mrb, self, idx, elem);
  return elem;
}

/*
 * Internal method: removes `len` elements at `start` as `slice!` does, without
 * building an array of them.
 */
static mrb_value
ary_remove_range(mrb_state *mrb, mrb_value self)
{
  mrb_int start, len;

  mrb_get_args(mrb, "ii", &start, &len);
  return mrb_ary_splice(mrb, self, start, len, mrb_undef_value());
}

/*
 * call-seq:
 *    ary.compact!    -> ary  or  nil
 *
 * Removes `nil` elements from the array.
 * Returns `nil` if no changes were made, otherwise returns
 * *ary*.
 *
 *    [ "a", nil, "b", nil, "c" ].compact! #=> [ "a", "b", "c" ]
 *    [ "a", "b", "c" ].compact!           #=> nil
 */
static mrb_value
ary_compact_bang(mrb_state *mrb, mrb_value self)
{
  struct RArray *a = mrb_ary_ptr(self);
  mrb_int i, j = 0;
  mrb_int len = ARY_LEN(a);

  mrb_ary_modify(mrb, a);
  /* a is still valid here, as mrb_ary_modify only modifies the RArray struct, not reallocates it */
  /* Hoist pointer retrieval outside loop to avoid repeated conditionals */
  mrb_value *ptr = RARRAY_PTR(self);
  for (i = 0; i < len; i++) {
    if (!mrb_nil_p(ptr[i])) {
      if (i != j) ptr[j] = ptr[i];
      j++;
    }
  }
  if (i == j) return mrb_nil_value();
  ARY_SET_LEN(RARRAY(self), j);
  return self;
}

/*
 * call-seq:
 *    ary.compact     -> new_ary
 *
 * Returns a copy of `self` with all `nil` elements removed.
 *
 *   [ "a", nil, "b", nil, "c", nil ].compact
 *                      #=> [ "a", "b", "c" ]
 */

static mrb_value
ary_compact(mrb_state *mrb, mrb_value self)
{
  mrb_value ary = mrb_ary_dup(mrb, self);
  ary_compact_bang(mrb, ary);
  return ary;
}


/*
 *  call-seq:
 *     ary.rotate(count=1)    -> new_ary
 *
 *  Returns a new array by rotating `self` so that the element at `count` is
 *  the first element of the new array.
 *
 *  If `count` is negative then it rotates in the opposite direction, starting
 *  from the end of `self` where +-1+ is the last element.
 *
 *     a = [ "a", "b", "c", "d" ]
 *     a.rotate         #=> ["b", "c", "d", "a"]
 *     a                #=> ["a", "b", "c", "d"]
 *     a.rotate(2)      #=> ["c", "d", "a", "b"]
 *     a.rotate(-3)     #=> ["b", "c", "d", "a"]
 */
static mrb_value
ary_rotate(mrb_state *mrb, mrb_value self)
{
  mrb_int count=1;
  mrb_get_args(mrb, "|i", &count);

  mrb_value ary = mrb_ary_new(mrb);
  mrb_int len = RARRAY_LEN(self);
  mrb_int idx;

  if (len <= 0) return ary;
  if (count < 0) {
    idx = len - (~count % len) - 1;
  }
  else {
    idx = count % len;
  }
  /* Hoist pointer retrieval outside loop */
  mrb_value *ptr = RARRAY_PTR(self);
  for (mrb_int i = 0; i<len; i++) {
    mrb_ary_push(mrb, ary, ptr[idx++]);
    if (idx == len) idx = 0;
  }
  return ary;
}

/* Helper function to reverse array elements in-place between beg and end indices */
static void
rev(mrb_value *p, mrb_int beg, mrb_int end)
{
  for (mrb_int i=beg,j=end-1; i<j; i++,j--) {
    mrb_value v = p[i];
    p[i] = p[j];
    p[j] = v;
  }
}

/*
 *  call-seq:
 *     ary.rotate!(count=1)   -> ary
 *
 *  Rotates `self` in place so that the element at `count` comes first, and
 *  returns `self`.
 *
 *  If `count` is negative then it rotates in the opposite direction, starting
 *  from the end of the array where `-1` is the last element.
 *
 *     a = [ "a", "b", "c", "d" ]
 *     a.rotate!        #=> ["b", "c", "d", "a"]
 *     a                #=> ["b", "c", "d", "a"]
 *     a.rotate!(2)     #=> ["d", "a", "b", "c"]
 *     a.rotate!(-3)    #=> ["a", "b", "c", "d"]
 */
static mrb_value
ary_rotate_bang(mrb_state *mrb, mrb_value self)
{
  mrb_int count=1;
  mrb_get_args(mrb, "|i", &count);

  struct RArray *a = mrb_ary_ptr(self);
  mrb_int len = ARY_LEN(a);
  mrb_int idx;

  mrb_ary_modify(mrb, a);
  mrb_value *p = ARY_PTR(a);
  if (len == 0 || count == 0) return self;
  if (count == 1) {
    mrb_value v = p[0];
    for (mrb_int i=1; i<len; i++) {
      p[i-1] = p[i];
    }
    p[len-1] = v;
    return self;
  }
  if (count < 0) {
    idx = len - (~count % len) - 1;
  }
  else {
    idx = count % len;
  }
  /* e.g. [1,2,3,4,5].rotate!(2) -> [3,4,5,1,2] */
  /* first, reverse the whole array */
  /* [1,2,3,4,5] -> [5,4,3,2,1] */
  rev(p, 0, len);
  /* then, re-reverse part before idx */
  /* [5,4,3,2,1] -> [3,4,5,2,1] */
  /*        ^idx     ~~~~~      */
  rev(p, 0, len-idx);
  /* finally, re-reverse part after idx */
  /* [3,4,5,2,1] -> [3,4,5,1,2] */
  /*        ^idx           ~~~  */
  rev(p, len-idx, len);
  return self;
}

/* Above this many deciding elements the khash set repays building it; at and
   below, the linear walk wins and allocates nothing. Driving the deciding
   length directly against a build that always walks and one that always
   builds the set, the walk stops winning at 6 elements for `uniq`, 4 for `|`
   and 8 for `&`, and the set is ahead from 8, 6 and 12; 8 takes the whole of
   the set's win without giving any operation's small sizes away. */
#define SET_OP_HASH_THRESHOLD 8

/* Helper functions for temporary khash sets */
static void
ary_init_temp_set(mrb_state *mrb, ary_set_t *set, mrb_int capacity)
{
  kh_init_data(ary_set, mrb, set, (khint_t)(capacity > 0 ? capacity : 8));
}

static void
ary_populate_temp_set(mrb_state *mrb, ary_set_t *set, mrb_value ary)
{
  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int i = 0; i < RARRAY_LEN(ary); i++) {
    mrb_value p = RARRAY_PTR(ary)[i];
    mrb_gc_protect(mrb, p); // p may be removed from ary by kh_put(ary_set, ...)
    kh_put(ary_set, mrb, set, p);
    mrb_gc_arena_restore(mrb, ai);
  }
}

static void
ary_destroy_temp_set(mrb_state *mrb, ary_set_t *set)
{
  if (set) {
    kh_destroy_data(ary_set, mrb, set);
  }
}


static mrb_int
ary_get_array_args(mrb_state *mrb, mrb_int argc, const mrb_value **argv_ptr)
{
  mrb_int total_len = 0;
  const mrb_value *argv = *argv_ptr;
  mrb_value *converted_argv = (mrb_value *)mrb_alloca(mrb, sizeof(mrb_value) * argc);

  for (mrb_int i = 0; i < argc; i++) {
    mrb_value other = mrb_check_array_type(mrb, argv[i]);
    if (mrb_nil_p(other)) {
      mrb_raise(mrb, E_TYPE_ERROR, "can't convert passed argument to Array");
    }
    converted_argv[i] = other;
    total_len += RARRAY_LEN(other);
  }
  *argv_ptr = converted_argv;
  return total_len;
}

/* Remembers elements and answers questions about them, hiding which of two
   strategies did the remembering. A khash set when there are enough elements
   to repay building one, a linear scan of an array the caller can already
   see when there are not.

   Choosing between those two is what makes this file fast and is worth
   keeping. Writing the surrounding operation twice, once per strategy, is
   what made it wrong: the two copies compared elements with different
   functions until #7352, and `Array#intersection` narrowed by the union of
   its arguments on one side and by each argument on the other until #7368.
   A caller states its algorithm once, against one of three questions, and
   never learns which strategy replied:

     ary_memb_has()    is this value one of the elements I hold?
     ary_memb_take()   the same, but each distinct element is handed out at
                       most once; asking spends it
     ary_memb_first()  is this the first time the caller meets this value? */
typedef struct ary_memb {
  mrb_bool use_set;
  ary_set_t set;
  mrb_int total_len;
  const mrb_value *arys;  /* shared copies under the set, the caller's own
                             arrays under the walk */
  mrb_int n_arys;
} ary_memb;

static void
ary_memb_init(mrb_state *mrb, ary_memb *m, const mrb_value *arys, mrb_int n_arys,
              mrb_int total_len, mrb_bool use_set)
{
  m->use_set = use_set;
  m->n_arys = n_arys;
  m->total_len = total_len;
  m->arys = arys;

  if (!use_set) {
    /* The walk reads the caller's arrays in place. It allocates nothing, which
       is most of why it is worth choosing at all. */
    return;
  }

  if (n_arys > 0) {
    /* Shared copies hold the keys while kh_get()/kh_put() runs `hash`, which
       is Ruby code and free to empty the caller's arrays. The copies are
       hidden from ObjectSpace.each_object as well (a class pointer of NULL,
       see os_each_object_cb), so that `hash` cannot reach a copy, empty it
       and have GC free the keys it was the only thing pinning: a
       use-after-free the next set probe would read (GHSA-xp9g-4qj8-x3c4).
       Every key the set can hold is an element of one of these arrays, so
       copying all of them pins all of them. */
    mrb_value *copies = (mrb_value *)mrb_alloca(mrb, sizeof(mrb_value) * n_arys);
    for (mrb_int i = 0; i < n_arys; i++) {
      mrb_value copy = mrb_ary_make_shared_copy(mrb, arys[i]);
      /* make_shared_copy returns a frozen argument unchanged: that is the
         caller's own object, never hidden, and a frozen array cannot be
         emptied from Ruby anyway. Only a fresh copy we own is hidden. */
      if (mrb_basic_ptr(copy) != mrb_basic_ptr(arys[i])) {
        mrb_basic_ptr(copy)->c = NULL;
      }
      copies[i] = copy;
    }
    m->arys = copies;
  }
  ary_init_temp_set(mrb, &m->set, total_len);
}

/* Filling is separate from init because `hash` can raise, and the set has to
   already be under an ensure when it does. A no-op for the walk. */
static inline void
ary_memb_fill(mrb_state *mrb, ary_memb *m)
{
  if (!m->use_set) return;
  for (mrb_int i = 0; i < m->n_arys; i++) {
    ary_populate_temp_set(mrb, &m->set, m->arys[i]);
  }
}

static void
ary_memb_destroy(mrb_state *mrb, ary_memb *m)
{
  if (m->use_set) {
    ary_destroy_temp_set(mrb, &m->set);
  }
}

static inline mrb_bool
ary_memb_has(mrb_state *mrb, ary_memb *m, mrb_value v)
{
  if (m->use_set) {
    return !kh_is_end(&m->set, kh_get(ary_set, mrb, &m->set, v));
  }
  for (mrb_int i = 0; i < m->n_arys; i++) {
    mrb_value ary = m->arys[i];
    for (mrb_int j = 0; j < RARRAY_LEN(ary); j++) {
      if (ary_elem_eql(mrb, v, RARRAY_PTR(ary)[j])) {
        return TRUE;
      }
    }
  }
  return FALSE;
}

/* Narrows take() to one of the init arrays. Arguments are selected in order,
   each at most once: the set forgets the previous argument's elements and
   holds this one's, the walk just reads the array named by `sel` when asked.
   Replaces ary_memb_fill() for a caller that takes; fill() answers for all
   the arrays at once and select() for one at a time. */
static void
ary_memb_select(mrb_state *mrb, ary_memb *m, mrb_int sel)
{
  if (!m->use_set) return;
  if (sel > 0) {
    kh_clear(ary_set, mrb, &m->set);
  }
  ary_populate_temp_set(mrb, &m->set, m->arys[sel]);
}

/* Membership in the selected array, spending each distinct element as it is
   taken so that a duplicate no longer finds it. The set spends by deleting
   the key. The walk cannot cross an element off an array it only reads, so
   it consults the caller's record of what was already taken, the first
   `kept_len` slots of `kept`; a caller whose source holds no duplicates
   passes 0 and skips that scan. */
static inline mrb_bool
ary_memb_take(mrb_state *mrb, ary_memb *m, mrb_int sel, mrb_value v,
              mrb_value kept, mrb_int kept_len)
{
  if (m->use_set) {
    khiter_t k = kh_get(ary_set, mrb, &m->set, v);
    if (kh_is_end(&m->set, k)) return FALSE;
    kh_del(ary_set, mrb, &m->set, k);
    return TRUE;
  }
  mrb_value ary = m->arys[sel];
  mrb_bool found = FALSE;
  for (mrb_int i = 0; i < RARRAY_LEN(ary); i++) {
    if (ary_elem_eql(mrb, v, RARRAY_PTR(ary)[i])) {
      found = TRUE;
      break;
    }
  }
  if (!found) return FALSE;
  for (mrb_int i = 0; i < kept_len && i < RARRAY_LEN(kept); i++) {
    if (ary_elem_eql(mrb, v, RARRAY_PTR(kept)[i])) return FALSE;
  }
  return TRUE;
}

/* Is this the first time the caller meets this value? The set remembers every
   value it is asked about. The walk remembers nothing and reads the caller's
   record of what it kept, the first `kept_len` slots of `kept`; bounding the
   scan by the caller's own count is what lets `uniq!` ask about the array it
   is still compacting. A caller of first() never calls fill(): the record
   starts empty and grows one answer at a time. */
static inline mrb_bool
ary_memb_first(mrb_state *mrb, ary_memb *m, mrb_value v,
               mrb_value kept, mrb_int kept_len)
{
  if (m->use_set) {
    khiter_t k = kh_get(ary_set, mrb, &m->set, v);
    if (!kh_is_end(&m->set, k)) return FALSE;
    kh_put(ary_set, mrb, &m->set, v);
    return TRUE;
  }
  for (mrb_int i = 0; i < kept_len && i < RARRAY_LEN(kept); i++) {
    if (ary_elem_eql(mrb, v, RARRAY_PTR(kept)[i])) return FALSE;
  }
  return TRUE;
}

/* Runs `body` with the set destroyed even if it raises. The walk owns nothing
   to destroy, so it calls straight through rather than paying for the setjmp
   that mrb_protect_error() sets up; the walk is picked exactly when the work
   is too small to absorb that. */
#define ARY_MEMB_RUN(mrb, result_var, body, ctx, memb)  \
  do {                                                  \
    if ((memb)->use_set) {                              \
      MRB_ENSURE(mrb, result_var, body, ctx) {          \
        ary_memb_destroy(mrb, memb);                    \
      }                                                 \
    }                                                   \
    else {                                              \
      (result_var) = body(mrb, ctx);                    \
    }                                                   \
  } while (0)

struct ary_subtract_ctx {
  ary_memb *memb;
  mrb_value self;
  mrb_value result;
};

static mrb_value
ary_subtract_body(mrb_state *mrb, void *data)
{
  struct ary_subtract_ctx *ctx = (struct ary_subtract_ctx *)data;

  ary_memb_fill(mrb, ctx->memb);

  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int i = 0; i < RARRAY_LEN(ctx->self); i++) {
    mrb_value p = RARRAY_PTR(ctx->self)[i];
    mrb_gc_protect(mrb, p); // p may be removed from self by ary_memb_has()
    if (!ary_memb_has(mrb, ctx->memb, p)) {  /* held by none of the arguments */
      mrb_ary_push(mrb, ctx->result, p);
    }
    mrb_gc_arena_restore(mrb, ai);
  }

  return ctx->result;
}

static mrb_value
ary_subtract_internal(mrb_state *mrb, mrb_value self, mrb_int argc, const mrb_value *argv)
{
  if (argc == 0) {
    return mrb_ary_dup(mrb, self);
  }

  mrb_int total_len = ary_get_array_args(mrb, argc, &argv);

  mrb_value result = mrb_ary_new(mrb);
  /* an element's #hash, #eql? and #== must not reach the result being filled */
  mrb_ary_ptr(result)->c = NULL; /* hide from ObjectSpace.each_object */

  /* Both sides have to be worth a set: it costs O(total_len) to build and is
     then asked RARRAY_LEN(self) questions. A short receiver cannot repay a
     long set, one lookup into a thousand entries losing to one linear scan of
     them, so, as CRuby does, either side being small picks the walk. */
  ary_memb memb;
  ary_memb_init(mrb, &memb, argv, argc, total_len,
                total_len > SET_OP_HASH_THRESHOLD &&
                RARRAY_LEN(self) > SET_OP_HASH_THRESHOLD);

  struct ary_subtract_ctx ctx = { &memb, self, result };
  ARY_MEMB_RUN(mrb, result, ary_subtract_body, &ctx, &memb);
  mrb_ary_ptr(result)->c = mrb->array_class;

  return result;
}

/*
 *  call-seq:
 *     ary - other_ary   -> new_ary
 *
 *  Returns a new array that is a copy of the original array, with any items
 *  that also appear in `other_ary` removed.
 *
 *     [ 1, 1, 2, 2, 3, 3, 4, 5 ] - [ 1, 2, 4 ]  #=> [ 3, 3, 5 ]
 */

static mrb_value
ary_sub(mrb_state *mrb, mrb_value self)
{
  mrb_value other;
  mrb_get_args(mrb, "A", &other);
  return ary_subtract_internal(mrb, self, 1, &other);
}

/*
 *  call-seq:
 *     ary.difference(other_ary, ...)   -> new_ary
 *
 *  Returns a new array that is a copy of the original array, removing all
 *  occurrences of any item that also appear in any of the `other_ary`s.
 *  The order is preserved from the original array.
 *
 *    [1, 2, 3, 4, 5].difference([2, 4], [1, 5])  #=> [3]
 */
static mrb_value
ary_difference(mrb_state *mrb, mrb_value self)
{
  const mrb_value *argv;
  mrb_int argc;
  mrb_get_args(mrb, "*", &argv, &argc);
  return ary_subtract_internal(mrb, self, argc, argv);
}

struct ary_union_ctx {
  ary_memb *memb;
  mrb_value self;
  mrb_value result;
  const mrb_value *argv;
  mrb_int argc;
};

static void
ary_union_add(mrb_state *mrb, ary_memb *memb, mrb_value src, mrb_value result)
{
  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int i = 0; i < RARRAY_LEN(src); i++) {
    mrb_value elem = RARRAY_PTR(src)[i];
    mrb_gc_protect(mrb, elem); // elem may be removed from src by ary_memb_first()
    if (ary_memb_first(mrb, memb, elem, result, RARRAY_LEN(result))) {
      mrb_ary_push(mrb, result, elem);
    }
    mrb_gc_arena_restore(mrb, ai);
  }
}

static mrb_value
ary_union_body(mrb_state *mrb, void *data)
{
  struct ary_union_ctx *ctx = (struct ary_union_ctx *)data;

  ary_union_add(mrb, ctx->memb, ctx->self, ctx->result);
  for (mrb_int i = 0; i < ctx->argc; i++) {
    ary_union_add(mrb, ctx->memb, ctx->argv[i], ctx->result);
  }

  return ctx->result;
}

static mrb_value
ary_union_internal(mrb_state *mrb, mrb_value self, mrb_int argc, const mrb_value *argv)
{
  mrb_int total_len = ary_get_array_args(mrb, argc, &argv) + RARRAY_LEN(self);

  mrb_value result = mrb_ary_new(mrb);
  /* an element's #hash, #eql? and #== must not reach the result being filled */
  mrb_ary_ptr(result)->c = NULL; /* hide from ObjectSpace.each_object */

  /* The record of what has been kept is the result itself; the sources are
     walked in place, each element kept in encounter order the first time it
     is met. The set's keys are the elements of the receiver and the
     arguments, so those are what the membership object is handed to pin:
     under the hash path its hidden copies keep every key alive while `hash`
     runs, where relying on the Ruby-visible result to do it let `hash` reach
     the result through ObjectSpace, empty it and free the keys
     (GHSA-xp9g-4qj8-x3c4). The copies pin only; the walk reads self and the
     arguments straight from the context. */
  mrb_value *sources = (mrb_value *)mrb_alloca(mrb, sizeof(mrb_value) * (argc + 1));
  sources[0] = self;
  for (mrb_int i = 0; i < argc; i++) {
    sources[i + 1] = argv[i];
  }

  ary_memb memb;
  ary_memb_init(mrb, &memb, sources, argc + 1, total_len,
                total_len > SET_OP_HASH_THRESHOLD);

  struct ary_union_ctx ctx = { &memb, self, result, argv, argc };
  ARY_MEMB_RUN(mrb, result, ary_union_body, &ctx, &memb);
  mrb_ary_ptr(result)->c = mrb->array_class;

  return result;
}

/*
 *  call-seq:
 *     ary | other_ary     -> new_ary
 *
 *  Set Union---Returns a new array by joining this array with
 *  `other_ary`, removing duplicates.
 *
 *     [ "a", "b", "c" ] | [ "c", "d", "a" ]
 *           #=> [ "a", "b", "c", "d" ]
 */

static mrb_value
ary_union(mrb_state *mrb, mrb_value self)
{
  mrb_value other;
  mrb_get_args(mrb, "A", &other);
  return ary_union_internal(mrb, self, 1, &other);
}

/*
 *  call-seq:
 *    ary.union(other_ary,...)  -> new_ary
 *
 *  Set Union---Returns a new array by joining this array with
 *  `other_ary`s, removing duplicates.
 *
 *    ["a", "b", "c"].union(["c", "d", "a"], ["a", "c", "e"])
 *           #=> ["a", "b", "c", "d", "e"]
 */
static mrb_value
ary_union_multi(mrb_state *mrb, mrb_value self)
{
  const mrb_value *argv;
  mrb_int argc;
  mrb_get_args(mrb, "*", &argv, &argc);
  return ary_union_internal(mrb, self, argc, argv);
}

struct ary_intersection_ctx {
  ary_memb *memb;
  mrb_value self;
  mrb_value result;
};

static mrb_value
ary_intersection_body(mrb_state *mrb, void *data)
{
  struct ary_intersection_ctx *ctx = (struct ary_intersection_ctx *)data;
  ary_memb *memb = ctx->memb;

  /* An element belongs in the result only if every argument holds it, so the
     arguments have to narrow the result one at a time. Asking one membership
     question over all of them instead answers `self & (a | b | ...)`, which
     let an element missing from one argument survive because another
     argument carried it. */
  for (mrb_int j = 0; j < memb->n_arys; j++) {
    ary_memb_select(mrb, memb, j);

    /* The first argument selects out of `self` into the still empty result;
       every later one narrows that result in place, the write position never
       running ahead of the read position. take() gives up an element the
       first time it is taken, so a duplicate in `self` no longer finds it and
       the result keeps one of each; from the second argument on the source is
       the result itself, already duplicate-free, so its record of taken
       elements stays empty. */
    mrb_value src = j > 0 ? ctx->result : ctx->self;

    mrb_int write_pos = 0;
    int ai = mrb_gc_arena_save(mrb);
    for (mrb_int i = 0; i < RARRAY_LEN(src); i++) {
      mrb_value p = RARRAY_PTR(src)[i];
      mrb_gc_protect(mrb, p); // p may be removed from src by ary_memb_take()
      if (ary_memb_take(mrb, memb, j, p, ctx->result, j == 0 ? write_pos : 0)) {
        if (j == 0) {
          mrb_ary_push(mrb, ctx->result, p);
        }
        else if (write_pos < RARRAY_LEN(ctx->result)) {
          /* take() ran `hash` or `eql?`, Ruby code that can reach the result and
             shrink, share or freeze it, so the slot is checked and the
             buffer made ours after the call, as uniq! does. */
          mrb_ary_modify(mrb, mrb_ary_ptr(ctx->result));
          RARRAY_PTR(ctx->result)[write_pos] = p;
        }
        write_pos++;
      }
      mrb_gc_arena_restore(mrb, ai);
    }
    if (j > 0) {
      mrb_ary_resize(mrb, ctx->result, write_pos);
    }

    if (write_pos == 0) break;
  }

  return ctx->result;
}

static mrb_value
ary_intersection_internal(mrb_state *mrb, mrb_value self, mrb_int argc, const mrb_value *argv)
{
  if (argc == 0) {
    /* Nothing to narrow by, so every element of the receiver survives, which
       CRuby answers with a copy of it. Duplicates are kept: what collapses
       them is an argument selecting each one the first time it is taken. */
    return mrb_ary_new_from_values(mrb, RARRAY_LEN(self), RARRAY_PTR(self));
  }

  mrb_int total_len = ary_get_array_args(mrb, argc, &argv);

  mrb_value result = mrb_ary_new(mrb);
  /* an element's #hash, #eql? and #== must not reach the result being filled */
  mrb_ary_ptr(result)->c = NULL; /* hide from ObjectSpace.each_object */

  ary_memb memb;
  ary_memb_init(mrb, &memb, argv, argc, total_len,
                total_len > SET_OP_HASH_THRESHOLD);

  struct ary_intersection_ctx ctx = { &memb, self, result };
  ARY_MEMB_RUN(mrb, result, ary_intersection_body, &ctx, &memb);
  mrb_ary_ptr(result)->c = mrb->array_class;

  return result;
}

/*
 *  call-seq:
 *     ary & other_ary      -> new_ary
 *
 *  Set Intersection---Returns a new array
 *  containing elements common to the two arrays, with no duplicates.
 *
 *     [ 1, 1, 3, 5 ] & [ 1, 2, 3 ]   #=> [ 1, 3 ]
 */

static mrb_value
ary_intersection(mrb_state *mrb, mrb_value self)
{
  mrb_value other;
  mrb_get_args(mrb, "A", &other);
  return ary_intersection_internal(mrb, self, 1, &other);
}

/*
 *  call-seq:
 *    ary.intersection(other_ary,...)  -> new_ary
 *
 *  Set Intersection---Returns a new array containing elements common to
 *  this array and `other_ary`s, removing duplicates. The order is
 *  preserved from the original array.
 *
 *    [1, 2, 3].intersection([3, 4, 1], [1, 3, 5])  #=> [1, 3]
 */
static mrb_value
ary_intersection_multi(mrb_state *mrb, mrb_value self)
{
  const mrb_value *argv;
  mrb_int argc;
  mrb_get_args(mrb, "*", &argv, &argc);
  return ary_intersection_internal(mrb, self, argc, argv);
}

/*
 *  call-seq:
 *    ary.intersect?(other_ary)   -> true or false
 *
 *  Returns `true` if the array and `other_ary` have at least one element in
 *  common, otherwise returns `false`.
 *
 *     a = [ 1, 2, 3 ]
 *     b = [ 3, 4, 5 ]
 *     c = [ 5, 6, 7 ]
 *     a.intersect?(b)   #=> true
 *     a.intersect?(c)   #=> false
 */

struct ary_intersect_p_ctx {
  ary_memb *memb;
  mrb_value longer_ary;
  mrb_bool *found;
};

static mrb_value
ary_intersect_p_body(mrb_state *mrb, void *data)
{
  struct ary_intersect_p_ctx *ctx = (struct ary_intersect_p_ctx *)data;

  ary_memb_fill(mrb, ctx->memb);

  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int i = 0; i < RARRAY_LEN(ctx->longer_ary); i++) {
    mrb_value p = RARRAY_PTR(ctx->longer_ary)[i];
    mrb_gc_protect(mrb, p); // p may be removed from longer_ary by ary_memb_has()
    mrb_bool hit = ary_memb_has(mrb, ctx->memb, p);
    mrb_gc_arena_restore(mrb, ai);
    if (hit) {
      *ctx->found = TRUE;
      break;
    }
  }

  return mrb_nil_value();
}

static mrb_value
ary_intersect_p(mrb_state *mrb, mrb_value self)
{
  mrb_value other;
  mrb_get_args(mrb, "A", &other);

  mrb_value shorter_ary, longer_ary;
  if (RARRAY_LEN(self) > RARRAY_LEN(other)) {
    shorter_ary = other;
    longer_ary = self;
  }
  else {
    shorter_ary = self;
    longer_ary = other;
  }

  if (RARRAY_LEN(shorter_ary) == 0 || RARRAY_LEN(longer_ary) == 0) {
    return mrb_false_value();
  }

  /* The shorter side is the one that would become the set, so it is the one
     that has to be long enough to be worth building. */
  ary_memb memb;
  ary_memb_init(mrb, &memb, &shorter_ary, 1, RARRAY_LEN(shorter_ary),
                RARRAY_LEN(shorter_ary) > SET_OP_HASH_THRESHOLD);

  mrb_bool found = FALSE;
  struct ary_intersect_p_ctx ctx = { &memb, longer_ary, &found };
  mrb_value result;
  ARY_MEMB_RUN(mrb, result, ary_intersect_p_body, &ctx, &memb);

  return found ? mrb_true_value() : mrb_false_value();
}

/*
 *  Internal helper for Array#fill that handles all the complex
 *  argument parsing logic including ranges, negative indices, etc.
 *  Returns normalized [start, length] array for use by ary_fill_exec.
 */

static mrb_value
ary_fill_parse_arg(mrb_state *mrb, mrb_value self)
{
  mrb_value arg0 = mrb_nil_value(), arg1 = mrb_nil_value(), arg2 = mrb_nil_value();
  mrb_value block = mrb_nil_value();
  mrb_int argc = mrb_get_args(mrb, "|ooo&", &arg0, &arg1, &arg2, &block);

  struct RArray *ary = mrb_ary_ptr(self);
  mrb_int ary_len = ARY_LEN(ary);
  mrb_int start = 0, length = 0;

  /* The value to fill with comes first, unless a block makes it. What
     follows it is the range, or the start and the length. A nil there is
     a nil that was given: it is the start 0 or the length to the end, as in
     CRuby, and not a missing argument, which only argc tells. */
  mrb_int n = (argc > 0 && mrb_nil_p(block)) ? argc - 1 : argc;
  mrb_value first = mrb_nil_p(block) ? arg1 : arg0;
  mrb_value second = mrb_nil_p(block) ? arg2 : arg1;

  if (n == 0) {
    /* fill(obj) or fill { |index| block } */
    start = 0;
    length = ary_len;
  }
  else if (mrb_range_p(first)) {
    /* fill(obj, range) or fill(range) { |index| block } */
    if (mrb_range_beg_len(mrb, first, &start, &length, ary_len, FALSE) != MRB_RANGE_OK) {
      mrb_raisef(mrb, E_RANGE_ERROR, "%v out of range", first);
    }
  }
  else {
    /* fill(obj, start [, length]) or fill(start [, length]) { |index| block } */
    start = mrb_nil_p(first) ? 0 : mrb_int(mrb, first);
    if (start < 0) start += ary_len;
    if (start < 0) start = 0;

    /* A length below 0, given or left by a start past the end, is passed
       on: it fills nothing, as in CRuby */
    if (n == 1 || mrb_nil_p(second)) {
      length = ary_len - start;
    }
    else {
      length = mrb_int(mrb, second);
    }
  }

  /* Return [start, length] array; mrb_int_value(), since a start or a
     length outside the fixnum range of a boxed build is given in full */
  mrb_value result = mrb_ary_new_capa(mrb, 2);
  mrb_ary_push(mrb, result, mrb_int_value(mrb, start));
  mrb_ary_push(mrb, result, mrb_int_value(mrb, length));
  return result;
}

/*
 *  Internal helper that fills a specific range of the array
 *  with the given object. Handles array extension if necessary.
 *  Used by Ruby-level Array#fill method.
 */

static mrb_value
ary_fill_exec(mrb_state *mrb, mrb_value self)
{
  mrb_value obj;
  mrb_int start, length;

  mrb_get_args(mrb, "iio", &start, &length, &obj);

  if (start < 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "negative start index");
  }
  if (length < 0) {
    /* Nothing to fill, and the array is not extended, as in CRuby; a frozen
       receiver is still turned away */
    mrb_check_frozen(mrb, mrb_ary_ptr(self));
    return self;
  }

  struct RArray *ary = mrb_ary_ptr(self);
  mrb_int ary_len = ARY_LEN(ary);

  mrb_int end;
  if (mrb_int_add_overflow(start, length, &end)) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "array size too big");
  }

  /* Extend array if necessary */
  if (end > ary_len) {
    mrb_ary_resize(mrb, self, end);
    ary = mrb_ary_ptr(self);  /* refresh pointer after resize */
  }

  /* Ensure we don't go beyond array bounds */
  if (start >= ARY_LEN(ary) || length <= 0) {
    /* Nothing to fill, so this returns ahead of the mrb_ary_modify() below
       that turns a frozen receiver away. The fill is a destructive call
       whatever the run comes to, so it is asked here. */
    mrb_check_frozen(mrb, ary);
    return self;
  }
  if (end > ARY_LEN(ary)) {
    length = ARY_LEN(ary) - start;
  }

  /* Fill the array */
  mrb_ary_modify(mrb, ary);
  mrb_value *ptr = ARY_PTR(ary) + start;
  for (mrb_int i = 0; i < length; i++) {
    ptr[i] = obj;
  }

  return self;
}

/*
 *  Internal helper for Array#uniq! without blocks.
 *  Modifies array in-place, returns nil if no changes.
 */
struct ary_uniq_bang_ctx {
  ary_memb *memb;
  mrb_value self;
  mrb_int *write_pos;
};

static mrb_value
ary_uniq_bang_body(mrb_state *mrb, void *data)
{
  struct ary_uniq_bang_ctx *ctx = (struct ary_uniq_bang_ctx *)data;
  mrb_value self = ctx->self;
  /* Under the set this is the shared copy, not `self`: the set keeps each
     element it is asked about as a key, and only the copy keeps a key alive.
     An element that `hash` put into `self` after the copy was taken would
     become a key nothing pins (GHSA-6vh7-2mq3-mhc5). Under the walk it is
     `self`; the walk keeps no keys. */
  mrb_value src = ctx->memb->arys[0];

  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int read_pos = 0; read_pos < RARRAY_LEN(src); read_pos++) {
    mrb_value elem = RARRAY_PTR(src)[read_pos];
    mrb_gc_protect(mrb, elem); // elem may be removed from self by ary_memb_first()
    if (ary_memb_first(mrb, ctx->memb, elem, self, *ctx->write_pos)) {
      if (*ctx->write_pos != read_pos && *ctx->write_pos < RARRAY_LEN(self)) {
        mrb_ary_modify(mrb, mrb_ary_ptr(self));
        RARRAY_PTR(self)[*ctx->write_pos] = elem;
      }
      (*ctx->write_pos)++;
    }
    /* Every turn protects `elem`, so every turn has to give the slot back:
       an element already seen took the other branch and left its slot behind,
       which filled a fixed arena after a hundred duplicates and raised where
       the answer was in reach. */
    mrb_gc_arena_restore(mrb, ai);
  }

  return mrb_nil_value();
}

static mrb_value
ary_uniq_bang(mrb_state *mrb, mrb_value self)
{
  mrb_int len = RARRAY_LEN(self);

  if (len <= 1) {
    /* No room for a duplicate, so this returns without reaching the
       mrb_ary_modify() below that turns a frozen receiver away. The call is
       destructive at any length, so it is asked here. */
    mrb_check_frozen(mrb, mrb_ary_ptr(self));
    return mrb_nil_value();
  }

  mrb_ary_modify(mrb, mrb_ary_ptr(self));

  /* The kept prefix of `self` is the record of first occurrences, so the
     membership object holds `self` itself: under the set as a shared copy
     that keeps every element alive while `hash` runs and that the body reads
     from, under the walk as the array whose prefix first() reads. */
  ary_memb memb;
  ary_memb_init(mrb, &memb, &self, 1, len, len > SET_OP_HASH_THRESHOLD);

  mrb_int write_pos = 0;
  struct ary_uniq_bang_ctx ctx = { &memb, self, &write_pos };
  mrb_value discard;
  ARY_MEMB_RUN(mrb, discard, ary_uniq_bang_body, &ctx, &memb);
  (void)discard;

  if (write_pos == len) {
    return mrb_nil_value();
  }

  mrb_ary_resize(mrb, self, write_pos);
  return self;
}

/*
 *  Internal helper for Array#uniq without blocks.
 *  Uses hash-based deduplication for large arrays,
 *  linear search for small arrays.
 */
static mrb_value
ary_uniq(mrb_state *mrb, mrb_value self)
{
  mrb_value ary = mrb_ary_dup(mrb, self);
  /* an element's #hash and #eql? must not reach the copy being narrowed */
  mrb_ary_ptr(ary)->c = NULL; /* hide from ObjectSpace.each_object */
  ary_uniq_bang(mrb, ary);
  mrb_ary_ptr(ary)->c = mrb->array_class;
  return ary;
}

/* Internal helper for flatten operations using iterative stack-based approach */
static mrb_value
flatten_internal(mrb_state *mrb, mrb_value self, mrb_int level, mrb_bool *modified)
{
  *modified = FALSE;
  mrb_value result = mrb_ary_new(mrb);
  mrb_value stack = mrb_ary_new(mrb);
  mrb_ary_push(mrb, stack, self);
  mrb_ary_push(mrb, stack, mrb_fixnum_value(0)); // index
  mrb_ary_push(mrb, stack, mrb_fixnum_value(1)); // depth

  while (RARRAY_LEN(stack) > 0) {
    mrb_int depth = mrb_fixnum(mrb_ary_pop(mrb, stack));
    mrb_int idx = mrb_fixnum(mrb_ary_pop(mrb, stack));
    mrb_value ary = mrb_ary_pop(mrb, stack);

    while (idx < RARRAY_LEN(ary)) {
      mrb_value e = mrb_ary_entry(ary, idx);
      idx++;

      if (mrb_array_p(e) && (level < 0 || depth <= level)) {
        /* check recursive: e must not be an ancestor on the current path.
           A bounded level terminates on its own, so only the unbounded
           walk checks (CRuby does the same). */
        if (level < 0) {
          if (mrb_obj_equal(mrb, e, ary)) {
            mrb_raise(mrb, E_ARGUMENT_ERROR, "tried to flatten recursive array");
          }
          for (mrb_int j = 0; j < RARRAY_LEN(stack); j += 3) {
            if (mrb_obj_equal(mrb, e, RARRAY_PTR(stack)[j])) {
              mrb_raise(mrb, E_ARGUMENT_ERROR, "tried to flatten recursive array");
            }
          }
        }
        *modified = TRUE;
        // Push current state back
        mrb_ary_push(mrb, stack, ary);
        mrb_ary_push(mrb, stack, mrb_fixnum_value(idx));
        mrb_ary_push(mrb, stack, mrb_fixnum_value(depth));

        // Push new array to process
        ary = e;
        idx = 0;
        depth++;
      }
      else {
        mrb_ary_push(mrb, result, e);
      }
    }
  }
  return result;
}

/*
 *  call-seq:
 *     ary.flatten -> new_ary
 *     ary.flatten(level) -> new_ary
 *
 *  Returns a new array that is a one-dimensional flattening of this
 *  array (recursively). That is, for every element that is an array,
 *  extract its elements into the new array. If the optional
 *  `level` argument determines the level of recursion to flatten.
 *
 *    s = [ 1, 2, 3 ]           #=> [1, 2, 3]
 *    t = [ 4, 5, 6, [7, 8] ]   #=> [4, 5, 6, [7, 8]]
 *    a = [ s, t, 9, 10 ]       #=> [[1, 2, 3], [4, 5, 6, [7, 8]], 9, 10]
 *    a.flatten                 #=> [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
 *    a = [ 1, 2, [3, [4, 5] ] ]
 *    a.flatten(1)              #=> [1, 2, 3, [4, 5]]
 */
static mrb_value
ary_flatten(mrb_state *mrb, mrb_value self)
{
  mrb_int level = -1;
  mrb_get_args(mrb, "|i", &level);
  mrb_bool modified; // dummy
  return flatten_internal(mrb, self, level, &modified);
}

/*
 *  Internal helper for index normalization and bounds checking.
 *  Returns normalized index if in bounds, nil if out of bounds.
 *  Used by Ruby-level array methods.
 */

static mrb_value
ary_normalize_index(mrb_state *mrb, mrb_value self)
{
  mrb_value index_val;
  mrb_get_args(mrb, "o", &index_val);

  mrb_int index = mrb_as_int(mrb, index_val);
  struct RArray *ary = mrb_ary_ptr(self);
  mrb_int len = ARY_LEN(ary);

  // Handle negative indices
  if (index < 0) {
    index += len;
  }

  // Check bounds
  if (index >= 0 && index < len) {
    return mrb_fixnum_value(index);
  }
  else {
    return mrb_nil_value();
  }
}

/*
 *  Internal helper for Array#fetch without blocks.
 *  Returns the element at index, or default if out of bounds.
 *  Raises IndexError if out of bounds and default equals none.
 */

static mrb_value
ary_fetch(mrb_state *mrb, mrb_value self)
{
  mrb_value index_val, default_val, none;
  mrb_get_args(mrb, "ooo", &index_val, &default_val, &none);

  // Convert index to integer
  mrb_int index = mrb_as_int(mrb, index_val);
  mrb_int original_index = index;  // Keep original for error message

  struct RArray *ary = mrb_ary_ptr(self);
  mrb_int len = ARY_LEN(ary);

  // Handle negative indices
  if (index < 0) {
    index += len;
  }

  // Check bounds
  if (index < 0 || index >= len) {
    // Check if default is the NONE sentinel (means no default provided)
    if (mrb_obj_equal(mrb, default_val, none)) {
      // No default provided - raise IndexError
      mrb_raisef(mrb, E_INDEX_ERROR,
                 "index %i outside of array bounds: %i...%i",
                 original_index, -len, len);
    }
    return default_val;
  }

  // Return element at index
  return ARY_PTR(ary)[index];
}

/*
 *  call-seq:
 *     ary.flatten!        -> ary or nil
 *     ary.flatten!(level) -> array or nil
 *
 *  Flattens `self` in place.  Returns `nil` if no modifications were made
 *  (i.e., *ary* contains no subarrays.) If the optional `level` argument
 *  determines the level of recursion to flatten.
 *
 *    a = [ 1, 2, [3, [4, 5] ] ]
 *    a.flatten!   #=> [1, 2, 3, 4, 5]
 *    a.flatten!   #=> nil
 *    a            #=> [1, 2, 3, 4, 5]
 *    a = [ 1, 2, [3, [4, 5] ] ]
 *    a.flatten!(1) #=> [1, 2, 3, [4, 5]]
 */
static mrb_value
ary_flatten_bang(mrb_state *mrb, mrb_value self)
{
  mrb_int level = -1;
  mrb_get_args(mrb, "|i", &level);

  mrb_ary_modify(mrb, mrb_ary_ptr(self));
  mrb_bool modified;
  mrb_value result = flatten_internal(mrb, self, level, &modified);

  if (!modified) {
    return mrb_nil_value();
  }
  mrb_ary_replace(mrb, self, result);
  return self;
}

/*
 *  call-seq:
 *     ary.insert(index, obj...)    -> ary
 *
 *  Inserts the given values before the element with the given index.
 *
 *  Negative indices count backwards from the end of the array, where -1
 *  is the last element. If a negative index is used, the elements are
 *  inserted after that element.
 *
 *  If the index is greater than the length of the array, the array is
 *  extended with nil elements.
 *
 *     a = %w{ a b c d }
 *     a.insert(2, 99)         #=> ["a", "b", 99, "c", "d"]
 *     a.insert(-2, 1, 2, 3)   #=> ["a", "b", 99, "c", 1, 2, 3, "d"]
 */
static mrb_value
ary_insert(mrb_state *mrb, mrb_value self)
{
  mrb_int idx;
  const mrb_value *argv;
  mrb_int argc;

  mrb_get_args(mrb, "i*", &idx, &argv, &argc);

  if (argc == 0) {
    /* Inserting nothing is still an insert, and this returns ahead of the
       mrb_ary_modify() below that a frozen receiver would have met. */
    mrb_check_frozen(mrb, mrb_ary_ptr(self));
    return self;
  }

  mrb_int len = RARRAY_LEN(self);

  if (idx < 0) {
    idx += len + 1;
    if (idx < 0) {
       mrb_raisef(mrb, E_INDEX_ERROR, "index %i outside of array bounds", idx - (len + 1));
    }
  }

  mrb_ary_modify(mrb, mrb_ary_ptr(self));

  mrb_int new_len;
  if (mrb_int_add_overflow(idx > len ? idx : len, argc, &new_len)) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "array size too big");
  }
  mrb_ary_resize(mrb, self, new_len);

  if (idx < len) {
    memmove(RARRAY_PTR(self) + idx + argc, RARRAY_PTR(self) + idx, (len - idx) * sizeof(mrb_value));
  }

  for (mrb_int i = 0; i < argc; i++) {
    mrb_ary_set(mrb, self, idx + i, argv[i]);
  }

  return self;
}

struct ary_product_generator {
  mrb_int total;
  mrb_int cursor;
};

static struct mrb_data_type ary_product_generator_type = { "ary_product_generator", mrb_free };

/*
 *  Internal helper for Array#product to construct a group array.
 *  Takes the base array (self), the array of other arrays (arys),
 *  the current iteration index (current_i), and the desired length
 *  of the group array (group_len).
 */
static mrb_value
ary_product_fetch(mrb_state *mrb, mrb_value self_ary, mrb_value arys_ary, mrb_int n)
{
  mrb_int j = RARRAY_LEN(arys_ary); // Corresponds to 'size' in Ruby
  mrb_value group = mrb_ary_new_capa(mrb, j + 1 /* self_ary */);

  while (j-- > 0) {
    mrb_value a = RARRAY_PTR(arys_ary)[j]; // arys[j]
    mrb_check_type(mrb, a, MRB_TT_ARRAY);
    mrb_int b = RARRAY_LEN(a);             // a.size
    if (b <= 0) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "cannot compute product with an empty array");
    }
    mrb_ary_set(mrb, group, j + 1, RARRAY_PTR(a)[n % b]);
    n /= b;
  }
  if (n >= RARRAY_LEN(self_ary)) {
    mrb_raise(mrb, E_INDEX_ERROR, "index out of range");
  }
  mrb_ary_set(mrb, group, 0, RARRAY_PTR(self_ary)[n]);

  return group;
}

static mrb_value
ary_product_generate(mrb_state *mrb, mrb_value self)
{
  mrb_value arys_ary, block;
  mrb_get_args(mrb, "A&", &arys_ary, &block);

  mrb_int total = RARRAY_LEN(self);
  for (mrb_int i = 0; i < RARRAY_LEN(arys_ary); i++) {
    mrb_value a = RARRAY_PTR(arys_ary)[i];
    mrb_check_type(mrb, a, MRB_TT_ARRAY);
    mrb_int n = RARRAY_LEN(a);
    if (n == 0) {
      total = 0;
      break;
    }
    if (mrb_int_mul_overflow(total, n, &total)) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "result too big");
    }
  }

  if (mrb_nil_p(block)) {
    mrb_value result = mrb_ary_new_capa(mrb, total);
    for (mrb_int i = 0; i < total; i++) {
      mrb_value group = ary_product_fetch(mrb, self, arys_ary, i);
      mrb_ary_push(mrb, result, group);
    }
    return result;
  }
  else if (total > 0) {
    struct RData *d;
    struct ary_product_generator *g;
    Data_Make_Struct(mrb, mrb->object_class, struct ary_product_generator,
                     &ary_product_generator_type, g, d);
    g->total = total;
    g->cursor = 0;
    return mrb_obj_value(d);
  }
  else {
    return mrb_nil_value();
  }
}

static mrb_value
ary_product_next(mrb_state *mrb, mrb_value self)
{
  mrb_value arys;
  struct ary_product_generator *g;
  mrb_get_args(mrb, "Ad", &arys, &g, &ary_product_generator_type);

  if (g->cursor >= g->total) {
    return mrb_nil_value();
  }

  return ary_product_fetch(mrb, self, arys, g->cursor++);
}

/*
 *  call-seq:
 *     ary.deconstruct -> ary
 *
 *  Returns the array itself for pattern matching.
 *
 *  This method is used by pattern matching to deconstruct arrays.
 *  It simply returns the array itself, allowing pattern matching
 *  to work with array elements.
 *
 *     a = [1, 2, 3]
 *     a.deconstruct   #=> [1, 2, 3]
 *
 *  Pattern matching usage:
 *     case [1, 2, 3]
 *     in [x, y, z]
 *       # x=1, y=2, z=3
 *     end
 */
static mrb_value
ary_deconstruct(mrb_state *mrb, mrb_value ary)
{
  return ary;
}

enum {
  comb_finished             = 0,
  comb_repeated_permutation = 1,
  comb_repeated_combination = 2,
  comb_permutation          = 3,
  comb_combination          = 4
};

/*
 *  Internal method to initialize combination state.
 *  Returns opaque state object for use by __combination_next.
 */
static mrb_value
ary_combination_init(mrb_state *mrb, mrb_value self)
{
  mrb_int k;
  mrb_sym mode_sym;

  mrb_get_args(mrb, "ni", &mode_sym, &k);
#if MRB_INT_MAX > SIZE_MAX
  if (k > SIZE_MAX) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "number too large");
  }
#endif

  if (k < 1 || RARRAY_LEN(self) < 1) {
    return mrb_nil_value();
  }

  int mode;
  switch (mode_sym) {
  case MRB_SYM(repeated_permutation):
    mode = comb_repeated_permutation;
    break;
  case MRB_SYM(repeated_combination):
    mode = comb_repeated_combination;
    break;
  case MRB_SYM(permutation):
    if (k > RARRAY_LEN(self)) {
      return mrb_nil_value();
    }
    mode = comb_permutation;
    break;
  case MRB_SYM(combination):
    if (k > RARRAY_LEN(self)) {
      return mrb_nil_value();
    }
    mode = comb_combination;
    break;
  default:
    mrb_raise(mrb, E_ARGUMENT_ERROR, "wrong mode");
  }

  struct RData *d;
  struct mrb_combination_state *state;
  Data_Make_Struct(mrb, mrb->object_class, struct mrb_combination_state,
                   &mrb_combination_state_type, state, d);

  state->k = k;
  state->n = RARRAY_LEN(self);
  state->mode = mode;
  state->indices = (mrb_int*)mrb_calloc(mrb, k, sizeof(mrb_int));

  if (mode == comb_permutation || mode == comb_combination) {
    for (mrb_int i = 0; i < k; i++) {
      state->indices[i] = i;
    }
  }

  return mrb_obj_value(d);
}

static void
adjust_next_permutation_index(struct mrb_combination_state *state, mrb_int i)
{
  for (mrb_int j = i - 1; j >= 0; j--) {
    if (state->indices[i] == state->indices[j]) {
      state->indices[i]++;
      j = i;
    }
  }
}

/*
 *  Internal method to get next combination as index array.
 *  Returns array of indices or nil when iteration is complete.
 */
static mrb_value
ary_combination_next(mrb_state *mrb, mrb_value self)
{
  struct mrb_combination_state *state;
  mrb_get_args(mrb, "d", &state, &mrb_combination_state_type);

  /* Check if iteration is complete */
  if (state->mode == comb_finished) return mrb_nil_value();

  /* Validate array hasn't been modified during iteration */
  if (RARRAY_LEN(self) != state->n) {
    mrb_raise(mrb, E_RUNTIME_ERROR, "array modified during iteration");
  }

  /* Validate current indices are still in bounds */
  for (mrb_int i = 0; i < state->k; i++) {
    if (state->indices[i] >= state->n) {
      state->mode = comb_finished;
      mrb_free(mrb, state->indices);
      state->indices = NULL;
      return mrb_nil_value();
    }
  }

  /* Build current combination */
  mrb_value result = mrb_ary_new_capa(mrb, state->k);
  const mrb_value *p = RARRAY_PTR(self);
  for (mrb_int i = 0; i < state->k; i++) {
    mrb_ary_push(mrb, result, p[state->indices[i]]);
  }

  switch (state->mode) {
  case comb_repeated_permutation:
  case comb_repeated_combination:
    for (mrb_int i = state->k - 1; i >= 0; i--) {
      state->indices[i]++;
      if (state->indices[i] < state->n) {
        /* Reset dependent indices */
        mrb_int reset = (state->mode == comb_repeated_permutation) ? 0 : state->indices[i];
        for (i++; i < state->k; i++) {
          state->indices[i] = reset;
        }
        return result;
      }
    }
    break;
  case comb_permutation:
    for (mrb_int i = state->k - 1; i >= 0; i--) {
      state->indices[i]++;

      // adjust so that it does not overlap with the leading index
      adjust_next_permutation_index(state, i);

      if (state->indices[i] < state->n) {
        // adjust all trailing indexes to complete the function
        for (i++; i < state->k; i++) {
          state->indices[i] = 0;
          adjust_next_permutation_index(state, i);
        }
        return result;
      }
    }
    break;
  case comb_combination:
    for (mrb_int i = state->k - 1; i >= 0; i--) {
      state->indices[i]++;

      if (state->indices[i] <= state->n - state->k + i) {
        // replace each overflowed indices with an index incremented by 1 from the previous one
        for (i++; i < state->k; i++) {
          state->indices[i] = state->indices[i - 1] + 1;
        }
        return result;
      }
    }
    break;
  default: // it probably won’t happen, but just in case
    result = mrb_nil_value();
    break;
  }

  state->mode = comb_finished;
  mrb_free(mrb, state->indices);
  state->indices = NULL;
  return result;
}

/* ---------------------------*/

/* `Enumerable#max` and `#min` reach an element through a call to `each`, a
   block call and a `__svalue` send, then compare it with a `<=>` send. An
   Array is walked in place instead, and `mrb_cmp()` answers for an Integer, a
   Float and a String without a send at all, as `Array#sort` already does. */
static mrb_int
ary_cmp_ordered(mrb_state *mrb, mrb_value a, mrb_value b)
{
  mrb_int cmp = mrb_cmp(mrb, a, b);
  if (cmp == -2) {
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "comparison of %T with %T failed", a, b);
  }
  return cmp;
}

/* `<=>` can run Ruby, which can grow the array, shrink it or drop the element
   held as the answer so far, so the length and the element are read afresh
   each time round and the answer is kept in the arena. */
static mrb_value
ary_max_min(mrb_state *mrb, mrb_value self, mrb_int want)
{
  if (RARRAY_LEN(self) == 0) return mrb_nil_value();

  mrb_value result = RARRAY_PTR(self)[0];
  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int i = 1; i < RARRAY_LEN(self); i++) {
    mrb_value val = RARRAY_PTR(self)[i];
    if (ary_cmp_ordered(mrb, val, result) == want) result = val;
    mrb_gc_arena_restore(mrb, ai);
    mrb_gc_protect(mrb, result);
  }
  return result;
}

static mrb_value
ary_max(mrb_state *mrb, mrb_value self)
{
  return ary_max_min(mrb, self, 1);
}

static mrb_value
ary_min(mrb_state *mrb, mrb_value self)
{
  return ary_max_min(mrb, self, -1);
}

/*
 *  call-seq:
 *     array.include?(obj) -> true or false
 *     array.member?(obj)  -> true or false
 *
 *  Returns `true` if the array holds an element equal to `obj`.
 *
 *  This is an optimized version of `Enumerable#include?` for arrays: the walk
 *  is made in C, and the pair is compared with `mrb_equal()`, which is what
 *  `Array#index` and `#delete` search with and what `a == b` reaches through
 *  `OP_EQ`.
 *
 *     [1, 2, 3].include?(2)   #=> true
 *     [1, 2, 3].include?(4)   #=> false
 *
 *  ISO 15.3.2.2.10, 15.3.2.2.15
 */
static mrb_value
ary_include(mrb_state *mrb, mrb_value self)
{
  mrb_value obj = mrb_get_arg1(mrb);

  /* `==` may run Ruby that grows or shrinks the array under us, so the length
     and the pointer are read afresh each turn.

     Nothing accumulates in the GC arena over the walk, which is why there is
     no arena restore in it, as there is none in `Array#index`: what a call
     leaves behind is its return value, and this walk returns at the first one
     that is true. The answers it walks past are false, which is immediate. */
  for (mrb_int i = 0; i < RARRAY_LEN(self); i++) {
    if (mrb_equal(mrb, RARRAY_PTR(self)[i], obj)) {
      return mrb_true_value();
    }
  }
  return mrb_false_value();
}

static const mrb_mt_entry array_ext_rom_entries[] = {
  MRB_MT_ENTRY(ary_assoc,              MRB_SYM(assoc),              MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(ary_at,                 MRB_SYM(at),                 MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(ary_rassoc,             MRB_SYM(rassoc),             MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(ary_values_at,          MRB_SYM(values_at),          MRB_ARGS_ANY()),
  MRB_MT_ENTRY(ary_slice_bang,         MRB_SYM_B(slice),            MRB_ARGS_ARG(1,1)),
  MRB_MT_ENTRY(ary_compact,            MRB_SYM(compact),            MRB_ARGS_NONE()),
  MRB_MT_ENTRY(ary_compact_bang,       MRB_SYM_B(compact),          MRB_ARGS_NONE()),
  MRB_MT_ENTRY(ary_rotate,             MRB_SYM(rotate),             MRB_ARGS_OPT(1)),
  MRB_MT_ENTRY(ary_rotate_bang,        MRB_SYM_B(rotate),           MRB_ARGS_OPT(1)),
  MRB_MT_ENTRY(ary_sub,                MRB_OPSYM(sub),              MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(ary_difference,         MRB_SYM(difference),         MRB_ARGS_ANY()),
  MRB_MT_ENTRY(ary_union,              MRB_OPSYM(or),               MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(ary_union_multi,        MRB_SYM(union),              MRB_ARGS_ANY()),
  MRB_MT_ENTRY(ary_intersection,       MRB_OPSYM(and),              MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(ary_intersection_multi, MRB_SYM(intersection),       MRB_ARGS_ANY()),
  MRB_MT_ENTRY(ary_intersect_p,        MRB_SYM_Q(intersect),        MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(ary_fill_parse_arg,     MRB_SYM(__fill_parse_arg),   MRB_ARGS_ARG(0,4)),
  MRB_MT_ENTRY(ary_store,              MRB_SYM(__store),            MRB_ARGS_REQ(2)),
  MRB_MT_ENTRY(ary_remove_range,       MRB_SYM(__remove_range),     MRB_ARGS_REQ(2)),
  MRB_MT_ENTRY(ary_fill_exec,          MRB_SYM(__fill_exec),        MRB_ARGS_REQ(3)),
  MRB_MT_ENTRY(ary_uniq,               MRB_SYM(__uniq),             MRB_ARGS_NONE()),
  MRB_MT_ENTRY(ary_uniq_bang,          MRB_SYM_B(__uniq),           MRB_ARGS_NONE()),
  MRB_MT_ENTRY(ary_flatten,            MRB_SYM(flatten),            MRB_ARGS_OPT(1)),
  MRB_MT_ENTRY(ary_flatten_bang,       MRB_SYM_B(flatten),          MRB_ARGS_OPT(1)),
  MRB_MT_ENTRY(ary_normalize_index,    MRB_SYM(__normalize_index),  MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(ary_fetch,              MRB_SYM(__fetch),            MRB_ARGS_REQ(3)),
  MRB_MT_ENTRY(ary_insert,             MRB_SYM(insert),             MRB_ARGS_REQ(1)|MRB_ARGS_REST()),
  MRB_MT_ENTRY(ary_deconstruct,        MRB_SYM(deconstruct),        MRB_ARGS_NONE()),
  MRB_MT_ENTRY(ary_product_generate,   MRB_SYM(__product_generate), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(ary_product_next,       MRB_SYM(__product_next),     MRB_ARGS_REQ(2)),
  MRB_MT_ENTRY(ary_combination_init,   MRB_SYM(__combination_init), MRB_ARGS_REQ(2)),
  MRB_MT_ENTRY(ary_combination_next,   MRB_SYM(__combination_next), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(ary_max,                MRB_SYM(__max),              MRB_ARGS_NONE()),
  MRB_MT_ENTRY(ary_min,                MRB_SYM(__min),              MRB_ARGS_NONE()),
  MRB_MT_ENTRY(ary_include,            MRB_SYM_Q(include),          MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(ary_include,            MRB_SYM_Q(member),           MRB_ARGS_REQ(1)),
};

/*
 *  call-seq:
 *    Array.try_convert(object) -> object or nil
 *
 *  Returns +object+ if it is an Array, nil otherwise. mruby converts
 *  nothing implicitly, so unlike CRuby's this does not call #to_ary:
 *  it reports what mruby takes as an Array, which is an Array alone.
 *
 *    Array.try_convert([1])  #=> [1]
 *    Array.try_convert(1)    #=> nil
 */
static mrb_value
ary_s_try_convert(mrb_state *mrb, mrb_value klass)
{
  mrb_value obj = mrb_get_arg1(mrb);

  return mrb_array_p(obj) ? obj : mrb_nil_value();
}

void
mrb_mruby_array_ext_gem_init(mrb_state* mrb)
{
  struct RClass * a = mrb->array_class;

  MRB_MT_INIT_ROM(mrb, a, array_ext_rom_entries);
  mrb_define_class_method_id(mrb, a, MRB_SYM(try_convert), ary_s_try_convert, MRB_ARGS_REQ(1));
}

void
mrb_mruby_array_ext_gem_final(mrb_state* mrb)
{
}
