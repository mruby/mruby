/*
** symbol.c - Symbol class
**
** See Copyright Notice in mruby.h
*/

#include <string.h>
/* The presym numbers as an enum rather than as macros: this object follows
   the whole table anyway, so this is where their names reach the debug
   information once, for a debugger to show a symbol number by its name
   (`p (enum mruby_presym)sym`) from any frame. The amalgamated source
   defines it ahead of every file it holds. */
#ifndef MRB_PRESYM_ENUM
# define MRB_PRESYM_ENUM 1
#endif
#include <mruby.h>
#include <mruby/array.h>
#include <mruby/string.h>
#include <mruby/dump.h>
#include <mruby/class.h>
#include <mruby/hash.h>
#include <mruby/proc.h>
#include <mruby/variable.h>
#include <mruby/gc.h>
#include <mruby/range.h>
#include <mruby/error.h>
#include <mruby/debug.h>
#include <mruby/internal.h>

#ifndef MRB_PRESYM_SCANNING
/* const char presym_names[]             every name and a NUL, by number
   const uintN_t presym_offset_table[]    where each starts in presym_names,
                                          by number from 1, and one past
                                          the last
   const uint16_t presym_sorted_table[]   the numbers in (length, bytes) order
   MRB_PRESYM_MAX                         how many

   A symbol is numbered by the part of the build that brings it (the core,
   then the gems), not by its place in the sorted order, so that a source
   compiles to the same object whatever the other parts add; the search
   below goes through the sorted order. */
# include <mruby/presym/table.h>
#endif

/* the length and the name of the presym numbered `sym`, from 1 */
#define PRESYM_LEN(sym) \
  (presym_offset_table[(sym)] - presym_offset_table[(sym)-1] - 1)
#define PRESYM_NAME(sym) (presym_names + presym_offset_table[(sym)-1])

static mrb_sym
presym_find(const char *name, size_t len)
{
  if ((size_t)PRESYM_LEN(presym_sorted_table[MRB_PRESYM_MAX-1]) < len) return 0;

  mrb_sym presym_size = MRB_PRESYM_MAX;
  for (mrb_sym start = 0; presym_size != 0; presym_size/=2) {
    mrb_sym idx = start+presym_size/2;
    mrb_sym sym = presym_sorted_table[idx];
    int cmp = (int)len-(int)PRESYM_LEN(sym);
    if (cmp == 0) {
      cmp = memcmp(name, PRESYM_NAME(sym), len);
      if (cmp == 0) return sym;
    }
    if (0 < cmp) {
      start = ++idx;
      --presym_size;
    }
  }
  return 0;
}

static const char*
presym_sym2name(mrb_sym sym, mrb_int *lenp)
{
  if (sym > MRB_PRESYM_MAX) return NULL;
  if (lenp) *lenp = PRESYM_LEN(sym);
  return PRESYM_NAME(sym);
}

/* How many symbols are preallocated, which is also the largest of their
   numbers. Where the table is not in view: the number is a macro of the
   table header, which this file alone includes, so that a change in the
   count leaves the other objects as they are. */
mrb_sym
mrb_presym_max(void)
{
  return MRB_PRESYM_MAX;
}

/* ------------------------------------------------------ */

/* Per-symbol flags (stored in mrb->sym_flags[]) */
#define SYM_FL_DYNAMIC  0x01  /* created at runtime (to_sym, send, etc.) */
#define SYM_FL_MARK     0x02  /* marked during symbol GC */
#define SYM_FL_PINNED   0x04  /* dynamic, but never swept (mrb_sym_pin) */
#define SYM_FL_CODE     0x08  /* dynamic, but a name in code (mrb_intern_code) */

#if MRB_SYMBOL_MAX > 0
static void mrb_symbol_gc(mrb_state *mrb);
#endif

/* LSB pointer tagging for literal flags */
#define SYMTBL_LITERAL_FLAG ((uintptr_t)1)

/* Extract clean pointer for memory operations */
static inline const char*
symtbl_get_ptr(const char *tagged_ptr)
{
  return (const char*)((uintptr_t)tagged_ptr & ~SYMTBL_LITERAL_FLAG);
}

/* Check if symbol is literal by testing LSB */
static inline mrb_bool
symtbl_is_literal(const char *tagged_ptr)
{
  return ((uintptr_t)tagged_ptr & SYMTBL_LITERAL_FLAG) != 0;
}

/* Create tagged pointer for literal string - with alignment verification */
static inline const char*
symtbl_tag_literal(const char *ptr)
{
  mrb_assert(((uintptr_t)ptr & 1) == 0);  /* Assert alignment */
  return (const char*)((uintptr_t)ptr | SYMTBL_LITERAL_FLAG);
}

static void
sym_validate_len(mrb_state *mrb, size_t len)
{
  if (len >= UINT16_MAX) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "symbol length too long");
  }
}

/* Chunk-based string pool for heap-allocated symbol names */
#define MRB_SYM_POOL_CHUNK_SIZE 4096

struct sym_pool_chunk {
  struct sym_pool_chunk *next;
  size_t used;
  char buf[];  /* flexible array */
};

static char*
sym_pool_alloc(mrb_state *mrb, size_t size)
{
  /* round up to even size to keep pointers even-aligned (LSB tagging) */
  size_t asize = (size + 1) & ~(size_t)1;
  struct sym_pool_chunk *chunk = (struct sym_pool_chunk*)mrb->sym_pool;
  if (chunk && chunk->used + asize <= MRB_SYM_POOL_CHUNK_SIZE) {
    char *p = chunk->buf + chunk->used;
    chunk->used += asize;
    return p;
  }
  size_t csize = asize > MRB_SYM_POOL_CHUNK_SIZE ? asize : MRB_SYM_POOL_CHUNK_SIZE;
  chunk = (struct sym_pool_chunk*)mrb_malloc(mrb,
    offsetof(struct sym_pool_chunk, buf) + csize);
  chunk->next = (struct sym_pool_chunk*)mrb->sym_pool;
  chunk->used = asize;
  mrb->sym_pool = (void*)chunk;
  return chunk->buf;
}

/* Hash table for symbols (allocated on demand when symbols exceed threshold):
 * open addressing with linear probing over the full hash. A slot holds a
 * symbol table index, 0 when empty. capa is a power of two and the table
 * grows before it is 3/4 full, so a probe ends at an empty slot. A slot
 * takes 16 bits while every index fits, 32 bits after that. */
struct mrb_sym_hash_table {
  void *slots;
  uint32_t capa;
  uint32_t count;
  mrb_bool wide;            /* slots are uint32_t, not uint16_t */
};

#define SYMHASH_MIN_CAPA 16

/* the next index does not fit in a 16-bit slot */
#define symhash_need_wide(mrb) ((mrb)->symidx >= UINT16_MAX)

static inline mrb_sym
symhash_slot(const struct mrb_sym_hash_table *ht, uint32_t idx)
{
  if (ht->wide) return ((uint32_t*)ht->slots)[idx];
  return ((uint16_t*)ht->slots)[idx];
}

#ifdef MRB_USE_ALL_SYMBOLS
# define SYMBOL_INLINE_P(sym) FALSE
# define sym_inline_pack(name, len) 0
# define sym_inline_unpack(sym, buf, lenp) NULL
#else
# define SYMBOL_INLINE_P(sym) ((sym) >= (1<<20))

static const char pack_table[] = "_abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789";

static mrb_sym
sym_inline_pack(const char *name, size_t len)
{
  const size_t pack_length_max = 4;
  mrb_sym sym = 0;

  if (len > pack_length_max) return 0; /* too long */
  if (len == 0) return 0; /* empty string */
  for (size_t i=0; i<len; i++) {
    char c = name[i];
    if (c == 0) return 0;       /* NUL in name */
    const char *p = strchr(pack_table, (int)c);
    if (p == 0) return 0;       /* non alnum char */

    uint32_t bits = (uint32_t)(p - pack_table)+1;
    sym |= bits<<(20-i*6);
  }
  mrb_assert(SYMBOL_INLINE_P(sym));
  return sym;
}

static const char*
sym_inline_unpack(mrb_sym sym, char *buf, mrb_int *lenp)
{
  const size_t pack_length_max = 4;
  size_t i;

  mrb_assert(SYMBOL_INLINE_P(sym));

  for (i=0; i<pack_length_max; i++) {
    uint32_t bits = sym>>(20-i*6) & 0x3f;
    if (bits == 0) break;
    buf[i] = pack_table[bits-1];
  }
  buf[i] = '\0';
  if (lenp) *lenp = i;
  return buf;
}
#endif

/* Check if using hash table mode */
static inline mrb_bool
using_hash_table(mrb_state *mrb)
{
  return mrb->symhash != NULL;
}

static mrb_bool
sym_check(mrb_state *mrb, const char *name, size_t len, mrb_sym i)
{
  const char *tagged_ptr = mrb->symtbl[i];
  if (tagged_ptr == NULL) return FALSE;  /* tombstone (freed by symbol GC) */
  const char *symname = symtbl_get_ptr(tagged_ptr);  /* Untag for access */
  size_t symlen;

  if (symtbl_is_literal(tagged_ptr)) {
    symlen = strlen(symname);
  }
  else {
    /* length in BER */
    const uint8_t *p = (const uint8_t*)symname;
    symlen = mrb_packed_int_decode(p, NULL, &p);
    symname = (const char*)p;
  }
  if (len == symlen && memcmp(symname, name, len) == 0) {
    return TRUE;
  }
  return FALSE;
}

/* the name and length of the live symbol table entry i */
static const char*
symtbl_name(mrb_state *mrb, mrb_sym i, size_t *lenp)
{
  const char *tagged_ptr = mrb->symtbl[i];
  const char *name = symtbl_get_ptr(tagged_ptr);

  if (symtbl_is_literal(tagged_ptr)) {
    *lenp = strlen(name);
  }
  else {
    const uint8_t *p = (const uint8_t*)name;
    *lenp = mrb_packed_int_decode(p, NULL, &p);
    name = (const char*)p;
  }
  return name;
}

static mrb_sym
find_symbol_linear(mrb_state *mrb, const char *name, size_t len)
{
  mrb_sym i;

  for (i = 1; i <= mrb->symidx; i++) {
    if (mrb->symtbl[i] == NULL) continue;  /* skip tombstones */
    if (sym_check(mrb, name, len, i)) {
      return (i + MRB_PRESYM_MAX);
    }
  }
  return 0;
}

static mrb_sym
find_symbol_hash(mrb_state *mrb, const char *name, size_t len)
{
  struct mrb_sym_hash_table *ht = mrb->symhash;
  uint32_t mask = ht->capa - 1;
  uint32_t idx = mrb_byte_hash((const uint8_t*)name, len) & mask;
  mrb_sym i;

  while ((i = symhash_slot(ht, idx)) != 0) {
    if (sym_check(mrb, name, len, i)) {
      return (i+MRB_PRESYM_MAX);
    }
    idx = (idx + 1) & mask;
  }
  return 0;
}

static mrb_sym
find_symbol(mrb_state *mrb, const char *name, size_t len)
{
  mrb_sym i;

  /* presym */
  i = presym_find(name, len);
  if (i > 0) return i;

  /* inline symbol */
  i = sym_inline_pack(name, len);
  if (i > 0) return i;

  if (using_hash_table(mrb)) {
    /* Hash table mode - O(1) average case */
    return find_symbol_hash(mrb, name, len);
  }
  else {
    /* Linear mode - O(n) but fast for small n */
    return find_symbol_linear(mrb, name, len);
  }
}

/* enter the live symbol table entry i into the hash table, which has room */
static void
symhash_put(mrb_state *mrb, struct mrb_sym_hash_table *ht, mrb_sym i)
{
  size_t len;
  const char *name = symtbl_name(mrb, i, &len);
  uint32_t mask = ht->capa - 1;
  uint32_t idx = mrb_byte_hash((const uint8_t*)name, len) & mask;

  while (symhash_slot(ht, idx) != 0) {
    idx = (idx + 1) & mask;
  }
  if (ht->wide) {
    ((uint32_t*)ht->slots)[idx] = i;
  }
  else {
    mrb_assert(i <= UINT16_MAX);
    ((uint16_t*)ht->slots)[idx] = (uint16_t)i;
  }
  ht->count++;
}

/* the slot count for n symbols: a power of two at most 3/4 full */
static uint32_t
symhash_capa_for(size_t n)
{
  uint32_t capa = SYMHASH_MIN_CAPA;
  while (capa / 4 * 3 <= n) capa *= 2;
  return capa;
}

/* the live entries of the symbol table */
static size_t
symtbl_live_count(mrb_state *mrb)
{
  size_t n = 0;
  for (mrb_sym i = 1; i <= mrb->symidx; i++) {
    if (mrb->symtbl[i] != NULL) n++;
  }
  return n;
}

/* fill the hash table, capa slots or more, from the live entries of the
 * symbol table; FALSE, with the table as it was, when there is no memory.
 * It raises nothing, so symbol GC can call it. The allocation can run GC,
 * and a finalizer can intern names meanwhile: when that rebuilt this table
 * the result stands, and when it added names past what capa holds or
 * past what a 16-bit slot holds, the size is chosen again. */
static mrb_bool
symhash_rebuild(mrb_state *mrb, struct mrb_sym_hash_table *ht, uint32_t capa)
{
  for (;;) {
    void *before = ht->slots;
    mrb_bool wide = symhash_need_wide(mrb);
    size_t size = (wide ? sizeof(uint32_t) : sizeof(uint16_t)) * capa;
    void *slots = mrb_malloc_simple(mrb, size);

    if (slots == NULL) return FALSE;
    if (ht->slots != before) {           /* rebuilt meanwhile */
      mrb_free(mrb, slots);
      return TRUE;
    }
    uint32_t need = symhash_capa_for(symtbl_live_count(mrb));
    if (capa < need || wide != symhash_need_wide(mrb)) {
      mrb_free(mrb, slots);              /* names added meanwhile */
      if (capa < need) capa = need;
      continue;
    }
    memset(slots, 0, size);
    mrb_free(mrb, ht->slots);
    ht->slots = slots;
    ht->capa = capa;
    ht->wide = wide;
    ht->count = 0;
    for (mrb_sym i = 1; i <= mrb->symidx; i++) {
      if (mrb->symtbl[i] == NULL) continue;  /* skip tombstones */
      symhash_put(mrb, ht, i);
    }
    return TRUE;
  }
}

static void
migrate_to_hash_table(mrb_state *mrb)
{
  struct mrb_sym_hash_table *ht;

  mrb_assert(mrb->symidx >= MRB_SYMBOL_LINEAR_THRESHOLD);

  ht = (struct mrb_sym_hash_table*)mrb_calloc(mrb, 1, sizeof(struct mrb_sym_hash_table));
  if (!symhash_rebuild(mrb, ht, symhash_capa_for(mrb->symidx + 1))) {
    mrb_free(mrb, ht);
    mrb_raise_nomemory(mrb);
  }
  if (mrb->symhash) {
    /* an intern from a finalizer, run by one of the allocations above,
       migrated first: its table holds every symbol */
    mrb_free(mrb, ht->slots);
    mrb_free(mrb, ht);
    return;
  }
  mrb->symhash = ht;   /* published only when filled */
}

/* make room in the symbol table for one more name */
static void
symtbl_reserve(mrb_state *mrb)
{
  mrb_bool collected = FALSE;

  while (mrb->sym_free_count == 0 && mrb->symcapa <= mrb->symidx + 1) {
    size_t symcapa = mrb->symcapa == 0 ? 100 : (size_t)(mrb->symcapa * 6 / 5);
    mrb_bool gc_disabled = mrb->gc.disabled;
    void *tbl, *flags = NULL;

    /* No GC inside of the realloc: a dfree that interns a name would grow the
       table there, and free the block that is being moved here. */
    mrb->gc.disabled = TRUE;
    tbl = mrb_realloc_simple(mrb, (void*)mrb->symtbl, sizeof(char*)*symcapa);
    if (tbl) {
      mrb->symtbl = (const char**)tbl;
      flags = mrb_realloc_simple(mrb, mrb->sym_flags, symcapa);
    }
    mrb->gc.disabled = gc_disabled;
    if (flags) {
      mrb->sym_flags = (uint8_t*)flags;
      memset(mrb->sym_flags + mrb->symcapa, 0, symcapa - mrb->symcapa);
      mrb->symcapa = symcapa;
      return;
    }
    if (collected || mrb->gc.collecting) mrb_raise_nomemory(mrb);
    mrb_full_gc(mrb);
    collected = TRUE;
  }
}

/* The entry for a new name, in a table with room for it. An entry that the
 * symbol GC freed is taken first, so that the table, and with it the time of
 * a symbol GC, grows with the names in use and not with all the names there
 * ever were. */
static mrb_sym
symtbl_take(mrb_state *mrb)
{
  mrb_sym sym;

  mrb->sym_made++;
  if (mrb->sym_free_count == 0) return ++mrb->symidx;
  sym = mrb->sym_free;
  while (mrb->symtbl[sym] != NULL) sym++;
  mrb->sym_free = sym + 1;
  mrb->sym_free_count--;
  return sym;
}

/* Add a name, unless other names came in since `made` was read: an allocation
 * can run the GC, and a dfree intern a name. That can be the same name, or
 * have taken the room there was, so the answer is 0 and the caller has to
 * start again. */
static mrb_sym
sym_intern_common(mrb_state *mrb, const char *name, size_t len, mrb_bool lit, mrb_sym made)
{
  mrb_sym sym;
  const char *entry;

  symtbl_reserve(mrb);

  lit = lit || mrb_ro_data_p(name);
  /* an unaligned literal cannot be tagged and is copied */
  if (lit && name[len] == 0 && strlen(name) == len && ((uintptr_t)name & 1) == 0) {
    entry = symtbl_tag_literal(name);
  }
  else {
    uint32_t ulen = (uint32_t)len;
    size_t ilen = mrb_packed_int_len(ulen);
    char *p;
    if (lit) {
      /* Static symbol from unaligned literal: use pool (not individually freeable) */
      p = sym_pool_alloc(mrb, len+ilen+1);
    }
    else {
      /* Dynamic symbol: use individual malloc (freeable by symbol GC) */
      p = (char*)mrb_malloc(mrb, len+ilen+1);
    }
    mrb_packed_int_encode(ulen, (uint8_t*)p);
    memcpy(p+ilen, name, len);
    p[ilen+len] = 0;
    entry = p;  /* Untagged = heap */
  }

  if (made != mrb->sym_made) {
    if (!lit) mrb_free(mrb, (void*)entry);
    return 0;
  }

  sym = symtbl_take(mrb);
  mrb->symtbl[sym] = entry;
  if (!lit) {
    mrb->sym_flags[sym] = SYM_FL_DYNAMIC;
    mrb->dynamic_sym_count++;
  }
  else {
    mrb->sym_flags[sym] = 0;
  }
  return sym;
}

static mrb_sym
sym_intern_linear_mode(mrb_state *mrb, const char *name, size_t len, mrb_bool lit, mrb_sym made)
{
  mrb_sym sym = sym_intern_common(mrb, name, len, lit, made);
  if (sym == 0) return 0;
  return (sym+MRB_PRESYM_MAX);
}

static mrb_sym
sym_intern_hash_mode(mrb_state *mrb, const char *name, size_t len, mrb_bool lit, mrb_sym made)
{
  struct mrb_sym_hash_table *ht = mrb->symhash;

  for (;;) {
    mrb_bool full = ht->capa / 4 * 3 <= ht->count + 1;
    if (!full && (ht->wide || !symhash_need_wide(mrb))) break;
    /* grow, or widen the slots for an index past 16 bits */
    if (!symhash_rebuild(mrb, ht, full ? ht->capa * 2 : ht->capa)) {
      mrb_raise_nomemory(mrb);   /* the table is as it was */
    }
  }
  mrb_sym sym = sym_intern_common(mrb, name, len, lit, made);
  if (sym == 0) return 0;
  symhash_put(mrb, ht, sym);
  return (sym+MRB_PRESYM_MAX);
}

static mrb_sym
sym_intern(mrb_state *mrb, const char *name, size_t len, mrb_bool lit, mrb_bool code)
{
  mrb_sym sym, made;

  sym_validate_len(mrb, len);
 retry:
  made = mrb->sym_made;
  sym = find_symbol(mrb, name, len);
  if (sym > 0) return sym;

#if MRB_SYMBOL_MAX > 0
  if (!lit && (code ? mrb->code_sym_count : mrb->dynamic_sym_count) >= MRB_SYMBOL_MAX) {
    mrb_symbol_gc(mrb);
    /* re-check: the symbol might have been reclaimed and re-interned */
    sym = find_symbol(mrb, name, len);
    if (sym > 0) return sym;
    if (!code && mrb->dynamic_sym_count >= MRB_SYMBOL_MAX) {
      mrb_raise(mrb, E_RUNTIME_ERROR, "symbol table overflow");
    }
  }
#endif

  /* Check if we need to migrate to hash table */
  if (!using_hash_table(mrb) && mrb->symidx >= MRB_SYMBOL_LINEAR_THRESHOLD) {
    migrate_to_hash_table(mrb);
  }

  /* Add new symbol using current mode */
  if (using_hash_table(mrb)) {
    sym = sym_intern_hash_mode(mrb, name, len, lit, made);
  }
  else {
    sym = sym_intern_linear_mode(mrb, name, len, lit, made);
  }
  if (sym == 0) goto retry;
  return sym;
}

/*
 * Interns a string, creating a symbol from it if it doesn't already exist,
 * or returning the existing symbol if it does.
 *
 * mrb: The mruby state.
 * name: The string to intern.
 * len: The length of the string.
 *
 * Returns the interned symbol.
 */
MRB_API mrb_sym
mrb_intern(mrb_state *mrb, const char *name, size_t len)
{
  return sym_intern(mrb, name, len, FALSE, FALSE);
}

/*
 * Interns a static string, creating a symbol from it.
 * This function is similar to mrb_intern, but it assumes that the given
 * string is static and will not be freed.
 *
 * mrb: The mruby state.
 * name: The static string to intern.
 * len: The length of the string.
 *
 * Returns the interned symbol.
 */
MRB_API mrb_sym
mrb_intern_static(mrb_state *mrb, const char *name, size_t len)
{
  return sym_intern(mrb, name, len, TRUE, FALSE);
}

/*
 * Interns a C string (null-terminated), creating a symbol from it.
 * This function is a convenience wrapper around mrb_intern that
 * automatically calculates the length of the string.
 *
 * mrb: The mruby state.
 * name: The C string to intern.
 *
 * Returns the interned symbol.
 */
MRB_API mrb_sym
mrb_intern_cstr(mrb_state *mrb, const char *name)
{
  return mrb_intern(mrb, name, strlen(name));
}

/*
 * Interns an mruby string value, creating a symbol from it.
 *
 * mrb: The mruby state.
 * str: The mruby string value to intern.
 *
 * Returns the interned symbol.
 */
MRB_API mrb_sym
mrb_intern_str(mrb_state *mrb, mrb_value str)
{
  return mrb_intern(mrb, RSTRING_PTR(str), RSTRING_LEN(str));
}

/*
 * Checks if a symbol already exists for the given string.
 *
 * mrb: The mruby state.
 * name: The string to check.
 * len: The length of the string.
 *
 * Returns the symbol if it exists, otherwise 0.
 */
MRB_API mrb_sym
mrb_intern_check(mrb_state *mrb, const char *name, size_t len)
{
  mrb_sym sym;

  sym_validate_len(mrb, len);
  sym = find_symbol(mrb, name, len);
  if (sym > 0) return sym;
  return 0;
}

/*
 * Checks if a symbol already exists for the given string.
 *
 * mrb: The mruby state.
 * name: The string to check.
 * len: The length of the string.
 *
 * Returns the symbol as an mrb_value if it exists, otherwise a nil value.
 */
MRB_API mrb_value
mrb_check_intern(mrb_state *mrb, const char *name, size_t len)
{
  mrb_sym sym = mrb_intern_check(mrb, name, len);
  if (sym == 0) return mrb_nil_value();
  return mrb_symbol_value(sym);
}

/*
 * Checks if a symbol already exists for the given C string (null-terminated).
 * This function is a convenience wrapper around mrb_intern_check that
 * automatically calculates the length of the string.
 *
 * mrb: The mruby state.
 * name: The C string to check.
 *
 * Returns the symbol if it exists, otherwise 0.
 */
MRB_API mrb_sym
mrb_intern_check_cstr(mrb_state *mrb, const char *name)
{
  return mrb_intern_check(mrb, name, strlen(name));
}

/*
 * Checks if a symbol already exists for the given C string (null-terminated).
 * This function is similar to mrb_intern_check_cstr, but returns the result
 * as an mrb_value (either the symbol or nil).
 *
 * mrb: The mruby state.
 * name: The C string to check.
 *
 * Returns the symbol as an mrb_value if it exists, otherwise a nil value.
 */
MRB_API mrb_value
mrb_check_intern_cstr(mrb_state *mrb, const char *name)
{
  mrb_sym sym = mrb_intern_check_cstr(mrb, name);
  if (sym == 0) return mrb_nil_value();
  return mrb_symbol_value(sym);
}

/*
 * Checks if a symbol already exists for the given mruby string value.
 *
 * mrb: The mruby state.
 * str: The mruby string value to check.
 *
 * Returns the symbol if it exists, otherwise 0.
 */
MRB_API mrb_sym
mrb_intern_check_str(mrb_state *mrb, mrb_value str)
{
  return mrb_intern_check(mrb, RSTRING_PTR(str), RSTRING_LEN(str));
}

/*
 * Checks if a symbol already exists for the given mruby string value.
 * This function is similar to mrb_intern_check_str, but returns the result
 * as an mrb_value (either the symbol or nil).
 *
 * mrb: The mruby state.
 * str: The mruby string value to check.
 *
 * Returns the symbol as an mrb_value if it exists, otherwise a nil value.
 */
MRB_API mrb_value
mrb_check_intern_str(mrb_state *mrb, mrb_value str)
{
  mrb_sym sym = mrb_intern_check_str(mrb, str);
  if (sym == 0) return mrb_nil_value();
  return mrb_symbol_value(sym);
}

static const char*
sym2name_len(mrb_state *mrb, mrb_sym sym, char *buf, mrb_int *lenp)
{
  if (sym == 0) goto outofsym;
  if (SYMBOL_INLINE_P(sym)) return sym_inline_unpack(sym, buf, lenp);

  {
    const char *name = presym_sym2name(sym, lenp);
    if (name) return name;
  }
  sym -= MRB_PRESYM_MAX;

  if (mrb->symidx < sym) {
  outofsym:
    if (lenp) *lenp = 0;
    return NULL;
  }

  const char *tagged_ptr = mrb->symtbl[sym];
  if (tagged_ptr == NULL) goto outofsym;  /* tombstone (freed by symbol GC) */
  const char *symname = symtbl_get_ptr(tagged_ptr);  /* Untag for access */

  if (!symtbl_is_literal(tagged_ptr)) {
    const uint8_t *p = (const uint8_t*)symname;
    uint32_t len = mrb_packed_int_decode(p, NULL, &p);
    symname = (const char*)p;
    if (lenp) *lenp = (mrb_int)len;
  }
  else if (lenp) {
    *lenp = (mrb_int)strlen(symname);
  }
  return symname;
}

/*
 * Retrieves the name and length of a symbol.
 *
 * mrb: The mruby state.
 * sym: The symbol to retrieve the name and length for.
 * lenp: A pointer to an mrb_int where the length of the symbol name will be stored.
 *       This can be NULL if the length is not needed.
 *
 * Returns a pointer to the C string representing the symbol's name,
 * or NULL if the symbol is invalid.
 * For inline symbols, the name is copied to an internal buffer (mrb->symbuf)
 * unless MRB_USE_ALL_SYMBOLS is defined.
 */
MRB_API const char*
mrb_sym_name_len(mrb_state *mrb, mrb_sym sym, mrb_int *lenp)
{
#ifdef MRB_USE_ALL_SYMBOLS
  return sym2name_len(mrb, sym, NULL, lenp);
#else
  return sym2name_len(mrb, sym, mrb->symbuf, lenp);
#endif
}

/*
 * Tells whether symbol GC may free the buffer holding the symbol's name.
 *
 * Only dynamic symbols own an individual allocation. Inline symbols carry
 * their name in the value, presym names are static data and literal names
 * come from the symbol pool, so none of those is ever freed and a string
 * may share them.
 */
static mrb_bool
sym_name_freeable_p(mrb_state *mrb, mrb_sym sym)
{
#if MRB_SYMBOL_MAX > 0
  if (SYMBOL_INLINE_P(sym)) return FALSE;
  if (sym <= MRB_PRESYM_MAX) return FALSE;
  sym -= MRB_PRESYM_MAX;
  if (sym > mrb->symidx) return FALSE;
  return (mrb->sym_flags[sym] & SYM_FL_DYNAMIC) != 0;
#else
  (void)mrb; (void)sym;
  return FALSE;
#endif
}

/*
 * Interns a name that a piece of loaded code holds: the symbols of an irep,
 * the names of its local variables and files. The symbol GC frees it as any
 * dynamic symbol, but it does not count toward MRB_SYMBOL_MAX, which limits
 * what a program makes at run time and not how long the program is. These
 * names start a symbol GC of their own, each time there are MRB_SYMBOL_MAX
 * new ones, however many of the others there are.
 */
mrb_sym
mrb_intern_code(mrb_state *mrb, const char *name, size_t len)
{
  mrb_sym sym = sym_intern(mrb, name, len, FALSE, TRUE);
#if MRB_SYMBOL_MAX > 0
  if (sym_name_freeable_p(mrb, sym)) {
    uint8_t *flags = &mrb->sym_flags[sym - MRB_PRESYM_MAX];
    if (!(*flags & SYM_FL_CODE)) {
      if (!(*flags & SYM_FL_PINNED)) mrb->dynamic_sym_count--;
      *flags |= SYM_FL_CODE;
      mrb->code_sym_count++;
    }
  }
#endif
  return sym;
}

/*
 * Keeps a dynamic symbol out of the symbol GC for good, for a name held
 * where the GC does not look, such as the local variable names a compile
 * context carries over. Such names come from source text and are few. The
 * name stays a heap copy, freed when the state closes.
 */
void
mrb_sym_pin(mrb_state *mrb, mrb_sym sym)
{
#if MRB_SYMBOL_MAX > 0
  if (!sym_name_freeable_p(mrb, sym)) return;
  mrb_sym idx = sym - MRB_PRESYM_MAX;
  if (mrb->sym_flags[idx] & SYM_FL_PINNED) return;
  mrb->sym_flags[idx] |= SYM_FL_PINNED;
  if (!(mrb->sym_flags[idx] & SYM_FL_CODE)) mrb->dynamic_sym_count--;
#else
  (void)mrb; (void)sym;
#endif
}

/*
 * Symbol GC: mark and sweep unreferenced dynamic symbols.
 * Called lazily when dynamic symbol count reaches MRB_SYMBOL_MAX.
 */
#if MRB_SYMBOL_MAX > 0

/* Mark a runtime symbol as live (skip presym/inline) */
static void
sym_gc_mark(mrb_state *mrb, mrb_sym sym)
{
  if (sym == 0) return;
  if (SYMBOL_INLINE_P(sym)) return;
  if (sym <= MRB_PRESYM_MAX) return;
  mrb_sym idx = sym - MRB_PRESYM_MAX;
  if (idx > mrb->symidx) return;
  mrb->sym_flags[idx] |= SYM_FL_MARK;
}

/* Callback: mark symbols in method table keys */
static int
sym_gc_mark_mt(mrb_state *mrb, mrb_sym sym, mrb_method_t m, void *p)
{
  sym_gc_mark(mrb, sym);
  return 0;
}

/* Callback: mark symbols in IV table keys */
static int
sym_gc_mark_iv(mrb_state *mrb, mrb_sym sym, mrb_value v, void *p)
{
  sym_gc_mark(mrb, sym);
  /* also mark symbol values stored in IV tables */
  if (mrb_symbol_p(v)) {
    sym_gc_mark(mrb, mrb_symbol(v));
  }
  return 0;
}

/* Callback: mark symbols in hash keys and values */
static int
sym_gc_mark_hash_entry(mrb_state *mrb, mrb_value key, mrb_value val, void *p)
{
  if (mrb_symbol_p(key)) sym_gc_mark(mrb, mrb_symbol(key));
  if (mrb_symbol_p(val)) sym_gc_mark(mrb, mrb_symbol(val));
  return 0;
}

#ifdef MRB_USE_SET
/* Callback: mark a symbol element of a Set */
static void
sym_gc_mark_set_elem(mrb_state *mrb, mrb_value v, void *p)
{
  if (mrb_symbol_p(v)) sym_gc_mark(mrb, mrb_symbol(v));
}
#endif

#if defined(MRB_USE_TASK_SCHEDULER) || defined(MRB_USE_GC_WEAK)
static void
sym_gc_mark_value(mrb_state *mrb, mrb_value v)
{
  if (mrb_symbol_p(v)) sym_gc_mark(mrb, mrb_symbol(v));
}
#endif

/* `sym_gc_mark_object` reaches a suspended fiber, whose stack this walks. */
static void sym_gc_mark_context(mrb_state *mrb, struct mrb_context *c);

/* Mark the symbols an irep holds: the pool the bytecode loads them from, the
   local variable names, the file names of its debug info, and the same for
   every irep nested inside it.  An irep is not an object, so the sweep below
   never reaches one on its own, and a symbol whose only holder is bytecode
   that has not run yet would be freed out from under the instruction that is
   going to load it. */
static void
sym_gc_mark_irep(mrb_state *mrb, const mrb_irep *irep)
{
  if (irep == NULL) return;
  for (int i = 0; i < irep->slen; i++) {
    sym_gc_mark(mrb, irep->syms[i]);
  }
  if (irep->lv) {
    for (int i = 0; i + 1 < irep->nlocals; i++) {
      sym_gc_mark(mrb, irep->lv[i]);
    }
  }
  if (irep->debug_info) {
    for (int i = 0; i < irep->debug_info->flen; i++) {
      sym_gc_mark(mrb, irep->debug_info->files[i]->filename_sym);
    }
  }
  for (int i = 0; i < irep->rlen; i++) {
    sym_gc_mark_irep(mrb, irep->reps[i]);
  }
}

/* Mark symbols from a single object */
static int
sym_gc_mark_object(mrb_state *mrb, struct RBasic *obj, void *data)
{
  if (mrb_object_dead_p(mrb, obj)) return MRB_EACH_OBJ_OK;

  switch (obj->tt) {
  case MRB_TT_CLASS:
  case MRB_TT_MODULE:
  case MRB_TT_SCLASS:
    mrb_mt_foreach(mrb, (struct RClass*)obj, sym_gc_mark_mt, NULL);
    /* fall through for IV */
  case MRB_TT_OBJECT:
  case MRB_TT_EXCEPTION:
  case MRB_TT_CDATA:
    mrb_iv_foreach(mrb, mrb_obj_value(obj), sym_gc_mark_iv, NULL);
    break;
  case MRB_TT_ICLASS:
    if (MRB_FLAG_TEST(obj, MRB_FL_CLASS_IS_ORIGIN)) {
      mrb_mt_foreach(mrb, (struct RClass*)obj, sym_gc_mark_mt, NULL);
    }
    break;
  case MRB_TT_ENV:
    {
      struct REnv *e = (struct REnv*)obj;
      sym_gc_mark(mrb, e->mid);
      mrb_int len = MRB_ENV_LEN(e);
      for (mrb_int i = 0; i < len; i++) {
        if (mrb_symbol_p(e->stack[i])) {
          sym_gc_mark(mrb, mrb_symbol(e->stack[i]));
        }
      }
    }
    break;
  case MRB_TT_STRUCT:
  case MRB_TT_ARRAY:
    {
      struct RArray *a = (struct RArray*)obj;
      mrb_int len = ARY_LEN(a);
      const mrb_value *p = ARY_PTR(a);
      for (mrb_int i = 0; i < len; i++) {
        if (mrb_symbol_p(p[i])) {
          sym_gc_mark(mrb, mrb_symbol(p[i]));
        }
      }
    }
    break;
  case MRB_TT_HASH:
    mrb_iv_foreach(mrb, mrb_obj_value(obj), sym_gc_mark_iv, NULL);
    mrb_hash_foreach(mrb, (struct RHash*)obj, sym_gc_mark_hash_entry, NULL);
    break;
  case MRB_TT_PROC:
    {
      struct RProc *p = (struct RProc*)obj;
      if (MRB_PROC_ALIAS_P(p)) {
        /* an alias keeps a method name where a proc keeps its irep */
        sym_gc_mark(mrb, p->body.mid);
      }
      else if (!MRB_PROC_CFUNC_P(p)) {
        sym_gc_mark_irep(mrb, p->body.irep);
      }
    }
    break;
  case MRB_TT_FIBER:
    {
      /* A suspended fiber's stack is a root of its own; `mrb_symbol_gc`
         reaches only the current and the root context. */
      struct mrb_context *c = ((struct RFiber*)obj)->cxt;
      if (c && c != mrb->root_c && c != mrb->c &&
          c->status != MRB_FIBER_TERMINATED) {
        sym_gc_mark_context(mrb, c);
      }
    }
    break;
  case MRB_TT_RANGE:
    {
      struct RRange *r = (struct RRange*)obj;
      if (RANGE_INITIALIZED_P(r)) {
        if (mrb_symbol_p(RANGE_BEG(r))) sym_gc_mark(mrb, mrb_symbol(RANGE_BEG(r)));
        if (mrb_symbol_p(RANGE_END(r))) sym_gc_mark(mrb, mrb_symbol(RANGE_END(r)));
      }
    }
    break;
  case MRB_TT_BREAK:
    {
      mrb_value v = mrb_break_value_get((struct RBreak*)obj);
      if (mrb_symbol_p(v)) sym_gc_mark(mrb, mrb_symbol(v));
    }
    break;
  case MRB_TT_BACKTRACE:
    {
      /* A location keeps the method name and the irep it reports, whose
         file names may have no other holder once the method is gone. */
      struct RBacktrace *bt = (struct RBacktrace*)obj;
      for (size_t i = 0; i < bt->len; i++) {
        sym_gc_mark(mrb, bt->locations[i].method_id);
        sym_gc_mark_irep(mrb, bt->locations[i].irep);
      }
    }
    break;
#ifdef MRB_USE_SET
  case MRB_TT_SET:
    mrb_set_foreach(mrb, obj, sym_gc_mark_set_elem, NULL);
    break;
#endif
  default:
    break;
  }
  return MRB_EACH_OBJ_OK;
}

/* Mark symbols from VM stack and callinfo */
static void
sym_gc_mark_context(mrb_state *mrb, struct mrb_context *c)
{
  if (!c || !c->stbase) return;

  /* Mark symbols on value stack */
  mrb_value *stend = c->ci ? c->ci->stack + mrb_ci_nregs(c->ci) : c->stbase;
  if (stend > c->stend) stend = c->stend;
  for (mrb_value *v = c->stbase; v < stend; v++) {
    if (mrb_symbol_p(*v)) {
      sym_gc_mark(mrb, mrb_symbol(*v));
    }
  }

  /* Mark method IDs in call stack */
  if (c->cibase) {
    for (mrb_callinfo *ci = c->cibase; ci <= c->ci; ci++) {
      sym_gc_mark(mrb, ci->mid);
    }
  }
}

static void
mrb_symbol_gc(mrb_state *mrb)
{
  mrb_sym i;

  if (mrb->symidx == 0) return;
  if (mrb->in_symbol_gc) return;  /* prevent recursive invocation */
  mrb->in_symbol_gc = TRUE;

  /* Phase 1: clear marks on all dynamic symbols */
  for (i = 1; i <= mrb->symidx; i++) {
    mrb->sym_flags[i] &= ~SYM_FL_MARK;
  }

  /* Phase 2: mark symbols referenced from all objects */
  /* Note: mrb_objspace_each_objects runs full GC first, then iterates */
  mrb_objspace_each_objects(mrb, sym_gc_mark_object, NULL);

  /* Mark symbols from root context */
  sym_gc_mark_context(mrb, mrb->root_c);
  if (mrb->c != mrb->root_c) {
    sym_gc_mark_context(mrb, mrb->c);
  }
#ifdef MRB_USE_TASK_SCHEDULER
  /* the contexts of the other tasks, and the values a task keeps */
  mrb_task_foreach(mrb, sym_gc_mark_context, sym_gc_mark_value);
#endif
#ifdef MRB_USE_GC_WEAK
  /* the keys and values of tables that hold objects weakly */
  for (struct mrb_gc_weak *w = mrb->gc.weaks; w; w = w->next) {
    if (w->syms) w->syms(mrb, w, sym_gc_mark_value);
  }
#endif

  /* Mark symbols from global variable table.
     `mrb->globals` is a table of its own, not the instance variables of
     `Object`; walking the latter reaches none of the global names. */
  mrb_gv_foreach(mrb, sym_gc_mark_iv, NULL);

  /* Phase 3: sweep unmarked dynamic symbols */
  mrb_sym freed = 0;
  for (i = 1; i <= mrb->symidx; i++) {
    if ((mrb->sym_flags[i] & SYM_FL_DYNAMIC) &&
        !(mrb->sym_flags[i] & (SYM_FL_MARK|SYM_FL_PINNED))) {
      if (!(mrb->sym_flags[i] & SYM_FL_CODE)) mrb->dynamic_sym_count--;
      /* Free individually-allocated string */
      mrb_free(mrb, (void*)mrb->symtbl[i]);
      mrb->symtbl[i] = NULL;  /* tombstone */
      if (mrb->sym_free_count++ == 0 || i < mrb->sym_free) mrb->sym_free = i;
      mrb->sym_flags[i] = 0;
      freed++;
    }
  }
  mrb->code_sym_count = 0;

  /* Phase 4: rebuild the hash table without the freed entries. Without
     memory the old table stays: a freed entry is a miss to sym_check, so
     a probe passes over it, and only the load is overstated. */
  if (freed > 0 && using_hash_table(mrb)) {
    struct mrb_sym_hash_table *ht = mrb->symhash;
    (void)symhash_rebuild(mrb, ht, ht->capa);
  }
  mrb->in_symbol_gc = FALSE;
}
#endif /* MRB_SYMBOL_MAX > 0 */

void
mrb_free_symtbl(mrb_state *mrb)
{
  /* Free individually-allocated dynamic symbol strings */
  if (mrb->sym_flags) {
    for (mrb_sym i = 1; i <= mrb->symidx; i++) {
      if ((mrb->sym_flags[i] & SYM_FL_DYNAMIC) && mrb->symtbl[i] != NULL) {
        mrb_free(mrb, (void*)mrb->symtbl[i]);
      }
    }
  }

  /* Free symbol string pool chunks (static symbols) */
  struct sym_pool_chunk *chunk = (struct sym_pool_chunk*)mrb->sym_pool;
  while (chunk) {
    struct sym_pool_chunk *next = chunk->next;
    mrb_free(mrb, chunk);
    chunk = next;
  }
  mrb->sym_pool = NULL;

  mrb_free(mrb, (void*)mrb->symtbl);
  mrb_free(mrb, mrb->sym_flags);

  /* Free hash table if allocated */
  if (mrb->symhash) {
    mrb_free(mrb, mrb->symhash->slots);
    mrb_free(mrb, mrb->symhash);
    mrb->symhash = NULL;
  }
}

void
mrb_init_symtbl(mrb_state *mrb)
{
  /* Initialize in linear mode - hash table allocated on demand */
  mrb->symhash = NULL;
  mrb->sym_pool = NULL;
}

/**********************************************************************
 * Document-class: Symbol
 *
 *  `Symbol` objects represent names and some strings
 *  inside the Ruby
 *  interpreter. They are generated using the `:name` and
 *  `:"string"` literals
 *  syntax, and by the various `to_sym` methods. The same
 *  `Symbol` object will be created for a given name or string
 *  for the duration of a program's execution, regardless of the context
 *  or meaning of that name. Thus if `Fred` is a constant in
 *  one context, a method in another, and a class in a third, the
 *  `Symbol` `:Fred` will be the same object in
 *  all three contexts.
 *
 *     module One
 *       class Fred
 *       end
 *       $f1 = :Fred
 *     end
 *     module Two
 *       Fred = 1
 *       $f2 = :Fred
 *     end
 *     def Fred()
 *     end
 *     $f3 = :Fred
 *     $f1.object_id   #=> 2514190
 *     $f2.object_id   #=> 2514190
 *     $f3.object_id   #=> 2514190
 *
 */

/* 15.2.11.3.2  */
/* 15.2.11.3.3  */
/*
 *  call-seq:
 *     sym.to_s      -> string
 *
 *  Returns the name or string corresponding to *sym*.
 *
 *     :fred.to_s   #=> "fred"
 */
static mrb_value
sym_to_s(mrb_state *mrb, mrb_value sym)
{
  return mrb_sym_str(mrb, mrb_symbol(sym));
}

/*
 *  call-seq:
 *     sym.name   -> string
 *
 *  Returns the name or string corresponding to *sym*. Unlike #to_s, the
 *  returned string is frozen.
 *
 *     :fred.name         #=> "fred"
 *     :fred.name.frozen? #=> true
 */
static mrb_value
sym_name(mrb_state *mrb, mrb_value vsym)
{
  mrb_sym sym = mrb_symbol(vsym);
  mrb_int len;
  const char *name = mrb_sym_name_len(mrb, sym, &len);

  mrb_assert(name != NULL);
  if (SYMBOL_INLINE_P(sym) || sym_name_freeable_p(mrb, sym)) {
    return mrb_str_new_frozen(mrb, name, len);
  }
  return mrb_str_new_static_frozen(mrb, name, len);
}

/* 15.2.11.3.4  */
/*
 * Document-method: Symbol#to_sym
 *
 * call-seq:
 *   sym.to_sym   -> sym
 *   sym.intern   -> sym
 *
 * In general, `to_sym` returns the `Symbol` corresponding
 * to an object. As *sym* is already a symbol, `self` is returned
 * in this case.
 */

/* 15.2.11.3.5(x)  */
/*
 *  call-seq:
 *     sym.inspect    -> string
 *
 *  Returns the representation of *sym* as a symbol literal.
 *
 *     :fred.inspect   #=> ":fred"
 */

#if __STDC__
# define SIGN_EXTEND_CHAR(c) ((signed char)(c))
#else  /* not __STDC__ */
/* As in Harbison and Steele.  */
# define SIGN_EXTEND_CHAR(c) ((((unsigned char)(c)) ^ 128) - 128)
#endif
#define is_identchar(c) (SIGN_EXTEND_CHAR(c)!=-1&&(ISALNUM(c) || (c) == '_'))

static mrb_bool
is_special_global_name(const char* m)
{
  switch (*m) {
    case '~': case '*': case '$': case '?': case '!': case '@':
    case '/': case '\\': case ';': case ',': case '.': case '=':
    case ':': case '<': case '>': case '\"':
    case '&': case '`': case '\'': case '+':
    case '0':
      m++;
      break;
    case '-':
      m++;
      if (!is_identchar(*m)) return FALSE;
      m++;
      break;
    default:
      if (!ISDIGIT(*m)) return FALSE;
      do m++; while (ISDIGIT(*m));
      break;
  }
  return !*m;
}

/* Whether the symbol names a writer, as `a=` does: a name and one `=`.
   The operators that end in `=` do not. */
mrb_bool
mrb_sym_writer_p(mrb_state *mrb, mrb_sym sym)
{
  mrb_int len;
  const char *p = mrb_sym_name_len(mrb, sym, &len);

  if (len < 2 || p[len-1] != '=') return FALSE;
  const char *e = p + len - 1;

  if (*p == '$') p++;
  else if (*p == '@' && *++p == '@') p++;
  if (e - p > 1 && (e[-1] == '?' || e[-1] == '!')) e--;
  if (p == e || ISDIGIT(*p)) return FALSE;
  for (; p < e; p++) {
    if (!is_identchar(*p) && !((unsigned char)*p & 0x80)) return FALSE;
  }
  return TRUE;
}

/* The byte length of the character at `p` when a name can have it anywhere:
   a letter, `_`, or with `utf8` a whole character outside ASCII. 0 for any
   other, a digit included. */
static mrb_int
name_char_len(const char *p, const char *e, mrb_bool utf8)
{
  if (p < e) {
    if (*p == '_' || ISALPHA(*p)) return 1;
#ifdef MRB_UTF8_STRING
    if (utf8 && !ISASCII(*p)) {
      mrb_int len = mrb_utf8len(p, e);
      if (len > 1) return len;
    }
#endif
  }
  return 0;
}

/* Whether `:` and the name is a symbol literal without quotes. A name with
   characters outside ASCII is one only if `utf8` is given. */
static mrb_bool
symname_p(const char *name, mrb_int len, mrb_bool utf8)
{
  const char *m = name;
  const char *e = name + len;
  mrb_bool suffix = FALSE;
  mrb_int clen;

  if (!m) return FALSE;
  switch (*m) {
    case '\0':
      return FALSE;

    case '$':
      if (is_special_global_name(++m)) return strlen(name) == (size_t)len;
      goto id;

    case '@':
      if (*++m == '@') ++m;
      goto id;

    case '<':
      switch (*++m) {
        case '<': ++m; break;
        case '=': if (*++m == '>') m++; break;
        default: break;
      }
      break;

    case '>':
      switch (*++m) {
        case '>': case '=': ++m; break;
        default: break;
      }
      break;

    case '=':
      switch (*++m) {
        case '~': m++; break;
        case '=': if (*++m == '=') m++; break;
        default: return FALSE;
      }
      break;

    case '*':
      if (*++m == '*') m++;
      break;
    case '!':
      switch (*++m) {
        case '=': case '~': m++;
      }
      break;
    case '+': case '-':
      if (*++m == '@') m++;
      break;

    case '|': case '&':
    case '^': case '/': case '%': case '~': case '`':
      m++;
      break;

    case '[':
      if (*++m != ']') return FALSE;
      if (*++m == '=') m++;
      break;

    default:
      suffix = TRUE;
id:
      if ((clen = name_char_len(m, e, utf8)) == 0) return FALSE;
      do {
        m += clen;
        while (ISDIGIT(*m)) m++;
      } while ((clen = name_char_len(m, e, utf8)) > 0);
      if (suffix && (*m == '!' || *m == '?' || *m == '=')) m++;
      break;
  }
  return m == e;
}

static mrb_value
sym_inspect(mrb_state *mrb, mrb_value sym)
{
  mrb_sym id = mrb_symbol(sym);
  mrb_int len;
  const char *name = mrb_sym_name_len(mrb, id, &len);
  mrb_value str = mrb_str_new(mrb, NULL, len+1);
  char *sp = RSTRING_PTR(str);

  sp[0] = ':';
  memcpy(sp+1, name, len);
  mrb_assert_int_fit(mrb_int, len, size_t, SIZE_MAX);
  if (!symname_p(name, len, TRUE)) {
    str = mrb_str_inspect(mrb, str);
    sp = RSTRING_PTR(str);
    sp[0] = ':';
    sp[1] = '"';
  }
#ifdef MRB_UTF8_STRING
  if (SYMBOL_INLINE_P(id)) RSTR_CODERANGE_SET(mrb_str_ptr(str), MRB_STR_CODERANGE_7BIT);
#endif
  return str;
}

/*
 * Converts a symbol to an mruby string value.
 *
 * mrb: The mruby state.
 * sym: The symbol to convert.
 *
 * Returns the mruby string value corresponding to the symbol.
 * The name is copied for an inline symbol and for a dynamic symbol, whose
 * name buffer symbol GC may free while the string is still alive.
 * Otherwise, a static string (sharing the symbol's name buffer) is returned.
 * Returns an undefined value if the symbol is invalid (though this should not happen).
 */
MRB_API mrb_value
mrb_sym_str(mrb_state *mrb, mrb_sym sym)
{
  mrb_int len;
  const char *name = mrb_sym_name_len(mrb, sym, &len);

  if (!name) return mrb_undef_value(); /* can't happen */
  if (SYMBOL_INLINE_P(sym)) {
    mrb_value str = mrb_str_new(mrb, name, len);
    RSTR_CODERANGE_SET(mrb_str_ptr(str), MRB_STR_CODERANGE_7BIT);
    return str;
  }
  if (sym_name_freeable_p(mrb, sym)) {
    return mrb_str_new(mrb, name, len);
  }
  return mrb_str_new_static(mrb, name, len);
}

static const char*
sym_cstr(mrb_state *mrb, mrb_sym sym, mrb_bool dump)
{
  mrb_int len;
  const char *name = mrb_sym_name_len(mrb, sym, &len);

  if (!name) return NULL;
  if (strlen(name) == (size_t)len && (!dump || symname_p(name, len, FALSE))) {
    return name;
  }
  else {
    mrb_value str = mrb_str_new_static(mrb, name, len);
    str = mrb_str_dump(mrb, str);
    return RSTRING_PTR(str);
  }
}

/*
 * Retrieves the C string representation of a symbol's name.
 *
 * mrb: The mruby state.
 * sym: The symbol to retrieve the name for.
 *
 * Returns a pointer to the C string representing the symbol's name.
 * Returns NULL if the symbol is invalid.
 * If the symbol's name contains null bytes or is not a valid identifier
 * for direct use (based on internal checks in sym_cstr), this function
 * might return a "dumped" (quoted and escaped) version of the name.
 */
MRB_API const char*
mrb_sym_name(mrb_state *mrb, mrb_sym sym)
{
  return sym_cstr(mrb, sym, FALSE);
}

/*
 * Retrieves the C string representation of a symbol's name, suitable for dumping.
 * This version is intended for producing a string that can be safely outputted,
 * for example, in debugging or serialization contexts. It may quote or escape
 * the symbol name if it's not a simple identifier.
 *
 * mrb: The mruby state.
 * sym: The symbol to retrieve the dump name for.
 *
 * Returns a pointer to the C string representing the symbol's name for dumping.
 * Returns NULL if the symbol is invalid.
 */
MRB_API const char*
mrb_sym_dump(mrb_state *mrb, mrb_sym sym)
{
  return sym_cstr(mrb, sym, TRUE);
}

#define lesser(a,b) (((a)>(b))?(b):(a))

static mrb_value
sym_cmp(mrb_state *mrb, mrb_value s1)
{
  mrb_value s2 = mrb_get_arg1(mrb);
  mrb_sym sym1, sym2;

  if (!mrb_symbol_p(s2)) return mrb_nil_value();
  sym1 = mrb_symbol(s1);
  sym2 = mrb_symbol(s2);
  if (sym1 == sym2) return mrb_fixnum_value(0);
  else {
    const char *p1, *p2;
    int retval;
    mrb_int len, len1, len2;
    char buf1[8], buf2[8];

    p1 = sym2name_len(mrb, sym1, buf1, &len1);
    p2 = sym2name_len(mrb, sym2, buf2, &len2);
    len = lesser(len1, len2);
    retval = memcmp(p1, p2, len);
    if (retval == 0) {
      if (len1 == len2) return mrb_fixnum_value(0);
      if (len1 > len2)  return mrb_fixnum_value(1);
      return mrb_fixnum_value(-1);
    }
    if (retval > 0) return mrb_fixnum_value(1);
    return mrb_fixnum_value(-1);
  }
}
#undef lesser

/* ---------------------------*/
static const mrb_mt_entry symbol_rom_entries[] = {
  MRB_MT_ENTRY(sym_to_s,         MRB_SYM(to_s), MRB_ARGS_NONE()),  /* 15.2.11.3.3 */
  MRB_MT_ENTRY(sym_name,         MRB_SYM(name), MRB_ARGS_NONE()),
  MRB_MT_ENTRY(mrb_obj_itself,   MRB_SYM(to_sym), MRB_ARGS_NONE()),  /* 15.2.11.3.4 */
  MRB_MT_ENTRY(sym_inspect,      MRB_SYM(inspect), MRB_ARGS_NONE()),  /* 15.2.11.3.5(x) */
  MRB_MT_ENTRY(sym_cmp,          MRB_OPSYM(cmp), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(mrb_obj_equal_m,  MRB_OPSYM(eq), MRB_ARGS_REQ(1)),
};

void
mrb_init_symbol(mrb_state *mrb)
{
  struct RClass *sym;

  mrb->symbol_class = sym = mrb_define_class_id(mrb, MRB_SYM(Symbol), mrb->object_class);  /* 15.2.11 */
  MRB_SET_INSTANCE_TT(sym, MRB_TT_SYMBOL);
  mrb_undef_class_method_id(mrb,  sym, MRB_SYM(new));

  MRB_MT_INIT_ROM(mrb, sym, symbol_rom_entries);
}
