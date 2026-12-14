/*
** re_exec.c - NFA execution engine (Pike VM)
**
** Executes compiled regexp bytecode using Thompson/Pike NFA simulation.
** O(pattern * text) time complexity guarantees ReDoS resistance.
**
** See Copyright Notice in mruby.h
*/

#include "re_internal.h"
#include <string.h>

/* Whether the rest of a prefix of two bytes or more stands at `p`, whose
   first byte is already known to. The last byte is tested before the ones
   between it and the first, so that a position the scan below is about to
   leave is left on one comparison. */
static inline mrb_bool
prefix_rest_at(const uint8_t *prefix, mrb_int plen, const char *p)
{
  return (uint8_t)p[plen - 1] == prefix[plen - 1] &&
         (plen == 2 || memcmp(p + 1, prefix + 1, (size_t)(plen - 2)) == 0);
}

/*
 * The first position at or after `sp` where a prefix of two bytes or more
 * stands, or NULL when the subject holds none before `str_end`.
 *
 * A scan on the first byte alone proposes a position per occurrence of it, and
 * a subject made mostly of that byte -- /aaaaab/ over a run of `a` -- then
 * costs a rejected comparison per position. The prefix's last byte is scanned
 * for too, at the offset it stands at: where it is not there, the next place
 * it is names the next position worth proposing, and getting there is one
 * scan rather than the occurrences of the first byte one at a time.
 *
 * The second scan runs only where the first byte was found and the last was
 * not, so a subject that holds the first byte nowhere costs what it costs with
 * one scan. Every round leaves `sp` past where it entered, so the two get
 * through the subject once between them whichever of the bytes is the one that
 * keeps being found.
 *
 * It earns its place by skipping positions the first scan would have proposed
 * one at a time, and a subject can be built where it skips none: both bytes
 * all through it, never at the distance the prefix puts them. It is dropped
 * where that shows, leaving the walk the one scan it had before, so no subject
 * pays for it twice over.
 */
static const char*
find_prefix_ends(const uint8_t *prefix, mrb_int plen, const char *sp, const char *str_end)
{
  if (str_end - sp < plen) return NULL;
  /* The last position a match can start at, so the first scan never proposes
     one the subject is too short to hold. */
  const char *limit = str_end - plen;
  mrb_int last = plen - 1;
  mrb_bool scan_last = TRUE;

  while (sp <= limit) {
    const char *base = sp;
    const char *p0 = (const char*)memchr(sp, prefix[0], (size_t)(limit - sp) + 1);
    if (!p0) return NULL;
    if (prefix_rest_at(prefix, plen, p0)) return p0;
    if (!scan_last || (uint8_t)p0[last] == prefix[last]) {
      /* Nothing to scan for: either the last byte is here too and only the
         bytes between the ends disagree, which says nothing about where the
         next position is, or the scan has been dropped. */
      sp = p0 + 1;
      continue;
    }
    /* Where the last byte stands next names the position a match holding it
       would start at, which is past the one the first byte just named. */
    const char *p1 = (const char*)memchr(p0 + last + 1, prefix[last],
                                         (size_t)(str_end - (p0 + last + 1)));
    if (!p1) return NULL;
    const char *cand = p1 - last;
    /* Reaching no further than the first scan had just reached is the second
       one proposing the positions it is supposed to be skipping. */
    if (cand - p0 <= p0 - base) scan_last = FALSE;
    sp = cand;
  }
  return NULL;
}

/* The first position at or after `sp` where a prefix of `plen` bytes stands,
   or NULL when the subject holds none. The first scan, and the comparison at
   the position it names, are here rather than behind the walk above: they are
   the whole of the question for a prefix of one byte, and the whole of it
   again wherever the position the scan names is the answer, which is what a
   pattern that matches often asks over and over. The walk is entered only
   where that answer was no. */
static inline const char*
find_prefix(const uint8_t *prefix, mrb_int plen, const char *sp, const char *str_end)
{
  if (str_end <= sp || str_end - sp < plen) return NULL;
  const char *p = (const char*)memchr(sp, prefix[0], (size_t)(str_end - sp));
  if (!p || plen == 1) return p;
  /* A first occurrence of the first byte too near the end settles the whole
     subject, since every later one stands nearer still. */
  if (str_end - p < plen) return NULL;
  if (prefix_rest_at(prefix, plen, p)) return p;
  return find_prefix_ends(prefix, plen, p, str_end);
}

const char*
mrb_re_find_literal(const uint8_t *needle, mrb_int nlen,
                    const char *sp, const char *str_end)
{
  if (nlen <= 0) return sp <= str_end ? sp : NULL;
  if (str_end - sp < nlen) return NULL;
  return find_prefix(needle, nlen, sp, str_end);
}

/*
 * Skip to the next position where the pattern's literal prefix could match.
 * Returns the found position, or NULL if no match is possible.
 */
static const char*
skip_to_prefix(const mrb_regexp_pattern *pat, const char *sp, const char *str_end)
{
  if (pat->prefix_len == 0) return sp;
  return find_prefix(RE_PAT_PREFIX(pat), pat->prefix_len, sp, str_end);
}

/* Check if a byte is in the first-byte bitmap (when first_byte_count == 0) */
#define FIRST_BYTE_OK(pat, ch) \
  ((pat)->first_bytes[(ch) >> 3] & (1 << ((ch) & 7)))

/* Check if a byte is in the pattern's first-byte set (inline array or bitmap). */
static inline mrb_bool
first_byte_ok(const mrb_regexp_pattern *pat, uint8_t ch)
{
  int n = pat->first_byte_count;
  if (n == 0) return FIRST_BYTE_OK(pat, ch) != 0;
  for (int i = 0; i < n; i++) {
    if (ch == pat->first_byte[i]) return TRUE;
  }
  return FALSE;
}

/* Whether `sp` is a word boundary (\b): a word character on exactly one
   side of it. */
static mrb_bool
word_boundary_p(const char *str, const char *sp, const char *str_end, mrb_bool binary)
{
  mrb_bool before = (sp > str) && mrb_re_word_before(str, sp, str_end, binary);
  mrb_bool after = (sp < str_end) && mrb_re_word_at(sp, str_end, binary);
  return before != after;
}

/*
 * Where each member of a first-byte set of up to three bytes next occurs, kept
 * across the calls of one search. The positions are looked for in chunks that
 * double from 64 bytes up to 64 KiB, so a member found near `sp` is found
 * without reading far, while a member absent from the rest of the subject is
 * not looked for again until the search leaves the chunk: every byte is read
 * at most once per member and chunk, which keeps the search linear where a
 * scan to the end per call made it quadratic (("bxx"*N) =~ /(?:a|b)\d/).
 */
typedef struct re_fb_scan {
  const char *cand[3];
  const char *chunk_end;
  size_t step;
} re_fb_scan;

/* only chunk_end needs setting: the first chunk sets the rest */
#define RE_FB_SCAN_INIT(fb) ((fb).chunk_end = NULL)

/* Whether the byte at `sp` (< end) is a member of a first-byte set of up to
   three: the search asks again after every failed attempt, and on a dense
   subject the answer is usually the position it is already at. */
#define FB_AT(pat, sp) \
  ((uint8_t)*(sp) == (pat)->first_byte[0] || \
   ((pat)->first_byte_count > 1 && (uint8_t)*(sp) == (pat)->first_byte[1]) || \
   ((pat)->first_byte_count > 2 && (uint8_t)*(sp) == (pat)->first_byte[2]))

/* The first position in [sp, end) holding a member of the first-byte set
   (first_byte_count > 0), or NULL; `end` is the same in every call of a
   search and `sp` never goes back. Callers test `*sp` itself first (see
   FB_AT()), the usual answer on a dense subject. */
static const char*
fb_scan_next(const mrb_regexp_pattern *pat, re_fb_scan *st, const char *sp, const char *end)
{
  int n = pat->first_byte_count;
  if (sp >= end) return NULL;
  for (;;) {
    if (!st->chunk_end || sp >= st->chunk_end) {
      size_t rem = (size_t)(end - sp);
      if (!st->chunk_end) st->step = 64;
      st->chunk_end = (rem > st->step) ? sp + st->step : end;
      if (st->step < (size_t)65536) st->step <<= 1;
      st->cand[0] = st->cand[1] = st->cand[2] = NULL;
    }
    const char *found = NULL;
    for (int i = 0; i < n; i++) {
      if (!st->cand[i] || st->cand[i] < sp) {
        const char *p = (const char*)memchr(sp, pat->first_byte[i],
                                            (size_t)(st->chunk_end - sp));
        st->cand[i] = p ? p : st->chunk_end;
      }
      if (st->cand[i] < st->chunk_end && (!found || st->cand[i] < found)) {
        found = st->cand[i];
      }
    }
    if (found) return found;
    if (st->chunk_end == end) return NULL;
    sp = st->chunk_end;
  }
}

/*
 * Skip to the next position a match could start at, per the first-byte set.
 * Returns NULL when no such position remains: the set never holds a byte the
 * pattern can match empty at (first_set_walk() answers FALSE there), so a
 * subject with none of it left holds no match either.
 *
 * A set of up to three bytes is scanned by fb_scan_next(); a wider set walks
 * the bitmap. Either can stop on a member byte inside a character, which the
 * search's interior test refuses as it refuses any position there; see
 * class_first_bytes().
 */
static const char*
skip_to_first_byte(const mrb_regexp_pattern *pat, re_fb_scan *fb,
                   const char *sp, const char *str_end)
{
  if (pat->first_byte_count > 0) {
    if (sp < str_end && FB_AT(pat, sp)) return sp;
    return fb_scan_next(pat, fb, sp, str_end);
  }
  while (sp < str_end && !FIRST_BYTE_OK(pat, (uint8_t)*sp)) sp++;
  return sp < str_end ? sp : NULL;
}

/*
 * Skip to the next position a line-anchored match could start at: the string
 * start, or just after a \n. Everything between fails RE_BOL on its first
 * step, so those positions are gone as candidates, found by memchr rather
 * than proposed one at a time. The tests here are RE_BOL's own: the very end
 * is no line start (a trailing \n opens no final line), except when the
 * string is empty and the end is the start. Returns NULL when no candidate
 * remains.
 */
static const char*
skip_to_line_start(const char *str, const char *sp,
                   const char *start_cap, const char *str_end)
{
  if (sp == str || (sp != str_end && sp[-1] == '\n')) return sp;
  /* a line start past start_cap is no candidate: read no further */
  if (sp >= start_cap) return NULL;
  const char *nl = (const char*)memchr(sp, '\n', (size_t)(start_cap - sp));
  if (!nl || nl + 1 == str_end) return NULL;
  return nl + 1;
}

/*
 * Skip to the first position a match could start at and still reach the end
 * assertion every path passes (see mrb_regexp_pattern::end_anchor): no
 * nearer than end_reach bytes before a place the assertion can pass. Under
 * \z that place is the end of the subject, and under \Z the \n that may
 * stand before it as well. Under $ it is the end of the first line ending at
 * or after `sp`, which is the nearest any match from here can stop at; the
 * search asks again after every attempt, so `*eol` keeps that line end until
 * the search passes it. A position the answer lands inside a character is
 * one the search's interior test refuses, as it refuses any other.
 *
 * Nothing moves the search's own idea of where it began: \G and a
 * lookbehind read the subject as it is, the text before the answer included.
 */
static const char*
skip_to_end_window(const mrb_regexp_pattern *pat, const char *sp,
                   const char *start_cap, const char *str_end, const char **eol)
{
  const char *end = str_end;
  size_t reach = pat->end_reach;
  if (pat->end_anchor == RE_END_EOTNL) {
    reach++;
  }
  else if (pat->end_anchor == RE_END_EOL) {
    if (!*eol || *eol < sp) {
      /* a line end further than end_reach past start_cap leaves no
         candidate, so the read stops there rather than at the end */
      size_t avail = (size_t)(str_end - sp);
      size_t max_dist = (size_t)(start_cap - sp);
      if (reach < avail && max_dist < avail - reach - 1) {
        const char *nl = (const char*)memchr(sp, '\n', max_dist + reach + 1);
        if (!nl) return start_cap + 1;
        *eol = nl;
      }
      else {
        const char *nl = (const char*)memchr(sp, '\n', avail);
        *eol = nl ? nl : str_end;
      }
    }
    end = *eol;
  }
  if ((size_t)(end - sp) > reach) return end - reach;
  return sp;
}

/* Where a scan for the required bytes may stop: a match starting at or
   before start_cap holds them within required_max_off of its start, when
   that is known. */
static const char*
required_end(const mrb_regexp_pattern *pat, const char *start_cap, const char *str_end)
{
  if (pat->required_max_off < UINT32_MAX - pat->required_len) {
    size_t span = (size_t)pat->required_max_off + (size_t)pat->required_len;
    if ((size_t)(str_end - start_cap) > span) return start_cap + span;
  }
  return str_end;
}

/* Advance `sp` to the next candidate start position satisfying all active
   prefilters: live required literal (with bounded back-offset when known),
   end-anchor window, line-start anchor, literal prefix, or first-byte set.
   Returns NULL when no candidate remains at or before `start_cap`. */
static inline const char*
skip_to_candidate(const mrb_regexp_pattern *pat, const char *str,
                  const char *sp, const char *str_end,
                  const char *start_cap, const char **eol,
                  const char **req_pos, re_fb_scan *fb)
{
  for (;;) {
    /* At the last start left, with no bound on where the required bytes
       stand, the attempt itself is no dearer than the scan for them. */
    if (pat->required_len > 0 &&
        (*req_pos || sp < start_cap || pat->required_max_off != UINT32_MAX)) {
      if (!*req_pos || sp > *req_pos) {
        *req_pos = find_prefix(RE_PAT_REQUIRED(pat), pat->required_len, sp,
                               required_end(pat, start_cap, str_end));
        if (!*req_pos) return NULL;
      }
      if (pat->required_max_off != UINT32_MAX &&
          (size_t)(*req_pos - sp) > pat->required_max_off) {
        sp = *req_pos - pat->required_max_off;
        if (sp > start_cap) return NULL;
      }
    }
    if (pat->end_anchor != RE_END_NONE) {
      sp = skip_to_end_window(pat, sp, start_cap, str_end, eol);
      if (sp > start_cap) return NULL;
    }
    if (pat->anchor != RE_ANCHOR_NONE) {
      sp = skip_to_line_start(str, sp, start_cap, str_end);
      if (!sp || sp > start_cap) return NULL;
    }
    if (pat->prefix_len > 0) {
      const char *prefix_end = (str_end - start_cap > pat->prefix_len)
                                 ? start_cap + pat->prefix_len : str_end;
      sp = skip_to_prefix(pat, sp, prefix_end);
      if (!sp) return NULL;
    }
    else if (pat->has_first_bytes) {
      const char *fb_end = (start_cap < str_end) ? start_cap + 1 : str_end;
      sp = skip_to_first_byte(pat, fb, sp, fb_end);
      if (!sp) return NULL;
    }
    if (sp > start_cap) return NULL;
    if (!*req_pos || sp <= *req_pos) return sp;
  }
}

/* Check if the current input character matches a character class. ASCII
   (cp < 128) hits the bitmap; non-ASCII falls back to the inclusive (lo, hi)
   range list, then to the types the class holds by POSIX bracket, then to the
   utf8_any catch-all (used by negated shorthand like \D).

   `raw` says the input is a byte rather than a character: a byte-indexed
   subject, or one whose byte at this position starts no whole character. It
   picks which half of the range list to read, since a byte member and a
   codepoint member of the same number are different members and arrive here as
   the same number. A byte has no type, so it is in the class through a
   negated bracket and not through a positive one. utf8_any is the answer for
   either, being about the byte being non-ASCII at all. */
/* Non-ASCII path of class_match(): ranges[] is sorted and disjoint (codepoint
   ranges first, then RE_CLASS_BYTE-tagged byte ranges), so classes with many
   ranges (such as Unicode properties like \p{L} or \p{Lu}) binary-search in
   O(log N) instead of scanning linearly. */
static mrb_bool
class_match_nonascii(const re_charclass *cc, uint32_t cp, mrb_bool raw)
{
  if (raw) cp |= RE_CLASS_BYTE;
  uint32_t n = cc->num_ranges;
  const uint32_t *ranges = cc->ranges;
  if (n > 8) {
    uint32_t lo = 0, hi = n;
    while (lo < hi) {
      uint32_t mid = lo + (hi - lo) / 2;
      if (cp > ranges[2 * mid + 1]) {
        lo = mid + 1;
      }
      else if (cp < ranges[2 * mid]) {
        hi = mid;
      }
      else {
        return TRUE;
      }
    }
  }
  else {
    for (uint32_t i = 0; i < n; i++) {
      if (cp >= ranges[2 * i] && cp <= ranges[2 * i + 1]) return TRUE;
    }
  }
#ifdef RE_UNICODE_CTYPE
  if (RE_CLASS_HAS_CTYPE(cc)) return mrb_re_class_ctype_match(cc, cp);
#endif
  return cc->utf8_any;
}

/* Check if the current input character matches a character class. ASCII
   (cp < 128) hits the bitmap inline; non-ASCII falls back to
   class_match_nonascii(). */
static inline mrb_bool
class_match(const re_charclass *cc, uint32_t cp, mrb_bool raw)
{
  if (cp < 128) {
    return (cc->bitmap[cp >> 3] >> (cp & 7)) & 1;
  }
  return class_match_nonascii(cc, cp, raw);
}

/* The fold of one unit of the subject. A byte-indexed subject hands out
   bytes, and a byte above 127 is not the codepoint of the same value: 0xC0 is
   not U+00C0, so folding it to 0xE0 would pair two bytes that spell no letter
   in common. The letters a byte can spell are the ASCII ones, and those fold
   as they do everywhere. */
static inline uint32_t
subject_fold(uint32_t c, mrb_bool binary)
{
  if (binary && c >= 128) return c;
  return mrb_re_case_fold(c);
}

/* Compare two spans ignoring case. Returns how many bytes of `a` were
   consumed, or -1 when they differ. The count is not always the length of
   `b`: with Unicode folding a counterpart can be a different width (U+212A
   folds to 'k'), so the two spans can match while holding different numbers
   of bytes. */
static int
memcmp_ci(const char *a, const char *a_end, const char *b, const char *b_end,
          mrb_bool binary)
{
  const char *a0 = a;
  while (b < b_end) {
    if (a >= a_end) return -1;
    uint8_t ba = (uint8_t)*a;
    uint8_t bb = (uint8_t)*b;
    if (ba < 0x80 && bb < 0x80) {
      if (ba != bb) {
        uint32_t fa = ba | 32u;
        if (fa != (uint32_t)(bb | 32u) || fa - (uint32_t)'a' > (uint32_t)('z' - 'a')) {
          return -1;
        }
      }
      a++;
      b++;
      continue;
    }
    int alen = 0, blen = 0;
    uint32_t ca = mrb_re_decode_char(a, a_end, &alen, binary);
    uint32_t cb = mrb_re_decode_char(b, b_end, &blen, binary);
    if (subject_fold(ca, binary) != subject_fold(cb, binary)) return -1;
    a += alen;
    b += blen;
  }
  return (int)(a - a0);
}

/*
 * Pike VM with optimized thread storage.
 *
 * Key optimizations vs naive approach:
 * - Captures stored in a flat pool, sized to actual ncap (not RE_MAX_CAPTURES)
 * - Generation counter for visited[] eliminates per-step memset
 * - Threads reference captures by pool index, avoiding 260-byte struct copies
 */

typedef re_thread_cache re_thread;

typedef struct {
  re_thread *threads;
  int count;
  int capa;
} re_threadlist;

/* A branch of a fork the closure has yet to walk: where it starts and what
   it starts with. The walk carries the higher-priority branch on and keeps
   the other one of these (see add_thread()). The position is not in here
   because a closure stands at one: the walk crosses no instruction that
   consumes, so every branch it keeps begins where the walk began. */
typedef struct {
  uint32_t pc;
  uint32_t key;
  int cap_slot;
} re_pending;

/* Branches the state holds without asking the allocator for room. A pattern
   whose forks nest no deeper than this spends nothing on them, which is
   every pattern short of the ones written to nest. */
#define RE_PEND_INLINE 16

/* Capture ints the state holds for the pool and for the best match without
   asking the allocator: two allocations a search is otherwise, and a scan or
   a split searches once per match. The pool of a short pattern with few
   groups fits, which is what those run; a larger one starts on the heap. */
#define RE_POOL_INLINE 128
#define RE_RESULT_INLINE 32

/* Capture slot copy-on-write tag for pike_vm() (when !no_pool): bit 30
   marks a pool slot shared across forked threads so RE_SPLIT/RE_SPLITNG need
   not copy the slot on fork, and RE_SAVE copies only when mutating a shared
   slot. pool_grow() keeps pool_capa below this bit so no slot index collides. */
#define RE_CAP_SHARED (1 << 30)
#define CAP_IDX(slot) ((slot) & ~RE_CAP_SHARED)

/* What a loop head held when the closure last walked it: the capture slot
   the walk carried there, frozen by RE_CAP_SHARED so the body's writes copy
   it, and the key of that walk. RE_NOT_HEAD marks a pc no repetition loops
   back to. See re_iter_counts(). */
typedef struct {
  int slot;
  uint32_t key;
} re_head_rec;

#define RE_NOT_HEAD (-2)

/* All Pike VM state */
typedef struct {
  mrb_state *mrb;
  const mrb_regexp_pattern *pat;
  int ncap;               /* actual capture count (num_captures * 2) */
  int *cap_pool;          /* flat: cap_pool[slot * ncap .. (slot+1) * ncap) */
  int pool_next;          /* next free slot */
  int pool_capa;          /* total slots allocated */
  uint32_t *visited;      /* generation-based */
  re_head_rec *heads;     /* per pc, or NULL where no iteration can be told
                             by its captures (see re_iter_counts()) */
  uint32_t gen;           /* visited key this step's first epsilon pass uses */
  uint32_t key_max;       /* highest key a further pass may reach this step */
  uint32_t pass_span;     /* keys one step reserves: key_max - gen + 1 */
  const char *str;
  const char *str_end;
  mrb_bool matched;
  mrb_bool match_only;    /* true: skip capture tracking (match? path) */
  mrb_bool no_pool;       /* true: match_only or capture-free (ncap == 2),
                             where cap_slot carries match start offset by value */
  mrb_bool binary;        /* true: subject is byte-indexed ASCII-8BIT */
  mrb_bool cut;           /* a higher-priority thread matched this step:
                             stop adding/processing lower-priority threads */
  mrb_bool nomem;         /* the allocator refused the search a buffer it
                             needed: it stops and answers RE_NOMEM */
  int *result_caps;       /* best match (ncap ints) */
  re_pending *pend;       /* branches a closure left for later: pend_inline
                             until the nesting outgrows it, the heap after */
  uint32_t pend_top;      /* entries in use, the newest at the top */
  uint32_t pend_capa;
  re_pending pend_inline[RE_PEND_INLINE];
  int pool_inline[RE_POOL_INLINE];
  int result_inline[RE_RESULT_INLINE];
} pike_state;

/* Hand out a capture slot, growing the pool where it has none left. TRUE is
   a slot having been handed out, and FALSE is the allocator having refused
   the growth, which is the search stopping: there is no slot to answer with,
   and an index that is not one would be read as a slot all the same. The
   refusal is recorded on the state as well, since the walk that asked for it
   is several frames deep and hands nothing back (see add_thread()).

   Growing with mrb_realloc_simple() rather than mrb_realloc() is what lets
   the refusal be an answer at all, for the reason pike_vm() gives: a raising
   allocator here jumps past the epilogue that frees the pool and releases
   the cache, and by this point the search holds all of both. */
static mrb_bool
pool_grow(pike_state *s)
{
  if (s->pool_capa >= RE_CAP_SHARED / 2) {
    s->nomem = TRUE;
    return FALSE;
  }
  int new_capa = s->pool_capa * 2;
  if (new_capa > INT_MAX / s->ncap ||
      (size_t)new_capa > SIZE_MAX / (sizeof(int) * (size_t)s->ncap)) {
    s->nomem = TRUE;
    return FALSE;
  }
  size_t size = sizeof(int) * (size_t)new_capa * (size_t)s->ncap;
  int *p;
  if (s->cap_pool == s->pool_inline) {
    /* The pool leaves the state for the heap, taking what it holds. */
    p = (int*)mrb_malloc_simple(s->mrb, size);
    if (p) memcpy(p, s->pool_inline, sizeof(int) * s->pool_capa * s->ncap);
  }
  else {
    p = (int*)mrb_realloc_simple(s->mrb, s->cap_pool, size);
  }
  if (!p) {
    s->nomem = TRUE;
    return FALSE;
  }
  s->cap_pool = p;
  s->pool_capa = new_capa;
  return TRUE;
}

/* Copy one thread's captures. A pattern without groups has the two ints of
   the whole match and no more, and the VM copies them at nearly every step
   of every thread, where a call into the C library costs more than the copy:
   that case is two stores. */
static inline void
caps_copy(int *dst, const int *src, int ncap)
{
  if (ncap == 2) {
    dst[0] = src[0];
    dst[1] = src[1];
    return;
  }
  memcpy(dst, src, sizeof(int) * ncap);
}

/* Mark every capture unset, for the same reason and with the same shortcut. */
static inline void
caps_clear(int *caps, int ncap)
{
  if (ncap == 2) {
    caps[0] = caps[1] = -1;
    return;
  }
  memset(caps, -1, sizeof(int) * ncap);
}

/* The growth is a call of its own so that this, which runs for every slot a
   step hands out, stays small enough to be taken inline. */
static inline mrb_bool
pool_alloc(pike_state *s, int *slot)
{
  if (s->pool_next >= s->pool_capa && !pool_grow(s)) return FALSE;
  *slot = s->pool_next++;
  return TRUE;
}

/* A fresh slot holding what `src_slot` holds. Answers as pool_alloc() does,
   and for the same reason. */
static inline mrb_bool
pool_copy(pike_state *s, int src_slot, int *slot)
{
  int dst;
  if (!pool_alloc(s, &dst)) return FALSE;
  caps_copy(&s->cap_pool[dst * s->ncap], &s->cap_pool[src_slot * s->ncap],
            s->ncap);
  *slot = dst;
  return TRUE;
}

#define CAP(s, slot) (&(s)->cap_pool[(slot) * (s)->ncap])

/* Hand this step's closure a fresh block of visited keys. A step reserves one
   key per epsilon pass, so the counter climbs faster than the single step it
   used to; on a long enough subject it would wrap, leaving marks from earlier
   steps outranking every fresh key and the closure adding nothing. Clear the
   marks and start the keys over when that comes into reach, which also keeps
   a live key below RE_LOOP_STOP. */
static void
advance_gen(pike_state *s)
{
  if (s->key_max > UINT32_MAX - 2 * s->pass_span) {
    memset(s->visited, 0, sizeof(uint32_t) * (s->pat->code_len + 1));
    s->gen = 0;
    s->key_max = s->pass_span - 1;
  }
  s->gen += s->pass_span;
  s->key_max += s->pass_span;
}

/* TRUE once this step's closure has walked the loop head at pc, which means
   the body just ran without consuming: an empty iteration. */
static mrb_bool
loop_head_seen(pike_state *s, uint32_t pc)
{
  return s->visited[pc] >= s->gen;
}

/* Whether two capture sets differ in some group's state: unset, empty, or
   holding text. The backtracker's bt_caps_sig() reads the same three. */
static mrb_bool
caps_state_differs(const int *a, const int *b, int ncap)
{
  for (int i = 2; i + 1 < ncap; i += 2) {
    int sa = (a[i] < 0 || a[i + 1] < 0) ? 0 : (a[i] == a[i + 1] ? 2 : 1);
    int sb = (b[i] < 0 || b[i + 1] < 0) ? 0 : (b[i] == b[i + 1] ? 2 : 1);
    if (sa != sb) return TRUE;
  }
  return FALSE;
}

/* Whether an iteration that consumed nothing still counts, which is
   Onigmo's NULL_CHECK_MEMST and the backtracker's ITER_EMPTY: it does when
   it changed the state of a capture, and the repetition goes round once
   more, where an iteration that leaves every state as it found it stops
   it. The state it is told against is what the walk carried into the head,
   and a record a later walk of the head has written over (a higher key) is
   not this iteration's: that iteration stops as it did before. So does one
   with no key left to go round in, since the walk would die on the marks
   of its own pass rather than leave the loop. */
static mrb_bool
re_iter_counts(pike_state *s, uint32_t head, int cap_slot, uint32_t key)
{
  if (!s->heads || key >= s->key_max) return FALSE;
  const re_head_rec *rec = &s->heads[head];
  if (rec->slot < 0 || rec->key > key) return FALSE;
  return caps_state_differs(CAP(s, rec->slot), CAP(s, CAP_IDX(cap_slot)), s->ncap);
}

/* A fork also closes e+: the body is laid out before it, so its jump target
   is the body start and pc+1 is the loop's exit. Returns the key the jump
   target's branch walks under, or RE_LOOP_STOP when the body matched empty
   and the repetition therefore has to stop. An ordinary fork, or one closing
   a loop whose body always consumes (`a` is 0, see mark_empty_loops()), has
   no empty iteration to account for and keeps the current key. advance_gen()
   holds every live key below the sentinel. */
#define RE_LOOP_STOP UINT32_MAX

static uint32_t
re_loop_back(pike_state *s, re_inst inst, uint32_t pc, int cap_slot, uint32_t key)
{
  if (inst.offset > pc || !inst.a) return key;
  if (loop_head_seen(s, inst.offset)) {
    return re_iter_counts(s, inst.offset, cap_slot, key) ? key + 1 : RE_LOOP_STOP;
  }
  return key < s->key_max ? key + 1 : key;
}

/* Room for one more branch, once the ones the state holds are all in use.
   Answers as pool_alloc() does, and for the same reason: FALSE is the
   allocator having refused the room, which is the search stopping, and the
   refusal is recorded on the state since the walk that asked for it hands
   nothing back. Kept out of pend_push() because a pattern reaching it at all
   is one written to nest. */
static mrb_bool
pend_grow(pike_state *s)
{
  uint32_t capa = s->pend_capa * 2;
  re_pending *p;
  if (s->pend == s->pend_inline) {
    p = (re_pending*)mrb_malloc_simple(s->mrb, sizeof(re_pending) * capa);
    if (p) memcpy(p, s->pend_inline, sizeof(re_pending) * s->pend_capa);
  }
  else {
    p = (re_pending*)mrb_realloc_simple(s->mrb, s->pend,
                                        sizeof(re_pending) * capa);
  }
  if (!p) {
    s->nomem = TRUE;
    return FALSE;
  }
  s->pend = p;
  s->pend_capa = capa;
  return TRUE;
}

/* Keep a fork's lower-priority branch for the walk to come back to. Inline:
   this stands where the recursive call it replaced stood, in the closure's
   own loop, and a call of its own is what the walk is here to stop making. */
static inline mrb_bool
pend_push(pike_state *s, uint32_t pc, int cap_slot, uint32_t key)
{
  if (s->pend_top == s->pend_capa && !pend_grow(s)) return FALSE;
  re_pending *e = &s->pend[s->pend_top++];
  e->pc = pc;
  e->cap_slot = cap_slot;
  e->key = key;
  return TRUE;
}

/* Add thread following epsilon transitions. `key` is s->gen for the first
   pass over this step's closure and one higher per further pass, and
   visited[pc] holds the key of the pass that last walked pc: a later pass may
   re-walk what an earlier one marked, and no key is ever reused by a later
   step.

   A fork's branches are walked in priority order: the walk carries the
   higher-priority one on and keeps the other on the state's own stack,
   coming back to the newest of them whenever the branch it followed ends.
   That order is the one walking the higher branch in a call of its own gave,
   and a closure now costs one C frame however deeply the forks it walks
   nest: 1,000 nested `(?:...)?` used to need more C stack than a 128 KiB
   build has, and the 4,095 levels the parse depth limit allows more than
   256 KiB. */
static void
add_thread(pike_state *s, re_threadlist *list,
           uint32_t pc, int cap_slot, const char *sp, uint32_t key)
{
  s->pend_top = 0;
  uint32_t seen = 0;  /* the mark the walk found on the pc it is at */

  for (;;) {
    for (;;) {
      /* Both of these end the walk without an answer to hand back: a cut is
         this step having been settled by a higher-priority thread, and a
         refused allocation is the search stopping (see pool_alloc()). */
      if (s->cut || s->nomem) goto leave;
      if (pc >= s->pat->code_len) goto next;
      seen = s->visited[pc];
      if (seen >= key) goto next;
      s->visited[pc] = key;
      if (s->heads && s->heads[pc].slot != RE_NOT_HEAD) {
        /* A loop head: keep what the iteration starts from. */
        s->heads[pc].slot = CAP_IDX(cap_slot);
        s->heads[pc].key = key;
        cap_slot |= RE_CAP_SHARED;
      }

      re_inst inst = s->pat->code[pc];
      switch (inst.op) {
      case RE_JMP:
        /* A backward jump closes a repetition (e*, e{n,}): it returns to the
           RE_SPLIT/RE_SPLITNG head, whose offset is the loop's exit. `a` is set
           only when that body can run empty (see mark_empty_loops()), which is
           the only case with a final empty iteration to account for. */
        if (inst.offset <= pc && inst.a) {
          uint32_t head = inst.offset;
          if (loop_head_seen(s, head)) {
            /* The head was walked at this position, so the iteration that just
               finished consumed nothing. Onigmo stops a repetition on an empty
               iteration and keeps what that iteration captured, so leave the
               loop from here rather than dying on the head's mark: this path
               outranks the exit the head itself queued before the body ran, and
               claims the exit pc first. An iteration that changed a capture's
               state goes round once more instead, in a pass of its own. */
            if (re_iter_counts(s, head, cap_slot, key)) {
              key++;
              pc = head;
              continue;
            }
            pc = s->pat->code[head].offset;
            continue;
          }
          /* The head is unmarked, so this closure resumed inside the body and
             the iteration it just finished is a real one. Run the next
             iteration in a fresh pass, past the marks the resumed tail left. */
          if (key < s->key_max) key++;
          pc = head;
          continue;
        }
        pc = inst.offset;
        continue;

      case RE_SPLIT:
        /* Greedy fork: the fall-through (pc+1) outranks the jump target, the
           same priority order the backtracking engine uses. Follow the
           higher-priority branch first so it claims shared pcs (visited[]) and
           reaches a match before the lower one. Tag the capture slot shared
           for both branches instead of copying eagerly; RE_SAVE copies on
           write if either branch mutates it. */
        {
          uint32_t back = re_loop_back(s, inst, pc, cap_slot, key);
          if (back == RE_LOOP_STOP) { pc++; continue; }
          if (inst.offset < s->pat->code_len && s->visited[inst.offset] < back) {
            if (!s->no_pool) cap_slot |= RE_CAP_SHARED;
            if (!pend_push(s, inst.offset, cap_slot, back)) goto leave;
          }
          pc = pc + 1;
        }
        continue;

      case RE_SPLITNG:
        /* Non-greedy fork: the jump target outranks the fall-through. */
        {
          uint32_t back = re_loop_back(s, inst, pc, cap_slot, key);
          if (back == RE_LOOP_STOP) { pc++; continue; }
          if (pc + 1 < s->pat->code_len && s->visited[pc + 1] < key) {
            if (!s->no_pool) cap_slot |= RE_CAP_SHARED;
            if (!pend_push(s, pc + 1, cap_slot, key)) goto leave;
          }
          pc = inst.offset;
          key = back;
        }
        continue;

      case RE_SAVE:
        /* No test that the position is a character boundary: it is one. A byte
           that spells no character is RE_BYTE and matches only where the subject
           byte stands alone, so no atom stops between two bytes of a character
           and no position a group is recorded at is inside one. The rule used to
           be tested here, on the end of group 0 and then on every slot. */
        if (!s->match_only) {
          int off = (int)(sp - s->str);
          if (s->no_pool) {
            /* Capture-free pattern (ncap == 2): the only RE_SAVE instructions
               are group 0 start (slot 0) and group 0 end (slot 1, immediately
               before RE_MATCH). Carry start offset directly in cap_slot. */
            if (inst.offset == 0) cap_slot = off;
          }
          else {
            int idx = CAP_IDX(cap_slot);
            if (CAP(s, idx)[inst.offset] != off) {
              if (cap_slot & RE_CAP_SHARED) {
                int new_slot;
                if (!pool_copy(s, idx, &new_slot)) goto leave;
                cap_slot = new_slot;
                idx = new_slot;
              }
              CAP(s, idx)[inst.offset] = off;
            }
          }
        }
        pc++;
        continue;

      case RE_BOL:
        /* ^ always matches at a line start (string start or just after a \n);
           Ruby's /m only affects `.`, not the line anchors. \A is RE_BOT. A
           trailing \n does not open a final line, so ^ does not match at the
           very end. */
        if (sp == s->str || (sp != s->str_end && sp[-1] == '\n')) {
          pc++; continue;
        }
        goto next;

      case RE_EOL:
        /* $ always matches at a line end (string end or just before a \n). */
        if (sp == s->str_end || *sp == '\n') {
          pc++; continue;
        }
        goto next;

      case RE_BOT:
        if (sp == s->str) { pc++; continue; }
        goto next;

      case RE_EOT:
        if (sp == s->str_end) { pc++; continue; }
        goto next;

      case RE_EOTNL:
        if (sp == s->str_end || (sp + 1 == s->str_end && *sp == '\n')) { pc++; continue; }
        goto next;

      case RE_WBOUND:
        if (word_boundary_p(s->str, sp, s->str_end, s->binary)) { pc++; continue; }
        goto next;

      case RE_NWBOUND:
        if (!word_boundary_p(s->str, sp, s->str_end, s->binary)) { pc++; continue; }
        goto next;

      case RE_MATCH:
        s->matched = TRUE;
        if (s->result_caps) {
          if (s->no_pool) {
            s->result_caps[0] = cap_slot;
            s->result_caps[1] = (int)(sp - s->str);
          }
          else {
            caps_copy(s->result_caps, CAP(s, CAP_IDX(cap_slot)), s->ncap);
          }
        }
        /* Leftmost-first: this is the highest-priority thread to reach a match
           this step (closures run in priority order), so cut every lower one.
           A surviving higher-priority thread can still match later and override
           this in a subsequent step, which is the correct greedy/longest case. */
        s->cut = TRUE;
        goto leave;

      default:
        break;
      }
      break;
    }

    /* An instruction that consumes holds one thread a step, the first to
       reach it: a later pass arriving there is a path of lower priority,
       which has nothing to add to what the thread already there goes on to
       find. What a further pass is walked for is the instructions no pass
       has reached yet. */
    if (seen < s->gen && list->count < list->capa) {
      re_thread *t = &list->threads[list->count++];
      t->pc = pc;
      t->cap_slot = cap_slot;
      t->sp = sp;
    }

  next:
    /* The branch the walk followed is finished, whether it left a thread
       behind or died on an assertion. What a fork kept is walked newest
       first, which is the order a call of its own gave the higher branch:
       every branch a fork opened below this one has been walked by now. */
    if (s->pend_top == 0) return;
    {
      re_pending *e = &s->pend[--s->pend_top];
      pc = e->pc;
      cap_slot = e->cap_slot;
      key = e->key;
    }
  }

leave:
  /* A cut and a refusal both end the closure whole, the branches kept for
     later included: the cut has nothing lower to add and the refusal has
     nowhere to add it. */
  s->pend_top = 0;
}

/* a pattern with a \K reports its match from where the \K last
   stood, so group 0 takes that start, and the start of the attempt itself,
   which `=~` answers and a search anchored at a position tests, goes into
   the \K's own pair in exchange: re_exec_attempt() reads it there. A \K
   the match never passed leaves group 0 where the attempt began. */
static void
keep_apply(const mrb_regexp_pattern *pat, int *caps)
{
  int k = pat->keep_slot;
  if (!k) return;
  int attempt = caps[0];
  if (caps[k] >= 0) caps[0] = caps[k];
  caps[k] = attempt;
}

/* Whether the closure keeps loop-head records (see re_iter_counts()): only
   a pattern with a group and a repetition whose body can match empty has an
   iteration that consumes nothing and changes a capture. Such an iteration
   goes round once more in a pass of its own, so every nesting level asks
   for two passes where it asked for one, and a pattern nested deeper than
   RE_MAX_PASS leaves room for keeps the stop it had: a pass taken there
   would be one an enclosing loop needs. */
#define RE_HAS_HEADS(pat) ((pat)->num_captures > 0 && (pat)->loop_depth > 0 && \
                           2 * (pat)->loop_depth <= RE_MAX_PASS)
#define RE_PASS_DEPTH(pat) (RE_HAS_HEADS(pat) ? 2 * (pat)->loop_depth : (pat)->loop_depth)

/* Compute tight thread-list capacity from the pattern's consuming instructions.
   Only consuming ops (RE_CHAR/RE_BYTE/RE_ANY/RE_ANY_NL/RE_CLASS/RE_NCLASS) ever
   enqueue into curr/next, and a step's closures leave one thread at each
   however many passes they walk (see add_thread). At a step sp, curr holds
   at most ncons threads carried from sp-1 (or 2 * ncons when multi-byte
   consumers carry a prior lead byte's deferred threads alongside a
   continuation byte's new generation), plus up to ncons threads seeded by
   the new attempt at sp.
   Always >= 1 so empty-match patterns never allocate a 0-length list. */
static int
pike_list_capa(const mrb_regexp_pattern *pat)
{
  uint32_t ncons = 0;
  mrb_bool has_mb = FALSE;
  for (uint32_t i = 0; i < pat->code_len; i++) {
    switch (pat->code[i].op) {
    case RE_CHAR:
    case RE_BYTE:
      ncons++;
      break;
    case RE_ANY:
    case RE_ANY_NL:
    case RE_CLASS:
    case RE_NCLASS:
      ncons++;
      has_mb = TRUE;
      break;
    default:
      break;
    }
  }
  if (ncons == 0) return 1;
  int max_capa = RE_LIST_CAPA(pat->code_len, RE_PASS_DEPTH(pat));
  uint32_t mult = has_mb ? 3 : 2;
  if (ncons > (uint32_t)max_capa / mult) return max_capa;
  int capa = (int)(ncons * mult);
  return capa < max_capa ? capa : max_capa;
}

/* Single-block layout for pike_vm buffers: [t0 (list_capa) | t1 (list_capa) |
   visited (code_len + 1)]. re_thread contains a uint32_t and pointer, so its
   size is always a multiple of sizeof(uint32_t) and visited is naturally aligned. */
mrb_static_assert(sizeof(re_thread) % sizeof(uint32_t) == 0,
                  "re_thread size must keep trailing uint32_t[] aligned");


static void*
pike_vm_block_alloc(mrb_state *mrb, const mrb_regexp_pattern *pat, int list_capa)
{
  uint32_t code_len = pat->code_len;
  size_t vsize = sizeof(uint32_t) * ((size_t)code_len + 1);
  size_t hsize = RE_HAS_HEADS(pat) ? sizeof(re_head_rec) * (size_t)code_len : 0;
  if ((size_t)list_capa > (SIZE_MAX - vsize - hsize) / (2 * sizeof(re_thread))) {
    return NULL;
  }
  size_t tbytes = 2 * sizeof(re_thread) * (size_t)list_capa;
  void *blk = mrb_malloc_simple(mrb, tbytes + vsize + hsize);
  if (!blk) return NULL;
  memset((char*)blk + tbytes, 0, vsize);
  if (hsize) {
    /* A head is a pc a repetition whose body can match empty loops back
       to: the e* fork a closing jump names, or the body start the fork
       closing e+ names. */
    re_head_rec *heads = (re_head_rec*)((char*)blk + tbytes + vsize);
    for (uint32_t i = 0; i < code_len; i++) heads[i].slot = RE_NOT_HEAD;
    for (uint32_t i = 0; i < code_len; i++) {
      re_inst inst = pat->code[i];
      if ((inst.op == RE_JMP || inst.op == RE_SPLIT || inst.op == RE_SPLITNG) &&
          inst.a && inst.offset <= i) {
        heads[inst.offset].slot = -1;
        heads[inst.offset].key = 0;
      }
    }
  }
  return blk;
}

static inline void
pike_vm_block_split(void *blk, const mrb_regexp_pattern *pat, int list_capa,
                    re_thread **t0, re_thread **t1, uint32_t **visited,
                    re_head_rec **heads)
{
  re_thread *base = (re_thread*)blk;
  *t0 = base;
  *t1 = base + list_capa;
  *visited = (uint32_t*)(base + 2 * (size_t)list_capa);
  *heads = RE_HAS_HEADS(pat) ? (re_head_rec*)(*visited + pat->code_len + 1) : NULL;
}

/* The cached VM state is allocated at the pattern's first pike_vm search
   rather than at compile time. Most compiled Regexp literals are never
   searched, or run on the literal or backtracking paths and never read this
   state; a long alternation's thread lists can otherwise hold megabytes
   unused. A refusal leaves the cache NULL, and the search stops with RE_NOMEM. */
static mrb_bool
cache_alloc(mrb_state *mrb, mrb_regexp_pattern *mpat, int list_capa)
{
  void *blk = pike_vm_block_alloc(mrb, mpat, list_capa);
  if (!blk) return FALSE;
  mpat->cached_gen = 0;
  mpat->cached_list_capa = list_capa;
  mpat->cached_vm = blk;
  return TRUE;
}

static int
pike_vm(mrb_state *mrb, const mrb_regexp_pattern *pat,
        const char *str, mrb_int len, mrb_int start, mrb_int start_limit,
        int *captures, int captures_size, mrb_bool binary, const char *req_pos)
{
  const char *start_cap = str + start_limit;
  const char *sp = str + start;
  const char *str_end = str + len;
  /* \A: no position past the string start can begin a match, which is what
     start_cap already bounds, so the anchor costs the scan loop nothing. */
  if (pat->anchor == RE_ANCHOR_BOT) start_cap = str;
  int ncap = pat->num_captures * 2;
  if (ncap == 0) ncap = 2;
  int nvis = ncap;  /* the slots the caller is answered; a \K's pair is past them */
  if (pat->keep_slot) ncap += 2;

  /* Use cached VM state if available (avoids malloc per call). Whether this
     search may have it is decided here, since it decides what there is left
     to allocate; the claim itself is made below, once nothing is left to
     ask for. */
  mrb_regexp_pattern *mpat = (mrb_regexp_pattern*)pat;  /* for cache_in_use flag */
  mrb_bool use_cache = !mpat->cache_in_use;
  int list_capa = mpat->cached_vm ? mpat->cached_list_capa : pike_list_capa(pat);

  mrb_bool match_only = (captures == NULL || captures_size == 0);
  mrb_bool no_pool = match_only || (ncap == 2);

  pike_state s;
  s.mrb = mrb;
  s.pat = pat;
  s.ncap = ncap;
  s.str = str;
  s.str_end = str_end;
  s.matched = FALSE;
  s.match_only = match_only;
  s.no_pool = no_pool;
  s.binary = binary;
  s.cut = FALSE;
  s.nomem = FALSE;
  s.pass_span = RE_PASS_SPAN(RE_PASS_DEPTH(pat));
  s.gen = 0;
  s.key_max = s.pass_span - 1;
  s.pend = s.pend_inline;
  s.pend_top = 0;
  s.pend_capa = RE_PEND_INLINE;

  /* Everything this search holds is given back by one epilogue below, which
     an allocator that raises would jump past: what had been taken by then
     would be leaked, and the cache claim made after it would stand for the
     rest of the pattern's life, since nothing but that epilogue clears it.
     The allocator that answers NULL is what lets a refusal be the search's
     own answer (RE_NOMEM) and leave by the same exit as every other one.
     What was not taken is left NULL, which the epilogue frees as readily. */
  size_t vsize = sizeof(uint32_t) * ((size_t)pat->code_len + 1);
  s.pool_next = 0;
  s.result_caps = NULL;
  if (no_pool) {
    s.pool_capa = 0;
    s.cap_pool = s.pool_inline;
  }
  else {
    int inline_capa = RE_POOL_INLINE / ncap;
    s.pool_capa = list_capa * 2;
    /* What the state holds inline is where the pool starts whenever a handful
       of slots fit there, even if the program could ask for more: a search
       holds a slot per live thread, which is a few for most patterns on most
       subjects, and pool_grow() moves the pool to the heap the step it needs
       more. Starting it on the heap at its largest size cost every search an
       allocation, which a short subject spent more time on than on matching.
       Always give an inline pool its full available RE_POOL_INLINE / ncap
       capacity so a tighter list_capa does not trigger premature heap growth. */
    if (inline_capa >= 4 || (size_t)s.pool_capa * ncap <= RE_POOL_INLINE) {
      s.pool_capa = inline_capa;
      s.cap_pool = s.pool_inline;
    }
    else {
      s.cap_pool = (int*)mrb_malloc_simple(mrb, sizeof(int) * s.pool_capa * ncap);
    }
  }
  if (!match_only) {
    if (ncap <= RE_RESULT_INLINE) s.result_caps = s.result_inline;
    else s.result_caps = (int*)mrb_malloc_simple(mrb, sizeof(int) * ncap);
  }
  if (!s.cap_pool || (!match_only && !s.result_caps)) s.nomem = TRUE;
  else if (s.result_caps) memset(s.result_caps, -1, sizeof(int) * ncap);

  re_threadlist curr, next;
  void *temp_vm = NULL;
  s.visited = NULL;
  s.heads = NULL;
  curr.threads = next.threads = NULL;
  curr.capa = next.capa = 0;
  curr.count = next.count = 0;
  if (s.nomem) {
    /* The search is over before it starts; there is nothing left to take. */
  }
  else {
    /* The first search to hold the cache takes it; see cache_alloc(). */
    if (use_cache && !mpat->cached_vm && !cache_alloc(mrb, mpat, list_capa)) {
      use_cache = FALSE;
      s.nomem = TRUE;
    }
    if (use_cache) {
      /* The marks the searches before this one left are all below the key the
         last of them reached, so going on from there reads every one of them
         as unmarked without clearing them: a short search would otherwise
         spend more on the clearing than on the program. advance_gen() clears
         them once the keys come near the top. */
      pike_vm_block_split(mpat->cached_vm, pat, mpat->cached_list_capa,
                          &curr.threads, &next.threads, &s.visited, &s.heads);
      s.gen = mpat->cached_gen;
      /* A search that ends before its first step, every position skipped,
         never runs advance_gen() and still hands its whole key range on, so a
         run of them climbs to the top without the clearing done there; the
         range would then wrap below the marks an earlier search left, and
         those would read as visited. Clear them here as advance_gen() does. */
      if (s.gen > UINT32_MAX - 2 * s.pass_span) {
        memset(s.visited, 0, vsize);
        s.gen = 0;
      }
      s.key_max = s.gen + s.pass_span - 1;
      curr.capa = next.capa = mpat->cached_list_capa;
    }
    else if (!s.nomem) {
      temp_vm = pike_vm_block_alloc(mrb, pat, list_capa);
      if (!temp_vm) {
        s.nomem = TRUE;
      }
      else {
        pike_vm_block_split(temp_vm, pat, list_capa,
                            &curr.threads, &next.threads, &s.visited, &s.heads);
        curr.capa = next.capa = list_capa;
      }
    }
  }

  /* Claim the cache last. The claim is on the pattern, which outlives the
     search, so it may not be made where something between it and the
     epilogue could leave without reaching the epilogue, which is what every
     allocation above could do until it stopped raising. A search that
     was refused the memory to run never claims it and never used it, so it
     is not the one to release it either. */
  if (s.nomem) use_cache = FALSE;
  else if (use_cache) mpat->cache_in_use = TRUE;
  /* Without captures to tell an iteration by, no record is read. */
  if (no_pool) s.heads = NULL;

  const char *eol = NULL;  /* see skip_to_end_window() */
  re_fb_scan fb;  /* see fb_scan_next() */
  RE_FB_SCAN_INIT(fb);
  mrb_bool has_prefilter = (pat->required_len > 0 || pat->end_anchor != RE_END_NONE ||
                            pat->anchor != RE_ANCHOR_NONE || pat->prefix_len > 0 ||
                            pat->has_first_bytes);
  for (; !s.nomem && sp <= str_end; sp++) {
    /* Past the last position a match may start at, only the threads already
       running can still answer; once they are gone nothing can. */
    if (!s.matched && sp > start_cap && curr.count == 0) break;
    if (!s.matched && sp <= start_cap) {
      /* Skip ahead when no active threads */
      if (curr.count == 0 && has_prefilter) {
        const char *skip = skip_to_candidate(pat, str, sp, str_end,
                                             start_cap, &eol, &req_pos, &fb);
        if (!skip) break;
        sp = skip;
      }
      /* Don't seed a new match attempt inside a character. Its interior is
         not a char boundary, and starting a thread there mis-decodes the
         char (e.g. a class match on a stray 0x82 instead of the leader's
         full codepoint). A byte that no lead byte reaches belongs to no
         character and is a boundary of its own.
         Threads seeded earlier are still stepped at this position, so the
         test guards the seeding alone and never skips the iteration. */
      if (s.binary || sp >= str_end ||
          !mrb_re_char_interior_p(str, sp, str_end)) {
        int slot = -1;
        if (!no_pool) {
          if (!pool_alloc(&s, &slot)) break;
          caps_clear(CAP(&s, slot), ncap);
        }
        advance_gen(&s);
        s.cut = FALSE;
        add_thread(&s, &curr, 0, slot, sp, s.gen);
        if (s.nomem) break;
        if (s.matched && curr.count == 0) break;
      }
    }

    if (sp >= str_end) break;

    /* Every live slot is a thread's, and a match keeps what it found in
       result_caps rather than in the pool (see RE_MATCH in add_thread), so a
       step with no threads left holds no slot either and the pool goes back
       to the front. Reclaiming only where there was something to renumber
       would leave the slot each dead attempt took: a run of positions where
       nothing survives climbs the pool by one a position, and a search over
       a long enough subject asks the allocator for memory in proportion to
       the subject rather than to the pattern.

       Where threads live, the slots the steps before handed out pile up
       behind them, the dead ones among them, and the pool is compacted once
       they fill half of it rather than at every step: compacting is a copy
       of every live thread's slots, which at every step cost more than the
       step's own work on a short pattern. Half is what leaves the step that
       follows room for as many slots again without growing. */
    if (curr.count == 0) {
      if (!no_pool) s.pool_next = 0;
      continue;
    }
    if (!no_pool && s.pool_next > s.pool_capa / 2) {
      /* Renumber each live thread's capture slot to its list index (unshared)
         so the pool can be reset to curr.count. Stage the copies through
         freshly allocated tail slots first: writing straight to CAP(i) would
         clobber a low slot that a later thread (index j > i) still needs to
         read whenever the slot assignment is a non-identity permutation --
         which happens once alternation reorders threads relative to their slot
         numbers. Tail slots are disjoint from every source slot; memmove
         handles the final block copy safely even when COW sharing lets
         curr.count exceed base. */
      int base = s.pool_next;
      for (int i = 0; i < curr.count; i++) {
        int dst;
        if (!pool_alloc(&s, &dst)) break;
        caps_copy(CAP(&s, dst), CAP(&s, CAP_IDX(curr.threads[i].cap_slot)), ncap);
        curr.threads[i].cap_slot = i;
      }
      /* Leave before the block copy rather than after it: the staging slots
         it reads from are the ones the loop above was refused, and `base` is
         past the end of the pool without them. */
      if (s.nomem) break;
      memmove(&s.cap_pool[0], &s.cap_pool[base * ncap],
              sizeof(int) * ncap * curr.count);
      s.pool_next = curr.count;
    }

    advance_gen(&s);
    s.cut = FALSE;
    next.count = 0;

    int ch = (uint8_t)*sp;
    int advance = 1;
    uint32_t curr_cp = mrb_re_decode_char(sp, str_end, &advance, s.binary);
    /* A non-ASCII byte that stands alone is a byte, not the character its
       number spells: every byte of a byte-indexed subject, and a byte that
       starts no whole character in a decoded one. */
    mrb_bool curr_raw = (advance == 1 && ch >= 0x80);

    for (int i = 0; i < curr.count; i++) {
      re_thread *th = &curr.threads[i];
      if (th->pc >= pat->code_len) continue;
      /* A thread enqueued at sp+advance (RE_CLASS over a multi-byte
         char) waits in the list until the byte-stepped outer sp catches
         up to its own sp. Until then, carry it forward to next
         iteration's curr unchanged. */
      if (th->sp != sp) {
        if (next.count < next.capa) {
          next.threads[next.count++] = *th;
        }
        continue;
      }

      /* A thread that consumes hands its capture slot (or match start offset
         when no_pool is set) on to what it becomes at the next position.
         Under COW sharing, forked threads carry RE_CAP_SHARED on their slot
         and RE_SAVE copies lazily only before mutating a shared slot; an
         unshared slot is owned solely by this thread and written in place. */
      re_inst inst = pat->code[th->pc];
      switch (inst.op) {
      case RE_CHAR:
        if (ch == inst.a) {
          add_thread(&s, &next, th->pc + 1, th->cap_slot, sp + 1, s.gen);
        }
        break;

      case RE_BYTE:
        /* A byte that spells no character matches only where the subject byte
           spells none either: inside a character the byte belongs to that
           character (see RE_BYTE). `curr_raw` is that question already asked
           for the class path, and a byte-indexed subject answers it for every
           byte, which is where this is RE_CHAR. */
        if (ch == inst.a && curr_raw) {
          add_thread(&s, &next, th->pc + 1, th->cap_slot, sp + 1, s.gen);
        }
        break;

      case RE_ANY:
        if (ch != '\n') {
          add_thread(&s, &next, th->pc + 1, th->cap_slot, sp + advance, s.gen);
        }
        break;

      case RE_ANY_NL:
        add_thread(&s, &next, th->pc + 1, th->cap_slot, sp + advance, s.gen);
        break;

      case RE_CLASS:
        if (class_match(&pat->classes[inst.offset], curr_cp, curr_raw)) {
          add_thread(&s, &next, th->pc + 1, th->cap_slot, sp + advance, s.gen);
        }
        break;

      case RE_NCLASS:
        if (!class_match(&pat->classes[inst.offset], curr_cp, curr_raw)) {
          add_thread(&s, &next, th->pc + 1, th->cap_slot, sp + advance, s.gen);
        }
        break;

      default:
        break;
      }

      /* A higher-priority thread reached a match while building `next`; the
         remaining (lower-priority) threads in `curr` are cut for this step.
         A refused allocation stops the whole search rather than this step,
         and the loop above reads it as its own end. */
      if (s.cut || s.nomem) break;
    }

    /* swap curr and next */
    {
      re_threadlist tmp = curr;
      curr = next;
      next = tmp;
    }

    if (s.matched && curr.count == 0) break;
  }

  int ret = 0;
  if (s.nomem) {
    /* The allocator had nothing left for a buffer this search needed. It is
       told apart from a limit all the way out to the caller for the reason
       backtrack_exec() gives: what it asks for is not a knob turned up. */
    ret = RE_NOMEM;
  }
  else if (s.matched) {
    if (captures && s.result_caps) {
      keep_apply(pat, s.result_caps);
      int copy = ncap < captures_size ? ncap : captures_size;
      memcpy(captures, s.result_caps, sizeof(int) * copy);
    }
    ret = nvis;
  }

  if (use_cache) {
    mpat->cached_gen = s.key_max;
    mpat->cache_in_use = FALSE;
  }
  else {
    mrb_free(mrb, temp_vm);
  }
  if (s.cap_pool != s.pool_inline) mrb_free(mrb, s.cap_pool);
  if (s.result_caps != s.result_inline) mrb_free(mrb, s.result_caps);
  if (s.pend != s.pend_inline) mrb_free(mrb, s.pend);

  return ret;
}

/*
 * Where a lookbehind branch starts matching from: sp rewound by the byte
 * count the RE_LB_WIDTH at its head carries for a binary subject, and
 * otherwise by the character count beside it. The backward walk steps over
 * continuation bytes with mrb_re_char_interior_p(), which keeps it on the
 * boundaries the forward decode uses, broken input included. Returns NULL
 * when the text before sp runs out first.
 */
static const char*
lookbehind_start(const char *str, const char *str_end, const char *sp,
                 uint16_t width, mrb_bool binary)
{
  if (binary) {
    int lb_len = RE_LB_BYTES(width);
    return (sp - str < lb_len) ? NULL : sp - lb_len;
  }
  int nchars = RE_LB_CHARS(width);
  while (nchars > 0) {
    if (sp <= str) return NULL;
    sp--;
    while (sp > str && mrb_re_char_interior_p(str, sp, str_end)) sp--;
    nchars--;
  }
  return sp;
}

/* What one bt_match() call answers. BT_MATCH is the search having reached
   RE_MATCH, BT_FAIL is every alternative it held having been tried, BT_LIMIT
   is the search giving up at one of the limits before it had either, and
   BT_NOMEM is the allocator having refused the state it needed. Neither of
   the last two says anything about the text, so neither is read as a branch
   having failed and answered from the alternatives left: that would be
   answering a smaller question with whatever they produce: a shorter match, a
   later one or none, told from the real answer by nothing. backtrack_exec()
   stops the whole search at either (see there), and tells the two apart
   there, since what a limit asks of the build is that MRB_REGEXP_STACK_LIMIT
   be turned up, which is the worst thing it could do about an allocator that
   had nothing left to give.

   BT_OK is not one of bt_match()'s answers. It is what bt_push(), bt_log()
   and bt_iter_begin() answer when there is nothing to hand up, so that what
   they answer otherwise is bt_match()'s answer as it stands. */
#define BT_FAIL 0
#define BT_MATCH 1
#define BT_LIMIT 2
#define BT_NOMEM 3
#define BT_OK 4

/* What taking a choice point does beyond resuming where it points. */
enum re_cp_kind {
  RE_CP_FORK,   /* nothing: a branch the search has not tried yet */
  RE_CP_ITER,   /* the branch begins an iteration of the loop its `group`
                   keys, whose record is written when the branch is taken
                   rather than when it was pushed (see bt_iter_begin()) */
  RE_CP_BARRIER,/* not a branch at all: where the group its `group` names was
                   entered. Reaching it while backtracking is that group
                   failing, so it resumes nothing and the search goes on
                   popping; its end drops it and everything above it, which is
                   how an atomic group and a positive lookaround cut (see
                   RE_ATOMIC_END and RE_LOOK_END). */
  RE_CP_NEG,    /* the barrier of a negative lookaround, which is both: its
                   sub-pattern running out of alternatives is the assertion
                   holding, so reaching it resumes the text after the
                   lookaround, at the sp and pc it holds. */
  RE_CP_CALL,   /* not a branch: a call frame, pushed where RE_CALL entered a
                   group's body. `pc` is where the body's RE_RETURN goes on
                   and `sp` is where the input stood, which is where the
                   invocation's capture opens; `group` is the group, for the
                   assert alone. Living on this stack is what makes a call
                   backtrack-safe with no bookkeeping: a failure that goes
                   back past the call pops the frame with everything above
                   it, and MRB_REGEXP_STACK_LIMIT bounds the call depth by
                   bounding the frames. */
  RE_CP_ABSENT, /* not a branch: the state one absent repeater's scan runs
                   on. `sp` is where the absent began. `pc` is how far it may
                   still reach as an offset into the subject: the whole of
                   what stands after it until a match of the body says
                   otherwise, and below `sp` once the body has matched empty
                   where the absent began, which is the absent matching
                   nothing anywhere. `group` is the end of the subject the
                   text around it runs against, put back when the scan ends.
                   RE_ABSENT pops it at the head of each round and pushes it
                   back for the next, so the scan's state is backtracking
                   state like any other and a failure that goes back past the
                   absent drops it. Reaching it while backtracking resumes
                   nothing: there is no round left to try. */
  RE_CP_ABSENT_ITER, /* the round after the one now running, pushed directly
                        above the state it belongs to: the body failing at
                        this position is the scan going on at the next.
                        RE_ABSENT_END takes it by hand once the body has
                        matched, which is what drops the alternatives the
                        body left rather than trying them. */
  RE_CP_ABSENT_BACK, /* the ends an absent repeater has not answered with
                        yet: `sp` is the next one and `group` is where the
                        absent began, which is the last. Taking one pushes
                        the one below it, so a scan of any length leaves one
                        choice point behind rather than one per position. */
  RE_CP_RET     /* not a branch either: the mark RE_RETURN leaves in place of
                   popping the frame it answered, which backtracking may
                   still need. The next RE_RETURN's downward scan counts
                   these against the frames it passes, so each return pairs
                   with the innermost frame no return has answered yet, as
                   Onigmo's STACK_RETURN counts its STK_RETURN marks. */
};

/* Entries each of the backtracker's two stacks holds in the state before it
   asks the allocator for room, and the ints of capture slots and iteration
   records it holds there: a search of a short pattern that holds little
   state allocates nothing, where one per search was what a short subject
   spent most of its time on. */
#define RE_BT_INLINE 32
#define RE_BT_CAPS_INLINE 160

/* A choice point: an alternative the search has not tried yet, as where the
   input stood (`sp`), which instruction takes the alternative (`pc`) and how
   tall the undo log was when it was pushed (`undo_top`). Backtracking pops
   one, takes back every write logged above its `undo_top` and goes on from
   its `sp` and `pc`. A fork costs one of these rather than the C frame the
   engine used to recurse into, so the C stack a search spends is the one
   bt_match() call it makes, whatever the subject: the state that grows is
   this stack, on the heap.

   MRB_REGEXP_STACK_LIMIT is what bounds it (see there and bt_room()). */
typedef struct {
  const char *sp;
  uint32_t pc;
  uint32_t undo_top;
  uint32_t group;   /* what `kind` names, where it names something */
  int pass;         /* the pass it was pushed in, which is the pass the
                       branch it holds runs in; for a lookaround's barrier
                       that is the pass the lookaround was entered from, and
                       the sub-pattern above it runs in one of its own */
  uint8_t kind;
} re_cpoint;

/* An undo record: one write the search must be able to take back, as the slot
   written and what stood in it. The records are a stack of their own beside
   the choice points rather than a field in them, because what a cut does to
   each differs: the captures a positive lookaround or an atomic group wrote
   outlive it, so its cut drops the choice points above the barrier and leaves
   the undo log alone, while a negative lookaround, whose captures do not
   outlive it, unwinds both. One mixed stack could not truncate at all: it
   would have to walk the region above the barrier and keep the undo records
   while dropping the choice points. */
typedef struct {
  int *slot;
  int old;
} re_undo;

/* Everything one backtrack_exec() call carries: the pattern, the subject,
   the capture slots being written, the step count, the iteration records and
   the two stacks the backtracking state stands on. What the search itself
   holds between instructions is only its position and its pc. */
typedef struct {
  mrb_state *mrb;
  const mrb_regexp_pattern *pat;
  const char *str;
  const char *str_end;
  int *captures;
  int ncap;
  int steps;
  int step_limit;  /* see backtrack_exec() */
  /* Per pc, the offset the loop that pc keys was entered at, or -1 while
     none is running; what a record means is what its pc is. For the edge of
     a repetition whose body can match empty it is where the running
     iteration began: such a repetition has to stop once an iteration ends
     where it began, or it would go round at the same position until a limit
     refused it and answer with whatever the alternatives left inside the
     limit produce. Onigmo stops it with a null check around the body; this
     array is that check's memory. The pc that keys a loop is its marked head
     for e* (the SPLIT/SPLITNG whose offset is the exit; the JMP closing the
     body reads the record) and its marked back edge for e+ (the
     SPLIT/SPLITNG at the end of the body, which both writes and reads it);
     see mark_empty_loops(). */
  int *entered_at;
  /* Per pc, the pass that wrote entered_at[pc]. A pass is one run of a
     lookaround's sub-pattern, numbered from `pass_seq` so that no two runs
     of one start position's attempt share one, and 0 is the pattern outside
     every lookaround; `pass` is the one the search is in. A record is read
     as the running iteration's only by the pass that wrote it: what a
     positive lookaround captured outlives it, and so do the records of the
     loops inside it, the undo log not unwinding at its end, so a repetition
     around the lookaround re-enters the sub-pattern with the records of the
     run before still live. The first iteration of an e+, which reads its
     record without having written it, would take one of those for its own
     where the positions coincide: `(?=(b|)+)+` on "b" re-enters at 0 while
     the run before left 1 for `(b|)+`, and its first iteration, ending at
     1, would stop there with "b" captured, where a fresh pass goes round
     once more and leaves "". */
  int *entered_in;
  /* Per pc, a signature of each capture group's state (unmatched / non-empty /
     empty) when the iteration that entered_at[pc] names began. An iteration
     that ended where it began is empty only if the states are what they were
     then (see ITER_EMPTY). */
  int *entered_sig;
  int pass;
  int pass_seq;
  mrb_bool binary;
  const char *gpos;   /* where this search started, for \G (RE_GPOS) */
  /* The choice points not yet tried and the writes not yet taken back. Both
     start in the state itself and move to the heap once a search outgrows
     what it holds there (see bt_grow()), so a search that holds little of
     either asks the allocator for nothing: a fork is a choice point, and a
     capture or an iteration record is an undo record. */
  re_cpoint *cp;
  uint32_t cp_top;
  uint32_t cp_capa;
  re_undo *undo;
  uint32_t undo_top;
  uint32_t undo_capa;
  re_cpoint cp_inline[RE_BT_INLINE];
  re_undo undo_inline[RE_BT_INLINE];
} bt_state;

/* Signature of every capture group's state (0 = unmatched, 1 = non-empty,
   2 = empty), hashed with FNV-1a. Hashing the 3-valued state rather than raw
   offsets avoids oscillation when a lookahead writes different non-empty spans
   into the same group at a fixed position, while still noticing unmatched ->
   empty, non-empty -> empty, and unmatched -> non-empty transitions. */
static int
bt_caps_sig(const bt_state *m)
{
  uint32_t h = 2166136261u;
  for (int i = 2; i + 1 < m->ncap; i += 2) {
    int s = m->captures[i], e = m->captures[i + 1];
    uint32_t st = (s < 0 || e < 0) ? 0u : (s == e ? 2u : 1u);
    h = (h ^ st) * 16777619u;
  }
  return (int)h;
}

/* Whether the loop `key` keys is at the end of an iteration that began at
   sp and left every capture group in the state it found it in: the record is
   this pass's, names sp, and holds the same signature. An iteration that
   consumed nothing but changed a capture's state (e.g. setting an empty group
   in `(a|\2b|())*` or `(a|\2b|(c?))*`) is not empty, matching Onigmo's
   NULL_CHECK_MEMST; the next iteration leaves the states unchanged and stops. */
#define ITER_EMPTY(m, key, sp) \
  ((m)->entered_at[key] == (int)((sp) - (m)->str) && (m)->entered_in[key] == (m)->pass && \
   (m)->entered_sig[key] == bt_caps_sig(m))

/* Whether the search may hold one more entry of backtracking state.
   MRB_REGEXP_STACK_LIMIT counts the two stacks together: a choice point and
   an undo record each stand for a branch or a write the search is still able
   to take back, and bounding their sum is what bounds the state one search
   holds. */
static mrb_bool
bt_room(const bt_state *m)
{
  return m->cp_top + m->undo_top < (uint32_t)MRB_REGEXP_STACK_LIMIT;
}

/* What a full stack grows to. Doubling is what makes a push amortised
   constant; the ceiling is what makes MRB_REGEXP_STACK_LIMIT a bound on the
   memory a search asks for and not only on the entries it holds at once,
   since a stack keeps its capacity for the rest of the search and the two of
   them reach their high-water marks at different times. A stack is grown only
   where bt_room() has just passed, so its height is below the limit and the
   ceiling always leaves room for the entry being pushed. */
static uint32_t
bt_grow_capa(uint32_t capa)
{
  capa = capa ? capa * 2 : 16;
  return capa < (uint32_t)MRB_REGEXP_STACK_LIMIT ? capa : (uint32_t)MRB_REGEXP_STACK_LIMIT;
}

/* Grow one of the two stacks, whose entries are `size` bytes, from `capa`
   entries to bt_grow_capa()'s answer. The first growth moves it off the
   state, taking what it holds; NULL is the allocator having refused, which
   leaves the stack as it was. */
static void*
bt_grow(bt_state *m, void *arr, const void *inline_arr, uint32_t *capa, size_t size)
{
  uint32_t n = bt_grow_capa(*capa);
  void *p;
  if (arr == inline_arr) {
    p = mrb_malloc_simple(m->mrb, size * n);
    if (p) memcpy(p, arr, size * *capa);
  }
  else {
    p = mrb_realloc_simple(m->mrb, arr, size * n);
  }
  if (p) *capa = n;
  return p;
}

/* Push a choice point. BT_OK is the push having happened, and anything else
   is the search stopping, to be handed up as the frame's answer: BT_LIMIT
   where the stack limit refuses the entry, BT_NOMEM where the allocator
   refuses the memory for it. Growing with mrb_realloc_simple() rather than
   mrb_realloc() is what lets a refusal be an answer at all, a raising
   allocator longjmping past the mrb_free() in backtrack_exec(). */
static int
bt_push(bt_state *m, const char *sp, uint32_t pc, uint8_t kind, uint32_t group)
{
  if (!bt_room(m)) return BT_LIMIT;
  if (m->cp_top == m->cp_capa) {
    re_cpoint *p = (re_cpoint*)bt_grow(m, m->cp, m->cp_inline, &m->cp_capa, sizeof(re_cpoint));
    if (!p) return BT_NOMEM;
    m->cp = p;
  }
  re_cpoint *c = &m->cp[m->cp_top++];
  c->sp = sp;
  c->pc = pc;
  c->undo_top = m->undo_top;
  c->group = group;
  c->pass = m->pass;
  c->kind = kind;
  return BT_OK;
}

/* Write `val` into `slot`, logging what stood there so that backtracking
   past this point puts it back. The answer is bt_push()'s, and means what it
   means there: BT_OK is the write having gone through, and BT_LIMIT or
   BT_NOMEM is the search stopping, for the same two reasons and told apart
   for the same one.

   A write of the value already there leaves nothing to put back, so it is not
   logged. What MRB_REGEXP_STACK_LIMIT counts is then the state a search would
   have to restore rather than the calls it made, and a search at the limit
   goes on through such a write rather than stopping at one that would have
   restored nothing. */
static int
bt_log(bt_state *m, int *slot, int val)
{
  if (*slot == val) return BT_OK;
  if (!bt_room(m)) return BT_LIMIT;
  if (m->undo_top == m->undo_capa) {
    re_undo *p = (re_undo*)bt_grow(m, m->undo, m->undo_inline, &m->undo_capa, sizeof(re_undo));
    if (!p) return BT_NOMEM;
    m->undo = p;
  }
  re_undo *u = &m->undo[m->undo_top++];
  u->slot = slot;
  u->old = *slot;
  *slot = val;
  return BT_OK;
}

/* Take back every write logged above `top`. */
static void
bt_undo_to(bt_state *m, uint32_t top)
{
  while (m->undo_top > top) {
    re_undo *u = &m->undo[--m->undo_top];
    *u->slot = u->old;
  }
}

/* Where the group `group` was entered, as an index into the choice point
   stack. Barriers nest and a group's end runs while its own is the innermost
   still standing, so the walk down from the top is over what that end is
   about to drop in any case. FALSE is a group's end reached without its
   opener, which a compiled pattern does not hold; the search reads it as a
   failure rather than trusting an index. */
static mrb_bool
bt_barrier_find(const bt_state *m, uint32_t group, uint32_t *idx)
{
  uint32_t i = m->cp_top;
  while (i > 0) {
    i--;
    if ((m->cp[i].kind == RE_CP_BARRIER || m->cp[i].kind == RE_CP_NEG) &&
        m->cp[i].group == group) {
      *idx = i;
      return TRUE;
    }
  }
  return FALSE;
}

/* Record that an iteration of the loop `key` keys begins at sp, so that the
   edge closing the body can tell an iteration that matched empty. The two
   records go on the undo log, so that backtracking out of an iteration puts
   back the record of the one it lands in; the branch that begins an
   iteration is written this way rather than in place when it is taken, so
   that there is one place that writes them. They go through bt_log() like
   any other write, so an iteration that begins where the record already
   says, in the pass it already names, spends nothing on saying so again. */
static int
bt_iter_begin(bt_state *m, uint32_t key, const char *sp)
{
  int r = bt_log(m, &m->entered_at[key], (int)(sp - m->str));
  if (r == BT_OK) r = bt_log(m, &m->entered_in[key], m->pass);
  return r != BT_OK ? r : bt_log(m, &m->entered_sig[key], bt_caps_sig(m));
}

/*
 * Backtracking engine for patterns with backreferences.
 *
 * A fork pushes a choice point and goes on with its first branch; a failure
 * pops one and goes on with the alternative it holds, taking back the writes
 * logged since it was pushed. The whole of a search is this one loop, so what
 * it costs the C stack is one call however long the subject is and however
 * deep the pattern nests; what grows instead are the two stacks on the heap,
 * which MRB_REGEXP_STACK_LIMIT bounds.
 *
 * Step-limited to prevent ReDoS.
 */
static int
bt_match(bt_state *m, const char *sp, uint32_t pc)
{
  const mrb_regexp_pattern *pat = m->pat;
  const char *str = m->str;
  /* Where the subject ends, which is where it really ends except while the
     body of an absent repeater runs: there it is the furthest the absent may
     still reach, since a run of text the absent could never take is one the
     body has no business reading. The whole of the search reads it, an
     assertion as much as a literal, so `\z` inside such a body holds where
     the scan stops rather than where the string does, which is CRuby's
     answer: Onigmo keeps the reach in the same `end` the rest of its
     executor measures against. RE_ABSENT puts it back at the head of every
     round. */
  const char *str_end = m->str_end;
  int *captures = m->captures;
  int ncap = m->ncap;
  mrb_bool binary = m->binary;
  /* What an operation on the stacks answers, which is this call's answer
     wherever it is not BT_OK. Outside the loop so that no `goto fail`
     crosses an initialization: a C++ build refuses a jump that does. */
  int r;
  re_inst inst;

  for (;;) {
    if (pc >= pat->code_len) goto fail;
    if (++m->steps > m->step_limit) return BT_LIMIT;

    inst = pat->code[pc];
    switch (inst.op) {
    case RE_CHAR:
      if (sp >= str_end || (uint8_t)*sp != inst.a) goto fail;
      sp++; pc++;
      break;

    case RE_BYTE:
      /* see the Pike VM case */
      if (sp >= str_end || (uint8_t)*sp != inst.a) goto fail;
      if (!binary && mrb_re_charlen(sp, str_end, FALSE) != 1) goto fail;
      sp++; pc++;
      break;

    case RE_ANY:
      if (sp >= str_end || *sp == '\n') goto fail;
      sp += mrb_re_charlen(sp, str_end, binary); pc++;
      break;

    case RE_ANY_NL:
      if (sp >= str_end) goto fail;
      sp += mrb_re_charlen(sp, str_end, binary); pc++;
      break;

    case RE_CLASS:
      if (sp >= str_end) goto fail;
      {
        int dlen = 0;
        uint32_t cp_ = mrb_re_decode_char(sp, str_end, &dlen, binary);
        mrb_bool raw = (dlen == 1 && (uint8_t)*sp >= 0x80);
        if (!class_match(&pat->classes[inst.offset], cp_, raw)) goto fail;
        sp += dlen;
      }
      pc++;
      break;

    case RE_NCLASS:
      if (sp >= str_end) goto fail;
      {
        int dlen = 0;
        uint32_t cp_ = mrb_re_decode_char(sp, str_end, &dlen, binary);
        mrb_bool raw = (dlen == 1 && (uint8_t)*sp >= 0x80);
        if (class_match(&pat->classes[inst.offset], cp_, raw)) goto fail;
        sp += dlen;
      }
      pc++;
      break;

    case RE_MATCH:
      return BT_MATCH;

    case RE_JMP:
      /* A backward jump closes e* and returns to its head. When the head is
         marked, the body can match empty and entered_at[head] holds where
         the iteration that just ended began (see bt_iter_begin()): an
         iteration that ended where it began matched empty, and the
         repetition stops here, taking the head's exit and keeping what the
         iteration captured, as Onigmo's null check does. */
      if (inst.a && ITER_EMPTY(m, inst.offset, sp)) {
        pc = pat->code[inst.offset].offset;
        break;
      }
      pc = inst.offset;
      break;

    case RE_SPLIT:
      /* Greedy fork: pc+1 first, then the jump target. A marked one is an
         edge of a repetition whose body can match empty. Forward, it heads
         e*, and pc+1 begins an iteration. Backward, it closes e+?, and its
         target begins the next iteration, unless the one that just ended was
         empty: then there is only the exit, as at a marked RE_JMP. */
      if (inst.a) {
        if (inst.offset > pc) {
          if ((r = bt_push(m, sp, inst.offset, RE_CP_FORK, 0)) != BT_OK ||
              (r = bt_iter_begin(m, pc, sp)) != BT_OK) return r;
          pc++;
          break;
        }
        if (ITER_EMPTY(m, pc, sp)) { pc++; break; }
        if ((r = bt_push(m, sp, inst.offset, RE_CP_ITER, pc)) != BT_OK) return r;
        pc++;
        break;
      }
      if ((r = bt_push(m, sp, inst.offset, RE_CP_FORK, 0)) != BT_OK) return r;
      pc++;
      break;

    case RE_SPLITNG:
      /* Non-greedy fork: the jump target first, then pc+1. Marked, forward
         it heads e*? and backward it closes e+; the iteration-starting branch
         is the other one from RE_SPLIT's, and the empty-iteration stop is the
         same. */
      if (inst.a) {
        if (inst.offset > pc) {
          if ((r = bt_push(m, sp, pc + 1, RE_CP_ITER, pc)) != BT_OK) return r;
          pc = inst.offset;
          break;
        }
        if (ITER_EMPTY(m, pc, sp)) { pc++; break; }
        if ((r = bt_push(m, sp, pc + 1, RE_CP_FORK, 0)) != BT_OK ||
            (r = bt_iter_begin(m, pc, sp)) != BT_OK) return r;
        pc = inst.offset;
        break;
      }
      if ((r = bt_push(m, sp, pc + 1, RE_CP_FORK, 0)) != BT_OK) return r;
      pc = inst.offset;
      break;

    case RE_SAVE:
      {
        int slot = inst.offset;
        /* No boundary test: see the Pike VM case. */
        if (slot >= ncap) goto fail;
        /* The write is logged rather than recursed over: backtracking past
           it puts the slot back, which is what undoes what a branch captured
           before it was abandoned. What a match keeps, and what an atomic
           group or a positive lookaround keeps once it has matched, is kept
           by the log not unwinding at all there. */
        if ((r = bt_log(m, &captures[slot], (int)(sp - str))) != BT_OK) return r;
        /* An even slot opens its group, and the pair it heads is a span
           only while the group is closed: clear the end slot with the
           start, so that RE_BACKREF reads a group a repetition has just
           re-entered the way it reads one never entered, instead of
           pairing this iteration's start with the end of the one before:
           an empty span where the two coincide, and a negative one where
           the start is past it, which no closed group holds. CRuby
           reads an open group as unmatched the same way (Onigmo's
           STACK_PUSH_MEM_START invalidates the end with the start). The
           end slot exists whenever the start does, ncap being even. The
           clear is logged too, so backtracking puts back the end the
           iteration before it left; where there is no such end, the group
           being one this attempt has not closed yet, the clear writes the
           -1 that already stands there and bt_log() records nothing. */
        if ((slot & 1) == 0 && (r = bt_log(m, &captures[slot + 1], -1)) != BT_OK) return r;
        pc++;
      }
      break;

    case RE_BOL:
      /* ^ always matches at a line start (see the Pike VM case); /m only
         affects `.`. \A is RE_BOT. A trailing \n opens no final line. */
      if (sp != str && (sp == str_end || sp[-1] != '\n')) goto fail;
      pc++;
      break;

    case RE_EOL:
      /* $ always matches at a line end. */
      if (sp != str_end && *sp != '\n') goto fail;
      pc++;
      break;

    case RE_BOT:
      if (sp != str) goto fail;
      pc++;
      break;

    case RE_GPOS:
      /* \G, only the position this search started from */
      if (sp != m->gpos) goto fail;
      pc++;
      break;

    case RE_EOT:
      if (sp != str_end) goto fail;
      pc++;
      break;

    case RE_EOTNL:
      if (sp != str_end && !(sp + 1 == str_end && *sp == '\n')) goto fail;
      pc++;
      break;

    case RE_WBOUND:
      if (!word_boundary_p(str, sp, str_end, binary)) goto fail;
      pc++;
      break;

    case RE_NWBOUND:
      if (word_boundary_p(str, sp, str_end, binary)) goto fail;
      pc++;
      break;

    case RE_BACKREF:
      {
        int group = inst.a;
        if (group * 2 + 1 >= ncap) goto fail;
        int gs = captures[group * 2];
        int ge = captures[group * 2 + 1];
        if (gs < 0 || ge < 0) goto fail;
        int blen = ge - gs;
        if (inst.offset) {
          /* A folded comparison can consume a different number of bytes than
             the captured text holds, so the span is measured, not assumed. */
          int used = memcmp_ci(sp, str_end, str + gs, str + ge, binary);
          if (used < 0) goto fail;
          sp += used;
        }
        else {
          if (sp + blen > str_end) goto fail;
          if (memcmp(sp, str + gs, blen) != 0) goto fail;
          sp += blen;
        }
        pc++;
      }
      break;

    case RE_COND:
      {
        /* The group has matched when its pair is closed, which is the test
           RE_BACKREF makes before it reads one: an open group holds a start
           and no end (see RE_SAVE), and a group nothing has entered holds
           neither. No choice point: which body runs is settled by the
           captures as they stand, and a failure inside the body backtracks
           past this instruction to whatever was pushed before it, which is
           what may change the captures and bring the search back here with
           the other answer. */
        int group = inst.a;
        if (group * 2 + 1 < ncap &&
            captures[group * 2] >= 0 && captures[group * 2 + 1] >= 0) {
          pc++;
        }
        else {
          pc = inst.offset;
        }
      }
      break;

    case RE_LOOKAHEAD:
    case RE_NEG_LOOKAHEAD:
    case RE_LOOKBEHIND:
    case RE_NEG_LOOKBEHIND:
      {
        /* The lookaround is entered: a barrier stands where it began, and
           the sub-pattern goes on from here. What the barrier holds is where
           the text after the lookaround goes on from and the pass to go on
           in; for a negative one that is what taking the barrier resumes,
           its sub-pattern running out of alternatives being the assertion
           holding. The sub-pattern runs as a pass of its own, one no run
           before it had, so the records of the loops inside it that an
           earlier run may have left live are not taken for this run's (see
           bt_state).

           A lookbehind is entered at the same position as a lookahead: the
           rewind belongs to the branch, not to the opener, so that the
           branches of a body whose widths differ each look back their own
           way and are tried in the order the alternation gives them. The
           RE_LB_WIDTH at the head of the branch does it (see there). */
        mrb_bool negated = (inst.op == RE_NEG_LOOKAHEAD || inst.op == RE_NEG_LOOKBEHIND);
        if ((r = bt_push(m, sp, inst.offset, negated ? RE_CP_NEG : RE_CP_BARRIER,
                         pat->code[inst.offset - 1].offset)) != BT_OK) {
          return r;
        }
        m->pass = ++m->pass_seq;
        pc++;
        /* A lookbehind whose body takes one width begins with that rewind,
           and taking it here rather than through another turn of the loop is
           what leaves such a lookbehind, every one this engine compiled
           before a branch could have a width of its own, costing what it
           did. A body whose branches differ begins with the fork that picks
           between them, and each branch rewinds when it is reached.

           The opcode alone tells the two apart for a lookahead as well: a
           rewind stands at the head of a lookbehind branch and nowhere
           else, so a lookahead's body never begins with one. */
        if (pat->code[pc].op != RE_LB_WIDTH) break;
        inst = pat->code[pc];
      }
      /* fall through */

    case RE_LB_WIDTH:
      {
        /* The branch this heads looks back by the width it carries. Too
           little text before is this branch failing and nothing more: what
           the search tries next is the branch after it, and with none left
           the barrier below answers, a positive lookbehind not holding and
           a negative one holding with no sub-pattern having run. */
        const char *from = lookbehind_start(str, str_end, sp, inst.offset, binary);
        if (!from) goto fail;
        sp = from;
        pc++;
      }
      break;

    case RE_LOOK_END:
      {
        /* The sub-pattern has matched, and that is the whole of what the
           lookaround asks of it: no alternative inside it may be tried for
           the text after, so its choice points go, barrier and all, as an
           atomic group's do. A positive one goes on with the text after from
           where it was entered, and what the sub-pattern captured stays --
           the undo log is left alone, and a failure that goes back past
           where the lookaround began takes it back with everything else
           logged since. A negative one is the assertion failing: the log
           unwinds to where the lookaround began, so what the sub-pattern
           captured goes with it, and the search backtracks. Either way the
           pass the lookaround was entered from comes back with the
           barrier. */
        uint32_t idx;
        if (!bt_barrier_find(m, inst.offset, &idx)) goto fail;
        re_cpoint c = m->cp[idx];
        /* Where the sub-pattern is one whose branches rewind by different
           widths, it has to have landed back where the lookaround was
           entered: `(?<=c|ab)` rewound the two characters `ab` asks for can
           still match `c` and stop a character short, which is a match of
           the text before the wrong position. The test comes before the cut
           below, so that a branch that lands short leaves the search the
           alternatives it has not tried, which are the branches after it,
           each with its own rewind. Every other lookaround lands where it
           must by construction and carries no such bit; see RE_LOOK_LANDING.
           No boundary test either: a sub-pattern reaches the same
           positions as the rest of the search, so an assertion that used to
           hold on half a character has no half to hold on. */
        if ((inst.a & RE_LOOK_LANDING) && sp != c.sp) goto fail;
        m->cp_top = idx;
        m->pass = c.pass;
        if (inst.a & RE_LOOK_NEGATED) {
          bt_undo_to(m, c.undo_top);
          goto fail;
        }
        sp = c.sp;
        pc++;
      }
      break;

    case RE_ATOMIC:
      /* The group is entered: a barrier stands where it began, so that a
         failure inside the body that reaches it is the group failing, and
         the body goes on from here. */
      if ((r = bt_push(m, sp, pc + 1, RE_CP_BARRIER, inst.offset)) != BT_OK) return r;
      pc++;
      break;

    case RE_ATOMIC_END:
      {
        /* The body has matched once, and that is the only way it matches:
           the alternatives it left are dropped, barrier and all, so that a
           failure after the group is not answered from inside it. What the
           body captured stays; the undo log is left as it is, and a
           failure that goes back past where the group began takes it back
           along with everything else logged since. */
        uint32_t idx;
        if (!bt_barrier_find(m, inst.offset, &idx)) goto fail;
        m->cp_top = idx;
        pc++;
      }
      break;

    case RE_CALL:
      {
        /* The group's body is entered: a frame holds where its RE_RETURN
           goes on and where the input stands, and the group's end slot is
           cleared so the group reads as unmatched while the invocation is
           open -- the same invalidation entering a group inline makes at
           RE_SAVE, and what makes `(?<a>x|\k<a>y)\g<a>` read \k<a> as
           unmatched inside the second invocation rather than as the first
           invocation's text, which is CRuby's answer. The clear is logged,
           so backtracking out of the call puts back what an earlier
           invocation captured. */
        int slot = inst.a * 2 + 1;
        if (slot < ncap && (r = bt_log(m, &captures[slot], -1)) != BT_OK) return r;
        if ((r = bt_push(m, sp, pc + 1, RE_CP_CALL, inst.a)) != BT_OK) return r;
        pc = inst.offset;
      }
      break;

    case RE_RETURN:
      {
        /* The invocation completed: find its frame -- the innermost one no
           return has answered yet, the returns already made counting
           against the frames they answered -- write the group's capture
           pair from it, leave the mark, and go on where the frame says.
           The pair is written whole here rather than half at entry: the
           invocation that completes last is the one the capture names, as
           in CRuby, where `(?<a>x)\g<a>` leaves the call's text and the
           recursion this feature exists for leaves the outermost span. */
        uint32_t i = m->cp_top;
        uint32_t level = 0;
        uint32_t idx = 0;
        mrb_bool found = FALSE;
        while (i > 0) {
          i--;
          if (m->cp[i].kind == RE_CP_RET) level++;
          else if (m->cp[i].kind == RE_CP_CALL) {
            if (level == 0) { idx = i; found = TRUE; break; }
            level--;
          }
        }
        if (!found) goto fail;  /* a compiled pattern always has the frame */
        mrb_assert(m->cp[idx].group == inst.a);
        /* Group 0 is the whole match, which may not close inside a
           character; the same rule RE_SAVE applies to slot 1. */
        if (inst.a == 0 && !binary && sp < str_end &&
            mrb_re_char_interior_p(str, sp, str_end)) {
          goto fail;
        }
        {
          int slot = inst.a * 2;
          if (slot + 1 >= ncap) goto fail;
          if ((r = bt_log(m, &captures[slot], (int)(m->cp[idx].sp - str))) != BT_OK) return r;
          if ((r = bt_log(m, &captures[slot + 1], (int)(sp - str))) != BT_OK) return r;
        }
        {
          uint32_t ret = m->cp[idx].pc;
          if ((r = bt_push(m, sp, 0, RE_CP_RET, inst.a)) != BT_OK) return r;
          pc = ret;
        }
      }
      break;

    case RE_ABSENT_START:
      /* The absent repeater is entered. Its scan runs on the state pushed
         here: it began at sp, it may reach as far as the subject reaches
         around it, and that same end is what the scan puts back when it is
         done. The subject an absent inside the body of another one runs
         against is the one that one has narrowed. */
      if ((r = bt_push(m, sp, (uint32_t)(str_end - str), RE_CP_ABSENT,
                       (uint32_t)(str_end - str))) != BT_OK) {
        return r;
      }
      pc++;
      break;

    case RE_ABSENT:
      {
        /* One round of the scan, at the position the round before left.
           Every position from where the absent began to the end it may still
           reach is an end the absent can take, so the round either takes the
           furthest of them, leaving the shorter ones to backtracking under
           one choice point for all of them, or runs the body once here and
           goes on at the next position.

           The state is popped and pushed back rather than read in place: the
           round runs the body above it, and a body that fails has to land on
           the choice point that begins the next round and not inside a state
           the next round is about to read. */
        if (m->cp_top == 0 || m->cp[m->cp_top - 1].kind != RE_CP_ABSENT) goto fail;
        re_cpoint st = m->cp[--m->cp_top];
        m->pass = st.pass;
        str_end = str + st.group;
        int begun = (int)(st.sp - str);
        int reach = (int32_t)st.pc;
        /* The body matched empty where the absent began, so every run of
           text from here holds a match of it, the empty one included. */
        if (reach < begun) goto fail;
        if ((int)(sp - str) >= reach) {
          if (reach > begun) {
            const char *prev = lookbehind_start(str, str_end, str + reach,
                                                RE_LB_PACK(1, 1), binary);
            if (prev && (r = bt_push(m, prev, inst.offset, RE_CP_ABSENT_BACK,
                                     (uint32_t)begun)) != BT_OK) {
              return r;
            }
          }
          sp = str + reach;
          pc = inst.offset;
          break;
        }
        {
          const char *next = sp + mrb_re_charlen(sp, str_end, binary);
          if ((r = bt_push(m, st.sp, st.pc, RE_CP_ABSENT, st.group)) != BT_OK) return r;
          if ((r = bt_push(m, next, pc, RE_CP_ABSENT_ITER, 0)) != BT_OK) return r;
        }
        /* The body runs against a subject that ends where the absent may
           still reach, and as a pass of its own, as a lookaround's
           sub-pattern does, so that the records of the loops inside it are
           read only by the round that wrote them. */
        str_end = str + reach;
        m->pass = ++m->pass_seq;
        pc++;
      }
      break;

    case RE_ABSENT_END:
      {
        /* The body has matched, which says how far the absent may still
           reach: not past the text the body just read, so it stops at the
           last character of that text, or, where the body matched empty, at
           the position the body ran at, which the empty match stands after
           rather than inside. An empty match where the absent began leaves
           it nothing at all, recorded as a reach below that position and
           answered at the head of the next round.

           The alternatives the body left are dropped: the scan asks whether
           the body matches here, and one match is the whole of the answer.
           So is what it captured. The body is a test the scan runs and no
           part of the match, so a group inside one is left as the match
           found it, whether the run of the body matched or failed. */
        uint32_t idx = m->cp_top;
        while (idx > 0 && m->cp[idx - 1].kind != RE_CP_ABSENT_ITER) idx--;
        if (idx == 0) goto fail;
        idx--;
        re_cpoint it = m->cp[idx];
        if (idx == 0 || m->cp[idx - 1].kind != RE_CP_ABSENT) goto fail;
        re_cpoint *st = &m->cp[idx - 1];
        int reach;
        if (sp < it.sp) {
          reach = (sp == st->sp) ? -1 : (int)(sp - str);
        }
        else {
          const char *prev = lookbehind_start(str, str_end, sp, RE_LB_PACK(1, 1), binary);
          reach = prev ? (int)(prev - str) : -1;
        }
        if (reach < (int32_t)st->pc) st->pc = (uint32_t)reach;
        m->cp_top = idx;
        bt_undo_to(m, it.undo_top);
        m->pass = it.pass;
        sp = it.sp;
        pc = it.pc;
      }
      break;

    default:
      goto fail;
    }
    continue;

  fail:
    /* This branch is spent. The next alternative is the choice point on top,
       with every write since it was pushed taken back; with none left there
       is nothing more to try from this start position. */
    for (;;) {
      if (m->cp_top == 0) return BT_FAIL;
      re_cpoint c = m->cp[--m->cp_top];
      bt_undo_to(m, c.undo_top);
      /* The pass a branch was pushed in is the pass it runs in, and for a
         lookaround's barrier it is the pass the lookaround was entered
         from, which is where the search is once the barrier is taken. */
      m->pass = c.pass;
      /* A barrier is where a group was entered, not a branch: reaching it is
         that group failing, and what is left to try is below it. A negative
         lookaround's is the exception: its sub-pattern having no match
         left is the assertion holding, and what it resumes is the text after
         the lookaround. A call frame and a return's mark are not branches
         either: backtracking past a call is just the call unwinding, and
         what is left to try is below them. */
      if (c.kind == RE_CP_BARRIER || c.kind == RE_CP_CALL || c.kind == RE_CP_RET) continue;
      /* An absent repeater's state is not a branch either: reaching it is
         the scan having no round left, and the subject the text around it
         runs against comes back with it. */
      if (c.kind == RE_CP_ABSENT) { str_end = str + c.group; continue; }
      /* The ends of an absent repeater are answered longest first, and the
         one below the end being taken is what is left to try after it. */
      if (c.kind == RE_CP_ABSENT_BACK && c.sp > str + c.group) {
        const char *prev = lookbehind_start(str, str_end, c.sp, RE_LB_PACK(1, 1), binary);
        if (prev && (r = bt_push(m, prev, c.pc, RE_CP_ABSENT_BACK, c.group)) != BT_OK) {
          return r;
        }
      }
      sp = c.sp;
      pc = c.pc;
      if (c.kind == RE_CP_ITER && (r = bt_iter_begin(m, c.group, sp)) != BT_OK) return r;
      break;
    }
  }
}

/* What backtrack_exec() answers when a trial (see exec_range()) ran out of
   its budget: not an answer about the text, and never seen past
   exec_range(). */
#define RE_TRIAL_OVER (-4)

/* Backtracking steps a trial may take per instruction of the pattern and
   byte of the subject: the Pike VM's own cost is up to one thread per
   instruction at every byte. */
#ifndef RE_TRIAL_FACTOR
#define RE_TRIAL_FACTOR 4
#endif

/* `trial` is 0 for a search only this engine can make, whose limits are the
   build's and answer the caller. Otherwise it is a step budget for the whole
   search rather than for one start position, and a limit reached is
   RE_TRIAL_OVER, for the caller to make the search again with the Pike VM. */
static int
backtrack_exec(mrb_state *mrb, const mrb_regexp_pattern *pat,
               const char *str, mrb_int len, mrb_int start, mrb_int start_limit, mrb_int gpos,
               int *captures, int captures_size, mrb_bool binary, const char *req_pos,
               int trial)
{
  const char *start_cap = str + start_limit;
  const char *str_end = str + len;
  /* \A bounds the start positions the way pike_vm's clamp does. */
  if (pat->anchor == RE_ANCHOR_BOT) start_cap = str;
  int ncap = pat->num_captures * 2;
  if (ncap == 0) ncap = 2;
  int nvis = ncap;  /* the slots the caller is answered; a \K's pair is past them */
  if (pat->keep_slot) ncap += 2;

  /* One block: the capture slots, then an entry record per pc and the pass
     that wrote it. The arrays are filled once here and put back to what they
     hold by the undo log unwinding between start positions (see there): an
     iteration's record is written on the log now, which a match does not
     unwind, so a record left by the attempt before would otherwise be read
     as this attempt's and stop a repetition that had not gone round yet.
     A short pattern's block is this frame's own (RE_BT_CAPS_INLINE).

     A longer one is taken with mrb_malloc_simple() rather than mrb_malloc(),
     so that a refusal is answered where the growth reallocs below already
     answer one.
     Nothing is held here yet, so raising from this one line would strand
     nothing; what it would cost is the engine's own answer. Every other
     refusal inside a search reaches the caller as RE_NOMEM, which
     re_check_exec_error() turns into the raise, and a search that raised
     from here instead would be one the caller never saw stop. */
  int caps_inline[RE_BT_CAPS_INLINE];
  size_t caps_n = (size_t)ncap + 3 * (size_t)pat->code_len;
  int *caps = caps_n <= RE_BT_CAPS_INLINE ? caps_inline
            : (int*)mrb_malloc_simple(mrb, sizeof(int) * caps_n);
  if (!caps) return RE_NOMEM;
  int ret = 0;
  bt_state m;
  m.mrb = mrb;
  m.pat = pat;
  m.str = str;
  m.str_end = str_end;
  m.captures = caps;
  m.ncap = ncap;
  m.steps = 0;
  m.step_limit = trial ? trial : MRB_REGEXP_STEP_LIMIT;
  m.entered_at = caps + ncap;
  m.entered_in = m.entered_at + pat->code_len;
  m.entered_sig = m.entered_in + pat->code_len;
  m.pass = 0;
  m.pass_seq = 0;
  m.binary = binary;
  m.gpos = str + gpos;   /* \G */
  m.cp = m.cp_inline;
  m.cp_top = 0;
  m.cp_capa = RE_BT_INLINE < MRB_REGEXP_STACK_LIMIT ? RE_BT_INLINE : MRB_REGEXP_STACK_LIMIT;
  m.undo = m.undo_inline;
  m.undo_top = 0;
  m.undo_capa = m.cp_capa;
  memset(m.entered_at, -1, sizeof(int) * pat->code_len);
  memset(m.entered_in, 0, sizeof(int) * pat->code_len);
  memset(m.entered_sig, 0, sizeof(int) * pat->code_len);

  const char *eol = NULL;  /* see skip_to_end_window() */
  re_fb_scan fb;  /* see fb_scan_next() */
  RE_FB_SCAN_INIT(fb);
  mrb_bool has_prefilter = (pat->required_len > 0 || pat->end_anchor != RE_END_NONE ||
                            pat->anchor != RE_ANCHOR_NONE || pat->prefix_len > 0 ||
                            pat->has_first_bytes);
  for (const char *sp = str + start; sp <= str_end && sp <= start_cap; sp++) {
    /* Skip ahead using the required literal, end assertion, anchor, literal
       prefix or first-byte bitmap; the same composition as pike_vm's. */
    if (has_prefilter) {
      const char *skip = skip_to_candidate(pat, str, sp, str_end,
                                           start_cap, &eol, &req_pos, &fb);
      if (!skip) break;
      sp = skip;
    }
    if (!binary && sp < str_end && mrb_re_char_interior_p(str, sp, str_end)) {
      continue;
    }
    memset(caps, -1, sizeof(int) * ncap);
    if (!trial) m.steps = 0;
    /* The state of the attempt before, which failed and left nothing to
       resume, is not this attempt's: the stacks start empty, and the writes
       still logged are taken back so that the records the arrays hold are
       what a fresh search finds. The pass numbering starts over with them.
       Every record a pass wrote is on that log, so once it has unwound
       there is nothing left for a number to be read against and the numbers
       need only be unique within the attempt; a counter that ran on across
       the start positions would climb with the length of the subject
       instead, until a long enough search overflowed it. */
    m.cp_top = 0;
    m.pass = 0;
    m.pass_seq = 0;
    bt_undo_to(&m, 0);

    int r = bt_match(&m, sp, 0);
    if (r == BT_MATCH) {
      if (captures) {
        keep_apply(pat, caps);
        int copy = ncap < captures_size ? ncap : captures_size;
        memcpy(captures, caps, sizeof(int) * copy);
      }
      ret = nvis;
      break;
    }
    if (r == BT_NOMEM) {
      /* The allocator had nothing left for the state this search needed. The
         search ends here as it does at a limit, and it is told apart from
         one all the way out to the caller, since what it asks for is not a
         knob turned up: raising MRB_REGEXP_STACK_LIMIT in answer to this
         would only let the next search ask for more. */
      ret = RE_NOMEM;
      break;
    }
    if (r == BT_LIMIT && trial) {
      ret = RE_TRIAL_OVER;
      break;
    }
    if (r == BT_LIMIT) {
      /* The search ends here, not this start position's attempt: the
         positions after it answer where the first match is only once this
         one has none, which is what the limit left unanswered. Which limit
         is read off the step count: nothing but the step check moves it, so
         it is over the step limit exactly when that check is what gave
         up. */
      ret = m.steps > m.step_limit ? RE_OVER_STEP_LIMIT : RE_OVER_STACK_LIMIT;
      break;
    }
  }
  if (m.undo != m.undo_inline) mrb_free(mrb, m.undo);
  if (m.cp != m.cp_inline) mrb_free(mrb, m.cp);
  if (caps != caps_inline) mrb_free(mrb, caps);
  return ret;
}

/* Fast path for pure literal patterns: the whole pattern is the prefix, so
   the search is the prefix skip itself and there is no NFA to run. */
static int
literal_exec(const mrb_regexp_pattern *pat,
             const char *str, mrb_int len, mrb_int start, mrb_int start_limit,
             int *captures, int captures_size, mrb_bool binary)
{
  const char *start_cap = str + start_limit;
  const char *sp = str + start;
  const char *str_end = str + len;
  mrb_int plen = pat->prefix_len;
  const char *scan_end = (str_end - start_cap > plen) ? start_cap + plen : str_end;
  if (sp > start_cap || scan_end - sp < plen) return 0;

  /* fb_scan_next() keeps where each folded first byte next occurs, so
     neither repeated mismatch retries ("Ax"*N =~ /ab/i) nor a folded variant
     absent from the rest (("xA"*N).scan(/a/i)) re-read the subject. */
  re_fb_scan fb;
  RE_FB_SCAN_INIT(fb);
  const char *cand_end = scan_end - plen + 1;

  const uint8_t *prefix = RE_PAT_PREFIX(pat);
  while (sp <= start_cap && scan_end - sp >= plen) {
    const char *found;
    if (pat->is_literal == 2) {
      found = FB_AT(pat, sp) ? sp : fb_scan_next(pat, &fb, sp, cand_end);
    }
    else {
      found = find_prefix(prefix, plen, sp, scan_end);
    }
    if (!found || found > start_cap) return 0;
    if (!binary && mrb_re_char_interior_p(str, found, str_end)) {
      sp = found + 1;  /* not a char boundary, same rule as the other engines */
      continue;
    }
    int matched = (int)plen;
    if (pat->is_literal == 2) {
      matched = memcmp_ci(found, str_end, (const char*)prefix,
                          (const char*)prefix + plen, binary);
      if (matched < 0) {
        sp = found + 1;
        continue;
      }
    }
    /* No test that the end is a character boundary: a byte that spells no
       character is RE_BYTE, which this path never holds (the prefix is
       RE_CHAR only), so the literal is whole characters and a lead byte
       that matched fixed the length of the one it starts. */
    if (captures && captures_size >= 2) {
      captures[0] = (int)(found - str);
      captures[1] = (int)(found - str) + matched;
    }
    return 2;  /* group 0 start/end */
  }
  return 0;
}

/* The search the three engines make, with the last position a match may
   start at named.  The bound is on where a match may begin and not on how
   far the subject is read: a match that begins at `start_limit` runs to
   wherever it ends, which is why this is a separate argument rather than a
   shorter `len`.  Shortening the subject would answer a different question
   -- `$` and `\z` would assert at the cut, and a match reaching past it
   would be lost. */
static int
exec_range(mrb_state *mrb, const mrb_regexp_pattern *pat,
           const char *str, mrb_int len, mrb_int start, mrb_int start_limit, mrb_int gpos,
           int *captures, int captures_size, mrb_bool binary)
{
  if (pat->is_literal) {
    return literal_exec(pat, str, len, start, start_limit, captures, captures_size, binary);
  }
  /* \G before anything else on every path: the one start position a match
     can have is the \G position, so no later one is tried */
  if (pat->gpos_anchored) {
    if (gpos < start || gpos > start_limit || gpos > len) return 0;
    start = start_limit = gpos;
  }
  /* When anchored to a single start offset, test prefix or first-byte at
     that offset in O(1) before scanning the whole subject for `required`. */
  if (start == start_limit && start >= 0 && start <= len) {
    const char *sp = str + start;
    const char *str_end = str + len;
    if (pat->prefix_len > 0) {
      if (str_end - sp < pat->prefix_len ||
          memcmp(sp, RE_PAT_PREFIX(pat), pat->prefix_len) != 0) {
        return 0;
      }
    }
    else if (pat->has_first_bytes) {
      if (sp >= str_end || !first_byte_ok(pat, (uint8_t)*sp)) {
        return 0;
      }
    }
  }
  /* Bytes every match holds at or after where it begins: a subject holding
     them nowhere from `start` on holds no match, which one scan answers
     before any attempt is made. Pass the first hit into the engine so it
     stays live across the search loop. */
  const char *req_pos = NULL;
  if (pat->required_len > 0 && start >= 0 && start <= len &&
      (start < start_limit || pat->required_max_off != UINT32_MAX)) {
    req_pos = find_prefix(RE_PAT_REQUIRED(pat), pat->required_len, str + start,
                          required_end(pat, str + start_limit, str + len));
    if (!req_pos) return 0;
  }
  if (pat->has_backref || pat->needs_backtrack) {
    return backtrack_exec(mrb, pat, str, len, start, start_limit, gpos,
                          captures, captures_size, binary, req_pos, 0);
  }
  /* A pattern the Pike VM can run is tried with the backtracker first. On
     the text most searches meet it answers in a few steps per byte, where
     the Pike VM pays for adding and advancing every thread it holds. Both
     answer the same leftmost-first match with the same captures, so the
     trial only decides which engine pays. (A repetition nested deeper than
     RE_HAS_HEADS() allows is where the Pike VM may still drop what an
     empty iteration captured.) What the trial may cost is bounded by
     a budget proportional to what the Pike VM would spend on the same
     text, so a pattern that makes the backtracker blow up costs a bounded
     wasted attempt and then the linear run, never a raise: the limits are
     not this search's answer, since the Pike VM has none to reach.
     A pattern whose trial ran out once is one whose shape makes the
     backtracker blow up, and it is not tried again: a search repeated in a
     loop pays the wasted attempt once, not every time. */
  if (!pat->no_trial) {
    mrb_int span = start < len ? len - start + 1 : 1;
    uint64_t budget = (uint64_t)RE_TRIAL_FACTOR * pat->code_len * (uint64_t)span;
    int ret = backtrack_exec(mrb, pat, str, len, start, start_limit, gpos,
                             captures, captures_size, binary, req_pos,
                             budget < MRB_REGEXP_STEP_LIMIT ? (int)budget : MRB_REGEXP_STEP_LIMIT);
    if (ret != RE_TRIAL_OVER) return ret;
    ((mrb_regexp_pattern*)pat)->no_trial = TRUE;
  }
  return pike_vm(mrb, pat, str, len, start, start_limit,
                 captures, captures_size, binary, req_pos);
}

/* Public entry point */
int
mrb_re_exec(mrb_state *mrb, const mrb_regexp_pattern *pat,
        const char *str, mrb_int len, mrb_int start,
        int *captures, int captures_size, mrb_bool binary)
{
  /* The end of the subject is the last position anything can start at, so
     the forward search is the unbounded case of the above. */
  return exec_range(mrb, pat, str, len, start, len, start, captures, captures_size, binary);
}

int
mrb_re_exec_at(mrb_state *mrb, const mrb_regexp_pattern *pat,
               const char *str, mrb_int len, mrb_int start,
               int *captures, int captures_size, mrb_bool binary)
{
  return mrb_re_exec_range(mrb, pat, str, len, start, start, start,
                           captures, captures_size, binary);
}

int
mrb_re_exec_range(mrb_state *mrb, const mrb_regexp_pattern *pat,
                  const char *str, mrb_int len, mrb_int start, mrb_int start_limit,
                  mrb_int gpos, int *captures, int captures_size, mrb_bool binary)
{
  if (start < 0 || start > start_limit || start_limit > len) return 0;
  return exec_range(mrb, pat, str, len, start, start_limit, gpos, captures, captures_size, binary);
}

/* How far the backward probe below may read before it stops being the cheap
   question. A search bounded to a window still reads from where the window
   starts to the end of the subject, so the bound is on that span and not on
   the window's own width: a narrow window at the end of a long subject is
   cheap, the same window asked about a position far from the end is the
   whole search over again. */
#define RE_RSEARCH_PROBE_SPAN 256

/* The last match that starts at or before `limit`, which is what `rindex`,
   `byterindex` and `rpartition` ask for.

   A forward walk answers this by stepping every match from the front and
   keeping the last, which costs a search per match: on a subject a pattern
   matches everywhere that is a search per position, and where one search is
   itself linear in the subject -- a greedy `/a+b?/` and the like -- the walk
   is quadratic in it.

   The last match is usually near the end, so ask about the end first: widen
   a window there until a match starts inside it. A window that catches one
   costs the window rather than the subject, and the walk that follows has
   only the window to cross. Widening stops at the span above rather than at
   the front, so a subject with no match near the end falls through to the
   single forward search this cost before, instead of paying for the
   widening as well. */
int
mrb_re_rexec(mrb_state *mrb, const mrb_regexp_pattern *pat,
             const char *str, mrb_int len, mrb_int limit,
             int *captures, int captures_size, mrb_bool binary)
{
  if (limit > len) limit = len;
  if (limit < 0) return 0;

  /* Pure literal: search backward from the last possible start position.
     Scan chunks from the back using find_prefix() so misses and distant
     matches run at memchr speed, then reverse-scan within a hit chunk when
     multiple matches exist so dense matches settle from the right. */
  if (pat->is_literal == 1) {
    mrb_int plen = pat->prefix_len;
    if (len < plen) return 0;
    const uint8_t *prefix = RE_PAT_PREFIX(pat);
    uint8_t first = prefix[0];
    uint8_t last_b = prefix[plen - 1];
    const char *str_end = str + len;
    mrb_int hi = limit < len - plen ? limit : len - plen;
    mrb_int chunk = 64;
    while (hi >= 0) {
      mrb_int lo = hi - chunk + 1;
      if (lo < 0) lo = 0;
      const char *found = find_prefix(prefix, plen, str + lo, str + hi + plen);
      if (found) {
        mrb_int first_pos = (mrb_int)(found - str);
        const char *second = (first_pos < hi)
          ? find_prefix(prefix, plen, found + 1, str + hi + plen)
          : NULL;
        if (!second) {
          if (binary || !mrb_re_char_interior_p(str, found, str_end)) {
            if (captures && captures_size >= 2) {
              captures[0] = (int)first_pos;
              captures[1] = (int)(first_pos + plen);
            }
            return 2;
          }
        }
        else {
          for (mrb_int pos = hi; pos >= first_pos; pos--) {
            const char *p = str + pos;
            if ((uint8_t)p[0] == first && (uint8_t)p[plen - 1] == last_b &&
                (plen <= 2 || memcmp(p + 1, prefix + 1, (size_t)(plen - 2)) == 0)) {
              if (!binary && mrb_re_char_interior_p(str, p, str_end)) {
                continue;
              }
              if (captures && captures_size >= 2) {
                captures[0] = (int)pos;
                captures[1] = (int)(pos + plen);
              }
              return 2;
            }
          }
        }
      }
      hi = lo - 1;
      if (chunk < 4096) chunk *= 2;
    }
    return 0;
  }

  /* With a \K the search runs into a buffer that also holds its pair, where
     keep_apply() leaves the start of the attempt: that is the position the
     walk below steps from, group 0 having moved to where the \K stood. */
  int full[RE_MAX_CAPTURES * 2 + 2];
  int last[RE_MAX_CAPTURES * 2 + 2];
  int *user = captures;
  int user_size = captures_size;
  if (pat->keep_slot) {
    captures = full;
    captures_size = pat->keep_slot + 2;
  }

  /* \A: only offset 0 can ever begin a match, so skip the backward probe
     and forward walk completely. */
  if (pat->anchor == RE_ANCHOR_BOT) {
    memset(captures, -1, sizeof(int) * captures_size);
    int n = exec_range(mrb, pat, str, len, 0, 0, limit, captures, captures_size, binary);
    if (n > 0 && captures != user) {
      memcpy(user, captures, sizeof(int) * user_size);
    }
    return n;
  }

  int at = pat->keep_slot;  /* the slot holding the attempt's start */
  int last_n = 0;

  for (mrb_int k = 1; ; k *= 2) {
    mrb_int lo = limit - k + 1;
    if (lo < 0) lo = 0;
    if (len - lo > RE_RSEARCH_PROBE_SPAN) break;
    memset(captures, -1, sizeof(int) * captures_size);
    last_n = exec_range(mrb, pat, str, len, lo, limit, limit, captures, captures_size, binary);
    /* A match or an execution error ends the probe. A limit, or an
       allocation the engine was refused, is the answer to the whole question
       and not to this window's: a window that gave up is not one with no
       match in it, and widening would only ask the same search again a size
       up. */
    if (last_n) break;
    /* The window had grown to the whole range, so there is no match to find
       and the search below would only ask again. */
    if (lo == 0) return 0;
  }

  if (last_n == 0) {
    memset(captures, -1, sizeof(int) * captures_size);
    last_n = exec_range(mrb, pat, str, len, 0, limit, limit, captures, captures_size, binary);
    if (last_n == 0) return 0;
  }
  if (last_n < 0) return last_n;

  /* Whichever range answered gave its leftmost match; the last one is found
     by walking forward from it. Each step resumes one byte past the match
     start and not at the match end, which is what keeps overlapping matches
     in view: `"aaa"` against `/aa/` answers 1, where resuming at the end
     would answer 0. A byte inside a character is not a position a match can
     start at, and the engine steps over one rather than seed an attempt
     there, so `+ 1` reaches the next character by itself. */
  memcpy(last, captures, sizeof(int) * captures_size);
  mrb_int pos = captures[at] + 1;
  while (pos <= limit) {
    memset(captures, -1, sizeof(int) * captures_size);
    int n = exec_range(mrb, pat, str, len, pos, limit, limit, captures, captures_size, binary);
    if (n == 0) break;
    if (n < 0) return n;
    last_n = n;
    memcpy(last, captures, sizeof(int) * captures_size);
    pos = captures[at] + 1;
  }
  memcpy(user, last, sizeof(int) * user_size);
  return last_n;
}
