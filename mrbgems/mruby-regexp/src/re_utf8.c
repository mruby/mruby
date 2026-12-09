/*
** re_utf8.c - case folding, character types and word characters for regexp engine
**
** See Copyright Notice in mruby.h
*/

#include "re_internal.h"

#ifdef RE_UNICODE_CTYPE

#include "re_ctype.h"

/* The table numbers its bits in the order re_internal.h names them, so that
   an entry read off it is a re_ctype value as it stands. */
mrb_static_assert(RE_CTYPE_TABLE_ALPHA == RE_CTYPE_ALPHA &&
                  RE_CTYPE_TABLE_UPPER == RE_CTYPE_UPPER &&
                  RE_CTYPE_TABLE_LOWER == RE_CTYPE_LOWER &&
                  RE_CTYPE_TABLE_DIGIT == RE_CTYPE_DIGIT &&
                  RE_CTYPE_TABLE_ALNUM == RE_CTYPE_ALNUM &&
                  RE_CTYPE_TABLE_WORD  == RE_CTYPE_WORD &&
                  RE_CTYPE_TABLE_PUNCT == RE_CTYPE_PUNCT &&
                  RE_CTYPE_TABLE_SPACE == RE_CTYPE_SPACE &&
                  RE_CTYPE_TABLE_BLANK == RE_CTYPE_BLANK &&
                  RE_CTYPE_TABLE_GRAPH == RE_CTYPE_GRAPH &&
                  RE_CTYPE_TABLE_PRINT == RE_CTYPE_PRINT &&
                  RE_CTYPE_CNTRL >= (1 << RE_CTYPE_MASK_BITS) &&
                  (RE_CTYPE_IDX_ALT_EVEN_UPPER & 1) == 1 &&
                  (RE_CTYPE_IDX_ALT_EVEN_LOWER & 1) == 0,
                  "re_ctype.h and re_internal.h number the types differently");

/* Look up the mask index of `cp` (>= RE_CTYPE_MIN) in the paged table below
   U+20000 or the 32-bit high table at/above U+20000. If `endp` is non-NULL,
   stores the last codepoint of the containing run (clamped to the page end). */
static inline uint32_t
ctype_lookup(uint32_t cp, uint32_t *endp)
{
  if (cp < RE_CTYPE_PAGED_END) {
    size_t page = cp >> RE_CTYPE_PAGE_SHIFT;
    size_t lo = re_ctype_page[page];
    size_t hi = re_ctype_page[page + 1];
    uint16_t off = (uint16_t)(cp & RE_CTYPE_PAGE_MASK);
    while (hi - lo > 1) {
      size_t mid = lo + (hi - lo) / 2;
      if ((re_ctype_runs16[mid] >> RE_CTYPE_IDX_BITS) <= off) lo = mid;
      else hi = mid;
    }
    if (endp) {
      *endp = lo + 1 < re_ctype_page[page + 1]
                ? (((uint32_t)page << RE_CTYPE_PAGE_SHIFT) +
                   (uint32_t)(re_ctype_runs16[lo + 1] >> RE_CTYPE_IDX_BITS) - 1)
                : (((uint32_t)(page + 1) << RE_CTYPE_PAGE_SHIFT) - 1);
    }
    return re_ctype_runs16[lo] & RE_CTYPE_IDX_MASK;
  }
  size_t lo = 0, hi = RE_CTYPE_RUNS32_COUNT;
  while (hi - lo > 1) {
    size_t mid = lo + (hi - lo) / 2;
    if ((re_ctype_runs32[mid] >> RE_CTYPE_IDX_BITS) <= cp) lo = mid;
    else hi = mid;
  }
  if (endp) {
    *endp = lo + 1 < RE_CTYPE_RUNS32_COUNT
              ? (re_ctype_runs32[lo + 1] >> RE_CTYPE_IDX_BITS) - 1 : 0x10ffff;
  }
  return re_ctype_runs32[lo] & RE_CTYPE_IDX_MASK;
}

/* The types of a codepoint above ASCII: the set of the run it falls in, which
   is the last run starting at or below it, and cntrl from its range. */
uint16_t
mrb_re_ctype(uint32_t cp)
{
  if (cp < RE_CTYPE_MIN) return 0;
  uint32_t idx = ctype_lookup(cp, NULL);
  uint16_t t = idx < RE_CTYPE_MASK_COUNT
                 ? re_ctype_masks[idx]
                 : (((cp ^ idx) & 1) ? RE_CTYPE_MASK_UPPER : RE_CTYPE_MASK_LOWER);
  if (cp >= RE_CTYPE_CNTRL_LO && cp <= RE_CTYPE_CNTRL_HI) t |= RE_CTYPE_CNTRL;
  return t;
}

/* Whether the brackets in a class admit a type: the pair says the type has a
   bit of ctype_yes or lacks a bit of ctype_no, and the masks that an
   intersection writes say it has every bit of ctype_all and none of
   ctype_none. A class with no pair puts only the masks, which is what a
   bracket read on its own never leaves it with. */
static mrb_bool
ctype_admits(const re_charclass *cc, uint16_t t)
{
  if ((cc->ctype_yes | cc->ctype_no) &&
      !((t & cc->ctype_yes) || (~t & cc->ctype_no))) {
    return FALSE;
  }
  return (t & cc->ctype_all) == cc->ctype_all && (t & cc->ctype_none) == 0;
}

/* Whether a class holds a codepoint above ASCII through the POSIX brackets in
   it, once its ranges have said nothing: yes when the brackets admit the
   codepoint's type, and failing that whatever utf8_any says. A byte, tagged
   RE_CLASS_BYTE by the caller, has no type: it is in the class through a
   negated bracket and not through a positive one.

   Under /i a character is in the class when any character sharing its folding
   is, so the question is put to every one of them, and to each as a whole:
   the brackets are a conjunction once an intersection has been taken, and it
   is one character having to answer all of it rather than a bracket at a time
   finding a different character to answer. The ASCII ones are left out, since
   what the class holds through an ASCII counterpart is in its ranges already;
   see compile_charclass(). */
mrb_bool
mrb_re_class_ctype_match(const re_charclass *cc, uint32_t cp)
{
  if (cp & RE_CLASS_BYTE) return ctype_admits(cc, 0) || cc->utf8_any;
  if (ctype_admits(cc, mrb_re_ctype(cp))) return TRUE;
  if (cc->ctype_fold) {
    uint32_t alt[MRB_UNI_MAX_UNFOLD];
    int n = mrb_uni_case_unfold(cp, alt, MRB_UNI_MAX_UNFOLD);
    for (int i = 0; i < n; i++) {
      if (alt[i] < 128) continue;
      if (ctype_admits(cc, mrb_re_ctype(alt[i]))) return TRUE;
    }
  }
  return cc->utf8_any;
}

uint32_t
mrb_re_ctype_span(const re_charclass *cc, uint32_t lo, uint32_t hi, mrb_bool *in)
{
  uint32_t end;
  uint32_t idx = ctype_lookup(lo, &end);
  /* Alternating upper/lower runs share one answer across the run only when
     the class treats both masks identically and does not fold case (some
     alternating codepoints, such as U+0130, have no 1:1 case fold). */
  if (idx >= RE_CTYPE_MASK_COUNT &&
      (cc->ctype_fold ||
       ctype_admits(cc, RE_CTYPE_MASK_UPPER) != ctype_admits(cc, RE_CTYPE_MASK_LOWER))) {
    end = lo;
  }
  /* The control range is not a run of its own: mrb_re_ctype() lays it over
     whatever runs it falls in, so it breaks a run the same way one does. */
  if (lo < RE_CTYPE_CNTRL_LO) {
    if (end >= RE_CTYPE_CNTRL_LO) end = RE_CTYPE_CNTRL_LO - 1;
  }
  else if (lo <= RE_CTYPE_CNTRL_HI) {
    if (end > RE_CTYPE_CNTRL_HI) end = RE_CTYPE_CNTRL_HI;
  }
  if (end > hi) end = hi;
  *in = mrb_re_class_ctype_match(cc, lo);
  return end;
}

#endif  /* RE_UNICODE_CTYPE */

#ifndef RE_UNICODE_CASE

#include "re_cased.h"

mrb_bool
mrb_re_needs_case_data(uint32_t lo, uint32_t hi)
{
  if (hi < RE_CASED_MIN || lo > RE_CASED_MAX) return FALSE;
  for (size_t i = 0; i < RE_CASED_RANGE_COUNT; i++) {
    if (lo <= re_cased_ranges[i][1] && re_cased_ranges[i][0] <= hi) return TRUE;
  }
  return FALSE;
}

#endif  /* !RE_UNICODE_CASE */

uint32_t
mrb_re_case_fold(uint32_t cp)
{
#ifdef RE_UNICODE_CASE
  return mrb_uni_case_fold(cp);
#else
  /* Without the option there is no table to walk, and the compiler reaches
     the same two foldings directly, since there are only two. */
  if (cp < 128) return (cp >= 'A' && cp <= 'Z') ? cp + 32 : cp;
  if (cp == RE_FOLD_LONG_S) return 's';
  if (cp == RE_FOLD_KELVIN) return 'k';
  return cp;
#endif
}
