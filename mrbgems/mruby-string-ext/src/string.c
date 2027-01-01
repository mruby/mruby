#include <string.h>
#include <mruby.h>
#include <mruby/array.h>
#include <mruby/class.h>
#include <mruby/string.h>
#include <mruby/range.h>
#include <mruby/numeric.h>
#include <mruby/internal.h>

#define ENC_ASCII_8BIT "ASCII-8BIT"
#define ENC_BINARY     "BINARY"
#define ENC_UTF8       "UTF-8"

static mrb_value
int_chr_binary(mrb_state *mrb, mrb_value num)
{
  mrb_int cp = mrb_as_int(mrb, num);

  if (cp < 0 || 0xff < cp) {
    mrb_raisef(mrb, E_RANGE_ERROR, "%v out of char range", num);
  }
  char c = (char)cp;
  mrb_value str = mrb_str_new(mrb, &c, 1);
  /* A byte below 0x80 is a character of its own and the string is ASCII. Above
     it the byte spells no UTF-8 character at all, so the string is not one
     character per byte and saying that it is left every reader of the flag
     handing the byte back as a character. What it is instead is a string read
     by bytes, which is what MRB_STR_ENCODING_BINARY names. */
  if (cp < 0x80) {
    RSTR_CODERANGE_SET(mrb_str_ptr(str), MRB_STR_CODERANGE_7BIT);
  }
  else {
    RSTR_ENCODING_SET(mrb_str_ptr(str), MRB_STR_ENCODING_BINARY);
  }
  return str;
}

#ifdef MRB_UTF8_STRING
static mrb_value
int_chr_utf8(mrb_state *mrb, mrb_value num)
{
  mrb_int cp = mrb_int(mrb, num);
  char utf8[4];
  mrb_int len;
  mrb_value str;

  /* A value outside the Unicode range spells no character and comes back as a
     zero length. A surrogate does spell one to the encoder, because CRuby's
     sprintf("%c") and pack("U") spell one; Integer#chr is where CRuby refuses
     it, so the refusal belongs here rather than in the encoder. */
  len = mrb_utf8_to_buf(utf8, cp);
  if (len == 0 || (0xD800 <= cp && cp <= 0xDFFF)) {
    mrb_raisef(mrb, E_RANGE_ERROR, "%v out of char range", num);
  }
  str = mrb_str_new(mrb, utf8, len);
  if (len == 1) {
    RSTR_CODERANGE_SET(mrb_str_ptr(str), MRB_STR_CODERANGE_7BIT);
  }
  return str;
}
#endif

/*
 *  call-seq:
 *     str.swapcase!   -> str or nil
 *     str.swapcase!(:ascii)   -> str or nil
 *
 *  Equivalent to `String#swapcase`, but modifies the receiver in
 *  place, returning *str*, or `nil` if no changes were made.
 */
static mrb_value
str_swapcase_bang(mrb_state *mrb, mrb_value str)
{
  int uc = mrb_str_case_ascii_opt_p(mrb) ? -1 : mrb_str_case_convert_unicode(mrb, str, MRB_CASE_SWAP);
  if (uc >= 0) return uc ? str : mrb_nil_value();

  int modify = 0;
  struct RString *s = mrb_str_ptr(str);

  /* The loop below swaps ASCII letters and passes every other byte through, so
     it puts ASCII where ASCII stood and leaves what the bytes read as standing.
     That holds both where the walk above declined the string and where the
     build carries no tables for it to walk with. */
  mrb_str_modify_keep_cr(mrb, s);
  char *p = RSTRING_PTR(str);
  char *pend = p + RSTRING_LEN(str);
  while (p < pend) {
    if (ISUPPER(*p)) {
      *p = TOLOWER(*p);
      modify = 1;
    }
    else if (ISLOWER(*p)) {
      *p = TOUPPER(*p);
      modify = 1;
    }
    p++;
  }

  if (modify) return str;
  return mrb_nil_value();
}

/*
 *  call-seq:
 *     str.swapcase   -> new_str
 *     str.swapcase(:ascii)   -> new_str
 *
 *  Returns a copy of *str* with uppercase alphabetic characters converted
 *  to lowercase and lowercase characters converted to uppercase. A build that
 *  reads a string as characters swaps every character Unicode gives a case,
 *  which can spell more characters than it was handed ("ß" to "SS"); one that
 *  reads it as bytes swaps ASCII letters alone.
 *  With `:ascii`, every build swaps those alone.
 *
 *     "Hello".swapcase          #=> "hELLO"
 *     "cYbEr_PuNk11".swapcase   #=> "CyBeR_pUnK11"
 */
static mrb_value
str_swapcase(mrb_state *mrb, mrb_value self)
{
  mrb_value str = mrb_str_dup(mrb, self);
  str_swapcase_bang(mrb, str);
  return str;
}

/* Bytes that were read as bytes and go above ASCII spell no character in the
   string they are spliced into, so they hand it the byte reading along with
   themselves, the same as an append through mrb_str_cat_str(). ASCII bytes
   read the same under any reading and move nothing. */
static void
str_mark_spliced_bytes(mrb_value recv, mrb_value src)
{
  struct RString *r = mrb_str_ptr(recv);
  struct RString *s = mrb_str_ptr(src);

  if (RSTR_BINARY_P(r) || !RSTR_BINARY_P(s)) return;
  const char *p = RSTR_PTR(s);
  const char *e = p + RSTR_LEN(s);
  while (p < e && !(*p & 0x80)) p++;
  if (p < e) RSTR_ENCODING_SET(r, MRB_STR_ENCODING_BINARY);
}

static void
str_concat(mrb_state *mrb, mrb_value self, mrb_value str, mrb_bool binary)
{
  if (mrb_integer_p(str) || mrb_float_p(str)) {
#ifdef MRB_UTF8_STRING
    if (binary) {
      str = int_chr_binary(mrb, str);
    }
    else {
      str = int_chr_utf8(mrb, str);
    }
#else
    str = int_chr_binary(mrb, str);
#endif
  }
  else
    mrb_ensure_string_type(mrb, str);
  if (binary) {
    /* append_as_bytes takes only the bytes of its argument, and a byte-read
       receiver already reads everything as bytes, so neither lets the
       argument's own reading move the receiver's. */
    mrb_str_cat(mrb, self, RSTRING_PTR(str), RSTRING_LEN(str));
  }
  else {
    mrb_str_cat_str(mrb, self, str);
  }
}

static mrb_value
str_concat0(mrb_state *mrb, mrb_value self, mrb_bool binary)
{
  if (mrb_get_argc(mrb) == 1) {
    str_concat(mrb, self, mrb_get_arg1(mrb), binary);
    return self;
  }

  mrb_value *args;
  mrb_int alen;

  mrb_get_args(mrb, "*", &args, &alen);
  mrb_check_frozen(mrb, mrb_str_ptr(self));
  if (alen == 0) return self;
  /* Joined apart from the receiver: it may be among the arguments, and it is
     left as it was when one of them is refused. */
  mrb_value joined = mrb_str_new(mrb, NULL, 0);
  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int i=0; i<alen; i++) {
    str_concat(mrb, joined, args[i], binary);
    mrb_gc_arena_restore(mrb, ai);
  }
  str_concat(mrb, self, joined, binary);
  return self;
}

/*
 *  call-seq:
 *     str << obj           -> str
 *     str.concat(*obj)     -> str
 *
 *    s = 'foo'
 *    s.concat('bar', 'baz') # => "foobarbaz"
 *    s                      # => "foobarbaz"
 *
 *  For each given object `object` that is an \Integer,
 *  the value is considered a codepoint and converted to a character before concatenation:
 *
 *    s = 'foo'
 *    s.concat(32, 'bar', 32, 'baz') # => "foo bar baz"
 *
 */
static mrb_value
str_concat_m(mrb_state *mrb, mrb_value self)
{
  mrb_bool binary = RSTR_BINARY_P(mrb_str_ptr(self));
  return str_concat0(mrb, self, binary);
}

/*
 *  call-seq:
 *     str.append_as_bytes(*obj)     -> str
 *
 *  Works like `concat` but consider arguments as binary strings.
 *
 */
static mrb_value
str_append_as_bytes(mrb_state *mrb, mrb_value self)
{
  return str_concat0(mrb, self, TRUE);
}

/* Whether the first `len` bytes of `str`, which a prefix has matched, end
   where a character of `str` ends. A prefix whose bytes stop inside a
   character starts nothing, as in CRuby: "\u00e9".start_with?("\xc3") is
   false. A byte string is matched by bytes, as String#index matches it. */
static mrb_bool
str_prefix_at_boundary_p(mrb_value str, mrb_value prefix, mrb_int len)
{
#ifdef MRB_UTF8_STRING
  struct RString *s = mrb_str_ptr(str);
  if (RSTR_SINGLE_BYTE_P(s) || RSTR_BINARY_P(mrb_str_ptr(prefix))) return TRUE;
  const char *b = RSTR_PTR(s);
  const char *p = b + len;
  return mrb_utf8_char_head(b, p, b + RSTR_LEN(s)) == p;
#else
  (void)str; (void)prefix; (void)len;
  return TRUE;
#endif
}

/*
 *  call-seq:
 *     str.start_with?([prefixes]+)   -> true or false
 *
 *  Returns true if `str` starts with one of the `prefixes` given.
 *
 *    "hello".start_with?("hell")               #=> true
 *
 *    # returns true if one of the prefixes matches.
 *    "hello".start_with?("heaven", "hell")     #=> true
 *    "hello".start_with?("heaven", "paradise") #=> false
 *    "h".start_with?("heaven", "hell")         #=> false
 */
static mrb_value
str_start_with(mrb_state *mrb, mrb_value self)
{
  const mrb_value *argv;
  mrb_int argc;
  mrb_get_args(mrb, "*", &argv, &argc);

  for (mrb_int i = 0; i < argc; i++) {
    int ai = mrb_gc_arena_save(mrb);
    mrb_value sub = argv[i];
    mrb_ensure_string_type(mrb, sub);
    mrb_gc_arena_restore(mrb, ai);
    size_t len_l = RSTRING_LEN(self);
    size_t len_r = RSTRING_LEN(sub);
    if (len_l >= len_r) {
      if (memcmp(RSTRING_PTR(self), RSTRING_PTR(sub), len_r) == 0 &&
          str_prefix_at_boundary_p(self, sub, (mrb_int)len_r)) {
        return mrb_true_value();
      }
    }
  }
  return mrb_false_value();
}

/*
 *  call-seq:
 *     str.end_with?([suffixes]+)   -> true or false
 *
 *  Returns true if `str` ends with one of the `suffixes` given.
 */
static mrb_value
str_end_with(mrb_state *mrb, mrb_value self)
{
  const mrb_value *argv;
  mrb_int argc;
  mrb_get_args(mrb, "*", &argv, &argc);

  for (mrb_int i = 0; i < argc; i++) {
    int ai = mrb_gc_arena_save(mrb);
    mrb_value sub = argv[i];
    mrb_ensure_string_type(mrb, sub);
    mrb_gc_arena_restore(mrb, ai);
    /* A suffix whose bytes are not the encoding it is taken to be in ends
       nothing, the way one is found nowhere by String#index. */
    if (!mrb_str_valid_encoding_p(mrb, sub)) continue;
    size_t len_l = RSTRING_LEN(self);
    size_t len_r = RSTRING_LEN(sub);
    if (len_l >= len_r) {
      if (memcmp(RSTRING_PTR(self) + (len_l - len_r),
                 RSTRING_PTR(sub),
                 len_r) == 0) {
        return mrb_true_value();
      }
    }
  }
  return mrb_false_value();
}

/* Store character ranges without expanding them, including literal characters
 * as one-element ranges. The backing array is GC-managed so parse errors and
 * allocation failures do not leak partially compiled patterns. An array rather
 * than a string, because the range table is scratch space and must not inherit
 * the user-facing MRB_STR_LENGTH_MAX cap that a string carries on some
 * platforms: a long pattern would otherwise raise there for its own size. */
struct tr_range {
  mrb_int first, last;
};

struct tr_pattern {
  mrb_value ranges;
  uint8_t bitmap[32];
  mrb_bool reverse;
};

/* An upper bound on the number of ranges a pattern may hold, so the ranges
 * array stays within MRB_ARY_LENGTH_MAX and the pattern is rejected the same
 * way on every platform rather than tripping a container limit only where one
 * is set. This is the long-standing tr limit, kept as matz asked. */
#define TR_RANGE_MAX 65535

static void
tr_validate(mrb_state *mrb, mrb_value str)
{
  if (!mrb_str_valid_encoding_p(mrb, str)) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "invalid UTF-8 byte sequence");
  }
}

static mrb_int
tr_next(const char **p, const char *end, mrb_bool binary)
{
#ifdef MRB_UTF8_STRING
  if (!binary && (unsigned char)**p >= 0x80) {
    mrb_int len;
    mrb_int cp = (mrb_int)mrb_utf8_decode(*p, end, &len);
    *p += len;
    return cp;
  }
#else
  (void)end;
  (void)binary;
#endif
  return (unsigned char)*(*p)++;
}

static mrb_int
tr_pattern_next(const char **p, const char *end, mrb_bool binary)
{
  mrb_int cp = tr_next(p, end, binary);
  if (cp == '\\' && *p < end) cp = tr_next(p, end, binary);
  return cp;
}

static struct tr_pattern
tr_parse_pattern(mrb_state *mrb, mrb_value str, mrb_bool reverse)
{
  tr_validate(mrb, str);
  struct tr_pattern pat;
  memset(pat.bitmap, 0, sizeof(pat.bitmap));
  pat.ranges = mrb_ary_new(mrb);
  const char *p = RSTRING_PTR(str), *end = p + RSTRING_LEN(str);
  mrb_bool binary = RSTR_BINARY_P(mrb_str_ptr(str));
  pat.reverse = reverse && end - p > 1 && *p == '^';
  if (pat.reverse) p++;
  mrb_int total = 0;
  while (p < end) {
    struct tr_range range;
    range.first = range.last = tr_pattern_next(&p, end, binary);
    if (end - p > 1 && *p == '-') {
      p++;
      /* A backslash at a range endpoint is literal, not an escape. */
      range.last = tr_next(&p, end, binary);
      if (range.first > range.last) {
        mrb_raise(mrb, E_ARGUMENT_ERROR, "invalid character range");
      }
    }
    mrb_int n = range.last - range.first + 1;
    if (total > MRB_INT_MAX - n) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "tr pattern too long");
    }
    total += n;
    if (RARRAY_LEN(pat.ranges) >= TR_RANGE_MAX * 2) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "tr pattern too long (max 65535)");
    }
    for (mrb_int ch = range.first; ch <= range.last && ch < 256; ch++) {
      pat.bitmap[ch / 8] |= 1u << (ch % 8);
    }
    mrb_ary_push(mrb, pat.ranges, mrb_fixnum_value(range.first));
    mrb_ary_push(mrb, pat.ranges, mrb_fixnum_value(range.last));
  }
  return pat;
}

static mrb_int
tr_find_character(const struct tr_pattern *pat, mrb_int ch)
{
  /* the ranges need no look for a byte that is in none of them */
  if (ch < 256 && !(pat->bitmap[ch / 8] & (1u << (ch % 8)))) {
    return pat->reverse ? MRB_INT_MAX : -1;
  }

  const mrb_value *r = RARRAY_PTR(pat->ranges);
  mrb_int len = RARRAY_LEN(pat->ranges), found = -1, offset = 0;
  for (mrb_int i = 0; i < len; i += 2) {
    mrb_int first = mrb_fixnum(r[i]), last = mrb_fixnum(r[i+1]);
    if (first <= ch && ch <= last) found = offset + (ch - first);
    offset += last - first + 1;
  }
  return pat->reverse ? (found < 0 ? MRB_INT_MAX : -1) : found;
}

/* Keep byte-sized set membership constant-time; larger characters use the
 * same ranges as transliteration, without allocating a Unicode-sized table. */
static mrb_bool
tr_matches(const struct tr_pattern *pat, mrb_int ch)
{
  if (ch < 256) {
    mrb_bool found = (pat->bitmap[ch / 8] & (1u << (ch % 8))) != 0;
    return found != pat->reverse;
  }
  return tr_find_character(pat, ch) >= 0;
}

/* The character sets given to String#count, #delete and #squeeze. A character
 * matches when it is in all of them, so with no set every character does. */
struct tr_sets {
  struct tr_pattern one, *pats;
  mrb_int len;
};

static void
tr_parse_sets(mrb_state *mrb, struct tr_sets *sets, const mrb_value *args, mrb_int len)
{
  sets->pats = &sets->one;
  sets->len = len;
  if (len <= 1) {
    if (len == 1) sets->one = tr_parse_pattern(mrb, mrb_ensure_string_type(mrb, args[0]), TRUE);
    return;
  }
  sets->pats = (struct tr_pattern*)mrb_temp_alloc(mrb, sizeof(struct tr_pattern) * len);
  /* keeps the ranges of every set alive with one arena slot */
  mrb_value ranges = mrb_ary_new_capa(mrb, len);
  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int i = 0; i < len; i++) {
    sets->pats[i] = tr_parse_pattern(mrb, mrb_ensure_string_type(mrb, args[i]), TRUE);
    mrb_ary_push(mrb, ranges, sets->pats[i].ranges);
    mrb_gc_arena_restore(mrb, ai);
  }
}

static mrb_bool
tr_sets_match(const struct tr_sets *sets, mrb_int ch)
{
  if (sets->len == 1) return tr_matches(&sets->one, ch);
  for (mrb_int i = 0; i < sets->len; i++) {
    if (!tr_matches(&sets->pats[i], ch)) return FALSE;
  }
  return TRUE;
}

static mrb_int
tr_get_character(const struct tr_pattern *pat, mrb_int index)
{
  const mrb_value *r = RARRAY_PTR(pat->ranges);
  mrb_int len = RARRAY_LEN(pat->ranges), last = -1;
  for (mrb_int i = 0; i < len; i += 2) {
    mrb_int first = mrb_fixnum(r[i]), rlast = mrb_fixnum(r[i+1]);
    mrb_int n = rlast - first + 1;
    if (index < n) return first + index;
    index -= n;
    last = rlast;
  }
  return last;
}

/* The new contents of the receiver. The characters gather in `buf`: appending
 * them to the string one by one takes several times longer. */
struct tr_result {
  mrb_value str;
  mrb_int len;
  char buf[128];
};

static void
tr_result_init(mrb_state *mrb, struct tr_result *res, mrb_value str)
{
  res->str = mrb_str_new(mrb, NULL, 0);
  RSTR_ENC_COPY(mrb_str_ptr(res->str), mrb_str_ptr(str));
  res->len = 0;
}

static void
tr_result_flush(mrb_state *mrb, struct tr_result *res)
{
  mrb_str_cat(mrb, res->str, res->buf, res->len);
  res->len = 0;
}

static inline void
tr_result_add(mrb_state *mrb, struct tr_result *res, const char *p, mrb_int len)
{
  if (res->len + len > (mrb_int)sizeof(res->buf)) tr_result_flush(mrb, res);
  for (mrb_int i = 0; i < len; i++) {
    res->buf[res->len++] = p[i];
  }
}

/* Commit only after reading the receiver and patterns in full: any of the
 * arguments may be the receiver itself, and replacements may grow in bytes. */
static void
tr_commit(mrb_state *mrb, mrb_value str, struct tr_result *res)
{
  tr_result_flush(mrb, res);
  mrb_str_resize(mrb, str, RSTRING_LEN(res->str));
  memcpy(RSTRING_PTR(str), RSTRING_PTR(res->str), RSTRING_LEN(res->str));
  RSTR_ENC_COPY(mrb_str_ptr(str), mrb_str_ptr(res->str));
}

static mrb_bool
str_tr(mrb_state *mrb, mrb_value str, mrb_value p1, mrb_value p2, mrb_bool squeeze)
{
  mrb_check_frozen(mrb, mrb_str_ptr(str));
  tr_validate(mrb, str);
  struct tr_pattern pat = tr_parse_pattern(mrb, p1, TRUE);
  struct tr_pattern rep = tr_parse_pattern(mrb, p2, FALSE);
  struct tr_result res;
  tr_result_init(mrb, &res, str);
  mrb_bool binary = RSTR_BINARY_P(mrb_str_ptr(str)), changed = FALSE;
  mrb_int last = -1;
  const char *p = RSTRING_PTR(str), *end = p + RSTRING_LEN(str);
  while (p < end) {
    const char *start = p;
    mrb_int ch = tr_next(&p, end, binary);
    mrb_int index = tr_find_character(&pat, ch);
    if (index < 0) {
      tr_result_add(mrb, &res, start, p - start);
      last = -1;
      continue;
    }
    changed = TRUE;
    ch = tr_get_character(&rep, index);
    if (ch < 0 || (squeeze && ch == last)) continue;
    last = ch;
    char buf[4];
    mrb_int len = 1;
#ifdef MRB_UTF8_STRING
    if (!RSTR_BINARY_P(mrb_str_ptr(p2))) len = mrb_utf8_to_buf(buf, ch);
    else
#endif
      buf[0] = (char)ch;
    tr_result_add(mrb, &res, buf, len);
    if (RSTR_BINARY_P(mrb_str_ptr(p2)) && ch >= 0x80) {
      RSTR_ENCODING_SET(mrb_str_ptr(res.str), MRB_STR_ENCODING_BINARY);
    }
  }
  if (changed) {
    tr_commit(mrb, str, &res);
  }
  return changed;
}

/*
 * call-seq:
 *   str.tr(from_str, to_str)   => new_str
 *
 * Returns a copy of str with the characters in from_str replaced by the
 * corresponding characters in to_str.  If to_str is shorter than from_str,
 * it is padded with its last character in order to maintain the
 * correspondence.
 *
 *  "hello".tr('el', 'ip')      #=> "hippo"
 *  "hello".tr('aeiou', '*')    #=> "h*ll*"
 *  "hello".tr('aeiou', 'AA*')  #=> "hAll*"
 *
 * Both strings may use the c1-c2 notation to denote ranges of characters,
 * and from_str may start with a ^, which denotes all characters except
 * those listed.
 *
 *  "hello".tr('a-y', 'b-z')    #=> "ifmmp"
 *  "hello".tr('^aeiou', '*')   #=> "*e**o"
 *
 * The backslash character \ can be used to escape ^ or - and is otherwise
 * ignored unless it appears at the end of a range or the end of the
 * from_str or to_str:
 *
 *
 *  "hello^world".tr("\\^aeiou", "*") #=> "h*ll**w*rld"
 *  "hello-world".tr("a\\-eo", "*")   #=> "h*ll**w*rld"
 *
 *  "hello\r\nworld".tr("\r", "")   #=> "hello\nworld"
 *  "hello\r\nworld".tr("\\r", "")  #=> "hello\r\nwold"
 *  "hello\r\nworld".tr("\\\r", "") #=> "hello\nworld"
 *
 *  "X['\\b']".tr("X\\", "")   #=> "['b']"
 *  "X['\\b']".tr("X-\\]", "") #=> "'b'"
 *
 * With MRB_UTF8_STRING, UTF-8 strings are transliterated by Unicode codepoint.
 * Binary strings and builds without MRB_UTF8_STRING use byte values.
 */
static mrb_value
str_tr_m(mrb_state *mrb, mrb_value str)
{
  mrb_value p1, p2;

  mrb_get_args(mrb, "SS", &p1, &p2);
  mrb_value dup = mrb_str_dup(mrb, str);
  str_tr(mrb, dup, p1, p2, FALSE);
  return dup;
}

/*
 * call-seq:
 *   str.tr!(from_str, to_str)   -> str or nil
 *
 * Translates str in place, using the same rules as String#tr.
 * Returns str, or nil if no changes were made.
 */
static mrb_value
str_tr_bang(mrb_state *mrb, mrb_value str)
{
  mrb_value p1, p2;

  mrb_get_args(mrb, "SS", &p1, &p2);
  if (str_tr(mrb, str, p1, p2, FALSE)) {
    return str;
  }
  return mrb_nil_value();
}

/*
 * call-seq:
 *   str.tr_s(from_str, to_str)   -> new_str
 *
 * Processes a copy of str as described under String#tr, then removes
 * duplicate characters in regions that were affected by the translation.
 *
 *  "hello".tr_s('l', 'r')     #=> "hero"
 *  "hello".tr_s('el', '*')    #=> "h*o"
 *  "hello".tr_s('el', 'hx')   #=> "hhxo"
 */
static mrb_value
str_tr_s(mrb_state *mrb, mrb_value str)
{
  mrb_value p1, p2;

  mrb_get_args(mrb, "SS", &p1, &p2);
  mrb_value dup = mrb_str_dup(mrb, str);
  str_tr(mrb, dup, p1, p2, TRUE);
  return dup;
}

/*
 * call-seq:
 *   str.tr_s!(from_str, to_str)   -> str or nil
 *
 * Performs String#tr_s processing on str in place, returning
 * str, or nil if no changes were made.
 */
static mrb_value
str_tr_s_bang(mrb_state *mrb, mrb_value str)
{
  mrb_value p1, p2;

  mrb_get_args(mrb, "SS", &p1, &p2);
  if (str_tr(mrb, str, p1, p2, TRUE)) {
    return str;
  }
  return mrb_nil_value();
}

static mrb_bool
str_filter(mrb_state *mrb, mrb_value str, const mrb_value *args, mrb_int len, mrb_bool squeeze)
{
  mrb_check_frozen(mrb, mrb_str_ptr(str));
  tr_validate(mrb, str);
  struct tr_sets sets;
  tr_parse_sets(mrb, &sets, args, len);
  /* The sets hold no pointer into the arguments, any of which may be the
   * receiver, and what is left is never longer: the characters move down in
   * place, once there is one to drop. */
  mrb_bool binary = RSTR_BINARY_P(mrb_str_ptr(str));
  mrb_int last = -1;
  char *dst = NULL;
  const char *p = RSTRING_PTR(str), *end = p + RSTRING_LEN(str);
  while (p < end) {
    const char *start = p;
    mrb_int ch = tr_next(&p, end, binary);
    if ((!squeeze || ch == last) && tr_sets_match(&sets, ch)) {
      if (!dst) {
        mrb_int pos = start - RSTRING_PTR(str), next = p - RSTRING_PTR(str);
        mrb_str_modify(mrb, mrb_str_ptr(str));
        dst = RSTRING_PTR(str) + pos;
        p = RSTRING_PTR(str) + next;
        end = RSTRING_PTR(str) + RSTRING_LEN(str);
      }
    }
    else if (dst) {
      while (start < p) *dst++ = *start++;
    }
    last = ch;
  }
  if (!dst) return FALSE;
  mrb_str_resize(mrb, str, dst - RSTRING_PTR(str));
  return TRUE;
}

/*
 * call-seq:
 *   str.squeeze([other_str]*)    -> new_str
 *
 * Builds a set of characters from the other_str
 * parameter(s) using the procedure described for String#count. Returns a
 * new string where runs of the same character that occur in this set are
 * replaced by a single character. If no arguments are given, all runs of
 * identical characters are replaced by a single character.
 *
 *  "yellow moon".squeeze                  #=> "yelow mon"
 *  "  now   is  the".squeeze(" ")         #=> " now is the"
 *  "putters shoot balls".squeeze("m-z")   #=> "puters shot balls"
 */
static mrb_value
str_squeeze_m(mrb_state *mrb, mrb_value str)
{
  const mrb_value *args;
  mrb_int len;

  mrb_get_args(mrb, "*!", &args, &len);
  mrb_value dup = mrb_str_dup(mrb, str);
  str_filter(mrb, dup, args, len, TRUE);
  return dup;
}

/*
 * call-seq:
 *   str.squeeze!([other_str]*)   -> str or nil
 *
 * Squeezes str in place, returning either str, or nil if no
 * changes were made.
 */
static mrb_value
str_squeeze_bang(mrb_state *mrb, mrb_value str)
{
  const mrb_value *args;
  mrb_int len;

  mrb_get_args(mrb, "*!", &args, &len);
  if (str_filter(mrb, str, args, len, TRUE)) {
    return str;
  }
  return mrb_nil_value();
}

/* The arguments of a method that takes one character set or more */
static mrb_int
tr_get_sets(mrb_state *mrb, const mrb_value **args)
{
  mrb_int len;
  mrb_get_args(mrb, "*!", args, &len);
  if (len == 0) mrb_argnum_error(mrb, 0, 1, -1);
  return len;
}

/* Internal helper for String#delete - returns new string with pattern characters removed */
static mrb_value
str_delete_m(mrb_state *mrb, mrb_value str)
{
  const mrb_value *args;
  mrb_int len = tr_get_sets(mrb, &args);
  mrb_value dup = mrb_str_dup(mrb, str);
  str_filter(mrb, dup, args, len, FALSE);
  return dup;
}

/* Internal helper for String#delete! - removes pattern characters in place */
static mrb_value
str_delete_bang(mrb_state *mrb, mrb_value str)
{
  const mrb_value *args;
  mrb_int len = tr_get_sets(mrb, &args);
  if (str_filter(mrb, str, args, len, FALSE)) {
    return str;
  }
  return mrb_nil_value();
}

/*
 * call_seq:
 *   str.count([other_str]+)   -> integer
 *
 * Each other_str parameter defines a set of characters to count in str.  The
 * intersection of these sets defines the characters to count.  An other_str that
 * starts with a caret ^ is negated.  The sequence c1-c2 means all
 * characters between c1 and c2.  The backslash character \ can be used to
 * escape ^ or - and is otherwise ignored unless it appears at the end of a
 * sequence or the end of other_str.
 */
static mrb_value
str_count(mrb_state *mrb, mrb_value str)
{
  const mrb_value *args;
  mrb_int len = tr_get_sets(mrb, &args);
  tr_validate(mrb, str);
  struct tr_sets sets;
  tr_parse_sets(mrb, &sets, args, len);
  const char *p = RSTRING_PTR(str), *end = p + RSTRING_LEN(str);
  mrb_int count = 0;
  while (p < end) {
    mrb_int ch = tr_next(&p, end, RSTR_BINARY_P(mrb_str_ptr(str)));
    if (tr_sets_match(&sets, ch)) count++;
  }
  return mrb_fixnum_value(count);
}

/*
 * call-seq:
 *   str.sum(bits = 16)   -> integer
 *
 * Returns a basic checksum of str: the sum of its bytes, modulo
 * 2**bits. With bits of zero or less, returns the sum as it is.
 *
 *   "abc".sum                #=> 294
 *   "abc".sum(8)             #=> 38
 *   ("\xff" * 1000).sum      #=> 58392
 *   ("\xff" * 1000).sum(0)   #=> 255000
 */
static mrb_value
str_sum(mrb_state *mrb, mrb_value str)
{
  mrb_int bits = 16;

  mrb_get_args(mrb, "|i", &bits);

  const unsigned char *p = (const unsigned char*)RSTRING_PTR(str);
  const unsigned char *end = p + RSTRING_LEN(str);
  /* 64 bits hold the sum of a string of up to 2**56 bytes, and past
     that still hold it modulo 2**64 */
  uint64_t sum = 0;

  while (p < end) sum += *p++;
  if (0 < bits && bits < 64) {
    sum &= ((uint64_t)1 << bits) - 1;
  }
  if (sum > (uint64_t)MRB_INT_MAX) {
#ifdef MRB_USE_BIGINT
    return mrb_bint_new_uint64(mrb, sum);
#else
    mrb_int_overflow(mrb, "sum");
#endif
  }
  return mrb_int_value(mrb, (mrb_int)sum);
}

/* Internal helper for String#hex - converts hex string to integer */
static mrb_value
str_hex(mrb_state *mrb, mrb_value self)
{
  return mrb_str_to_integer(mrb, self, 16, FALSE);
}

/* Internal helper for String#oct - converts octal string to integer; a
   negative base honors a 0b, 0o, 0d or 0x prefix, as CRuby's oct does */
static mrb_value
str_oct(mrb_state *mrb, mrb_value self)
{
  return mrb_str_to_integer(mrb, self, -8, FALSE);
}

/*
 *  call-seq:
 *     string.chr    ->  string
 *
 *  Returns a one-character string at the beginning of the string.
 *
 *     a = "abcde"
 *     a.chr    #=> "a"
 */
static mrb_value
str_chr(mrb_state *mrb, mrb_value self)
{
  return mrb_str_substr(mrb, self, 0, 1);
}

/*
 *  call-seq:
 *     int.chr([encoding])  ->  string
 *
 *  Returns a string containing the character represented by the `int`'s value
 *  according to `encoding`. +"ASCII-8BIT"+ (+"BINARY"+) and +"UTF-8"+ (only
 *  with `MRB_UTF8_STRING`) can be specified as `encoding` (default is
 *  +"ASCII-8BIT"+).
 *
 *     65.chr                  #=> "A"
 *     230.chr                 #=> "\xE6"
 *     230.chr("ASCII-8BIT")   #=> "\xE6"
 *     230.chr("UTF-8")        #=> "\u00E6"
 */
static mrb_value
int_chr(mrb_state *mrb, mrb_value num)
{
  mrb_value enc;
  mrb_bool enc_given;

  mrb_get_args(mrb, "|S?", &enc, &enc_given);
  if (!enc_given ||
      MRB_STR_CASECMP_P(enc, ENC_ASCII_8BIT) ||
      MRB_STR_CASECMP_P(enc, ENC_BINARY)) {
    return int_chr_binary(mrb, num);
  }
#ifdef MRB_UTF8_STRING
  else if (MRB_STR_CASECMP_P(enc, ENC_UTF8)) {
    return int_chr_utf8(mrb, num);
  }
#endif
  else {
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "unknown encoding name - %v", enc);
  }
  /* not reached */
  return mrb_nil_value();
}

/* String#succ steps the last character of a string, and it steps a run of
   ASCII letters or digits the way an odometer does: the rightmost one that
   can go up goes up, and one that cannot ('9', 'z', 'Z') wraps to the start of
   its run and carries into the one before it. What a step did to a character
   is one of these three, which is what CRuby's `enc_succ_char()` and
   `enc_succ_alnum_char()` answer. */
enum succ_step {
  SUCC_NOT_CHAR,   /* not one this walk steps; left as it is, walk moves on */
  SUCC_FOUND,      /* stepped in place; the walk is done */
  SUCC_WRAPPED     /* wrapped to the start of its run; the walk carries on */
};

/* Where the character before `p` starts, and how many bytes the character at
   `p` covers, in the reading the string has. A string read as bytes has a
   character per byte, and so has every string of a build without
   MRB_UTF8_STRING; a UTF-8 string steps by character, and a run of bytes in
   it that spells no character has length 0 here, which is what the walks
   below step over without touching. */
static char*
succ_prev_char(char *sbeg, char *p, char *e, mrb_bool chars)
{
#ifdef MRB_UTF8_STRING
  if (chars) return (char*)mrb_utf8_char_head(sbeg, p - 1, e);
#else
  (void)sbeg; (void)e; (void)chars;
#endif
  return p - 1;
}

static mrb_int
succ_char_len(char *p, char *e, mrb_bool chars)
{
#ifdef MRB_UTF8_STRING
  if (chars) {
    mrb_int len = mrb_utf8len(p, e);
    return (len == 1 && (unsigned char)*p >= 0x80) ? 0 : len;
  }
#else
  (void)p; (void)e; (void)chars;
#endif
  return 1;
}

#ifdef MRB_UTF8_STRING
/* Whether `cp` is the code point that spells a character of `len` bytes after
   the one at `p`: it is written there when it is. A surrogate spells no
   character, and neither does the byte length growing, since a wider
   character would move every character behind it. */
static mrb_bool
succ_utf8_write(char *p, mrb_int len, mrb_int cp)
{
  char buf[4];

  if (0xD800 <= cp && cp <= 0xDFFF) return FALSE;
  if (mrb_utf8_to_buf(buf, cp) != len) return FALSE;
  memcpy(p, buf, len);
  return TRUE;
}

/* The first character of each byte length, which is where a wrap of that
   length goes back to when nothing before it is left to wrap to. */
static const mrb_int succ_first_of_len[] = { 0, 0, 0x80, 0x800, 0x10000 };

/* The code point after `cp`, over the surrogates, which spell no character. */
static mrb_int
succ_next_cp(mrb_int cp)
{
  return cp + 1 == 0xD800 ? 0xE000 : cp + 1;
}
#endif

#if defined(MRB_UTF8_STRING) && !defined(MRB_USE_ASCII_CTYPE)
/* Which letters and digits there are above ASCII, and where each run of them
   starts, out of the Unicode character database. A build that reads its
   strings as bytes has nothing above ASCII to ask about, and one narrowed by
   MRB_USE_ASCII_CTYPE answers that nothing above ASCII is a letter or a
   digit, which is the trade it already makes for case: the table is compiled
   into neither. */
#include "str_alnum.h"

/* Which of the two the character `cp` is, or 0 for neither, and where the run
   holding it starts. Nothing is both, so a run is as long as its kind goes,
   and its start is what a wrap goes back to. */
static uint32_t
succ_alnum_run(mrb_int cp, mrb_int *start)
{
  size_t lo = 0, hi = STR_ALNUM_RUN_COUNT;

  if (cp < STR_ALNUM_MIN) return 0;
  while (hi - lo > 1) {
    size_t mid = (lo + hi) / 2;
    if ((mrb_int)(str_alnum_runs[mid] >> STR_ALNUM_MASK_BITS) <= cp) lo = mid;
    else hi = mid;
  }
  *start = (mrb_int)(str_alnum_runs[lo] >> STR_ALNUM_MASK_BITS);
  return str_alnum_runs[lo] & ((1u << STR_ALNUM_MASK_BITS) - 1);
}
#endif

/* Step the character at `p` as an alphanumeric, which is what String#succ
   looks for first. A letter or a digit steps within its own run: to the next
   one of its kind where there is one, and where there is not, back to the
   first of the run, leaving the run's carry (its first member, or the digit
   after it) in `carry` for the character before it. Anything else, and every
   byte of a string read as bytes, is not one.

   Which characters those are above ASCII is str_alnum.h's to say, and it says
   what CRuby's `enc_succ_alnum_char()` asks its encoding, so "ת" steps to
   "אא" and "ｚ" to "ａ" with a carry. The step over one code point that is
   not of the kind is CRuby's too: it is what takes "Ρ" to "Σ" over the
   unassigned U+03A2. A build with no table above ASCII finds nothing there to
   step, and the walk moves on to the character before it. */
static enum succ_step
succ_alnum(char *p, mrb_int len, char *carry, mrb_int *carry_len)
{
  unsigned char c = (unsigned char)*p;

  if (len == 1) {
    if (!ISALNUM(c)) return SUCC_NOT_CHAR;
    *carry_len = 1;
    if (c == '9') { *p = '0'; *carry = '1'; return SUCC_WRAPPED; }
    if (c == 'z') { *p = 'a'; *carry = 'a'; return SUCC_WRAPPED; }
    if (c == 'Z') { *p = 'A'; *carry = 'A'; return SUCC_WRAPPED; }
    *p = (char)(c + 1);
    return SUCC_FOUND;
  }
#if defined(MRB_UTF8_STRING) && !defined(MRB_USE_ASCII_CTYPE)
  {
    mrb_int l, start, first, next, cp = (mrb_int)mrb_utf8_decode(p, p + len, &l);
    uint32_t kind = succ_alnum_run(cp, &start);
    int step;

    if (kind == 0) return SUCC_NOT_CHAR;

    for (step = 0, next = cp; step < 2; step++) {
      mrb_int at;
      next = succ_next_cp(next);
      if (succ_alnum_run(next, &at) == kind && succ_utf8_write(p, len, next)) {
        return SUCC_FOUND;
      }
    }

    /* Nothing of the kind is left at this byte length, so the run wraps. A
       character alone in its run has nowhere to wrap to and is not one this
       walk steps. */
    first = start > succ_first_of_len[len] ? start : succ_first_of_len[len];
    if (first == cp) return SUCC_NOT_CHAR;
    succ_utf8_write(p, len, first);
    *carry_len = mrb_utf8_to_buf(carry, kind == STR_ALNUM_DIGIT ? first + 1 : first);
    return SUCC_WRAPPED;
  }
#else
  return SUCC_NOT_CHAR;
#endif
}

/* Step the character at `p` as a character, which is what String#succ falls
   back to when the string holds no alphanumeric: the next one that spells a
   character of the same byte length. A byte steps to the next byte and 0xFF
   wraps to 0x00; a UTF-8 character steps to the next code point, over the
   surrogates, and wraps to the first character of its byte length ("\u{7FF}"
   to "\u{80}") where the next would take one more. */
static enum succ_step
succ_char(char *p, mrb_int len, mrb_bool chars)
{
#ifdef MRB_UTF8_STRING
  if (chars) {
    mrb_int l;
    mrb_int cp = (mrb_int)mrb_utf8_decode(p, p + len, &l);
    if (succ_utf8_write(p, len, succ_next_cp(cp))) return SUCC_FOUND;
    succ_utf8_write(p, len, succ_first_of_len[len]);
    return SUCC_WRAPPED;
  }
#else
  (void)len; (void)chars;
#endif
  if ((unsigned char)*p == 0xFF) {
    *p = 0;
    return SUCC_WRAPPED;
  }
  (*p)++;
  return SUCC_FOUND;
}

/*
 *  call-seq:
 *     string.succ    ->  string
 *
 *  Returns next sequence of the string;
 *
 *     a = "bed"
 *     a.succ    #=> "bee"
 */
static mrb_value
str_succ_bang(mrb_state *mrb, mrb_value self)
{
  struct RString *s = mrb_str_ptr(self);
  mrb_int slen = RSTR_LEN(s);
  char *sbeg, *e, *p, *last_alnum = NULL;
  mrb_bool chars = FALSE, found_alnum = FALSE;
  char carry[4] = { '\1' };
  mrb_int carry_len = 1, carry_pos = 0;
  enum succ_step step = SUCC_FOUND;

  mrb_str_modify(mrb, s);
  if (slen == 0) return self;
#ifdef MRB_UTF8_STRING
  chars = !RSTR_BINARY_P(s);
#endif
  sbeg = RSTR_PTR(s);
  e = sbeg + slen;

  /* The rightmost alphanumeric steps; one that wraps carries into the
     alphanumeric before it, across whatever is not one, but a letter does not
     carry into a digit nor a digit into a letter across such a gap: "1.9" is
     "2.0" and "a-z" is "b-a", while "1-z" is "1-aa". */
  p = e;
  while (p > sbeg) {
    mrb_int len;
    p = succ_prev_char(sbeg, p, e, chars);
    if (step == SUCC_NOT_CHAR && last_alnum &&
        (ISALPHA(*last_alnum) ? ISDIGIT(*p) :
         ISDIGIT(*last_alnum) ? ISALPHA(*p) : FALSE)) {
      break;
    }
    len = succ_char_len(p, e, chars);
    if (len == 0) continue;
    step = succ_alnum(p, len, carry, &carry_len);
    if (step == SUCC_NOT_CHAR) continue;
    if (step == SUCC_FOUND) return self;
    last_alnum = p;
    found_alnum = TRUE;
    carry_pos = p - sbeg;
  }

  /* No alphanumeric: the last character steps instead, and one that wraps
     carries into the character before it. */
  if (!found_alnum) {
    p = e;
    while (p > sbeg) {
      mrb_int len;
      p = succ_prev_char(sbeg, p, e, chars);
      len = succ_char_len(p, e, chars);
      if (len == 0) continue;
      if (succ_char(p, len, chars) == SUCC_FOUND) return self;
      carry_pos = p - sbeg;
    }
  }

  /* Everything that could carry has wrapped, so the carry goes in before the
     leftmost character that did: "zz" to "aaa", "\xff\xff".b to
     "\x01\x00\x00", and "\xff" read as UTF-8, which spells nothing to step,
     to "\x01\xff". The carry of a wrap above ASCII is a character of that
     run, so what goes in is as wide as it is: "ת" to "אא". */
  mrb_str_resize(mrb, self, slen + carry_len);
  sbeg = RSTR_PTR(s);
  memmove(sbeg + carry_pos + carry_len, sbeg + carry_pos, slen - carry_pos);
  memcpy(sbeg + carry_pos, carry, carry_len);
  return self;
}

static mrb_value
str_succ(mrb_state *mrb, mrb_value self)
{
  mrb_value str = mrb_str_dup(mrb, self);
  str_succ_bang(mrb, str);
  return str;
}

#ifdef MRB_UTF8_STRING
/* Decodes the UTF-8 character starting at p, storing its byte length through
   lenp when that is not NULL. mrb_utf8_decode() hands back a rejected
   sequence as its lead byte over one byte; String treats that as an error. */
MRB_INLINE mrb_int
utf8code(mrb_state* mrb, const unsigned char* p, const unsigned char *e, mrb_int *lenp)
{
  mrb_int len;
  uint32_t cp = mrb_utf8_decode((const char*)p, (const char*)e, &len);
  if (lenp) *lenp = len;
  if (len == 1 && p[0] >= 0x80) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "invalid UTF-8 byte sequence");
  }
  return (mrb_int)cp;
}

static mrb_value
str_ord(mrb_state* mrb, mrb_value str)
{
  struct RString *s = mrb_str_ptr(str);
  const unsigned char *p = (unsigned char*)RSTR_PTR(s);
  const unsigned char *e = p + RSTR_LEN(s);
  mrb_int c;

  if (p == e) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "empty string");
  }
  if (RSTR_SINGLE_BYTE_P(s)) {
    c = p[0];
  }
  else {
    c = utf8code(mrb, p, e, NULL);
  }
  return mrb_fixnum_value(c);
}

/* Returns the byte length of a valid UTF-8 char starting at p, or -1 for
   any invalid sequence (illegal lead byte, truncated tail, invalid
   continuation byte, overlong encoding, UTF-16 surrogate, or codepoint
   above U+10FFFF). Like utf8code() but reports rather than raises. */
static mrb_int
str_scrub_char_len(const unsigned char *p, const unsigned char *e)
{
  mrb_int len = mrb_utf8len((const char*)p, (const char*)e);
  if (len == 1 && p[0] >= 0x80) return -1;
  return len;
}

/* The byte length of the maximal subpart at p, which is the longest prefix
   that could still have grown into a well-formed sequence. Unicode 3.9 gives
   one U+FFFD to each of those rather than one to a whole run of bad bytes, so
   "\xE0\x80\xAF" is three replacements and a truncated "\xE3\x81" is one.
   Only called where the sequence at p is known to be ill-formed. */
static mrb_int
str_scrub_subpart_len(const unsigned char *p, const unsigned char *e)
{
  unsigned char c = p[0], lo = 0x80, hi = 0xBF;
  mrb_int want;

  /* a byte that leads nothing stands alone, continuation bytes included */
  if (c < 0xC2 || 0xF4 < c) return 1;
  if (c < 0xE0)      want = 2;
  else if (c < 0xF0) want = 3;
  else               want = 4;
  /* the second byte is the one whose range depends on the lead */
  switch (c) {
  case 0xE0: lo = 0xA0; break;
  case 0xED: hi = 0x9F; break;
  case 0xF0: lo = 0x90; break;
  case 0xF4: hi = 0x8F; break;
  }

  mrb_int n = 1;
  while (n < want && p + n < e) {
    unsigned char b = p[n];
    if (n == 1 ? (b < lo || hi < b) : (b < 0x80 || 0xBF < b)) break;
    n++;
  }
  return n;
}

static void
str_scrub_validate_replacement(mrb_state *mrb, mrb_value repl)
{
  const unsigned char *p = (const unsigned char*)RSTRING_PTR(repl);
  const unsigned char *e = p + RSTRING_LEN(repl);
  while (p < e) {
    mrb_int len = str_scrub_char_len(p, e);
    if (len < 0) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "replacement must be valid UTF-8");
    }
    p += len;
  }
}

/* Core of String#scrub for the no-block case. Returns a new string with
   each maximal run of invalid UTF-8 bytes replaced by `repl` (or U+FFFD
   if `repl` is nil). Already-valid strings are returned via mrb_str_dup. */
static mrb_value
str_scrub_core(mrb_state *mrb, mrb_value self)
{
  mrb_value repl = mrb_nil_value();
  mrb_get_args(mrb, "|S!", &repl);

  const char *replace;
  mrb_int replace_len;
  if (mrb_nil_p(repl)) {
    replace = "\xEF\xBF\xBD";  /* U+FFFD REPLACEMENT CHARACTER */
    replace_len = 3;
  }
  else {
    str_scrub_validate_replacement(mrb, repl);
    replace = RSTRING_PTR(repl);
    replace_len = RSTRING_LEN(repl);
  }

  struct RString *s = mrb_str_ptr(self);
  if (RSTR_SINGLE_BYTE_P(s)) {
    return mrb_str_dup(mrb, self);
  }

  const unsigned char *p = (const unsigned char*)RSTR_PTR(s);
  const unsigned char *e = p + RSTR_LEN(s);
  const unsigned char *valid_start = p;
  const unsigned char *q = p;
  mrb_value result = mrb_nil_value();  /* lazily allocated on first invalid byte */

  while (q < e) {
    mrb_int len = str_scrub_char_len(q, e);
    if (len < 0) {
      if (mrb_nil_p(result)) {
        result = mrb_str_new(mrb, NULL, 0);
      }
      mrb_str_cat(mrb, result, (const char*)valid_start, q - valid_start);
      mrb_str_cat(mrb, result, replace, replace_len);
      q += str_scrub_subpart_len(q, e);
      valid_start = q;
    }
    else {
      q += len;
    }
  }

  if (mrb_nil_p(result)) {
    return mrb_str_dup(mrb, self);  /* already valid */
  }
  mrb_str_cat(mrb, result, (const char*)valid_start, q - valid_start);
  return result;
}

/* Splits self into alternating valid/invalid byte runs and returns them
   as an Array of strings ([valid, invalid, valid, ...], odd length).
   Used by the block form of String#scrub in mrblib; the block can then
   map each invalid run to a replacement of its choosing without the C
   side having to call back into the VM. */
static mrb_value
str_scrub_chunks(mrb_state *mrb, mrb_value self)
{
  mrb_value ary = mrb_ary_new(mrb);
  struct RString *s = mrb_str_ptr(self);
  if (RSTR_SINGLE_BYTE_P(s)) {
    mrb_ary_push(mrb, ary, mrb_str_dup(mrb, self));
    return ary;
  }
  const unsigned char *p = (const unsigned char*)RSTR_PTR(s);
  const unsigned char *e = p + RSTR_LEN(s);
  const unsigned char *valid_start = p;
  const unsigned char *q = p;
  while (q < e) {
    mrb_int len = str_scrub_char_len(q, e);
    if (len < 0) {
      mrb_ary_push(mrb, ary, mrb_str_new(mrb, (const char*)valid_start, q - valid_start));
      const unsigned char *invalid_start = q;
      q += str_scrub_subpart_len(q, e);
      mrb_ary_push(mrb, ary, mrb_str_new(mrb, (const char*)invalid_start, q - invalid_start));
      valid_start = q;
    }
    else {
      q += len;
    }
  }
  mrb_ary_push(mrb, ary, mrb_str_new(mrb, (const char*)valid_start, q - valid_start));
  return ary;
}

/* Internal helper for String#codepoints - returns array of character codepoints */
static mrb_value
str_codepoints(mrb_state *mrb, mrb_value str)
{
  struct RString *s = mrb_str_ptr(str);
  const unsigned char *p = (unsigned char*)RSTR_PTR(s);
  const unsigned char *e = p + RSTR_LEN(s);

  mrb->c->ci->mid = 0;
  mrb_value result = mrb_ary_new(mrb);
  if (RSTR_SINGLE_BYTE_P(s)) {
    while (p < e) {
      mrb_ary_push(mrb, result, mrb_int_value(mrb, (mrb_int)*p));
      p++;
    }
  }
  else {
    while (p < e) {
      mrb_int len;
      mrb_int c = utf8code(mrb, p, e, &len);
      mrb_ary_push(mrb, result, mrb_int_value(mrb, c));
      p += len;
    }
  }
  return result;
}
#else
static mrb_value
str_ord(mrb_state* mrb, mrb_value str)
{
  if (RSTRING_LEN(str) == 0)
    mrb_raise(mrb, E_ARGUMENT_ERROR, "empty string");
  return mrb_fixnum_value((unsigned char)RSTRING_PTR(str)[0]);
}

static mrb_value
str_codepoints(mrb_state *mrb, mrb_value self)
{
  char *p = RSTRING_PTR(self);
  char *e = p + RSTRING_LEN(self);

  mrb->c->ci->mid = 0;
  mrb_value result = mrb_ary_new(mrb);
  while (p < e) {
    mrb_ary_push(mrb, result, mrb_int_value(mrb, (mrb_int)(unsigned char)*p));
    p++;
  }
  return result;
}

/* Non-UTF-8 builds: scrub is a no-op. The replacement arg is accepted
   (and validated only as a String) for API parity with the UTF-8 build. */
static mrb_value
str_scrub_core(mrb_state *mrb, mrb_value self)
{
  mrb_value repl = mrb_nil_value();
  mrb_get_args(mrb, "|S!", &repl);
  return mrb_str_dup(mrb, self);
}

static mrb_value
str_scrub_chunks(mrb_state *mrb, mrb_value self)
{
  mrb_value ary = mrb_ary_new(mrb);
  mrb_ary_push(mrb, ary, mrb_str_dup(mrb, self));
  return ary;
}
#endif

/* Whether cutting the `cutlen` bytes at `cut` off an end of `s` leaves what
   the rest of it is read as standing. A byte below 0x80 stands for a character
   of its own and is never part of one that began earlier, so a cut of nothing
   but ASCII lands exactly where a character ends; and it cannot have taken the
   last non-ASCII byte with it either, so a string that was read as UTF-8 with
   characters in it still is. Cutting a byte at or above 0x80 can do both, and
   what is left has to be asked about again. This is the question `chomp!` in
   src/string.c asks of the bytes it cuts.

   Asked before the cut, of a string that has an answer to keep: one carrying
   nothing has none, and one holding a character per byte is cutting ASCII
   whatever it cuts, so neither is worth reading a byte for. */
static mrb_bool
str_cut_keeps_cr(struct RString *s, const char *cut, mrb_int cutlen)
{
#ifdef MRB_UTF8_STRING
  if (RSTR_CODERANGE(s) == MRB_STR_CODERANGE_UNKNOWN) return FALSE;
  if (RSTR_CODERANGE(s) == MRB_STR_CODERANGE_7BIT) return TRUE;
  for (mrb_int i = 0; i < cutlen; i++) {
    if ((uint8_t)cut[i] & 0x80) return FALSE;
  }
  return TRUE;
#else
  (void)s; (void)cut; (void)cutlen;
  return FALSE;
#endif
}

/* mrb_str_modify_keep_cr()'s rule without the unsharing, which a cut that
   writes no byte has no use for. A build that records nothing has nothing to
   say here, down to the arguments. */
static void
str_cut_coderange(struct RString *s, mrb_bool keep_cr)
{
#ifdef MRB_UTF8_STRING
  if (!keep_cr || RSTR_CODERANGE(s) == MRB_STR_CODERANGE_BROKEN) {
    RSTR_CODERANGE_SET(s, MRB_STR_CODERANGE_UNKNOWN);
  }
#else
  (void)s; (void)keep_cr;
#endif
}

static mrb_bool
str_prefix_p(mrb_state *mrb, mrb_value str, const char *prefix_ptr, mrb_int prefix_len)
{
  mrb_int str_len = RSTRING_LEN(str);
  if (prefix_len > str_len) return FALSE;
  return memcmp(RSTRING_PTR(str), prefix_ptr, prefix_len) == 0;
}

/*
 *  call-seq:
 *     str.delete_prefix!(prefix) -> self or nil
 *
 *  Deletes leading `prefix` from *str*, returning
 *  `nil` if no change was made.
 *
 *     "hello".delete_prefix!("hel") #=> "lo"
 *     "hello".delete_prefix!("llo") #=> nil
 */
static mrb_value
str_del_prefix_bang(mrb_state *mrb, mrb_value self)
{
  mrb_value prefix;

  mrb_get_args(mrb, "S", &prefix);
  mrb_check_frozen(mrb, mrb_obj_ptr(self));
  const char *ptr = RSTRING_PTR(prefix);
  mrb_int plen = RSTRING_LEN(prefix);
  struct RString *str = RSTRING(self);
  if (plen == 0) return mrb_nil_value();
  mrb_int slen = RSTR_LEN(str);
  if (plen > slen) return mrb_nil_value();
  char *s = RSTR_PTR(str);
  if (!str_prefix_p(mrb, self, ptr, plen)) return mrb_nil_value();
  if (!str_prefix_at_boundary_p(self, prefix, plen)) return mrb_nil_value();
  /* The prefix matched, so its bytes are the ones being cut. */
  mrb_bool keep_cr = str_cut_keeps_cr(str, ptr, plen);
  if (!mrb_frozen_p(str) && (RSTR_SHARED_P(str) || RSTR_FSHARED_P(str))) {
    /* Sliding the start of a shared buffer writes no byte, so there is nothing
       to unshare, and nothing here drops the answer the string was carrying,
       which is what the branch below gets from its modify. */
    str->as.heap.ptr += plen;
  }
  else {
    mrb_str_modify_keep_cr(mrb, str);
    s = RSTR_PTR(str);
    memmove(s, s+plen, slen-plen);
  }
  RSTR_SET_LEN(str, slen-plen);
  str_cut_coderange(str, keep_cr);
  return self;
}

/*
 *  call-seq:
 *     str.delete_prefix(prefix) -> new_str
 *
 *  Returns a copy of *str* with leading `prefix` deleted.
 *
 *     "hello".delete_prefix("hel") #=> "lo"
 *     "hello".delete_prefix("llo") #=> "hello"
 */
static mrb_value
str_del_prefix(mrb_state *mrb, mrb_value self)
{
  mrb_value prefix;

  mrb_get_args(mrb, "S", &prefix);
  const char *ptr = RSTRING_PTR(prefix);
  mrb_int plen = RSTRING_LEN(prefix);
  mrb_int slen = RSTRING_LEN(self);
  if (plen > slen) return mrb_str_dup(mrb, self);
  if (!str_prefix_p(mrb, self, ptr, plen) ||
      !str_prefix_at_boundary_p(self, prefix, plen))
    return mrb_str_dup(mrb, self);
  return mrb_str_byte_subseq(mrb, self, plen, slen-plen);
}

static mrb_bool
str_suffix_p(mrb_state *mrb, mrb_value str, const char *suffix_ptr, mrb_int suffix_len)
{
  mrb_int str_len = RSTRING_LEN(str);
  if (suffix_len > str_len) return FALSE;
  return memcmp(RSTRING_PTR(str) + (str_len - suffix_len), suffix_ptr, suffix_len) == 0;
}

/*
 *  call-seq:
 *     str.delete_suffix!(suffix) -> self or nil
 *
 *  Deletes trailing `suffix` from *str*, returning
 *  `nil` if no change was made.
 *
 *     "hello".delete_suffix!("llo") #=> "he"
 *     "hello".delete_suffix!("hel") #=> nil
 */
static mrb_value
str_del_suffix_bang(mrb_state *mrb, mrb_value self)
{
  mrb_int plen;
  const char *ptr;

  mrb_get_args(mrb, "s", &ptr, &plen);
  struct RString *str = RSTRING(self);
  mrb_check_frozen(mrb, str);
  if (plen == 0) return mrb_nil_value();
  mrb_int slen = RSTR_LEN(str);
  if (plen > slen) return mrb_nil_value();
  if (!str_suffix_p(mrb, self, ptr, plen)) return mrb_nil_value();
  /* Cutting the end back writes no byte, so there is nothing to unshare. The
     suffix matched, so its bytes are the ones being cut. */
  mrb_bool keep_cr = str_cut_keeps_cr(str, ptr, plen);
  RSTR_SET_LEN(str, slen-plen);
  str_cut_coderange(str, keep_cr);
  return self;
}

/*
 *  call-seq:
 *     str.delete_suffix(suffix) -> new_str
 *
 *  Returns a copy of *str* with leading `suffix` deleted.
 *
 *     "hello".delete_suffix("hel") #=> "lo"
 *     "hello".delete_suffix("llo") #=> "hello"
 */
static mrb_value
str_del_suffix(mrb_state *mrb, mrb_value self)
{
  mrb_int plen;
  const char *ptr;

  mrb_get_args(mrb, "s", &ptr, &plen);
  mrb_int slen = RSTRING_LEN(self);
  if (plen > slen) return mrb_str_dup(mrb, self);
  if (!str_suffix_p(mrb, self, ptr, plen))
    return mrb_str_dup(mrb, self);
  return mrb_str_byte_subseq(mrb, self, 0, slen-plen);
}

#define lesser(a,b) (((a)>(b))?(b):(a))

/*
 * call-seq:
 *   str.casecmp(other_str)   -> -1, 0, +1 or nil
 *
 * Case-insensitive version of `String#<=>`.
 *
 *   "abcdef".casecmp("abcde")     #=> 1
 *   "aBcDeF".casecmp("abcdef")    #=> 0
 *   "abcdef".casecmp("abcdefg")   #=> -1
 *   "abcdef".casecmp("ABCDEF")    #=> 0
 */
static mrb_value
str_casecmp(mrb_state *mrb, mrb_value self)
{
  mrb_value str = mrb_get_arg1(mrb);

  if (!mrb_string_p(str)) return mrb_nil_value();

  struct RString *s1 = mrb_str_ptr(self);
  struct RString *s2 = mrb_str_ptr(str);

  mrb_int len1 = RSTR_LEN(s1);
  mrb_int len2 = RSTR_LEN(s2);
  mrb_int len = lesser(len1, len2);
  char *p1 = RSTR_PTR(s1);
  char *p2 = RSTR_PTR(s2);
  if (p1 == p2) return mrb_fixnum_value(0);

  for (mrb_int i=0; i<len; i++) {
    /* Read as unsigned, as `String#<=>` reads the same bytes: a plain `char`
       is signed on most targets, which would order a byte of 0x80 or above
       below every ASCII one. */
    int c1 = (unsigned char)p1[i], c2 = (unsigned char)p2[i];
    if (ISASCII(c1) && ISUPPER(c1)) c1 = TOLOWER(c1);
    if (ISASCII(c2) && ISUPPER(c2)) c2 = TOLOWER(c2);
    if (c1 > c2) return mrb_fixnum_value(1);
    if (c1 < c2) return mrb_fixnum_value(-1);
  }
  if (len1 == len2) return mrb_fixnum_value(0);
  if (len1 > len2)  return mrb_fixnum_value(1);
  return mrb_fixnum_value(-1);
}
#undef lesser

#ifdef MRB_UTF8_STRING
/* Whether a string holds anything the fold table could speak about. A string
   of nothing but ASCII does not, and one read as bytes spells no characters
   at all, so neither needs the walk: those are the two a single-byte string is
   arrived at from.

   The reading is asked for rather than taken off the flags, so that a string
   nobody has read through yet is read through here. The answer is left on the
   string, so the next comparison of it is a flag away; sending it down the
   folding path instead would copy it, read the copy, and throw the answer away
   with the copy, which is a cost that never stops being paid. */
static mrb_bool
str_folds_beyond_ascii(mrb_state *mrb, mrb_value str)
{
  return !mrb_str_single_byte_p(mrb, str);
}

/* Fold the one side the tables have nothing to say about. Only one of the two
   has to hold a character above ASCII for both to be folded, and folding is
   ASCII's lower case where it is nothing more: "SS" has to reach "ss" for
   `"ß".casecmp?("SS")` to be true, and the walk in core hands such a string
   back untouched. */
static void
str_fold_ascii(mrb_state *mrb, mrb_value str)
{
  struct RString *s = mrb_str_ptr(str);
  mrb_str_modify(mrb, s);
  char *p = RSTR_PTR(s);
  for (char *pend = p + RSTR_LEN(s); p < pend; p++) {
    if (ISUPPER(*p)) *p = TOLOWER(*p);
  }
}
#endif

/*
 * call-seq:
 *   str.casecmp?(other)  -> true, false, or nil
 *
 * Returns true if str and other_str are equal after case folding,
 * false if they are not equal, and nil if other is not a string.
 *
 * Folding is what makes this wider than `casecmp`, which orders strings by
 * ASCII case alone: a build that reads a string as characters folds every
 * character Unicode gives a folding, and one folding spells a character as
 * several ("ß" as "ss").
 *
 *   "ä".casecmp("Ä")    #=> 1
 *   "ä".casecmp?("Ä")   #=> true
 *   "ß".casecmp?("ss")  #=> true
 */
static mrb_value
str_casecmp_p(mrb_state *mrb, mrb_value self)
{
#ifdef MRB_UTF8_STRING
  mrb_value other = mrb_get_arg1(mrb);
  if (!mrb_string_p(other)) return mrb_nil_value();

  /* Nothing above ASCII on either side leaves nothing for the tables to fold,
     and the two strings order by their bytes as they always have. */
  if (str_folds_beyond_ascii(mrb, self) || str_folds_beyond_ascii(mrb, other)) {
    mrb_value a = mrb_str_dup(mrb, self);
    mrb_value b = mrb_str_dup(mrb, other);
    if (mrb_str_case_convert_unicode(mrb, a, MRB_CASE_FOLD) < 0) str_fold_ascii(mrb, a);
    if (mrb_str_case_convert_unicode(mrb, b, MRB_CASE_FOLD) < 0) str_fold_ascii(mrb, b);
    return mrb_bool_value(mrb_str_equal(mrb, a, b));
  }
#endif
  mrb_value c = str_casecmp(mrb, self);
  if (mrb_nil_p(c)) return c;
  return mrb_bool_value(mrb_fixnum(c) == 0);
}

/* Internal helper for String#lines - splits string into array of lines */
static mrb_value
str_lines(mrb_state *mrb, mrb_value self)
{
  char *b = RSTRING_PTR(self);
  char *p = b, *t;
  char *e = b + RSTRING_LEN(self);

  mrb->c->ci->mid = 0;
  mrb_value result = mrb_ary_new(mrb);
  int ai = mrb_gc_arena_save(mrb);
  while (p < e) {
    t = p;
    while (p < e && *p != '\n') p++;
    if (*p == '\n') p++;
    mrb_int len = (mrb_int) (p - t);
    /* a line of a byte-read string is a subrange of its bytes, read the
       same way */
    mrb_value line = mrb_str_new(mrb, t, len);
    RSTR_ENC_COPY(mrb_str_ptr(line), mrb_str_ptr(self));
    mrb_ary_push(mrb, result, line);
    mrb_gc_arena_restore(mrb, ai);
  }
  return result;
}

/* `mrb_str_dup()` keeping the receiver's class but not its singleton class,
   and without calling `initialize_copy`, as the unary operators copy in CRuby.
   The copy is fresh, so storing the class needs no write barrier. */
static mrb_value
str_copy_with_class(mrb_state *mrb, mrb_value str)
{
  mrb_value copy = mrb_str_dup(mrb, str);

  mrb_obj_ptr(copy)->c = mrb_obj_class(mrb, str);
  return copy;
}

/*
 * call-seq:
 *   +string -> new_string or self
 *
 * Returns `self` if `self` is not frozen.
 *
 * Otherwise returns an unfrozen copy of `self`, of the same class.
 */
static mrb_value
str_uplus(mrb_state *mrb, mrb_value str)
{
  if (mrb_frozen_p(mrb_obj_ptr(str))) {
    return str_copy_with_class(mrb, str);
  }
  else {
    return str;
  }
}

/*
 * call-seq:
 *   -string -> frozen_string
 *   string.dedup -> frozen_string
 *
 * Returns `self` if `self` is already frozen.
 *
 * Otherwise returns a frozen copy of `self`, of the same class.
 */
static mrb_value
str_uminus(mrb_state *mrb, mrb_value str)
{
  if (mrb_frozen_p(mrb_obj_ptr(str))) {
    return str;
  }
  return mrb_obj_freeze(mrb, str_copy_with_class(mrb, str));
}

/* Internal helper for String#ascii_only? - checks if string contains only ASCII characters */
static mrb_value
str_ascii_only_p(mrb_state *mrb, mrb_value str)
{
  struct RString *s = mrb_str_ptr(str);
  const char *p = RSTR_PTR(s);
  const char *e = p + RSTR_LEN(s);

  while (p < e) {
    if (*p & 0x80) return mrb_false_value();
    p++;
  }
  RSTR_CODERANGE_SET(s, MRB_STR_CODERANGE_7BIT);
  return mrb_true_value();
}

/* Internal helper for String#b - returns binary encoded copy of string */
static mrb_value
str_b(mrb_state *mrb, mrb_value self)
{
  mrb_value str = mrb_str_dup(mrb, self);
  RSTR_ENCODING_SET(mrb_str_ptr(str), MRB_STR_ENCODING_BINARY);
  return str;
}

/*
 * Check if character is whitespace for the strip family: space, tab, newline,
 * carriage return, form feed, vertical tab, and NUL.  CRuby's `strip`,
 * `lstrip` and `rstrip` all treat NUL as whitespace on both ends.
 */
static inline mrb_bool
is_whitespace(char c)
{
  return (c == ' ' || c == '\t' || c == '\n' || c == '\r' || c == '\f' || c == '\v' || c == '\0');
}

/*
 *  call-seq:
 *     str.lstrip   -> new_str
 *
 *  Returns a copy of str with leading whitespace removed.
 *
 *     "  hello  ".lstrip   #=> "hello  "
 *     "hello".lstrip       #=> "hello"
 */
static mrb_value
str_lstrip(mrb_state *mrb, mrb_value self)
{
  struct RString *s = mrb_str_ptr(self);
  const char *ptr = RSTR_PTR(s);
  mrb_int len = RSTR_LEN(s);
  mrb_int start = 0;

  /* Find first non-whitespace character */
  while (start < len && is_whitespace(ptr[start])) {
    start++;
  }

  /* Return empty string if all whitespace */
  if (start >= len) {
    return mrb_str_new_lit(mrb, "");
  }

  /* Return substring from first non-whitespace to end */
  return mrb_str_byte_subseq(mrb, self, start, len - start);
}

/*
 *  call-seq:
 *     str.rstrip   -> new_str
 *
 *  Returns a copy of str with trailing whitespace removed.
 *
 *     "  hello  ".rstrip   #=> "  hello"
 *     "hello".rstrip       #=> "hello"
 */
static mrb_value
str_rstrip(mrb_state *mrb, mrb_value self)
{
  struct RString *s = mrb_str_ptr(self);
  const char *ptr = RSTR_PTR(s);
  mrb_int len = RSTR_LEN(s);
  mrb_int end = len;

  /* Find last non-whitespace character */
  while (end > 0 && is_whitespace(ptr[end - 1])) {
    end--;
  }

  /* Return empty string if all whitespace */
  if (end <= 0) {
    return mrb_str_new_lit(mrb, "");
  }

  /* Return substring from start to last non-whitespace */
  return mrb_str_byte_subseq(mrb, self, 0, end);
}

/*
 *  call-seq:
 *     str.strip   -> new_str
 *
 *  Returns a copy of str with leading and trailing whitespace removed.
 *
 *     "    hello    ".strip   #=> "hello"
 *     "\tgoodbye\r\n".strip   #=> "goodbye"
 */
static mrb_value
str_strip(mrb_state *mrb, mrb_value self)
{
  struct RString *s = mrb_str_ptr(self);
  const char *ptr = RSTR_PTR(s);
  mrb_int len = RSTR_LEN(s);
  mrb_int start = 0;
  mrb_int end = len;

  /* Find first non-whitespace character */
  while (start < len && is_whitespace(ptr[start])) {
    start++;
  }

  /* Find last non-whitespace character */
  while (end > start && is_whitespace(ptr[end - 1])) {
    end--;
  }

  /* Return empty string if all whitespace */
  if (start >= end) {
    return mrb_str_new_lit(mrb, "");
  }

  /* Return substring from first to last non-whitespace */
  return mrb_str_byte_subseq(mrb, self, start, end - start);
}

/*
 *  call-seq:
 *     str.lstrip!   -> self or nil
 *
 *  Removes leading whitespace from str, returning nil if no change was made.
 *
 *     "  hello  ".lstrip!   #=> "hello  "
 *     "hello".lstrip!       #=> nil
 */
static mrb_value
str_lstrip_bang(mrb_state *mrb, mrb_value self)
{
  struct RString *s = mrb_str_ptr(self);
  mrb_int len = RSTR_LEN(s);
  mrb_int start = 0;

  mrb_check_frozen(mrb, mrb_obj_ptr(self));
  /* Whitespace is ASCII, so the cut below lands where a character ends and
     what the rest is read as stands. */
  mrb_str_modify_keep_cr(mrb, s);
  char *ptr = RSTR_PTR(s);

  /* Find first non-whitespace character */
  while (start < len && is_whitespace(ptr[start])) {
    start++;
  }

  /* No change needed */
  if (start == 0) {
    return mrb_nil_value();
  }

  /* Move remaining characters to beginning */
  if (start < len) {
    memmove(ptr, ptr + start, len - start);
    RSTR_SET_LEN(s, len - start);
    ptr[len - start] = '\0';
  }
  else {
    /* All whitespace - make empty */
    RSTR_SET_LEN(s, 0);
    ptr[0] = '\0';
  }

  return self;
}

/*
 *  call-seq:
 *     str.rstrip!   -> self or nil
 *
 *  Removes trailing whitespace from str, returning nil if no change was made.
 *
 *     "  hello  ".rstrip!   #=> "  hello"
 *     "hello".rstrip!       #=> nil
 */
static mrb_value
str_rstrip_bang(mrb_state *mrb, mrb_value self)
{
  struct RString *s = mrb_str_ptr(self);
  mrb_int len = RSTR_LEN(s);
  mrb_int end = len;

  mrb_check_frozen(mrb, mrb_obj_ptr(self));
  /* Whitespace is ASCII, so the cut below lands where a character ends and
     what the rest is read as stands. */
  mrb_str_modify_keep_cr(mrb, s);
  char *ptr = RSTR_PTR(s);

  /* Find last non-whitespace character */
  while (end > 0 && is_whitespace(ptr[end - 1])) {
    end--;
  }

  /* No change needed */
  if (end == len) {
    return mrb_nil_value();
  }

  /* Truncate string */
  RSTR_SET_LEN(s, end);
  ptr[end] = '\0';

  return self;
}

/*
 *  call-seq:
 *     str.strip!   -> self or nil
 *
 *  Removes leading and trailing whitespace from str, returning nil if no change was made.
 *
 *     "    hello    ".strip!   #=> "hello"
 *     "hello".strip!           #=> nil
 */
static mrb_value
str_strip_bang(mrb_state *mrb, mrb_value self)
{
  struct RString *s = mrb_str_ptr(self);
  mrb_int len = RSTR_LEN(s);
  mrb_int start = 0;
  mrb_int end = len;
  mrb_bool changed = FALSE;

  mrb_check_frozen(mrb, mrb_obj_ptr(self));
  /* Whitespace is ASCII, so the cuts below land where a character ends and
     what the rest is read as stands. */
  mrb_str_modify_keep_cr(mrb, s);
  char *ptr = RSTR_PTR(s);

  /* Find first non-whitespace character */
  while (start < len && is_whitespace(ptr[start])) {
    start++;
  }

  /* Find last non-whitespace character */
  while (end > start && is_whitespace(ptr[end - 1])) {
    end--;
  }

  /* Check if any changes needed */
  if (start > 0) {
    changed = TRUE;
    if (start < end) {
      memmove(ptr, ptr + start, end - start);
    }
  }

  if (end != len) {
    changed = TRUE;
  }

  if (!changed) {
    return mrb_nil_value();
  }

  /* Set new length */
  RSTR_SET_LEN(s, end - start);
  ptr[end - start] = '\0';

  return self;
}

/* Internal fast path for String#chars - returns array of individual characters */
static mrb_value
str_chars_ary(mrb_state *mrb, mrb_value self)
{
  struct RString *s = mrb_str_ptr(self);
  const char *p = RSTR_PTR(s);
  const char *e = p + RSTR_LEN(s);
  /* the count comes first: it is the exact capacity, and where every byte is
     ASCII it also settles at 7BIT the answer the walk reads */
  mrb_value result = mrb_ary_new_capa(mrb, mrb_str_char_len(mrb, self));
  /* Saved after `result`, so restoring keeps it. Each piece is unreachable
     from anything but the arena until it is pushed, and reachable from
     `result` after, so the arena has no more to say about it: without the
     restore a string of more than MRB_GC_ARENA_SIZE characters leaves that
     many pieces in an arena sized for 100, which is what `str_lines()` below
     avoids the same way. */
  int ai = mrb_gc_arena_save(mrb);

#ifdef MRB_UTF8_STRING
  if (!RSTR_SINGLE_BYTE_P(s)) {
    while (p < e) {
      mrb_int char_len = mrb_utf8len(p, e);
      mrb_ary_push(mrb, result, mrb_str_new(mrb, p, char_len));
      p += char_len;
      mrb_gc_arena_restore(mrb, ai);
    }
    return result;
  }
#endif

  /* one character per byte; a piece of a byte-read string is read the same
     way, so the marking goes with each one */
  while (p < e) {
    mrb_value piece = mrb_str_new(mrb, p, 1);
    RSTR_ENC_COPY(mrb_str_ptr(piece), s);
    mrb_ary_push(mrb, result, piece);
    p++;
    mrb_gc_arena_restore(mrb, ai);
  }
  return result;
}

/* Internal: the character that starts at a byte offset, nil at the end of the
   string. String#each_char steps by it, as finding a character by its index
   reads the string from the start each time. */
static mrb_value
str_char_at(mrb_state *mrb, mrb_value self)
{
  mrb_int pos = mrb_as_int(mrb, mrb_get_arg1(mrb));
  struct RString *s = mrb_str_ptr(self);
  mrb_int len = 1;

  if (pos < 0 || RSTR_LEN(s) <= pos) return mrb_nil_value();
#ifdef MRB_UTF8_STRING
  if (!RSTR_SINGLE_BYTE_P(s)) {
    len = mrb_utf8len(RSTR_PTR(s) + pos, RSTR_PTR(s) + RSTR_LEN(s));
  }
#endif
  return mrb_str_byte_subseq(mrb, self, pos, len);
}

/* The bytes nchars characters of padding take at most: whole copies of
   padstr and one cut short. */
static mrb_int
str_padding_len(mrb_state *mrb, mrb_value padstr, mrb_int nchars, mrb_int pad_char_len)
{
  mrb_int pad_len = RSTRING_LEN(padstr);
  mrb_int len;

  if (mrb_int_mul_overflow(nchars / pad_char_len, pad_len, &len) ||
      mrb_int_add_overflow(len, nchars % pad_char_len ? pad_len : 0, &len)) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "argument too big");
  }
  return len;
}

/* Appends padstr to dst, repeated to nchars characters with the last copy
   cut short where it has to be.  The copies are doubled in place: adding
   them one at a time took a call per copy. */
static void
str_cat_padding(mrb_state *mrb, mrb_value dst, mrb_value padstr, mrb_int nchars, mrb_int pad_char_len)
{
  mrb_int pad_len = RSTRING_LEN(padstr);
  mrb_int reps = nchars / pad_char_len;
  mrb_int rest = nchars % pad_char_len;

  if (reps > 0) {
    mrb_int start = RSTRING_LEN(dst);
    mrb_int n = 1;

    mrb_str_cat_str(mrb, dst, padstr);
    while (n <= reps / 2) {
      mrb_str_cat(mrb, dst, RSTRING_PTR(dst) + start, n * pad_len);
      n *= 2;
    }
    if (n < reps) {
      mrb_str_cat(mrb, dst, RSTRING_PTR(dst) + start, (reps - n) * pad_len);
    }
  }
  if (rest > 0) {
    mrb_str_cat_str(mrb, dst, mrb_str_substr(mrb, padstr, 0, rest));
  }
}

/* self with `left` characters of padding before it and `right` after.  The
   result is allocated at its full size before anything is written, so a
   width nothing can hold fails here instead of being grown toward. */
static mrb_value
str_justify(mrb_state *mrb, mrb_value self, mrb_value padstr, mrb_int left, mrb_int right)
{
  mrb_int pad_char_len = mrb_str_char_len(mrb, padstr);
  if (pad_char_len == 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "zero width padding");
  }

  mrb_int capa = RSTRING_LEN(self);
  if (mrb_int_add_overflow(capa, str_padding_len(mrb, padstr, left, pad_char_len), &capa) ||
      mrb_int_add_overflow(capa, str_padding_len(mrb, padstr, right, pad_char_len), &capa) ||
      mrb_int_add_overflow(capa, 1, &capa)) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "argument too big");
  }

  mrb_value result = mrb_str_new_capa(mrb, capa);
  str_cat_padding(mrb, result, padstr, left, pad_char_len);
  mrb_str_cat_str(mrb, result, self);
  str_cat_padding(mrb, result, padstr, right, pad_char_len);
  /* the padded string is the receiver's bytes in wider clothes, so it is
     read the way the receiver was, ASCII bytes and all */
  if (RSTR_BINARY_P(mrb_str_ptr(self))) {
    RSTR_ENCODING_SET(mrb_str_ptr(result), MRB_STR_ENCODING_BINARY);
  }
  return result;
}

/* The arguments ljust, rjust and center share; the characters of padding
   the width asks for, 0 when the receiver is that wide already. */
static mrb_int
str_justify_args(mrb_state *mrb, mrb_value self, mrb_value *padstr)
{
  mrb_int width;

  *padstr = mrb_str_new_lit(mrb, " ");
  mrb_get_args(mrb, "i|S", &width, padstr);
  if (RSTRING_LEN(*padstr) == 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "zero width padding");
  }

  mrb_int char_len = mrb_str_char_len(mrb, self);
  return width <= char_len ? 0 : width - char_len;
}

/*
 *  call-seq:
 *     str.ljust(integer, padstr=' ')   -> new_str
 *
 *  If integer is greater than the length of str, returns a new
 *  String of length integer with str left justified and padded with padstr;
 *  otherwise, returns str.
 */
static mrb_value
str_ljust_core(mrb_state *mrb, mrb_value self)
{
  mrb_value padstr;
  mrb_int pad = str_justify_args(mrb, self, &padstr);

  if (pad == 0) return mrb_str_dup(mrb, self);
  return str_justify(mrb, self, padstr, 0, pad);
}

/*
 *  call-seq:
 *     str.rjust(integer, padstr=' ')   -> new_str
 *
 *  If integer is greater than the length of str, returns a new
 *  String of length integer with str right justified and padded with padstr;
 *  otherwise, returns str.
 */
static mrb_value
str_rjust_core(mrb_state *mrb, mrb_value self)
{
  mrb_value padstr;
  mrb_int pad = str_justify_args(mrb, self, &padstr);

  if (pad == 0) return mrb_str_dup(mrb, self);
  return str_justify(mrb, self, padstr, pad, 0);
}

/*
 *  call-seq:
 *     str.center(width, padstr=' ')   -> new_str
 *
 *  Centers str in width.  If width is greater than the length of str,
 *  returns a new String of length width with str centered and padded with
 *  padstr; otherwise, returns str.
 */
static mrb_value
str_center_core(mrb_state *mrb, mrb_value self)
{
  mrb_value padstr;
  mrb_int pad = str_justify_args(mrb, self, &padstr);

  if (pad == 0) return mrb_str_dup(mrb, self);
  return str_justify(mrb, self, padstr, pad / 2, pad - pad / 2);
}

static mrb_value
mrb_str_slice_bang(mrb_state *mrb, mrb_value self)
{
  mrb_check_frozen(mrb, mrb_obj_ptr(self));

  mrb_value arg1, arg2;
  mrb_int argc = mrb_get_args(mrb, "o|o", &arg1, &arg2);

  struct RString *str = mrb_str_ptr(self);
  const char *ptr = RSTRING_PTR(self);

  mrb_int str_len = mrb_str_char_len(mrb, self);

  mrb_int beg, len;

  if (argc == 1) {
    if (mrb_string_p(arg1)) {
      /* see String#index: a needle that spells no character is found nowhere */
      if (!mrb_str_valid_encoding_p(mrb, arg1)) return mrb_nil_value();
      mrb_int pos = mrb_str_index(mrb, self, RSTRING_PTR(arg1), RSTRING_LEN(arg1), 0);
      if (pos == -1) return mrb_nil_value();
      /* The search runs over bytes, so a match may start inside a character;
         mrb_str_byte_to_char() answers -1 there, and a match no character
         index reaches is no match. */
      beg = mrb_str_byte_to_char(mrb, self, pos);
      if (beg < 0) return mrb_nil_value();
      len = mrb_str_char_len(mrb, arg1);
    }
    else if (mrb_range_p(arg1)) {
      if (mrb_range_beg_len(mrb, arg1, &beg, &len, str_len, TRUE) != MRB_RANGE_OK) {
        return mrb_nil_value();
      }
    }
    else {
      beg = mrb_as_int(mrb, arg1);
      if (beg < 0) beg += str_len;
      if (beg < 0 || beg >= str_len) return mrb_nil_value();
      len = 1;
    }
  }
  else { // argc == 2
    beg = mrb_as_int(mrb, arg1);
    len = mrb_as_int(mrb, arg2);
    if (beg < 0) beg += str_len;
    if (len < 0) return mrb_nil_value();
    if (beg < 0 || beg > str_len) return mrb_nil_value();
  }

  if (beg > str_len) return mrb_nil_value();
  mrb_int end;
  if (mrb_int_add_overflow(beg, len, &end) || end > str_len) {
    len = str_len - beg;
  }
  if (len < 0) len = 0;

  mrb_int byte_beg = mrb_str_char_to_byte(mrb, self, 0, beg);
  mrb_int byte_len = mrb_str_char_to_byte(mrb, self, byte_beg, len);

  mrb_int byte_end;
  if (byte_beg < 0 || byte_beg > RSTRING_LEN(self) ||
      mrb_int_add_overflow(byte_beg, byte_len, &byte_end) || byte_end > RSTRING_LEN(self)) {
    return mrb_nil_value();
  }

  mrb_value result = mrb_str_new(mrb, RSTRING_PTR(self) + byte_beg, byte_len);
  /* the piece cut out is a subrange of the receiver's bytes, read the same
     way; copied rather than shared, since the memmove below would slide the
     receiver's remaining bytes through a shared buffer */
  RSTR_ENC_COPY(mrb_str_ptr(result), str);

  mrb_str_modify(mrb, str);
  ptr = RSTRING_PTR(self);
  memmove((char*)ptr + byte_beg, ptr + byte_beg + byte_len, RSTRING_LEN(self) - byte_beg - byte_len);
  RSTR_SET_LEN(str, RSTRING_LEN(self) - byte_len);

  return result;
}

/*
 *  call-seq:
 *     string.clear    ->  string
 *
 *  Makes string empty.
 *
 *     a = "abcde"
 *     a.clear    #=> ""
 */
static mrb_value
str_clear(mrb_state *mrb, mrb_value self)
{
  struct RString *s = mrb_str_ptr(self);
  mrb_str_modify(mrb, s);
  RSTR_SET_LEN(s, 0);
  return self;
}

/* A piece cut out of a string holds nothing but bytes of it, so it is read the
   way the string is. An empty piece stands for a place in the string and is
   read the same way, having no bytes to say otherwise. */
static mrb_value
str_cut_piece(mrb_state *mrb, mrb_value str, const char *p, mrb_int len)
{
  mrb_value piece = mrb_str_new(mrb, p, len);
  RSTR_ENC_COPY(mrb_str_ptr(piece), mrb_str_ptr(str));
  return piece;
}

/*
 *  call-seq:
 *     str.partition(sep) -> [head, sep, tail]
 *
 *  Searches for the first occurrence of `sep` in `str`. If `sep` is found,
 *  returns a 3-element array containing the part of `str` before `sep`,
 *  `sep` itself, and the part of `str` after `sep`.
 *
 *  If `sep` is not found, returns a 3-element array containing `str`,
 *  an empty string, and an empty string.
 *
 *     "hello world".partition(" ")   #=> ["hello", " ", "world"]
 *     "hello world".partition("o")   #=> ["hell", "o", " world"]
 *     "hello world".partition("x")   #=> ["hello world", "", ""]
 */
static mrb_value
str_partition(mrb_state *mrb, mrb_value self)
{
  mrb_value sep;
  mrb_get_args(mrb, "S", &sep);

  mrb_int self_len = RSTRING_LEN(self);
  mrb_int sep_len = RSTRING_LEN(sep);
  const char *self_ptr = RSTRING_PTR(self);
  const char *sep_ptr = RSTRING_PTR(sep);

  mrb_value result_ary = mrb_ary_new_capa(mrb, 3);

  if (sep_len == 0) {
    mrb_ary_push(mrb, result_ary, str_cut_piece(mrb, self, self_ptr, 0));
    mrb_ary_push(mrb, result_ary, mrb_str_dup(mrb, sep));
    mrb_ary_push(mrb, result_ary, mrb_str_dup(mrb, self));
    return result_ary;
  }

  const char *found_ptr = NULL;
  /* A separator whose bytes are not the encoding it is taken to be in
     splits nothing, the way one is found nowhere by String#index. */
  if (mrb_str_valid_encoding_p(mrb, sep)) {
    for (mrb_int i = 0; i <= self_len - sep_len; ++i) {
      if (memcmp(self_ptr + i, sep_ptr, sep_len) == 0) {
        found_ptr = self_ptr + i;
        break;
      }
    }
  }

  if (found_ptr) {
    mrb_int pre_len = found_ptr - self_ptr;
    mrb_int post_len = self_len - pre_len - sep_len;

    mrb_ary_push(mrb, result_ary, str_cut_piece(mrb, self, self_ptr, pre_len));
    mrb_ary_push(mrb, result_ary, mrb_str_dup(mrb, sep));
    mrb_ary_push(mrb, result_ary, str_cut_piece(mrb, self, found_ptr + sep_len, post_len));
  }
  else {
    mrb_ary_push(mrb, result_ary, mrb_str_dup(mrb, self));
    mrb_ary_push(mrb, result_ary, str_cut_piece(mrb, self, self_ptr, 0));
    mrb_ary_push(mrb, result_ary, str_cut_piece(mrb, self, self_ptr, 0));
  }

  return result_ary;
}

/*
 *  call-seq:
 *     str.rpartition(sep) -> [head, sep, tail]
 *
 *  Searches for the last occurrence of `sep` in `str`. If `sep` is found,
 *  returns a 3-element array containing the part of `str` before `sep`,
 *  `sep` itself, and the part of `str` after `sep`.
 *
 *  If `sep` is not found, returns a 3-element array containing an empty string,
 *  an empty string, and `str`.
 *
 *     "hello world".rpartition(" ")   #=> ["hello", " ", "world"]
 *     "hello world".rpartition("o")   #=> ["hello w", "o", "rld"]
 *     "hello world".rpartition("x")   #=> ["", "", "hello world"]
 */
static mrb_value
str_rpartition(mrb_state *mrb, mrb_value self)
{
  mrb_value sep;
  mrb_get_args(mrb, "S", &sep);

  mrb_int self_len = RSTRING_LEN(self);
  mrb_int sep_len = RSTRING_LEN(sep);
  const char *self_ptr = RSTRING_PTR(self);
  const char *sep_ptr = RSTRING_PTR(sep);

  mrb_value result_ary = mrb_ary_new_capa(mrb, 3);

  if (sep_len == 0) {
    mrb_ary_push(mrb, result_ary, mrb_str_dup(mrb, self));
    mrb_ary_push(mrb, result_ary, mrb_str_dup(mrb, sep));
    mrb_ary_push(mrb, result_ary, str_cut_piece(mrb, self, self_ptr, 0));
    return result_ary;
  }

  const char *found_ptr = NULL;
  /* A separator whose bytes are not the encoding it is taken to be in
     splits nothing, the way one is found nowhere by String#index. */
  if (mrb_str_valid_encoding_p(mrb, sep)) {
    for (mrb_int i = self_len - sep_len; i >= 0; --i) {
      if (memcmp(self_ptr + i, sep_ptr, sep_len) == 0) {
        found_ptr = self_ptr + i;
        break;
      }
    }
  }

  if (found_ptr) {
    mrb_int pre_len = found_ptr - self_ptr;
    mrb_int post_len = self_len - pre_len - sep_len;

    mrb_ary_push(mrb, result_ary, str_cut_piece(mrb, self, self_ptr, pre_len));
    mrb_ary_push(mrb, result_ary, mrb_str_dup(mrb, sep));
    mrb_ary_push(mrb, result_ary, str_cut_piece(mrb, self, found_ptr + sep_len, post_len));
  }
  else {
    mrb_ary_push(mrb, result_ary, str_cut_piece(mrb, self, self_ptr, 0));
    mrb_ary_push(mrb, result_ary, str_cut_piece(mrb, self, self_ptr, 0));
    mrb_ary_push(mrb, result_ary, mrb_str_dup(mrb, self));
  }

  return result_ary;
}

/*
 *  call-seq:
 *     str.insert(index, other_str)   -> str
 *
 *  Inserts *other_str* before the character at the given
 *  *index*, modifying *str*. Negative indices count from the
 *  end of the string, and insert <em>after</em> the given character.
 *  The intent is insert *aString* so that it starts at the given
 *  *index*.
 *
 *     "abcd".insert(0, 'X')    #=> "Xabcd"
 *     "abcd".insert(3, 'X')    #=> "abcXd"
 *     "abcd".insert(4, 'X')    #=> "abcdX"
 *     "abcd".insert(-3, 'X')   #=> "abXcd"
 *     "abcd".insert(-1, 'X')   #=> "abcdX"
 */
static mrb_value
str_insert(mrb_state *mrb, mrb_value self)
{
  mrb_int idx;
  mrb_value str_to_insert;
  mrb_get_args(mrb, "iS", &idx, &str_to_insert);

  struct RString *s = mrb_str_ptr(self);
  mrb_int self_len = RSTR_LEN(s);
  mrb_int insert_len = RSTRING_LEN(str_to_insert);

  mrb_check_frozen(mrb, s);

  /* The index counts characters. -1 is the end, which takes no counting. */
  if (idx == -1) {
    idx = self_len;
  }
  else {
    mrb_int char_len = mrb_str_char_len(mrb, self);

    if (idx < 0) {
      idx = char_len + idx + 1;
    }

    if (idx < 0 || idx > char_len) {
      mrb_raisef(mrb, E_INDEX_ERROR, "index %S out of string", mrb_int_value(mrb, idx));
    }
    idx = mrb_str_char_to_byte(mrb, self, 0, idx);
  }

  /* Inserting at the end is an append: it writes nothing any sharer of the
     buffer can see, so mrb_str_cat() may grow the string inside that buffer
     where mrb_str_modify() below would copy the whole of it first. */
  if (idx == self_len) {
    mrb_str_cat(mrb, self, RSTRING_PTR(str_to_insert), (size_t)insert_len);
    str_mark_spliced_bytes(self, str_to_insert);
    return self;
  }

  mrb_str_modify(mrb, s);
  mrb_str_resize(mrb, self, self_len + insert_len);

  char *p = RSTRING_PTR(self);
  memmove(p + idx + insert_len, p + idx, self_len - idx);
  /* The receiver inserted into itself is read from the same buffer, and the
     bytes it is copied over are its own, so the two ranges overlap. */
  memmove(p + idx, RSTRING_PTR(str_to_insert), insert_len);
  str_mark_spliced_bytes(self, str_to_insert);

  return self;
}

/*
 *  call-seq:
 *     str.prepend(*other_str)   -> str
 *
 *  Prepend---Prepend the given strings to *str*.
 *
 *     a = "world"
 *     a.prepend("hello ") #=> "hello world"
 *     a                   #=> "hello world"
 *
 *  Multiple arguments are prepended in order:
 *
 *     a = "world"
 *     a.prepend("hello ", "beautiful ") #=> "hello beautiful world"
 */
static mrb_value
str_prepend(mrb_state *mrb, mrb_value self)
{
  mrb_value *argv;
  mrb_int argc;
  mrb_get_args(mrb, "*", &argv, &argc);

  struct RString *s = mrb_str_ptr(self);
  /* Ahead of the return for no arguments below: prepending nothing is still
     a prepend, and a frozen receiver answers FrozenError either way. */
  mrb_check_frozen(mrb, s);

  if (argc == 0) {
    return self;
  }

  /* Calculate total length needed for all prepended strings */
  mrb_int total_prepend_len = 0;
  for (mrb_int i = 0; i < argc; i++) {
    mrb_ensure_string_type(mrb, argv[i]);
    total_prepend_len += RSTRING_LEN(argv[i]);
  }

  if (total_prepend_len == 0) {
    return self;
  }

  mrb_int self_len = RSTRING_LEN(self);
  mrb_str_modify(mrb, s);
  mrb_str_resize(mrb, self, self_len + total_prepend_len);

  char *p = RSTRING_PTR(self);

  /* Move original content to the end. The original self data now lives
     at p + total_prepend_len, which we use as the source for any
     self-referencing arguments (e.g., s.prepend(s, s)) to avoid reading
     data that has already been overwritten by earlier copies. */
  memmove(p + total_prepend_len, p, self_len);

  /* Copy prepended strings in order */
  mrb_int offset = 0;
  for (mrb_int i = 0; i < argc; i++) {
    const char *src;
    mrb_int arg_len;
    if (mrb_obj_eq(mrb, self, argv[i])) {
      src = p + total_prepend_len;
      arg_len = self_len;
    }
    else {
      src = RSTRING_PTR(argv[i]);
      arg_len = RSTRING_LEN(argv[i]);
    }
    if (arg_len > 0) {
      memcpy(p + offset, src, arg_len);
      offset += arg_len;
    }
    str_mark_spliced_bytes(self, argv[i]);
  }

  return self;
}

/* ---------------------------*/
static const mrb_mt_entry string_ext_rom_entries[] = {
  MRB_MT_ENTRY(mrb_str_dump,        MRB_SYM(dump),            MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_swapcase_bang,   MRB_SYM_B(swapcase),      MRB_ARGS_OPT(1)),
  MRB_MT_ENTRY(mrb_str_slice_bang,  MRB_SYM_B(slice),         MRB_ARGS_ARG(1,1)),
  MRB_MT_ENTRY(str_swapcase,        MRB_SYM(swapcase),        MRB_ARGS_OPT(1)),
  MRB_MT_ENTRY(str_clear,           MRB_SYM(clear),           MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_concat_m,        MRB_OPSYM(lshift),        MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(str_concat_m,        MRB_SYM(concat),          MRB_ARGS_REST()),
  MRB_MT_ENTRY(str_append_as_bytes, MRB_SYM(append_as_bytes), MRB_ARGS_REST()),
  MRB_MT_ENTRY(str_count,           MRB_SYM(count),           MRB_ARGS_REQ(1)|MRB_ARGS_REST()),
  MRB_MT_ENTRY(str_sum,             MRB_SYM(sum),             MRB_ARGS_OPT(1)),
  MRB_MT_ENTRY(str_tr_m,            MRB_SYM(tr),              MRB_ARGS_REQ(2)),
  MRB_MT_ENTRY(str_partition,       MRB_SYM(partition),       MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(str_rpartition,      MRB_SYM(rpartition),      MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(str_insert,          MRB_SYM(insert),          MRB_ARGS_REQ(2)),
  MRB_MT_ENTRY(str_prepend,         MRB_SYM(prepend),         MRB_ARGS_REST()),
  MRB_MT_ENTRY(str_tr_bang,         MRB_SYM_B(tr),            MRB_ARGS_REQ(2)),
  MRB_MT_ENTRY(str_tr_s,            MRB_SYM(tr_s),            MRB_ARGS_REQ(2)),
  MRB_MT_ENTRY(str_tr_s_bang,       MRB_SYM_B(tr_s),          MRB_ARGS_REQ(2)),
  MRB_MT_ENTRY(str_squeeze_m,       MRB_SYM(squeeze),         MRB_ARGS_REST()),
  MRB_MT_ENTRY(str_squeeze_bang,    MRB_SYM_B(squeeze),       MRB_ARGS_REST()),
  MRB_MT_ENTRY(str_delete_m,        MRB_SYM(delete),          MRB_ARGS_REQ(1)|MRB_ARGS_REST()),
  MRB_MT_ENTRY(str_delete_bang,     MRB_SYM_B(delete),        MRB_ARGS_REQ(1)|MRB_ARGS_REST()),
  MRB_MT_ENTRY(str_start_with,      MRB_SYM_Q(start_with),    MRB_ARGS_REST()),
  MRB_MT_ENTRY(str_end_with,        MRB_SYM_Q(end_with),      MRB_ARGS_REST()),
  MRB_MT_ENTRY(str_hex,             MRB_SYM(hex),             MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_oct,             MRB_SYM(oct),             MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_chr,             MRB_SYM(chr),             MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_succ,            MRB_SYM(succ),            MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_succ_bang,       MRB_SYM_B(succ),          MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_succ,            MRB_SYM(next),            MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_succ_bang,       MRB_SYM_B(next),          MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_ord,             MRB_SYM(ord),             MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_del_prefix_bang, MRB_SYM_B(delete_prefix), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(str_del_prefix,      MRB_SYM(delete_prefix),   MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(str_del_suffix_bang, MRB_SYM_B(delete_suffix), MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(str_del_suffix,      MRB_SYM(delete_suffix),   MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(str_casecmp,         MRB_SYM(casecmp),         MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(str_casecmp_p,       MRB_SYM_Q(casecmp),       MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(str_uplus,           MRB_OPSYM(plus),          MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_uminus,          MRB_OPSYM(minus),         MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_uminus,          MRB_SYM(dedup),           MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_ascii_only_p,    MRB_SYM_Q(ascii_only),    MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_b,               MRB_SYM(b),               MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_lines,           MRB_SYM(__lines),         MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_codepoints,      MRB_SYM(__codepoints),    MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_scrub_core,      MRB_SYM(__scrub),         MRB_ARGS_OPT(1)),
  MRB_MT_ENTRY(str_scrub_chunks,    MRB_SYM(__scrub_chunks),  MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_lstrip,          MRB_SYM(lstrip),          MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_rstrip,          MRB_SYM(rstrip),          MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_strip,           MRB_SYM(strip),           MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_lstrip_bang,     MRB_SYM_B(lstrip),        MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_rstrip_bang,     MRB_SYM_B(rstrip),        MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_strip_bang,      MRB_SYM_B(strip),         MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_chars_ary,       MRB_SYM(__chars),         MRB_ARGS_NONE()),
  MRB_MT_ENTRY(str_char_at,         MRB_SYM(__char_at),       MRB_ARGS_REQ(1)),
  MRB_MT_ENTRY(str_ljust_core,      MRB_SYM(ljust),           MRB_ARGS_ARG(1,1)),
  MRB_MT_ENTRY(str_rjust_core,      MRB_SYM(rjust),           MRB_ARGS_ARG(1,1)),
  MRB_MT_ENTRY(str_center_core,     MRB_SYM(center),          MRB_ARGS_ARG(1,1)),
};

/*
 *  call-seq:
 *    String.try_convert(object) -> object or nil
 *
 *  Returns +object+ if it is a String, nil otherwise. mruby converts
 *  nothing implicitly, so unlike CRuby's this does not call #to_str:
 *  it reports what mruby takes as a String, which is a String alone.
 *
 *    String.try_convert("a")  #=> "a"
 *    String.try_convert(1)    #=> nil
 */
static mrb_value
str_s_try_convert(mrb_state *mrb, mrb_value klass)
{
  mrb_value obj = mrb_get_arg1(mrb);

  return mrb_string_p(obj) ? obj : mrb_nil_value();
}

void
mrb_mruby_string_ext_gem_init(mrb_state* mrb)
{
  struct RClass *s = mrb->string_class;

  MRB_MT_INIT_ROM(mrb, s, string_ext_rom_entries);
  mrb_define_method_id(mrb, mrb->integer_class, MRB_SYM(chr), int_chr, MRB_ARGS_NONE()|MRB_ARGS_OPT(1));
  mrb_define_class_method_id(mrb, s, MRB_SYM(try_convert), str_s_try_convert, MRB_ARGS_REQ(1));
}

void
mrb_mruby_string_ext_gem_final(mrb_state* mrb)
{
}
