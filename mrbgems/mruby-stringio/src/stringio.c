/*
original is https://github.com/ruby/ruby/blob/trunk/ext/stringio/stringio.c
*/

#include <string.h>
#include <errno.h>
#include "mruby.h"
#include "mruby/string.h"
#include "mruby/variable.h"
#include "mruby/error.h"
#include "mruby/data.h"
#include "mruby/class.h"
#include "mruby/object.h"
#include "mruby/internal.h"

#if MRUBY_RELEASE_NO >= 30000
#include "mruby/presym.h"
#else
#define MRB_IVSYM(s) mrb_intern_lit(mrb, "@"#s)
#endif

#define FMODE_READABLE              0x0001
#define FMODE_WRITABLE              0x0002
#define FMODE_READWRITE             (FMODE_READABLE|FMODE_WRITABLE)
#define FMODE_BINMODE               0x0004
#define FMODE_APPEND                0x0040
#define FMODE_TRUNC                 0x0800
#define FMODE_UTF8                  0x1000 /* set_encoding named UTF-8 */

#define stringio_iv_get(name) mrb_iv_get(mrb, self, MRB_IVSYM(name))
#define E_IOERROR (mrb_class_get(mrb, "IOError"))
#define StringIO(self) get_strio(mrb, self)

// For compatibility before https://github.com/mruby/mruby/pull/3340
#ifndef MRB_FROZEN_P
#ifdef mrb_frozen_p
#define MRB_FROZEN_P(o) mrb_frozen_p(o)
#else
#define MRB_FROZEN_P(o) RSTR_FROZEN_P(o)
#endif
#endif

struct StringIO {
  mrb_int pos;
  mrb_int lineno;
  int count;
};

static struct StringIO *
stringio_alloc(mrb_state *mrb)
{
  struct StringIO *ptr = (struct StringIO *)mrb_malloc(mrb, sizeof(struct StringIO));
  ptr->pos = 0;
  ptr->lineno = 0;
  ptr->count = 1;
  return ptr;
}

static void
stringio_free(mrb_state *mrb, void *p) {
  struct StringIO *ptr = ((struct StringIO *)p);
  if (--ptr->count <= 0) {
    mrb_free(mrb, p);
  }
}

static const struct mrb_data_type mrb_stringio_type = { "StringIO", stringio_free };

/* seek's whence, as IO::SEEK_SET, SEEK_CUR and SEEK_END: the gem's own
 * values, so that a build without stdio.h has them too */
#define STRIO_SEEK_SET 0
#define STRIO_SEEK_CUR 1
#define STRIO_SEEK_END 2

static struct StringIO *
get_strio(mrb_state *mrb, mrb_value self)
{
  struct StringIO *ptr = (struct StringIO *)mrb_data_get_ptr(mrb, self, &mrb_stringio_type);
  if (!ptr) mrb_raise(mrb, E_IOERROR, "uninitialized stream");
  return ptr;
}

static void
check_modifiable(mrb_state *mrb, mrb_value self)
{
  mrb_value string = stringio_iv_get(string);
  if (MRB_FROZEN_P(mrb_str_ptr(string))) {
    mrb_raise(mrb, E_IOERROR, "not modifiable string");
  }
}

/* Raises the SystemCallError of errno no, as mrb_sys_fail() does */
static mrb_noreturn void
strio_syserr_fail(mrb_state *mrb, int no, const char *mesg)
{
  errno = no;
  mrb_sys_fail(mrb, mesg);
}

/* Boyer-Moore search: copied from https://github.com/ruby/ruby/ext/stringio/stringio.c */
static void
bm_init_skip(mrb_int *skip, const char *pat, mrb_int m)
{
  int c;

  for (c = 0; c < (1 << CHAR_BIT); c++) {
    skip[c] = m;
  }
  while (--m) {
    skip[(unsigned char)*pat++] = m;
  }
}

static mrb_int
bm_search(const char *little, mrb_int llen, const char *big, mrb_int blen, const mrb_int *skip)
{
  mrb_int i, j, k;

  i = llen - 1;
  while (i < blen) {
    k = i;
    j = llen - 1;
    while (j >= 0 && big[k] == little[j]) {
      k--;
      j--;
    }
    if (j < 0) return k + 1;
    i += skip[(unsigned char)big[i]];
  }
  return -1;
}

static mrb_int
modestr_fmode(mrb_state *mrb, const char *modestr)
{
  mrb_int fmode = 0;
  const char *m = modestr;

  switch (*m++) {
    case 'r':
      fmode |= FMODE_READABLE;
      break;
    case 'w':
      fmode |= FMODE_WRITABLE | FMODE_TRUNC;
      break;
    case 'a':
      fmode |= FMODE_WRITABLE | FMODE_APPEND;
      break;
    default:
      goto error;
  }

  while (*m) {
    switch (*m++) {
      case '+':
        fmode |= FMODE_READWRITE;
        break;
      case 'b':
        fmode |= FMODE_BINMODE;
        break;
      case 't':             /* text mode: what a String is anyway */
        break;
      case ':':             /* an encoding follows; a String has its own */
        return fmode;
      default:
        goto error;
    }
  }
  return fmode;

error:
  mrb_raisef(mrb, E_ARGUMENT_ERROR, "invalid access mode %S", mrb_str_new_static(mrb, modestr, strlen(modestr)));
  return -1;
}

/* Whether the stream reads binary strings: in binary mode, or where the
   string is binary itself, unless set_encoding said UTF-8 */
static mrb_bool
strio_binary_p(mrb_state *mrb, mrb_value self)
{
  mrb_int flags = mrb_fixnum(stringio_iv_get(flags));

  if (flags & FMODE_BINMODE) return TRUE;
  if (flags & FMODE_UTF8) return FALSE;
  return RSTR_BINARY_P(mrb_str_ptr(stringio_iv_get(string)));
}

static mrb_value
strio_set_binary(mrb_value str, mrb_bool binary)
{
  RSTR_ENCODING_SET(mrb_str_ptr(str), binary ? MRB_STR_ENCODING_BINARY : MRB_STR_ENCODING_DEFAULT);
  return str;
}

/* A string read from the stream, in the stream's encoding */
static mrb_value
strio_str_new(mrb_state *mrb, mrb_value self, const char *p, mrb_int len)
{
  return strio_set_binary(mrb_str_new(mrb, p, len), strio_binary_p(mrb, self));
}

static mrb_value
strio_substr(mrb_state *mrb, mrb_value self, mrb_int pos, mrb_int len)
{
  mrb_value str = stringio_iv_get(string);
  mrb_int rlen = RSTRING_LEN(str) - pos;

  if (len > rlen) len = rlen;
  if (len < 0) len = 0;
  if (len == 0) return strio_str_new(mrb, self, NULL, 0);
  return strio_str_new(mrb, self, RSTRING_PTR(str)+pos, len);
}

static void
strio_extend(mrb_state *mrb, mrb_value self, mrb_int pos, mrb_int len)
{
  mrb_int olen;
  mrb_value string = stringio_iv_get(string);

  olen = RSTRING_LEN(string);
  if (len > MRB_INT_MAX - pos) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "string size too big");
  }
  if (pos + len > olen) {
    mrb_str_resize(mrb, string, pos + len);
    if (pos > olen)
      memset(RSTRING_PTR(string) + olen, 0, sizeof(char) * (pos - olen));
  } else {
    mrb_str_modify(mrb, mrb_str_ptr(string));
  }
}

static void
strio_init(mrb_state *mrb, mrb_value self, mrb_int argc, mrb_value *argv)
{
  mrb_int flags;
  struct StringIO *ptr;
  mrb_value string = mrb_nil_value();
  mrb_value mode = mrb_nil_value();
  switch (argc) {
    case 0:
      break;
    case 1:
      string = argv[0];
      break;
    case 2:
      string = argv[0];
      mode = argv[1];
      break;
    default:
      mrb_raisef(mrb, E_ARGUMENT_ERROR, "wrong number of arguments (given %i, expected 0..2)", argc);
      break;
  }
  if (mrb_nil_p(string)) {
    string = mrb_str_new(mrb, 0, 0);
  }
  else {
    string = mrb_string_type(mrb, string);
  }
  if (mrb_nil_p(mode)) {
    flags = MRB_FROZEN_P(mrb_str_ptr(string)) ? FMODE_READABLE : FMODE_READWRITE;
  } else {
    flags = modestr_fmode(mrb, RSTRING_PTR(mrb_string_type(mrb, mode)));
  }

  if (argc == 2 && (flags & FMODE_WRITABLE) && MRB_FROZEN_P(mrb_str_ptr(string))) {
    strio_syserr_fail(mrb, EACCES, 0);
  }
  if (flags & FMODE_TRUNC) {
    /* "w" empties the string, as it truncates a file */
    mrb_str_resize(mrb, string, 0);
    flags &= ~FMODE_TRUNC;
  }

  /* a reopen takes the new string in place of the old one, which stays as
     it was, and leaves a stream that shared its state by dup as it was */
  ptr = (struct StringIO*)DATA_PTR(self);
  if (!ptr || ptr->count > 1) {
    struct StringIO *nptr = stringio_alloc(mrb);
    if (ptr) ptr->count--;
    ptr = nptr;
  }
  mrb_data_init(self, ptr, &mrb_stringio_type);
  mrb_iv_set(mrb, self, MRB_IVSYM(string), string);
  ptr->lineno = 0;
  ptr->pos = 0;
  mrb_iv_set(mrb, self, MRB_IVSYM(flags), mrb_fixnum_value(flags));
}

static mrb_value
stringio_initialize(mrb_state *mrb, mrb_value self)
{
  mrb_value string = mrb_nil_value();
  mrb_value mode = mrb_nil_value();
  mrb_int argc;
  mrb_value argv[2];

  argc = mrb_get_args(mrb, "|SS", &string, &mode);
  argv[0] = string;
  argv[1] = mode;
  strio_init(mrb, self, argc, argv);
  return self;
}

static mrb_value
stringio_copy(mrb_state *mrb, mrb_value copy, mrb_value orig)
{
  struct StringIO *ptr;
  mrb_value flags;
  mrb_value string;

  /* a frozen receiver raises before anything of it changes, as CRuby's does */
  mrb_check_frozen(mrb, mrb_basic_ptr(copy));
  /* a StringIO only: no conversion by to_strio */
  if (!mrb_data_p(orig) || DATA_TYPE(orig) != &mrb_stringio_type) {
    mrb_raisef(mrb, E_TYPE_ERROR, "%Y cannot be converted to StringIO", orig);
  }
  if (mrb_obj_equal(mrb, copy, orig)) return copy;
  ptr = StringIO(orig);
  string = mrb_iv_get(mrb, orig, MRB_IVSYM(string));
  flags = mrb_iv_get(mrb, orig, MRB_IVSYM(flags));
  /* the new reference is taken before the old state goes, so that a raise
     in between cannot leave the state shared and uncounted */
  ++ptr->count;
  if (mrb_data_check_get_ptr(mrb, copy, &mrb_stringio_type)) {
    stringio_free(mrb, DATA_PTR(copy));
  }
  mrb_data_init(copy, ptr, &mrb_stringio_type);
  mrb_iv_set(mrb, copy, MRB_IVSYM(string), string);
  mrb_iv_set(mrb, copy, MRB_IVSYM(flags), flags);
  return copy;
}

static mrb_value
stringio_initialize_copy(mrb_state *mrb, mrb_value copy)
{
  mrb_value orig;

  mrb_get_args(mrb, "o", &orig);
  return stringio_copy(mrb, copy, orig);
}

static mrb_value
stringio_get_lineno(mrb_state *mrb, mrb_value self)
{
  struct StringIO *ptr = StringIO(self);
  return mrb_int_value(mrb, ptr->lineno);
}

static mrb_value
stringio_set_lineno(mrb_state *mrb, mrb_value self)
{
  struct StringIO *ptr = StringIO(self);
  mrb_int lineno = 0;
  mrb_get_args(mrb, "i", &lineno);
  ptr->lineno = lineno;
  return mrb_int_value(mrb, lineno);
}

static mrb_value
stringio_get_pos(mrb_state *mrb, mrb_value self)
{
  struct StringIO *ptr = StringIO(self);
  return mrb_int_value(mrb, ptr->pos);
}

static mrb_value
stringio_set_pos(mrb_state *mrb, mrb_value self)
{
  struct StringIO *ptr = StringIO(self);
  mrb_int pos = 0;

  mrb_get_args(mrb, "i", &pos);
  if (pos < 0) {
    strio_syserr_fail(mrb, EINVAL, 0);
  }
  ptr->pos = pos;
  return mrb_int_value(mrb, pos);
}

static mrb_value
stringio_rewind(mrb_state *mrb, mrb_value self)
{
  struct StringIO *ptr = StringIO(self);
  ptr->pos = 0;
  ptr->lineno = 0;
  return mrb_fixnum_value(0);
}

static mrb_value
stringio_closed_p(mrb_state *mrb, mrb_value self)
{
  mrb_int flags;

  StringIO(self);
  flags = mrb_fixnum(stringio_iv_get(flags));
  return ((flags & FMODE_READWRITE) == 0) ? mrb_true_value() : mrb_false_value();
}

static mrb_value
stringio_close(mrb_state *mrb, mrb_value self)
{
  mrb_int flags;

  StringIO(self);
  flags = mrb_fixnum(stringio_iv_get(flags));
  if ((flags & FMODE_READWRITE) == 0)
    mrb_raise(mrb, E_IOERROR, "closed stream");
  flags &= ~FMODE_READWRITE;
  mrb_iv_set(mrb, self, MRB_IVSYM(flags), mrb_fixnum_value(flags));
  return mrb_nil_value();
}

static mrb_value
stringio_read(mrb_state *mrb, mrb_value self)
{
  mrb_int argc;
  mrb_int clen;
  struct StringIO *ptr = StringIO(self);
  mrb_value rlen = mrb_nil_value();
  mrb_value rstr = mrb_nil_value();
  mrb_value string = stringio_iv_get(string);
  mrb_int flags = mrb_fixnum(stringio_iv_get(flags));

  if ((flags & FMODE_READABLE) != FMODE_READABLE)
    mrb_raise(mrb, E_IOERROR, "not opened for reading");

  argc = mrb_get_args(mrb, "|oo", &rlen, &rstr);
  switch (argc) {
    case 2:
      if (!mrb_nil_p(rstr)) {
        rstr = mrb_string_type(mrb, rstr);
        mrb_str_modify(mrb, mrb_str_ptr(rstr));
      }
      /* fall through */
    case 1:
      if (!mrb_nil_p(rlen)) {
        if (!mrb_fixnum_p(rlen)) {
          mrb_raise(mrb, E_TYPE_ERROR, "length must be an Integer");
        }
        clen = mrb_fixnum(rlen);
        if (clen < 0) {
          mrb_raisef(mrb, E_ARGUMENT_ERROR, "negative length %S given", rlen);
        }
        if (clen > 0 && ptr->pos >= RSTRING_LEN(string)) {
          if (!mrb_nil_p(rstr)) mrb_str_resize(mrb, rstr, 0);
          return mrb_nil_value();
        }
        break;
      }
      /* fall through */
    case 0:
      clen = RSTRING_LEN(string);
      if (clen <= ptr->pos) {
        if (mrb_nil_p(rstr)) {
          rstr = strio_str_new(mrb, self, NULL, 0);
        } else {
          mrb_str_resize(mrb, rstr, 0);
          strio_set_binary(rstr, strio_binary_p(mrb, self));
        }
        return rstr;
      } else {
        clen -= ptr->pos;
      }
      break;
    default:
      mrb_raisef(mrb, E_ARGUMENT_ERROR, "wrong number of arguments (given %S, expected 0..2)", mrb_fixnum_value(argc));
      break;
  }
  if (mrb_nil_p(rstr)) {
    rstr = strio_substr(mrb, self, ptr->pos, clen);
    /* read(length) reads bytes, whatever the stream's encoding is */
    if (!mrb_nil_p(rlen)) strio_set_binary(rstr, TRUE);
  } else {
    mrb_int rest = RSTRING_LEN(string) - ptr->pos;
    if (clen > rest) clen = rest;
    if (mrb_obj_equal(mrb, rstr, string)) {
      /* The buffer read into is the backing string itself: resizing it
         first can shrink its allocation out from under the bytes at the
         position, and the copy would read past what is left of it (and
         overlap what remains). Read a copy out first, as ungetbyte does
         for the same string. */
      mrb_value copy = strio_substr(mrb, self, ptr->pos, clen);
      mrb_str_resize(mrb, rstr, clen);
      memcpy(RSTRING_PTR(rstr), RSTRING_PTR(copy), sizeof(char) * clen);
    }
    else {
      mrb_str_resize(mrb, rstr, clen);
      memcpy(RSTRING_PTR(rstr), RSTRING_PTR(string) + ptr->pos, sizeof(char) * clen);
    }
    /* a buffer keeps its encoding in read(length, buffer) */
    if (mrb_nil_p(rlen)) strio_set_binary(rstr, strio_binary_p(mrb, self));
  }
  ptr->pos += RSTRING_LEN(rstr);
  return rstr;
}

static mrb_value
stringio_truncate(mrb_state *mrb, mrb_value self)
{
  mrb_int len, olen;
  mrb_value string;
  mrb_int flags;

  StringIO(self);
  mrb_get_args(mrb, "i", &len);
  flags = mrb_fixnum(stringio_iv_get(flags));
  if ((flags & FMODE_WRITABLE) != FMODE_WRITABLE)
    mrb_raise(mrb, E_IOERROR, "not opened for writing");
  if (len < 0) {
    strio_syserr_fail(mrb, EINVAL, "negative length");
  }
  check_modifiable(mrb, self);
  string = stringio_iv_get(string);
  olen = RSTRING_LEN(string);
  mrb_str_resize(mrb, string, len);
  if (len > olen) {
    memset(RSTRING_PTR(string) + olen, 0, len - olen);
  }
  return mrb_fixnum_value(0);
}

/* Writes the String str at the position of the stream */
static mrb_int
strio_write(mrb_state *mrb, mrb_value self, mrb_value str)
{
  struct StringIO *ptr;
  mrb_int len, olen;
  mrb_value string;
  mrb_int flags;

  ptr = StringIO(self);
  string = stringio_iv_get(string);
  flags = mrb_fixnum(stringio_iv_get(flags));

  if ((flags & FMODE_WRITABLE) != FMODE_WRITABLE)
    mrb_raise(mrb, E_IOERROR, "not opened for writing");

  len = RSTRING_LEN(str);
  if (len == 0)
    return 0;
  check_modifiable(mrb, self);
  olen = RSTRING_LEN(string);
  if (flags & FMODE_APPEND) {
    ptr->pos = olen;
  }
  if (ptr->pos == olen) {
    /* the bytes go in as they are: a binary str leaves the string's encoding */
    mrb_bool binary = RSTR_BINARY_P(mrb_str_ptr(string));
    mrb_str_append(mrb, string, str);
    strio_set_binary(string, binary);
  } else {
    strio_extend(mrb, self, ptr->pos, len);
    memmove(RSTRING_PTR(string) + ptr->pos, RSTRING_PTR(str), len);
  }
  ptr->pos += len;
  return len;
}

static mrb_value
stringio_write(mrb_state *mrb, mrb_value self)
{
  mrb_value str;

  mrb_get_args(mrb, "o", &str);
  /* the argument's to_s runs Ruby, which may reopen this very stream: the
     stream is read only after it */
  if (!mrb_string_p(str))
    str = mrb_obj_as_string(mrb, str);
  return mrb_int_value(mrb, strio_write(mrb, self, str));
}

/* An Integer writes its low byte, a String its first character */
static mrb_value
stringio_putc(mrb_state *mrb, mrb_value self)
{
  mrb_value obj, str;

  mrb_get_args(mrb, "o", &obj);
  if (mrb_string_p(obj)) {
    str = mrb_str_substr(mrb, obj, 0, 1);
  }
  else {
    char c = (char)(mrb_int(mrb, obj) & 0xff);
    str = mrb_str_new(mrb, &c, 1);
  }
  /* the stream itself, not a write method of a subclass, as in CRuby */
  strio_write(mrb, self, str);
  return obj;
}

/* The bytes of the UTF-8 character at p, as CRuby reads it: a byte that
   does not start a whole character is one by itself */
static mrb_int
utf8_char_len(const char *p, const char *e)
{
  unsigned char c = (unsigned char)*p;
  mrb_int len, i;

  if (c < 0xc0) return 1;
  else if (c < 0xe0) len = 2;
  else if (c < 0xf0) len = 3;
  else if (c < 0xf8) len = 4;
  else return 1;
  if (e - p < len) return 1;
  for (i = 1; i < len; i++) {
    if (((unsigned char)p[i] & 0xc0) != 0x80) return 1;
  }
  return len;
}

static mrb_value
stringio_getc(mrb_state *mrb, mrb_value self)
{
  struct StringIO *ptr = StringIO(self);
  mrb_value string = stringio_iv_get(string);
  mrb_value ret;
  mrb_int flags = mrb_fixnum(stringio_iv_get(flags));

  if ((flags & FMODE_READABLE) == 0)
    mrb_raise(mrb, E_IOERROR, "not opened for reading");

  if (ptr->pos >= RSTRING_LEN(string)) {
    return mrb_nil_value();
  }

  {
    const char *p = RSTRING_PTR(string) + ptr->pos;
    /* a binary stream reads a byte at a time, as CRuby's does */
    mrb_int len = strio_binary_p(mrb, self) ? 1 : utf8_char_len(p, RSTRING_PTR(string) + RSTRING_LEN(string));
    ret = strio_str_new(mrb, self, p, len);
    ptr->pos += len;
  }
  return ret;
}

static mrb_value
stringio_getbyte(mrb_state *mrb, mrb_value self)
{
  struct StringIO *ptr = StringIO(self);
  mrb_value string = stringio_iv_get(string);
  mrb_int flags = mrb_fixnum(stringio_iv_get(flags));
  unsigned char c;

  if ((flags & FMODE_READABLE) == 0)
    mrb_raise(mrb, E_IOERROR, "not opened for reading");
  if (ptr->pos >= RSTRING_LEN(string)) {
    return mrb_nil_value();
  }
  c = (unsigned char)RSTRING_PTR(string)[ptr->pos];
  ptr->pos += 1;
  return mrb_fixnum_value(c);
}

/* Pushes back a byte (an Integer) or the bytes of a String, which the
   next read reads first: the bytes before the position are overwritten,
   and the string grows at its start when there are fewer of them. */
/* StringIO#__chr(code): the bytes ungetc pushes back for an Integer, the
 * character's UTF-8, or its one byte on a binary stream, as CRuby encodes
 * for the stream */
static mrb_value
stringio_chr(mrb_state *mrb, mrb_value self)
{
  mrb_int code;
  char buf[4];
  mrb_int len;

  mrb_get_args(mrb, "i", &code);
  if (strio_binary_p(mrb, self)) {
    if (code < 0 || 0xff < code) mrb_raisef(mrb, E_RANGE_ERROR, "%i out of char range", code);
    buf[0] = (char)code;
    return mrb_str_new(mrb, buf, 1);
  }
  if (code < 0 || 0x10ffff < code) mrb_raisef(mrb, E_RANGE_ERROR, "invalid codepoint %i", code);
  if (code < 0x80) {
    buf[0] = (char)code; len = 1;
  }
  else if (code < 0x800) {
    buf[0] = (char)(0xc0 | (code >> 6)); buf[1] = (char)(0x80 | (code & 0x3f)); len = 2;
  }
  else if (code < 0x10000) {
    buf[0] = (char)(0xe0 | (code >> 12)); buf[1] = (char)(0x80 | ((code >> 6) & 0x3f)); buf[2] = (char)(0x80 | (code & 0x3f)); len = 3;
  }
  else {
    buf[0] = (char)(0xf0 | (code >> 18)); buf[1] = (char)(0x80 | ((code >> 12) & 0x3f)); buf[2] = (char)(0x80 | ((code >> 6) & 0x3f)); buf[3] = (char)(0x80 | (code & 0x3f)); len = 4;
  }
  return mrb_str_new(mrb, buf, len);
}

static mrb_value
stringio_ungetbyte(mrb_state *mrb, mrb_value self)
{
  struct StringIO *ptr = StringIO(self);
  mrb_value obj, string;
  mrb_int flags = mrb_fixnum(stringio_iv_get(flags));
  const char *buf;
  char c;
  mrb_int len, slen, pos;

  mrb_get_args(mrb, "o", &obj);
  if (mrb_nil_p(obj)) return mrb_nil_value();
  if ((flags & FMODE_READABLE) == 0)
    mrb_raise(mrb, E_IOERROR, "not opened for reading");
  check_modifiable(mrb, self);
  if (mrb_fixnum_p(obj)) {
    c = (char)(mrb_fixnum(obj) & 0xff);
    buf = &c;
    len = 1;
  }
  else {
    obj = mrb_string_type(mrb, obj);
    len = RSTRING_LEN(obj);
    buf = NULL;
  }
  if (len == 0) return mrb_nil_value();
  string = stringio_iv_get(string);
  /* the bytes may be the backing string's own (ungetbyte(io.string)), which
     the extension below can move: a copy is pushed back then */
  if (buf == NULL && mrb_obj_equal(mrb, obj, string)) {
    obj = mrb_str_dup(mrb, obj);
  }
  pos = ptr->pos;
  /* a position past the end: the string grows to it, NUL-filled, as CRuby's */
  strio_extend(mrb, self, pos, 0);
  slen = RSTRING_LEN(string);
  mrb_str_modify(mrb, mrb_str_ptr(string));
  if (buf == NULL) buf = RSTRING_PTR(obj);
  if (len <= pos) {
    memcpy(RSTRING_PTR(string) + pos - len, buf, len);
    ptr->pos = pos - len;
  }
  else {
    mrb_value bytes = mrb_str_new(mrb, buf, len);
    mrb_str_resize(mrb, string, slen - pos + len);
    memmove(RSTRING_PTR(string) + len, RSTRING_PTR(string) + pos, slen - pos);
    memcpy(RSTRING_PTR(string), RSTRING_PTR(bytes), len);
    ptr->pos = 0;
  }
  return mrb_nil_value();
}

/* The limit argument of gets: an Integer, a Float cut to one, else TypeError
 * as CRuby's "no implicit conversion of X into Integer" */
static mrb_int
strio_limit(mrb_state *mrb, mrb_value v)
{
  if (mrb_integer_p(v)) return mrb_integer(v);
  /* a Float, or a big integer where mruby-bigint is in: RangeError beyond
     what an mrb_int holds, as CRuby raises */
  if (mrb_float_p(v) || mrb_bigint_p(v)) return mrb_as_int(mrb, v);
  mrb_raisef(mrb, E_TYPE_ERROR, "no implicit conversion of %C into Integer", mrb_obj_class(mrb, v));
  return 0;
}

/* The length of the newline at p: 1 for "\n", 2 for "\r\n", else 0 */
static mrb_int
strio_newline_len(const char *p, const char *e)
{
  if (p < e && p[0] == '\n') return 1;
  if (p + 1 < e && p[0] == '\r' && p[1] == '\n') return 2;
  return 0;
}

static mrb_value
stringio_gets(mrb_state *mrb, mrb_value self)
{
  struct StringIO *ptr = StringIO(self);
  mrb_value string = stringio_iv_get(string);
  mrb_int flags = mrb_fixnum(stringio_iv_get(flags));
  mrb_int argc;
  mrb_value *argv;
  mrb_value mrb_rs = mrb_str_new_lit(mrb, "\n");
  mrb_value str = mrb_nil_value();
  mrb_value lim = mrb_nil_value();
  const char *s, *e, *p;
  mrb_int n, limit = 0;

  if ((flags & FMODE_READABLE) != FMODE_READABLE)
    mrb_raise(mrb, E_IOERROR, "not opened for reading");

  mrb_get_args(mrb, "*", &argv, &argc);
  switch (argc) {
    case 0:
      str = mrb_rs;
      break;
    case 1:
      str = argv[0];
      if (!mrb_nil_p(str) && !mrb_string_p(str)) {
        mrb_value tmp = mrb_check_string_type(mrb, str);
        if (mrb_nil_p(tmp)) {
          limit = strio_limit(mrb, str);
          if (limit == 0) return strio_str_new(mrb, self, NULL, 0);
          str = mrb_rs;
        } else {
          str = tmp;
        }
      }
      break;
    case 2:
      str = argv[0];
      lim = argv[1];
      if (!mrb_nil_p(str)) str = mrb_string_type(mrb, str);
      if (!mrb_nil_p(lim)) {
        limit = strio_limit(mrb, lim);
        if (limit == 0) return strio_str_new(mrb, self, NULL, 0);
      }
      break;
  }

  if (ptr->pos >= (n = RSTRING_LEN(string))) {
    return mrb_nil_value();
  }
  s = RSTRING_PTR(string);
  e = s + RSTRING_LEN(string);
  s += ptr->pos;
  if (limit > 0 && s + limit < e) {
    const char *end = e;
    e = s + limit;
    /* the whole of the character the limit falls in */
    if (!strio_binary_p(mrb, self)) {
      while (e < end && ((unsigned char)*e & 0xc0) == 0x80) e++;
    }
  }
  if (mrb_nil_p(str)) {
    str = strio_substr(mrb, self, ptr->pos, e - s);
  }
  else if ((n = RSTRING_LEN(str)) == 0) {
    p = s;
    while (*p == '\n') {
      if (++p == e) {
        return mrb_nil_value();
      }
    }
    s = p;
    /* the paragraph ends with all the empty lines after it, "\n" or "\r\n" */
    while (p < e && (p = (const char *)memchr(p, '\n', e - p)) != NULL) {
      mrb_int nl = strio_newline_len(++p, e);
      if (nl == 0) continue;
      do {
        p += nl;
      } while ((nl = strio_newline_len(p, e)) > 0);
      e = p;
      break;
    }
    str = strio_substr(mrb, self, s - RSTRING_PTR(string), e - s);
  }
  else if (n == 1) {
    if ((p = (const char *)memchr(s, RSTRING_PTR(str)[0], e - s)) != 0) {
      e = p + 1;
    }
    str = strio_substr(mrb, self, ptr->pos, e - s);
  }
  else {
    if (n < e - s) {
      if (e - s < 1024) {
        for (p = s; p + n <= e; ++p) {
          if (memcmp(p, RSTRING_PTR(str), sizeof(char) * n) == 0) {
            e = p + n;
            break;
          }
        }
      } else {
        mrb_int skip[1 << CHAR_BIT], pos;
        p = RSTRING_PTR(str);
        bm_init_skip(skip, p, n);
        if ((pos = bm_search(p, n, s, e - s, skip)) >= 0) {
          e = s + pos + n;
        }
      }
    }
    str = strio_substr(mrb, self, ptr->pos, e - s);
  }
  ptr->pos = e - RSTRING_PTR(string);
  /* wraps as CRuby's does; a signed overflow is undefined in C */
  ptr->lineno = (ptr->lineno == MRB_INT_MAX) ? MRB_INT_MIN : ptr->lineno + 1;
  return str;
}

static mrb_value
stringio_seek(mrb_state *mrb, mrb_value self)
{
  struct StringIO *ptr = StringIO(self);
  mrb_value whence = mrb_nil_value();
  mrb_int offset = 0, base = 0;
  mrb_value string = stringio_iv_get(string);
  mrb_int flags = mrb_fixnum(stringio_iv_get(flags));

  mrb_get_args(mrb, "i|o", &offset, &whence);
  if ((flags & FMODE_READWRITE) == 0) {
    mrb_raise(mrb, E_IOERROR, "closed stream");
  }
  if (!mrb_nil_p(whence) && !mrb_fixnum_p(whence)) {
    mrb_raise(mrb, E_TYPE_ERROR, "whence must be an Integer");
  }
  switch (mrb_nil_p(whence) ? 0 : mrb_fixnum(whence)) {
    case STRIO_SEEK_SET:
      break;
    case STRIO_SEEK_CUR:
      base = ptr->pos;
      break;
    case STRIO_SEEK_END:
      base = RSTRING_LEN(string);
      break;
    default:
      strio_syserr_fail(mrb, EINVAL, "invalid whence");
  }
  if (offset > MRB_INT_MAX - base) {
    strio_syserr_fail(mrb, EINVAL, 0);
  }
  offset += base;
  if (offset < 0) {
    strio_syserr_fail(mrb, EINVAL, 0);
  }
  ptr->pos = offset;
  return mrb_fixnum_value(0);
}

static mrb_value
stringio_size(mrb_state *mrb, mrb_value self)
{
  mrb_value string = stringio_iv_get(string);
  if (mrb_nil_p(string)) {
    mrb_raise(mrb, E_IOERROR, "not opened");
  }
  return mrb_int_value(mrb, RSTRING_LEN(string));
}

static mrb_value
stringio_eof_p(mrb_state *mrb, mrb_value self)
{
  mrb_value string = stringio_iv_get(string);
  struct StringIO *ptr = StringIO(self);
  /* StringIO.open lets go of the string when its block ends, and a stream
     that escaped the block has nothing left to read: it is at its end,
     rather than a length to read off the nil it holds. */
  if (mrb_nil_p(string)) return mrb_true_value();
  return (RSTRING_LEN(string) <= ptr->pos) ? mrb_true_value() : mrb_false_value();
}

static mrb_value
stringio_reopen(mrb_state *mrb, mrb_value self)
{
  mrb_int argc;
  mrb_value *argv;

  mrb_get_args(mrb, "*", &argv, &argc);
  /* a frozen receiver raises before anything of it changes */
  mrb_check_frozen(mrb, mrb_basic_ptr(self));
  if (argc == 1 && !(mrb_type(*argv) == MRB_TT_STRING)) {
    return stringio_copy(mrb, self, *argv);
  }
  strio_init(mrb, self, argc, argv);
  return self;
}

void
mrb_mruby_stringio_gem_init(mrb_state* mrb)
{
  struct RClass *stringio = mrb_define_class(mrb, "StringIO", mrb->object_class);
  MRB_SET_INSTANCE_TT(stringio, MRB_TT_DATA);
  mrb_define_method(mrb, stringio, "initialize", stringio_initialize, MRB_ARGS_ANY());
  mrb_define_method(mrb, stringio, "initialize_copy", stringio_initialize_copy, MRB_ARGS_ANY());
  mrb_define_method(mrb, stringio, "lineno", stringio_get_lineno, MRB_ARGS_NONE());
  mrb_define_method(mrb, stringio, "lineno=", stringio_set_lineno, MRB_ARGS_REQ(1));
  mrb_define_method(mrb, stringio, "pos", stringio_get_pos, MRB_ARGS_NONE());
  mrb_define_method(mrb, stringio, "pos=", stringio_set_pos, MRB_ARGS_REQ(1));
  mrb_define_method(mrb, stringio, "rewind", stringio_rewind, MRB_ARGS_NONE());
  mrb_define_method(mrb, stringio, "closed?", stringio_closed_p, MRB_ARGS_NONE());
  mrb_define_method(mrb, stringio, "close", stringio_close, MRB_ARGS_NONE());
  mrb_define_method(mrb, stringio, "read", stringio_read, MRB_ARGS_ANY());
  mrb_define_method(mrb, stringio, "write", stringio_write, MRB_ARGS_REQ(1));
  mrb_define_alias(mrb, stringio, "syswrite", "write");
  mrb_define_method(mrb, stringio, "getc", stringio_getc, MRB_ARGS_ANY());
  mrb_define_method(mrb, stringio, "gets", stringio_gets, MRB_ARGS_ANY());
  mrb_define_method(mrb, stringio, "seek", stringio_seek, MRB_ARGS_ANY());
  mrb_define_method(mrb, stringio, "size", stringio_size, MRB_ARGS_NONE());
  mrb_define_alias(mrb, stringio, "length", "size");
  mrb_define_method(mrb, stringio, "eof?", stringio_eof_p, MRB_ARGS_NONE());
  mrb_define_alias(mrb, stringio, "eof", "eof?");
  mrb_define_method(mrb, stringio, "reopen", stringio_reopen, MRB_ARGS_ANY());
  mrb_define_method(mrb, stringio, "truncate", stringio_truncate, MRB_ARGS_REQ(1));
  mrb_define_method(mrb, stringio, "putc", stringio_putc, MRB_ARGS_REQ(1));
  mrb_define_method(mrb, stringio, "getbyte", stringio_getbyte, MRB_ARGS_NONE());
  mrb_define_method(mrb, stringio, "ungetbyte", stringio_ungetbyte, MRB_ARGS_REQ(1));
  mrb_define_method(mrb, stringio, "__chr", stringio_chr, MRB_ARGS_REQ(1));

  struct RClass *io = mrb_define_class(mrb, "IO", mrb->object_class);
  /* Set I/O position from the beginning */
  mrb_define_const(mrb, io, "SEEK_SET", mrb_fixnum_value(STRIO_SEEK_SET));
  /* Set I/O position from the current position */
  mrb_define_const(mrb, io, "SEEK_CUR", mrb_fixnum_value(STRIO_SEEK_CUR));
  /* Set I/O position from the end */
  mrb_define_const(mrb, io, "SEEK_END", mrb_fixnum_value(STRIO_SEEK_END));

  struct RClass *io_error = mrb_define_class(mrb, "IOError", mrb->eStandardError_class);
  mrb_define_class(mrb, "EOFError", io_error);
}

void
mrb_mruby_stringio_gem_final(mrb_state* mrb)
{
}
