/*
** strftime.c - Time#strftime
**
** See Copyright Notice in mruby.h
*/

#include <mruby.h>
#include <mruby/string.h>
#include <mruby/time.h>
#include <mruby/class.h>
#include <time.h>
#include <stdio.h>
#include <string.h>

#define MAX_BUFFER_SIZE 4096

/* The seconds since the Unix epoch of a struct tm in UTC. Not Time#to_i,
   which cannot answer a time out of the range of Integer. */
static long long
utc_epoch(const struct tm *tm)
{
  /* the years are counted from March, so that a leap day ends one */
  long long y = (long long)tm->tm_year + 1900 - (tm->tm_mon < 2);
  long long era = (y >= 0 ? y : y - 399) / 400;
  long long yoe = y - era * 400;
  long long doy = (153 * ((tm->tm_mon + 10) % 12) + 2) / 5 + tm->tm_mday - 1;
  long long days = era * 146097 + yoe * 365 + yoe / 4 - yoe / 100 + doy - 719468;

  return ((days * 24 + tm->tm_hour) * 60 + tm->tm_min) * 60 + tm->tm_sec;
}

/* A directive: `%`, the flags, width and modifier, and the conversion */
struct directive {
  const char *beg;
  const char *end;
  int width;                    /* 0 if it has none */
  int colons;                   /* of %:z, %::z and %:::z */
  char pad;                     /* '0' or ' ' of a flag, or 0 */
  mrb_bool left;                /* `-`: do not pad */
  mrb_bool upper;               /* `^` */
  mrb_bool chcase;              /* `#` */
  mrb_bool plus;                /* `+`, which only strftime(3) may take */
  mrb_bool valid;               /* the flags are before the width */
  mrb_bool plain;               /* nothing between `%` and the conversion */
  char conv;
};

/* Find the first directive in the `e - p` bytes at `p`. An `E` or `O` that no
   directive of this file takes is given as the conversion. */
static mrb_noinline mrb_bool
next_directive(const char *p, const char *e, struct directive *d)
{
  if (p >= e || (p = (const char*)memchr(p, '%', e - p)) == NULL) return FALSE;
  memset(d, 0, sizeof(*d));
  d->beg = p++;
  d->valid = TRUE;
  while (p < e && *p != '\0' && strchr("-_^#+: 0123456789", *p)) {
    if (ISDIGIT(*p)) {
      if (*p == '0' && d->width == 0) d->pad = '0';
      if (d->width < MAX_BUFFER_SIZE) d->width = d->width * 10 + (*p - '0');
    }
    else if (*p == ':') {
      d->colons++;
    }
    else {
      if (d->width > 0) d->valid = FALSE;
      switch (*p) {
      case '-': d->left = TRUE; d->pad = 0; break;
      case '_': d->pad = ' '; break;
      case '^': d->upper = TRUE; break;
      case '#': d->chcase = TRUE; break;
      case '+': d->plus = TRUE; break;
      default: d->valid = FALSE; break;
      }
    }
    if (d->colons > 0 && *p != ':') d->valid = FALSE;
    p++;
  }
  if (p == e) return FALSE;
  d->plain = (p - d->beg == 1);
  d->conv = *p;
  if (d->colons > (d->conv == 'z' ? 3 : 0)) d->valid = FALSE;
  d->end = p + 1;
  return TRUE;
}

static mrb_bool
fraction_p(const struct directive *d)
{
  return d->conv == 'L' || d->conv == 'N';
}

/* Append `len` bytes of `buf`, padded to the width. Zeros go after the sign,
   which is the first `sign` bytes. */
static mrb_noinline void
cat_padded(mrb_state *mrb, mrb_value str, char pad, mrb_int width, const char *buf, mrb_int len, int sign)
{
  if (pad == '0') {
    mrb_str_cat(mrb, str, buf, sign);
    buf += sign;
  }
  else {
    sign = 0;
  }
  for (; width > len; width--) {
    mrb_str_cat(mrb, str, &pad, 1);
  }
  mrb_str_cat(mrb, str, buf, len - sign);
}

/* Append the first digits of the fraction of the second, cut off and not
   rounded. The digits past the nanoseconds are zeros. */
static void
cat_fraction(mrb_state *mrb, mrb_value str, long nsec, const struct directive *d)
{
  int width = d->width > 0 ? d->width : d->conv == 'L' ? 3 : 9;
  char buf[16];

  snprintf(buf, sizeof(buf), "%09ld", nsec);
  mrb_str_cat(mrb, str, buf, width < 9 ? width : 9);
  cat_padded(mrb, str, '0', width - 9, "", 0, 0);
}

/* %F, with four digits of the year at least. Not all strftime(3) pad it. */
static mrb_int
convert_date(char *buf, size_t size, const struct tm *tm)
{
  mrb_int len = (mrb_int)strftime(buf, size, "%Y-%m-%d", tm);
  int sign = len > 0 && (*buf == '-' || *buf == '+');  /* musl has a + past 9999 */
  int digits = 0;

  if (len == 0) return 0;
  while (ISDIGIT(buf[sign + digits])) digits++;
  if (digits < 4) {
    memmove(buf + sign + 4 - digits, buf + sign, len - sign + 1);
    memset(buf + sign, '0', 4 - digits);
    len += 4 - digits;
  }
  return len;
}

/* What the conversion alone gives. strftime(3) takes the struct tm for a
   local time in %s, and some systems name UTC "GMT" in %Z. Not all have %e,
   %k and %l, but these are other conversions with another padding. */
static mrb_int
convert(char *buf, size_t size, char conv, const struct tm *tm, mrb_bool utc)
{
  char fmt[3] = {'%', conv, '\0'};

  if (utc && conv == 's') return snprintf(buf, size, "%lld", utc_epoch(tm));
  if (utc && conv == 'Z') return snprintf(buf, size, "UTC");
  if (conv == 'F') return convert_date(buf, size, tm);
  switch (conv) {
  case 'e': fmt[1] = 'd'; break;
  case 'k': fmt[1] = 'H'; break;
  case 'l': fmt[1] = 'I'; break;
  case 'P': fmt[1] = 'p'; break;
  }
  return (mrb_int)strftime(buf, size, fmt, tm);
}

/* Append a number, `len` bytes of `buf` with any padding, as `d` asks. */
static void
cat_number(mrb_state *mrb, mrb_value str, char *buf, mrb_int len, const struct directive *d)
{
  int neg = len > 0 && *buf == '-';
  char pad = d->pad ? d->pad : strchr("ekl", d->conv) ? ' ' : '0';
  mrb_int width = d->left ? 1 : d->width > 0 ? d->width :
    strchr("YG", d->conv) ? 4 + neg : d->conv == 'j' ? 3 : strchr("suw", d->conv) ? 1 : 2;

  while (len > neg + 1 && (buf[neg] == '0' || buf[neg] == ' ')) { buf++; len--; }
  if (neg) *buf = '-';
  cat_padded(mrb, str, pad, width, buf, len, neg);
}

/* Append the offset from UTC as %z, %:z, %::z or %:::z. The width is that of
   the whole, and pads the hours. */
static void
cat_offset(mrb_state *mrb, mrb_value str, mrb_int off, mrb_bool utc, const struct directive *d)
{
  mrb_bool neg = off < 0 || (utc && d->left); /* %-z is -0000 for UTC */
  const char *colon = d->colons > 0 ? ":" : "";
  int cut = d->colons == 2 ? 0 : 1;           /* of minutes and seconds */
  char buf[48];

  if (off < 0) off = -off;
  if (d->colons == 3) {         /* only those needed */
    cut = off % 60 ? 0 : off % 3600 ? 1 : 2;
  }
  int len = snprintf(buf, sizeof(buf), "%c%d%s%02d%s%02d", neg ? '-' : '+', (int)(off / 3600),
                     colon, (int)(off / 60 % 60), colon, (int)(off % 60));
  int part = d->colons > 0 ? 3 : 2;
  int width = 3 + (2 - cut) * part;
  if (width < d->width) width = d->width;
  cat_padded(mrb, str, d->pad ? d->pad : '0', width, buf, len - cut * part, 1);
}

/* Append a directive with its flags and width. FALSE if it is none that is
   known here. */
static mrb_bool
cat_directive(mrb_state *mrb, mrb_value str, mrb_int off, const struct tm *tm, mrb_bool utc, const struct directive *d)
{
  char conv = d->conv;

  if (!d->valid || conv == '\0') return FALSE;
  if (conv == 'z') {
    cat_offset(mrb, str, off, utc, d);
  }
  else if (strchr("deHIjklmMsSuUVwWyYCgG", conv)) {
    char num[32];
    cat_number(mrb, str, num, convert(num, sizeof(num), conv, tm, utc), d);
  }
  else if (strchr("aAbBhpPZcDFrRTxXnt%", conv)) {
    int ai = mrb_gc_arena_save(mrb);
    mrb_bool lower = conv == 'P' ? !d->chcase && !d->upper : d->chcase && strchr("pZ", conv);
    mrb_bool upper = d->upper || (d->chcase && strchr("aAbBh", conv));
    /* a width after `-` is one for these */
    mrb_int width = d->left && !strchr("cDFrRTxX", conv) ? 0 : d->width;
    /* a name of a time zone can be long */
    char *buf = (char*)mrb_temp_alloc(mrb, MAX_BUFFER_SIZE);
    mrb_int len = convert(buf, MAX_BUFFER_SIZE, conv, tm, utc);

    buf[len] = '\0';             /* it may have been too long to be written */
    for (char *c = buf; *c; c++) {
      if (lower) *c = TOLOWER(*c);
      else if (upper) *c = TOUPPER(*c);
    }
    cat_padded(mrb, str, d->pad ? d->pad : ' ', width, buf, len, 0);
    mrb_gc_arena_restore(mrb, ai);
  }
  else {
    return FALSE;
  }
  return TRUE;
}

/* Append what strftime(3) makes of the `remaining` bytes at `fmt_ptr`. */
static mrb_noinline void
cat_strftime(mrb_state *mrb, mrb_value result, const char *fmt_ptr, mrb_int remaining, const struct tm *tm)
{
  /* Process format string in segments, handling NUL bytes */
  while (remaining > 0) {
    const char *nul_pos = (const char *)memchr(fmt_ptr, '\0', (size_t)remaining);
    mrb_int segment_len = nul_pos ? (nul_pos - fmt_ptr) : remaining;

    /* Process this segment (up to NUL or end of string) */
    if (segment_len > 0) {
      int ai = mrb_gc_arena_save(mrb);
      char *segment;
      char *buf;
      size_t n;

      /* Create null-terminated copy of this segment */
      /* Use mrb_temp_alloc for exception safety - GC will clean up on exception */
      segment = (char *)mrb_temp_alloc(mrb, (size_t)segment_len + 1);
      memcpy(segment, fmt_ptr, (size_t)segment_len);
      segment[segment_len] = '\0';

#ifdef _MSC_VER
      /* Check for GNU extension %-flag which crashes on MSVC */
      /* Scan for %- patterns in the format string */
      for (const char *p = segment; *p != '\0'; p++) {
        if (p[0] == '%' && p[1] == '-') {
          mrb_raisef(mrb, E_ARGUMENT_ERROR,
                     "strftime format flag '%-' not supported on this platform (use '%%#' on Windows)");
        }
      }
#endif

      /* Allocate buffer for formatted output */
      /* Use mrb_temp_alloc with max size for exception safety */
      buf = (char *)mrb_temp_alloc(mrb, MAX_BUFFER_SIZE);

      /* Try formatting with max buffer size */
      n = strftime(buf, MAX_BUFFER_SIZE, segment, tm);

      /* Append formatted output to result */
      mrb_str_cat(mrb, result, buf, n);
      mrb_gc_arena_restore(mrb, ai);
    }

    /* If there was a NUL, append it to result and advance past it */
    if (nul_pos) {
      mrb_str_cat(mrb, result, "\0", 1);
      fmt_ptr = nul_pos + 1;
      remaining -= segment_len + 1;
    }
    else {
      break;
    }
  }
}

/* What a method of the time answers, or 0 if that is no mrb_int */
static mrb_int
time_int(mrb_state *mrb, mrb_value self, mrb_sym name)
{
  mrb_value v = mrb_funcall_argv(mrb, self, name, 0, NULL);
  return mrb_integer_p(v) ? mrb_integer(v) : 0;
}

/*
 * call-seq:
 *   time.strftime(format) -> string
 *
 * Formats time according to the directives in the given format string.
 *
 * The format string may contain NUL bytes, which will be preserved in
 * the output string.
 *
 * Common format directives:
 *   %Y - Year with century (e.g., 2023)
 *   %m - Month of the year (01-12)
 *   %d - Day of the month (01-31)
 *   %H - Hour of the day, 24-hour clock (00-23)
 *   %M - Minute of the hour (00-59)
 *   %S - Second of the minute (00-60)
 *   %L - Millisecond of the second (000-999)
 *   %N - Nanosecond of the second, or %3N, %6N for its first digits
 *   %z - Offset from UTC (e.g., +0900)
 *   %:z - Offset from UTC with a colon (e.g., +09:00)
 *   %s - Seconds since the Unix epoch
 *   %% - Literal % character
 *
 * Flags and a width may follow the %: `-` for no padding, `_` and `0` to pad
 * with spaces and zeros, `^` for upper case and `#` to change the case.
 *
 * See your system's strftime(3) documentation for a complete list.
 *
 *   t = Time.new(2023, 12, 25, 10, 30, 45)
 *   t.strftime("%Y-%m-%d %H:%M:%S")  #=> "2023-12-25 10:30:45"
 *   t.strftime("%A, %B %d, %Y")      #=> "Monday, December 25, 2023"
 */
static mrb_value
mrb_time_strftime(mrb_state *mrb, mrb_value self)
{
  mrb_value format;
  struct directive d;
  long nsec = 0;
  mrb_int off = 0;
  mrb_bool need_nsec = FALSE, need_off = FALSE;

  mrb_get_args(mrb, "S", &format);
  mrb_bool utc = mrb_test(mrb_funcall_argv(mrb, self, MRB_SYM_Q(utc), 0, NULL));
  const char *p = RSTRING_PTR(format);
  const char *e = p + RSTRING_LEN(format);
  while (next_directive(p, e, &d)) {
    if (fraction_p(&d)) need_nsec = need_nsec || d.valid;
    else if (d.conv == 'z' && d.valid && !utc) need_off = TRUE;
    p = d.end;
  }
  /* these methods may change the format, so its pointers are taken again */
  if (need_nsec) nsec = (long)time_int(mrb, self, MRB_SYM(nsec));
  if (need_off) {
    mrb_time_get_tm(mrb, self); /* the time zone may have changed */
    off = time_int(mrb, self, MRB_SYM(utc_offset));
  }

  struct tm *tm = mrb_time_get_tm(mrb, self);
  mrb_value result = mrb_str_new(mrb, NULL, 0);

  /* strftime(3) cannot answer %L and %N from a struct tm, takes the struct tm
     for a local time in %s, and in %z on some systems, and names UTC "GMT" in
     %Z on some. Windows can give -0000 in %z for a local time at UTC. Flags and
     widths are extensions of some systems, which read them in their own ways,
     and so are %P, %k and %l. Not all pad a year below 1000, and the one of %G
     can be that early in 1000. All these are written here. */
  mrb_bool short_year = tm->tm_year <= 1000 - 1900;
  p = RSTRING_PTR(format);
  e = p + RSTRING_LEN(format);
  const char *start = p;        /* what is not formatted yet */
  while (next_directive(p, e, &d)) {
    if (d.width >= MAX_BUFFER_SIZE) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "strftime width too big");
    }
    mrb_bool fraction = fraction_p(&d) && d.valid;
    if (fraction ||
        (d.plain ? d.conv != '\0' && (strchr("Pklz", d.conv) || (utc && strchr("sZ", d.conv)) || (short_year && strchr("CFGY", d.conv)))
                 : !d.plus && d.conv != 'E' && d.conv != 'O')) {
      cat_strftime(mrb, result, start, d.beg - start, tm);
      if (fraction) {
        cat_fraction(mrb, result, nsec, &d);
      }
      else if (!cat_directive(mrb, result, off, tm, utc, &d)) {
        mrb_str_cat(mrb, result, d.beg, d.end - d.beg); /* as it is */
      }
      start = d.end;
    }
    p = d.end;
  }
  cat_strftime(mrb, result, start, e - start, tm);

  return result;
}

void
mrb_mruby_strftime_gem_init(mrb_state *mrb)
{
  struct RClass *time_class;

  time_class = mrb_class_get_id(mrb, MRB_SYM(Time));
  mrb_define_method_id(mrb, time_class, MRB_SYM(strftime), mrb_time_strftime, MRB_ARGS_REQ(1));
}

void
mrb_mruby_strftime_gem_final(mrb_state *mrb)
{
}
