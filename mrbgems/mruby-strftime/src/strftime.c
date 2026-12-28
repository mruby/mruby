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

/* Append the first `width` digits of the fraction of the second, cut off and
   not rounded. The digits past the nanoseconds are zeros. */
static void
cat_fraction(mrb_state *mrb, mrb_value str, long nsec, int width)
{
  char buf[16];

  snprintf(buf, sizeof(buf), "%09ld", nsec);
  mrb_str_cat(mrb, str, buf, width < 9 ? width : 9);
  for (; width > 9; width--) {
    mrb_str_cat_lit(mrb, str, "0");
  }
}

/* `format` with what strftime(3) cannot answer from a struct tm written out:
   %L and %N, and %s and %z of a UTC time. It takes the struct tm for a local
   time in %s, and on some systems in %z as well. A %s or %z with a flag or a
   width is left to it. */
static mrb_value
expand_format(mrb_state *mrb, mrb_value format, const struct tm *tm, long nsec, mrb_bool utc)
{
  const char *p = RSTRING_PTR(format);
  const char *e = p + RSTRING_LEN(format);
  const char *start = p;        /* what is not copied yet */
  mrb_value result = mrb_str_new(mrb, NULL, 0);

  while (p < e && (p = (const char*)memchr(p, '%', e - p)) != NULL) {
    const char *directive = p++;
    int width = 0;
    /* the flags, width and modifier, so that the % of %5% starts nothing */
    while (p < e && *p != '\0' && strchr("-_^#+: EO0123456789", *p)) {
      if (ISDIGIT(*p) && width < MAX_BUFFER_SIZE) width = width * 10 + (*p - '0');
      p++;
    }
    if (p == e) break;
    mrb_bool fraction = (*p == 'L' || *p == 'N');
    if (fraction || (utc && p - directive == 1 && (*p == 's' || *p == 'z'))) {
      mrb_str_cat(mrb, result, start, directive - start);
      if (fraction) {
        if (width >= MAX_BUFFER_SIZE) {
          mrb_raise(mrb, E_ARGUMENT_ERROR, "strftime width too big");
        }
        cat_fraction(mrb, result, nsec, width > 0 ? width : *p == 'L' ? 3 : 9);
      }
      else if (*p == 's') {
        char buf[24];
        int len = snprintf(buf, sizeof(buf), "%lld", utc_epoch(tm));
        mrb_str_cat(mrb, result, buf, len);
      }
      else {
        mrb_str_cat_lit(mrb, result, "+0000");
      }
      start = p + 1;
    }
    p++;
  }
  return mrb_str_cat(mrb, result, start, e - start);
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
 *   %s - Seconds since the Unix epoch
 *   %% - Literal % character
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

  mrb_get_args(mrb, "S", &format);
  mrb_bool utc = mrb_test(mrb_funcall_argv(mrb, self, MRB_SYM_Q(utc), 0, NULL));
  mrb_bool fraction = memchr(RSTRING_PTR(format), 'L', RSTRING_LEN(format)) ||
                      memchr(RSTRING_PTR(format), 'N', RSTRING_LEN(format));
  long nsec = 0;
  if (fraction) {
    mrb_value v = mrb_funcall_argv(mrb, self, MRB_SYM(nsec), 0, NULL);
    if (mrb_integer_p(v)) nsec = (long)mrb_integer(v);
  }
  struct tm *tm = mrb_time_get_tm(mrb, self);
  if (utc || fraction) format = expand_format(mrb, format, tm, nsec, utc);

  mrb_value result = mrb_str_new(mrb, NULL, 0);
  const char *fmt_ptr = RSTRING_PTR(format);
  mrb_int remaining = RSTRING_LEN(format);

  /* Process format string in segments, handling NUL bytes */
  while (remaining > 0) {
    const char *nul_pos = (const char *)memchr(fmt_ptr, '\0', (size_t)remaining);
    mrb_int segment_len = nul_pos ? (nul_pos - fmt_ptr) : remaining;

    /* Process this segment (up to NUL or end of string) */
    if (segment_len > 0) {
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
