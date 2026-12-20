/*
** mrbtest - Test for Embeddable Ruby
**
** This program runs Ruby test programs in test/t directory
** against the current mruby implementation.
*/


#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#include <mruby.h>
#include <mruby/proc.h>
#include <mruby/data.h>
#include <mruby/compile.h>
#include <mruby/internal.h>
#include <mruby/string.h>
#include <mruby/variable.h>
#include <mruby/array.h>

#if defined(MRBTEST_COMPILER_PRISM)
extern MRC_THREAD_LOCAL mrb_state *global_mrb; /* defined in mruby-compiler (ccontext.c) */
#endif

extern const uint8_t mrbtest_assert_irep[];

void mrbgemtest_init(mrb_state* mrb);
void mrb_init_test_vformat(mrb_state* mrb);
void mrb_init_test_notimplement(mrb_state* mrb);
void mrb_init_test_sysfail(mrb_state* mrb);
void mrb_init_test_ary_shared(mrb_state* mrb);
void mrb_init_test_env(mrb_state* mrb);
void mrb_init_test_gc(mrb_state* mrb);
void mrb_init_test_iv(mrb_state* mrb);

/* Print a short remark for the user */
static void
print_hint(void)
{
  printf("mrbtest - Embeddable Ruby Test\n\n");
}

static int
eval_test(mrb_state *mrb)
{
  /* evaluate the test */
  mrb_value result = mrb_funcall(mrb, mrb_top_self(mrb), "report", 0);
  /* did an exception occur? */
  if (mrb->exc) {
    mrb_print_error(mrb);
    mrb->exc = 0;
    return EXIT_FAILURE;
  }
  else {
    return mrb_bool(result) ? EXIT_SUCCESS : EXIT_FAILURE;
  }
}

/* Implementation of print due to the reason that there might be no print */
static mrb_value
t_print(mrb_state *mrb, mrb_value self)
{
  const mrb_value *argv;
  mrb_int argc;

  mrb_get_args(mrb, "*!", &argv, &argc);
  int ai = mrb_gc_arena_save(mrb);
  for (mrb_int i = 0; i < argc; i++) {
    mrb_value s = mrb_obj_as_string(mrb, argv[i]);
    fwrite(RSTRING_PTR(s), RSTRING_LEN(s), 1, stdout);
    mrb_gc_arena_restore(mrb, ai);
  }
  fflush(stdout);

  return mrb_nil_value();
}

#define UNESCAPE(p, endp) ((p) != (endp) && *(p) == '\\' ? (p)+1 : (p))
#define CHAR_CMP(c1, c2) ((unsigned char)(c1) - (unsigned char)(c2))

static const char *
str_match_bracket(const char *p, const char *pat_end,
                  const char *s, const char *str_end)
{
  mrb_bool ok = FALSE, negated = FALSE;

  if (p == pat_end) return NULL;
  if (*p == '!' || *p == '^') {
    negated = TRUE;
    p++;
  }

  while (*p != ']') {
    const char *t1 = p;
    if ((t1 = UNESCAPE(t1, pat_end)) == pat_end) return NULL;
    if ((p = t1 + 1) == pat_end) return NULL;
    if (p[0] == '-' && p[1] != ']') {
      const char *t2 = p + 1;
      if ((t2 = UNESCAPE(t2, pat_end)) == pat_end) return NULL;
      p = t2 + 1;
      if (!ok && CHAR_CMP(*t1, *s) <= 0 && CHAR_CMP(*s, *t2) <= 0) ok = TRUE;
    }
    else {
      if (!ok && CHAR_CMP(*t1, *s) == 0) ok = TRUE;
    }
  }

  return ok == negated ? NULL : p + 1;
}

static mrb_bool
str_match_no_brace_p(const char *pat, mrb_int pat_len,
                     const char *str, mrb_int str_len)
{
  const char *p = pat, *s = str;
  const char *pat_end = pat + pat_len, *str_end = str + str_len;
  const char *p_tmp = NULL, *s_tmp = NULL;

  for (;;) {
    if (p == pat_end) return s == str_end;
    switch (*p) {
      case '*':
        do { p++; } while (p != pat_end && *p == '*');
        if (UNESCAPE(p, pat_end) == pat_end) return TRUE;
        if (s == str_end) return FALSE;
        p_tmp = p;
        s_tmp = s;
        continue;
      case '?':
        if (s == str_end) return FALSE;
        p++;
        s++;
        continue;
      case '[': {
        const char *t;
        if (s == str_end) return FALSE;
        if ((t = str_match_bracket(p+1, pat_end, s, str_end))) {
          p = t;
          s++;
          continue;
        }
        goto L_failed;
      }
    }

    /* ordinary */
    p = UNESCAPE(p, pat_end);
    if (s == str_end) return p == pat_end;
    if (p == pat_end) goto L_failed;
    if (*p++ != *s++) goto L_failed;
    continue;

    L_failed:
    if (p_tmp && s_tmp) {
      /* try next '*' position */
      p = p_tmp;
      s = ++s_tmp;
      continue;
    }

    return FALSE;
  }
}

#define COPY_AND_INC(dst, src, len) \
  do { memcpy(dst, src, len); dst += len; } while (0)

/* Well above any hand-written test pattern, well below a C stack overflow. */
#define STR_MATCH_MAX_BRACE_DEPTH 100

static mrb_bool
str_match_p(mrb_state *mrb,
            const char *pat, mrb_int pat_len,
            const char *str, mrb_int str_len,
            int depth)
{
  const char *p = pat, *pat_end = pat + pat_len;
  const char *lbrace = NULL, *rbrace = NULL;
  int nest = 0;
  mrb_bool ret = FALSE;

  /* Bound brace-expansion recursion so a pathologically nested pattern
     cannot exhaust the C stack (#6959). */
  if (depth > STR_MATCH_MAX_BRACE_DEPTH) return FALSE;

  for (; p != pat_end; p++) {
    if (*p == '{' && nest++ == 0) lbrace = p;
    else if (*p == '}' && lbrace && --nest == 0) { rbrace = p; break; }
    else if (*p == '\\' && ++p == pat_end) break;
  }

  if (lbrace && rbrace) {
    /* expand brace */
    char *ex_pat = (char*)mrb_malloc(mrb, pat_len-2);  /* expanded pattern */
    char *ex_p = ex_pat;

    COPY_AND_INC(ex_p, pat, lbrace-pat);
    p = lbrace;
    while (p < rbrace) {
      char *orig_ex_p = ex_p;
      const char *t = ++p;
      for (nest = 0; p < rbrace && !(*p == ',' && nest == 0); p++) {
        if (*p == '{') nest++;
        else if (*p == '}') nest--;
        else if (*p == '\\' && ++p == rbrace) break;
      }
      COPY_AND_INC(ex_p, t, p-t);
      COPY_AND_INC(ex_p, rbrace+1, pat_end-rbrace-1);
      if ((ret = str_match_p(mrb, ex_pat, ex_p-ex_pat, str, str_len, depth + 1))) break;
      ex_p = orig_ex_p;
    }
    mrb_free(mrb, ex_pat);
  }
  else if (!lbrace && !rbrace) {
    ret = str_match_no_brace_p(pat, pat_len, str, str_len);
  }

  return ret;
}

static mrb_value
m_str_match_p(mrb_state *mrb, mrb_value self)
{
  const char *pat, *str;
  mrb_int pat_len, str_len;

  mrb_get_args(mrb, "ss", &pat, &pat_len, &str, &str_len);
  return mrb_bool_value(str_match_p(mrb, pat, pat_len, str, str_len, 0));
}

static mrb_value
mrbtest_nofree_cstr(mrb_state *mrb, mrb_value self)
{
  mrb_int len = RSTRING_EMBED_LEN_MAX + 1;
  char *buf = (char*)mrb_malloc(mrb, (size_t)len);
  memset(buf, 'x', (size_t)len);

  mrb_value str = mrb_str_new_static(mrb, buf, len);
  const char *cstr = RSTRING_CSTR(mrb, str);
  mrb_bool valid = cstr != buf &&
    memcmp(cstr, buf, (size_t)len) == 0 && cstr[len] == '\0';
  mrb_free(mrb, buf);
  return mrb_bool_value(valid);
}

/* Mrbtest.fstr_sites: entries in the frozen string literal site cache */
static mrb_value
mrbtest_fstr_sites(mrb_state *mrb, mrb_value self)
{
  return mrb_fixnum_value((mrb_int)mrb_fstr_site_count(mrb));
}

/* Mrbtest.fstr_contents: entries in the frozen string literal content index */
static mrb_value
mrbtest_fstr_contents(mrb_state *mrb, mrb_value self)
{
  return mrb_fixnum_value((mrb_int)mrb_fstr_content_count(mrb));
}

#if defined(MRBTEST_COMPILER_PRISM)
/* Mrbtest.fstr_load(src): run src through mrb_load_string() so its irep is
   freeable afterwards (the arena does not keep its proc) */
static mrb_value
mrbtest_fstr_load(mrb_state *mrb, mrb_value self)
{
  const char *src;
  int ai = mrb_gc_arena_save(mrb);

  mrb_get_args(mrb, "z", &src);
  mrb_value v = mrb_load_string(mrb, src);
  mrb_gc_arena_restore(mrb, ai);
  mrb_gc_protect(mrb, v);
  return v;
}
/* Mrbtest.fstr_orphans_left: in a state of its own, two literals whose ireps
   are freed (so the content index is still a small table) should both leave
   the index on the next full GC; answers how many are left */
static mrb_value
mrbtest_fstr_orphans_left(mrb_state *mrb, mrb_value self)
{
  mrb_state *m2 = mrb_open_core();
  size_t n;

  if (!m2) return mrb_nil_value();
  /* no GC step during the loads, so exactly two cycles follow them */
  mrb_full_gc(m2);
  m2->gc.disabled = TRUE;
  int ai = mrb_gc_arena_save(m2);
  mrb_load_string(m2, "# frozen_string_literal: true\n'fsl orphan one'");
  mrb_load_string(m2, "# frozen_string_literal: true\n'fsl orphan two'");
  mrb_load_string(m2, "nil");  /* the top-level register that held the last literal */
  mrb_gc_arena_restore(m2, ai);
  m2->gc.disabled = FALSE;
  mrb_full_gc(m2);  /* cycle 1 frees the ireps: their sites go */
  mrb_full_gc(m2);  /* cycle 2 marks neither String: both are pruned */
  n = mrb_fstr_content_count(m2);
  mrb_close(m2);
  return mrb_fixnum_value((mrb_int)n);
}
#endif

/* Mrbtest.gem_init_by_name(name): mrb_gem_init_by_name() for test/t/mrbgems.rb,
   which checks a gem the build config marked lazy. */
static mrb_value
mrbtest_gem_init_by_name(mrb_state *mrb, mrb_value self)
{
  const char *name;

  mrb_get_args(mrb, "z", &name);
  return mrb_bool_value(mrb_gem_init_by_name(mrb, name));
}

/* Mrbtest.gem_init_by_name_in_frame(name, *args): the same call made by a C
   method that reads its own frame afterwards, as a stub that forwards its
   arguments to the gem it initialized does. Answers [result, receiver, args],
   the receiver as its register 0 holds it and the arguments through the
   pointer mrb_get_args() handed out, which point into the same registers. */
static mrb_value
mrbtest_gem_init_by_name_in_frame(mrb_state *mrb, mrb_value self)
{
  const char *name;
  const mrb_value *argv;
  mrb_int argc;

  mrb_get_args(mrb, "z*", &name, &argv, &argc);
  mrb_bool inited = mrb_gem_init_by_name(mrb, name);
  mrb_value result = mrb_ary_new_capa(mrb, 3);
  mrb_ary_push(mrb, result, mrb_bool_value(inited));
  mrb_ary_push(mrb, result, mrb->c->ci->stack[0]);
  mrb_ary_push(mrb, result, mrb_ary_new_from_values(mrb, argc, argv));
  return result;
}

/* Whether the stress tests run (test/assert.rb, `stress`). Every gem's suite
   runs in a state of its own that reloads assert.rb, so the flag is kept here
   and handed to each state as it is set up. */
static mrb_bool mrbtest_stress = FALSE;

void
mrb_init_test_driver(mrb_state *mrb, mrb_bool verbose)
{
  struct RClass *krn = mrb->kernel_module;
  mrb_define_method(mrb, krn, "t_print", t_print, MRB_ARGS_ANY());
  mrb_define_method(mrb, krn, "_str_match?", m_str_match_p, MRB_ARGS_REQ(2));

  struct RClass *mrbtest = mrb_define_module(mrb, "Mrbtest");
  mrb_define_module_function(mrb, mrbtest, "nofree_cstr?", mrbtest_nofree_cstr, MRB_ARGS_NONE());
  mrb_define_module_function(mrb, mrbtest, "fstr_sites", mrbtest_fstr_sites, MRB_ARGS_NONE());
  mrb_define_module_function(mrb, mrbtest, "fstr_contents", mrbtest_fstr_contents, MRB_ARGS_NONE());
#if defined(MRBTEST_COMPILER_PRISM)
  mrb_define_module_function(mrb, mrbtest, "fstr_load", mrbtest_fstr_load, MRB_ARGS_REQ(1));
  mrb_define_module_function(mrb, mrbtest, "fstr_orphans_left", mrbtest_fstr_orphans_left, MRB_ARGS_NONE());
#endif
  mrb_define_module_function(mrb, mrbtest, "gem_init_by_name", mrbtest_gem_init_by_name, MRB_ARGS_REQ(1));
  mrb_define_module_function(mrb, mrbtest, "gem_init_by_name_in_frame", mrbtest_gem_init_by_name_in_frame, MRB_ARGS_REQ(1)|MRB_ARGS_REST());

#ifndef MRB_NO_FLOAT
#ifdef MRB_USE_FLOAT32
#ifdef MRB_WORDBOX_NO_INLINE_FLOAT
  mrb_define_const(mrb, mrbtest, "FLOAT_TOLERANCE", mrb_float_value(mrb, 1e-5));
#else
  mrb_define_const(mrb, mrbtest, "FLOAT_TOLERANCE", mrb_float_value(mrb, 1e-4));
#endif
#else
  mrb_define_const(mrb, mrbtest, "FLOAT_TOLERANCE", mrb_float_value(mrb, 1e-10));
#endif
#else
  (void)mrbtest;
#endif

  mrb_init_test_vformat(mrb);
  mrb_init_test_notimplement(mrb);
  mrb_init_test_sysfail(mrb);
  mrb_init_test_ary_shared(mrb);
  mrb_init_test_env(mrb);
  mrb_init_test_gc(mrb);
  mrb_init_test_iv(mrb);

  if (verbose) {
    mrb_gv_set(mrb, mrb_intern_lit(mrb, "$mrbtest_verbose"), mrb_true_value());
  }
  if (mrbtest_stress) {
    mrb_gv_set(mrb, mrb_intern_lit(mrb, "$mrbtest_stress"), mrb_true_value());
  }
}

void
mrb_t_pass_result(mrb_state *mrb_dst, mrb_state *mrb_src)
{
  if (mrb_src->exc) {
    mrb_print_error(mrb_src);
    exit(EXIT_FAILURE);
  }

#define TEST_COUNT_PASS(name)                                           \
  do {                                                                  \
    mrb_value res_src = mrb_gv_get(mrb_src, mrb_intern_lit(mrb_src, "$" #name)); \
    if (mrb_integer_p(res_src)) {                                       \
      mrb_value res_dst = mrb_gv_get(mrb_dst, mrb_intern_lit(mrb_dst, "$" #name)); \
      mrb_gv_set(mrb_dst, mrb_intern_lit(mrb_dst, "$" #name), mrb_int_value(mrb_dst, mrb_integer(res_dst) + mrb_integer(res_src))); \
    }                                                                   \
  } while (FALSE)                                                       \

  TEST_COUNT_PASS(ok_test);
  TEST_COUNT_PASS(ko_test);
  TEST_COUNT_PASS(kill_test);
  TEST_COUNT_PASS(warning_test);
  TEST_COUNT_PASS(skip_test);
  TEST_COUNT_PASS(stress_test);

#undef TEST_COUNT_PASS

  mrb_value res_src = mrb_gv_get(mrb_src, mrb_intern_lit(mrb_src, "$asserts"));

  if (mrb_array_p(res_src)) {
    mrb_int i;
    mrb_value res_dst = mrb_gv_get(mrb_dst, mrb_intern_lit(mrb_dst, "$asserts"));
    int ai = mrb_gc_arena_save(mrb_dst);
    for (i = 0; i < RARRAY_LEN(res_src); i++) {
      mrb_value val_src = RARRAY_PTR(res_src)[i];
      mrb_ensure_string_type(mrb_dst, val_src);
      mrb_ary_push(mrb_dst, res_dst, mrb_str_new(mrb_dst, RSTRING_PTR(val_src), RSTRING_LEN(val_src)));
      mrb_gc_arena_restore(mrb_dst, ai);
    }
  }
}

int
main(int argc, char **argv)
{
  mrb_state *mrb;
  mrb_bool verbose = FALSE;

  print_hint();

  /* new interpreter instance */
  mrb = mrb_open();
  if (MRB_OPEN_FAILURE(mrb)) {
    mrb_print_error(mrb);  /* handles NULL */
    mrb_close(mrb);        /* handles NULL */
    return EXIT_FAILURE;
  }
#if defined(MRBTEST_COMPILER_PRISM)
  global_mrb = mrb;
#endif

  /* -v: name each test as it runs; -s: run the stress tests as well, which
     MRBTEST_STRESS in the environment also asks for (anything but empty or
     "0"), so a rake invocation can turn them on without a flag of its own. */
  const char *env = getenv("MRBTEST_STRESS");
  if (env && env[0] != '\0' && !(env[0] == '0' && env[1] == '\0')) {
    mrbtest_stress = TRUE;
  }
  for (int i = 1; i < argc; i++) {
    if (strcmp(argv[i], "-v") == 0) {
      verbose = TRUE;
    }
    else if (strcmp(argv[i], "-s") == 0) {
      mrbtest_stress = TRUE;
    }
  }
  if (verbose) {
    printf("verbose mode: enable\n\n");
  }
  if (mrbtest_stress) {
    printf("stress tests: enable\n\n");
  }

  int ai = mrb_gc_arena_save(mrb);
  mrb_init_test_driver(mrb, verbose);
  mrb_gc_arena_restore(mrb, ai);
  mrb_load_irep(mrb, mrbtest_assert_irep);
  mrb_gc_arena_restore(mrb, ai);
  mrbgemtest_init(mrb);

  int ret = eval_test(mrb);
  mrb_close(mrb);

  return ret;
}
