#include "../include/mrc_parser_util.h"
#include "../include/mrc_irep.h"
#include "../include/mrc_ccontext.h"
#include "../include/mrc_codegen.h"
#include "../include/mrc_dump.h"
#include "../include/mrc_codedump.h"
#include "../include/mrc_opcode.h"
#include "../include/mrc_presym.h"
#include "../include/mrc_diagnostic.h"
#include "../include/mrc_compile.h"

#if defined(MRC_TARGET_MRUBY)
#include "../include/mrc_proc.h"
#endif

static mrc_irep *
mrc_load_exec(mrc_ccontext *c, mrc_node *ast)
{
  mrc_irep *irep;
  /* parse error */
  if (0 < pm_parser_errors_size(c->p)) {
    const pm_diagnostic_t *e = pm_parser_errors_first(c->p);
    while (e) {
      mrc_diagnostic_list_append(c, c->p->start + pm_diagnostic_location(e).start,
                                 pm_diagnostic_message(e), MRC_PARSER_ERROR);
      e = pm_diagnostic_next(e);
    }
    return NULL;
  }
  /* parse warning */
  if (0 < pm_parser_warnings_size(c->p)) {
    const pm_diagnostic_t *w = pm_parser_warnings_first(c->p);
    while (w) {
      mrc_diagnostic_list_append(c, c->p->start + pm_diagnostic_location(w).start,
                                 pm_diagnostic_message(w), MRC_PARSER_WARNING);
      w = pm_diagnostic_next(w);
    }
  }
#if defined(MRC_DUMP_PRETTY) && !defined(MRC_NO_STDIO)
  if (c->dump_ast) {
    pm_buffer_t buffer = { 0 };
    pm_prettyprint(&buffer, c->p, ast);
    /* stdout, like the irep dump from mrc_codedump_all(). The buffer is not
       NUL terminated, so it must be written by length. */
    fwrite(pm_buffer_value(&buffer), 1, pm_buffer_length(&buffer), stdout);
    putchar('\n');
    pm_buffer_cleanup(&buffer);
  }
#endif
  irep = mrc_generate_code(c, ast);
  if (c->capture_errors) {
    return NULL;
  }
  if (c->dump_result) {
    mrc_codedump_all(c, irep);
  }

  return irep;
}

/* Refuse a nesting deeper than Prism means to parse.
 *
 * Prism counts how deep it is and refuses to go past PRISM_DEPTH_MAXIMUM,
 * but only where it parses an expression: the walk over a pattern carries
 * the count and never reads it, so a pattern nested as deep as it is
 * written recurses until the C stack runs out.  The count kept here is of
 * the brackets the lexer has opened, which is what such a nesting is made
 * of, and the token that would open one past the limit is handed to the
 * parser as the end of the input instead, which every part of Prism is
 * written to stop at.
 *
 * The limit is Prism's own, so a program it would have parsed is parsed
 * still: a nesting it accepts never reaches this, and one it refuses was
 * refused before, only now before the recursion rather than during it.
 */
static void
lex_nesting_check(mrc_ccontext *c, pm_token_t *token)
{
  switch (token->type) {
  case PM_TOKEN_BRACKET_LEFT: case PM_TOKEN_BRACKET_LEFT_ARRAY:
  case PM_TOKEN_BRACE_LEFT: case PM_TOKEN_PARENTHESIS_LEFT:
  case PM_TOKEN_EMBEXPR_BEGIN:
    if (c->nesting > PRISM_DEPTH_MAXIMUM) {
      /* The parser stops at the end of the input wherever it stands, and
         reports what it was waiting for; the tree it built so far goes back
         with the arena. */
      token->type = PM_TOKEN_EOF;
      token->end = token->start;
      return;
    }
    c->nesting++;
    break;
  case PM_TOKEN_BRACKET_RIGHT: case PM_TOKEN_BRACE_RIGHT:
  case PM_TOKEN_PARENTHESIS_RIGHT: case PM_TOKEN_EMBEXPR_END:
    if (c->nesting > 0) c->nesting--;
    break;
  default:
    break;
  }
}

static void
partial_hook(pm_parser_t *p, pm_token_t *token, void *data)
{
  mrc_ccontext *c = (mrc_ccontext *)data;

  lex_nesting_check(c, token);
  if (c->current_filename_index + 1 == c->filename_table_length) {
    return;
  }
  uint32_t token_pos = (uint32_t)(token->start - p->start);
  if (token_pos < c->filename_table[c->current_filename_index].start) {
    return;
  }
  if (c->filename_table[c->current_filename_index + 1].start <= token_pos) {
    c->current_filename_index++;
    const char *filename = c->filename_table[c->current_filename_index].filename;
    pm_string_init(&p->filepath, (const uint8_t *)filename, strlen(filename));
  }
}

#if defined(MRC_TARGET_MRUBY)
static mrc_bool
mrc_mruby_lvspace_proc_p(const struct RProc *proc)
{
  const struct mrc_irep *irep;

  if (proc == NULL || MRC_PROC_CFUNC_P(proc) || proc->upper == NULL) {
    return FALSE;
  }
  irep = (const struct mrc_irep *)proc->body.irep;
  return irep && irep->lv == NULL && irep->nlocals == 1;
}

static size_t
mrc_mruby_irep_local_count(mrb_state *mrb, const struct mrc_irep *irep)
{
  size_t count = 0;

  if (irep && irep->lv) {
    size_t lv_count = irep->nlocals > 0 ? irep->nlocals - 1 : 0;
    for (size_t i = 0; i < lv_count; i++) {
      if (mrb_sym_name(mrb, irep->lv[i])) {
        count++;
      }
    }
  }
  return count;
}

static void
mrc_mruby_options_scope_local_init(mrc_ccontext *cc, pm_string_t *local, mrc_sym sym)
{
  const char *name = mrb_sym_name(cc->mrb, sym);
  size_t length;
  uint8_t *copy;

  if (!name) return;
  length = strlen(name);
  copy = (uint8_t *)mrc_malloc(cc, length);
  memcpy(copy, name, length);
  pm_string_init(local, copy, length);
}

static void
mrc_pm_options_init(mrc_ccontext *cc)
{
  if (cc->options) return;
  if (cc->upper == NULL) return;

  struct RProc *u;

  pm_options_t *options = (pm_options_t *)mrc_calloc(cc, 1, sizeof(pm_options_t));
  pm_string_init(&options->encoding, (const uint8_t *)"UTF-8", 5);

  /* The scopes the string is compiled against are the ones codegen can reach
     from here, so this walk ends where the chain of local variables does
     (MRB_PROC_LVAR_BOUNDARY_P() in mruby/proc.h). A scope past that end
     resolves a name in the parser that codegen would then have nowhere to
     put. Both loops below ask the question of every proc, including one whose
     scope is left out: an empty scope is indistinguishable from a binding's
     local-variable space, and the two have to end on the same proc for the
     index the second one counts down to hold. */
  size_t scopes_count = 0;
  for (u = (struct RProc *)cc->upper; u && !MRC_PROC_CFUNC_P(u); u = (struct RProc *)u->upper) {
    if (!mrc_mruby_lvspace_proc_p(u)) {
      scopes_count++;
    }
    if (MRC_PROC_LVAR_BOUNDARY_P(u)) break;
  }

  pm_options_scopes_init(options, scopes_count + 1); // Prism requires one more scope

  u = (struct RProc *)cc->upper;
  pm_options_scope_t *scope;
  size_t scope_index = scopes_count;
  for (; u && !MRC_PROC_CFUNC_P(u); u = (struct RProc *)u->upper) {
    if (!mrc_mruby_lvspace_proc_p(u)) {
      const struct mrc_irep *ir = (const struct mrc_irep *)u->body.irep;
      size_t lv_count = ir->nlocals > 0 ? ir->nlocals - 1 : 0;
      const mrc_sym *v = ir->lv;
      size_t locals_count = mrc_mruby_irep_local_count(cc->mrb, ir);

      scope = &options->scopes[--scope_index];
      pm_options_scope_init(scope, locals_count);
      if (v) {
        const char *name;
        size_t local_index = 0;
        for (size_t j = 0; j < lv_count; j++) {
          name = mrb_sym_name(cc->mrb, v[j]);
          if (name) {
            mrc_mruby_options_scope_local_init(cc, &scope->locals[local_index++], v[j]);
          }
        }
      }
    }
    if (MRC_PROC_LVAR_BOUNDARY_P(u)) break;
  }

  cc->options = options;
}
#endif

static void
mrc_pm_parser_init(mrc_parser_state *p, uint8_t **source, size_t size, mrc_ccontext *cc)
{
#if defined(MRC_TARGET_MRUBY)
  mrc_pm_options_init(cc);
#endif
  cc->nesting = 0;
  mrc_diagnostic_source_reset(cc);
  if (p->arena) {
    /* A parse before this one on the same context: what it left is done
       with, since its irep has been generated and dumped. */
    pm_parser_cleanup(p);
    pm_arena_cleanup(&cc->node_arena);
  }
  pm_parser_init(&cc->node_arena, p, *source, size, cc->options);
  pm_parser_lex_callback_set(p, partial_hook, cc);
  mrc_init_presym(&p->metadata_arena, &p->constant_pool);
  if (cc->filename_table) {
    const char *filename = cc->filename_table[0].filename;
    pm_string_init(&p->filepath, (const uint8_t *)filename, strlen(filename));
  }
}

static mrc_node *
mrc_pm_parse(mrc_ccontext *cc)
{
  mrc_node *node = pm_parse(cc->p);

#if defined(PICORB_VM_MRUBYC)
  // Workaround: save top-level locals for PicoRuby(mruby/c) IRB
  pm_program_node_t *program = (pm_program_node_t *)node;
  uint32_t nlocals = program->locals.size;
  pm_options_t *options = (pm_options_t *)mrc_malloc(cc, sizeof(pm_options_t));
  memset(options, 0, sizeof(pm_options_t));
  pm_string_init(&options->encoding, (const uint8_t *)"UTF-8", 5);
  pm_options_scopes_init(options, 1);
  pm_options_scope_t *options_scope = &options->scopes[0];
  pm_options_scope_init(options_scope, nlocals);
  pm_constant_id_t id;
  pm_constant_t *local;
  pm_string_t *scope_local;
  uint8_t *allocated;
  for (int i = 0; i < nlocals; i++) {
    scope_local = &options_scope->locals[i];
    id = program->locals.ids[i];
    local = pm_constant_pool_id_to_constant(&cc->p->constant_pool, id);
    allocated = (uint8_t *)mrc_malloc(cc, local->length);
    memcpy(allocated, local->start, local->length);
    pm_string_init(scope_local, allocated, local->length);
  }
  if (cc->options && cc->options->scopes) {
    for (int i = 0; i < cc->options->scopes[0].locals_count; i++) {
      mrc_free(cc, (void *)cc->options->scopes[0].locals[i].source);
    }
    /* The scope and locals arrays are Prism's own allocations. */
    pm_options_cleanup(cc->options);
    mrc_free(cc, cc->options);
  }
  cc->options = options;
#endif

  return node;
}

/* Give back the tree.  Nothing is done here: Prism 2 builds the tree in
   c->node_arena, and the constant pool keeps the bytes of some names (an
   attribute writer's `foo=`) in that arena too.  The pool outlives the parse,
   since the irep is dumped from it, so the arena is given back where the
   parser is: at the next parse on c, or at mrc_ccontext_free(). */
static void
mrc_prism_release_tree(mrc_ccontext *c, mrc_node *root)
{
  (void)c; (void)root;
}

#ifndef MRC_NO_STDIO

#define INITIAL_BUF_SIZE 1024
static intptr_t
append_from_stdin(mrc_ccontext *c, uint8_t **source, size_t source_length)
{
  uint8_t *buffer = (uint8_t *)mrc_malloc(c, INITIAL_BUF_SIZE);
  if (buffer == NULL) return -1;

  size_t capacity = INITIAL_BUF_SIZE;
  size_t length = 0;

  while (1) {
    int ch = getchar();
    if (ch == EOF) {
      buffer[length] = '\0';
      if (*source == NULL)
        *source = (uint8_t *)mrc_malloc(c, source_length + length + 1);
      else
        *source = (uint8_t *)mrc_realloc(c, *source, source_length + length + 1);
      memcpy(*source + source_length, buffer, length);
      (*source)[source_length + length] = '\0';
      mrc_free(c, buffer);
      return length;
    }

    buffer[length++] = (uint8_t)ch;

    if (capacity <= length) {
      capacity *= 2;
      uint8_t *new_buffer = (uint8_t *)mrc_realloc(c, buffer, capacity);
      if (new_buffer == NULL) {
        mrc_free(c, buffer);
        return -1;
      }
      buffer = new_buffer;
    }
  }
}

/* A directory opens for reading on POSIX systems and then fails every read
   with EISDIR, so a stream that opened says nothing about whether it can be
   read.  One byte tells the two apart without asking the platform what kind
   of file this is: an empty file reports end-of-file and no error, while a
   directory raises the error indicator.  The byte is pushed back, so the
   stream is left where it was found.

   The same probe is exported as mrb_stream_is_unreadable() for callers that
   have mruby.h.  This file does not: it is the portable mrc layer, built for
   targets with no mruby core, so it keeps its own copy rather than reach for
   one. */
static int
stream_is_unreadable(FILE *file)
{
  int c = getc(file);
  if (c == EOF) return ferror(file) != 0;
  ungetc(c, file);
  return 0;
}

static intptr_t
read_input_files(mrc_ccontext *c, const char **filenames, uint8_t **source, mrc_filename_table *filename_table)
{
  int i = 0;
  size_t pos = 0;
  intptr_t length = 0;
  intptr_t each_size;
  FILE *file;
  const char *filename = filenames[0];
  while (filename) {
    if (i > 0) {
      /* Separate files with a newline so that a file without a trailing
         newline does not merge its last token with the first token of the
         next file (e.g. `end` + `module` becoming `endmodule`). The separator
         precedes the file content, so filename_table[i].start still points at
         the content and the filename/line mapping is unaffected. See #6907. */
      length += 1;
      if (*source == NULL) {
        *source = (uint8_t *)mrc_malloc(c, length + 1);
      }
      else {
        *source = (uint8_t *)mrc_realloc(c, *source, length + 1);
      }
      (*source)[pos++] = '\n';
      (*source)[length] = '\0';
    }
    filename_table[i].filename = filenames[i];
    filename_table[i].start = pos;
    if (filename[0] == '-' && filename[1] == '\0') {
      each_size = append_from_stdin(c, source, length);
      if (each_size < 0) {
        fprintf(stderr, "compile.c: cannot read from stdin\n");
        return -1;
      }
      length += each_size;
    }
    else {
      file = NULL;
      file = fopen(filename, "rb");
      if (!file) {
        fprintf(stderr, "compile.c: cannot open program file. (%s)\n", filename);
        return -1;
      }
      fseek(file, 0, SEEK_END);
      each_size = ftell(file);
      fseek(file, 0, SEEK_SET);
      if (each_size < 0) {
        /* Not a seekable file (a pipe, FIFO or terminal); its size cannot be
           determined up front, so the read-it-all-at-once path below does not
           apply. */
        fprintf(stderr, "compile.c: cannot get size of program file. (%s)\n", filename);
        fclose(file);
        return -1;
      }
      if (stream_is_unreadable(file)) {
        /* The size above is not trustworthy for a stream that cannot be read:
           a directory answers LONG_MAX to ftell() on ext4 and 0 on tmpfs, so
           it either overflows the length arithmetic below before the
           allocation is attempted, or compiles as an empty program.  The
           wording differs from the fread() failure below so that the two
           cannot be mistaken for each other. */
        fprintf(stderr, "compile.c: cannot read from program file. (%s)\n", filename);
        fclose(file);
        return -1;
      }
      length += each_size;
      if (*source == NULL) {
        *source = (uint8_t *)mrc_malloc(c, length + 1);
      }
      else {
        *source = (uint8_t *)mrc_realloc(c, *source, length + 1);
      }
      if (fread(*source + pos, sizeof(char), (size_t)each_size, file) != (size_t)each_size) {
        fprintf(stderr, "compile.c: cannot read program file. (%s)\n", filename);
        fclose(file);
        return -1;
      }
      fclose(file);
      (*source)[length] = '\0';
    }
    pos += each_size;
    filename = filenames[++i];
  }
  return length;
}

static mrc_node *
mrc_parse_file_cxt(mrc_ccontext *c, const char **filenames, uint8_t **source)
{
  size_t filecount = 0;
  while (filenames[filecount]) {
    filecount++;
  }
  c->filename_table = (mrc_filename_table *)mrc_malloc(c, sizeof(mrc_filename_table) * filecount);
  c->filename_table_length = filecount;
  c->current_filename_index = 0;
  intptr_t length = read_input_files(c, filenames, source, c->filename_table);
  if (length < 0) {
    fprintf(stderr, "Cannot open files: ");
    for (size_t i = 0; i < filecount; i++) {
      fprintf(stderr, "%s ", filenames[i]);
    }
    fprintf(stderr, "\n");
    return NULL;
  }
  mrc_pm_parser_init(c->p, source, length, c);
  return mrc_pm_parse(c);
}

MRC_API mrc_irep *
mrc_load_file_cxt(mrc_ccontext *c, const char **filenames, uint8_t **source)
{
  mrc_node *root = mrc_parse_file_cxt(c, filenames, source);
  if (root == NULL) {
    return NULL;
  }
  mrc_irep *irep = mrc_load_exec(c, root);
  mrc_prism_release_tree(c, root);
  return irep;
}
#endif

static mrc_node *
mrc_parse_string_cxt(mrc_ccontext *c, const uint8_t **source, size_t length)
{
  c->filename_table = (mrc_filename_table *)mrc_malloc(c, sizeof(mrc_filename_table));
  c->filename_table[0].filename = c->filename ? c->filename : "-e";
  c->filename_table[0].start = 0;
  c->filename_table_length = 1;
  c->current_filename_index = 0;
  mrc_pm_parser_init(c->p, (uint8_t **)source, length, c);
  return mrc_pm_parse(c);
}

/* As mrc_load_string_cxt(), with `hook` called between the parse and the
   code generation, so an embedder that reads the tree parses only once.
   The hook is not called for a source with syntax errors: those are
   reported as without a hook.  The tree is read-only and lives in c's arena
   until the next parse on c, so it is valid only during the call.  A hook
   that answers FALSE stops the load, which then answers NULL. */
MRC_API mrc_irep *
mrc_load_string_cxt_hook(mrc_ccontext *c, const uint8_t **source, size_t length,
                         mrc_ast_hook_f hook, void *user_data)
{
  mrc_node *root = mrc_parse_string_cxt(c, source, length);
  mrc_irep *irep = NULL;

  if (hook == NULL || root == NULL || 0 < pm_parser_errors_size(c->p) ||
      hook(c, root, user_data)) {
    irep = mrc_load_exec(c, root);
  }
  mrc_prism_release_tree(c, root);
  return irep;
}

MRC_API mrc_irep *
mrc_load_string_cxt(mrc_ccontext *c, const uint8_t **source, size_t length)
{
  return mrc_load_string_cxt_hook(c, source, length, NULL, NULL);
}

#if defined(MRC_TARGET_MRUBY)

MRC_API void
mrb_mruby_compiler2_gem_init(mrb_state *mrb)
{
}

MRC_API void
mrb_mruby_compiler2_gem_final(mrb_state *mrb)
{
}

MRC_API void
mrb_mruby_compiler_gem_init(mrb_state *mrb)
{
}

MRC_API void
mrb_mruby_compiler_gem_final(mrb_state *mrb)
{
}

#endif
