#include <mruby.h>
#include <mruby/string.h>
#include <mruby/variable.h>
#include <mruby/internal.h>

#define ENC_ASCII_8BIT "ASCII-8BIT"
#define ENC_BINARY     "BINARY"
#define ENC_UTF8       "UTF-8"

/*
 * call-seq:
 *   string.valid_encoding? -> true or false
 *
 * Returns true for a string which is encoded correctly.
 *
 */
static mrb_value
str_valid_enc_p(mrb_state *mrb, mrb_value str)
{
  return mrb_bool_value(mrb_str_valid_encoding_p(mrb, str));
}

static mrb_value
get_encoding(mrb_state *mrb, mrb_sym enc)
{
  struct RClass *e = mrb_module_get_id(mrb, MRB_SYM(Encoding));
  return mrb_const_get(mrb, mrb_obj_value(e), enc);
}

/*
 * call-seq:
 *   string.encoding -> encoding
 *
 * Returns the Encoding object that represents the encoding of the string.
 * In mruby, this returns either "UTF-8" or "ASCII-8BIT" (BINARY).
 *
 *   "hello".encoding          #=> "UTF-8"
 *   "\xff\xfe".encoding       #=> "ASCII-8BIT"
 */
static mrb_value
str_encoding(mrb_state *mrb, mrb_value self)
{
  struct RString *s = mrb_str_ptr(self);
  if (RSTR_BINARY_P(s)) {
    return get_encoding(mrb, MRB_SYM(BINARY));
  }
  return get_encoding(mrb, MRB_SYM(UTF_8));
}

/* The Encoding constant an encoding name (matched without regard to case)
 * stands for: UTF_8, ASCII_8BIT or US_ASCII, or 0 for a name mruby does
 * not know. */
static mrb_sym
enc_name_to_sym(mrb_value name)
{
  if (MRB_STR_CASECMP_P(name, ENC_UTF8)) {
    return MRB_SYM(UTF_8);
  }
  if (MRB_STR_CASECMP_P(name, ENC_ASCII_8BIT) ||
      MRB_STR_CASECMP_P(name, ENC_BINARY)) {
    return MRB_SYM(ASCII_8BIT);
  }
  if (MRB_STR_CASECMP_P(name, "US-ASCII") ||
      MRB_STR_CASECMP_P(name, "ASCII")) {
    return MRB_SYM(US_ASCII);
  }
  return 0;
}

/*
 * call-seq:
 *   string.force_encoding(encoding) -> string
 *
 * Changes the encoding of the string to the specified encoding.
 * This method modifies the string in place and returns self.
 * In mruby, only "UTF-8", "ASCII-8BIT", and "BINARY" are supported, and
 * "US-ASCII" (or "ASCII"), which is read a byte at a time as CRuby reads
 * it and so is taken as ASCII-8BIT.
 *
 *   str = "hello"
 *   str.force_encoding("ASCII-8BIT")  #=> "hello"
 *   str.encoding                      #=> "ASCII-8BIT"
 */
static void
str_set_encoding(mrb_state *mrb, struct RString *s, mrb_value enc)
{
  switch (enc_name_to_sym(enc)) {
  case MRB_SYM(UTF_8):
    RSTR_ENCODING_SET(s, MRB_STR_ENCODING_UTF8);
    break;
  case MRB_SYM(ASCII_8BIT):
  case MRB_SYM(US_ASCII):
    RSTR_ENCODING_SET(s, MRB_STR_ENCODING_BINARY);
    break;
  default:
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "unknown encoding name - %v", enc);
  }
}

static mrb_value
str_force_encoding(mrb_state *mrb, mrb_value self)
{
  mrb_value enc;

  mrb_get_args(mrb, "S", &enc);

  mrb_check_frozen_value(mrb, self);  /* the encoding is part of the frozen state */
  str_set_encoding(mrb, mrb_str_ptr(self), enc);
  return self;
}

/*
 * call-seq:
 *   String.new(str = "", encoding: enc, capacity: size) -> new_str
 *
 * String#initialize of the core with the encoding: keyword: the new
 * string has the encoding, as String#force_encoding gives it.
 *
 *   String.new("abc", encoding: "BINARY").encoding  #=> "ASCII-8BIT"
 *   String.new(encoding: Encoding::UTF_8).encoding  #=> "UTF-8"
 */
static mrb_value
str_init(mrb_state *mrb, mrb_value self)
{
  mrb_value orig = mrb_undef_value();
  mrb_sym kw_names[] = { MRB_SYM(encoding), MRB_SYM(capacity) };
  mrb_value kw_values[2] = { mrb_undef_value(), mrb_undef_value() };
  mrb_kwargs kw = { 2, 0, kw_names, kw_values, NULL };

  /* the keyword form allocates a Hash even when there are no keywords */
  if (mrb->c->ci->kw) {
    mrb_get_args(mrb, "|S:", &orig, &kw);
  }
  else {
    mrb_get_args(mrb, "|S", &orig);
  }
  mrb_str_initialize(mrb, self, orig, kw_values[1]);
  if (!mrb_undef_p(kw_values[0])) {
    mrb_ensure_string_type(mrb, kw_values[0]);
    str_set_encoding(mrb, mrb_str_ptr(self), kw_values[0]);
  }
  return self;
}

/*
 * call-seq:
 *   Encoding.find(name) -> encoding or nil
 *
 * Returns the encoding named +name+, matched without regard to case:
 * Encoding::UTF_8, Encoding::ASCII_8BIT (also as "BINARY") or
 * Encoding::US_ASCII (also as "ASCII"). An encoding, being its name here,
 * finds itself. The names CRuby gives its default encodings answer the
 * one encoding mruby has: "locale", "filesystem" and "external" are
 * Encoding::UTF_8, and "internal" is nil. Any other name raises
 * ArgumentError.
 *
 *   Encoding.find("utf-8")       #=> "UTF-8"
 *   Encoding.find("binary")      #=> "ASCII-8BIT"
 *   Encoding.find("filesystem")  #=> "UTF-8"
 *   Encoding.find("internal")    #=> nil
 */
static mrb_value
enc_s_find(mrb_state *mrb, mrb_value self)
{
  mrb_value name;

  mrb_get_args(mrb, "S", &name);

  if (MRB_STR_CASECMP_P(name, "locale") ||
      MRB_STR_CASECMP_P(name, "filesystem") ||
      MRB_STR_CASECMP_P(name, "external")) {
    return get_encoding(mrb, MRB_SYM(UTF_8));
  }
  if (MRB_STR_CASECMP_P(name, "internal")) {
    return mrb_nil_value();
  }
  mrb_sym sym = enc_name_to_sym(name);
  if (sym == 0) {
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "unknown encoding name - %v", name);
  }
  return get_encoding(mrb, sym);
}

/*
 * call-seq:
 *   symbol.encoding -> encoding
 *
 * Returns the encoding of the symbol's name: US-ASCII when it is all ASCII,
 * UTF-8 when it is valid UTF-8, and ASCII-8BIT (BINARY) otherwise.
 *
 *   :abc.encoding    #=> Encoding::US_ASCII
 *   :"日本".encoding  #=> Encoding::UTF_8
 */
static mrb_value
sym_encoding(mrb_state *mrb, mrb_value self)
{
  mrb_int len;
  const char *p = mrb_sym_name_len(mrb, mrb_symbol(self), &len);

  for (mrb_int i = 0; i < len; i++) {
    if ((unsigned char)p[i] >= 0x80) {
      mrb_value str = mrb_str_new(mrb, p, len);
      return get_encoding(mrb, mrb_str_valid_encoding_p(mrb, str) ? MRB_SYM(UTF_8) : MRB_SYM(BINARY));
    }
  }
  return get_encoding(mrb, MRB_SYM(US_ASCII));
}

void
mrb_mruby_encoding_gem_init(mrb_state* mrb)
{
  struct RClass *s = mrb->string_class;

  mrb_define_method_id(mrb, s, MRB_SYM_Q(valid_encoding), str_valid_enc_p,     MRB_ARGS_NONE());
  mrb_define_method_id(mrb, s, MRB_SYM(encoding),         str_encoding,        MRB_ARGS_NONE());
  mrb_define_method_id(mrb, s, MRB_SYM(force_encoding),   str_force_encoding,  MRB_ARGS_REQ(1));
  mrb_define_private_method_id(mrb, s, MRB_SYM(initialize), str_init, MRB_ARGS_OPT(1) | MRB_ARGS_KEY(2,0));

  /* Poorman's Encoding
   *
   * Encoding - module instead of class
   * encodings - supports only UTF-8 and ASCII-8BIT (and its alias BINARY)
   * each Encoding - encoding name string instead of Encoding object
   *
   */
  struct RClass *e = mrb_define_module_id(mrb, MRB_SYM(Encoding));
  mrb_value b = mrb_str_new_lit_frozen(mrb, ENC_ASCII_8BIT);
  mrb_define_const_id(mrb, e, MRB_SYM(ASCII_8BIT), b);
  mrb_define_const_id(mrb, e, MRB_SYM(BINARY), b);
  mrb_define_const_id(mrb, e, MRB_SYM(UTF_8), mrb_str_new_lit_frozen(mrb, ENC_UTF8));
  /* every string of ASCII bytes is also US-ASCII; the constant lets code
     name the encoding (Active Support lists it) */
  mrb_value ascii = mrb_str_new_lit_frozen(mrb, "US-ASCII");
  mrb_define_const_id(mrb, e, MRB_SYM(US_ASCII), ascii);
  mrb_define_const_id(mrb, e, MRB_SYM(ASCII), ascii);
  mrb_define_module_function_id(mrb, e, MRB_SYM(find), enc_s_find, MRB_ARGS_REQ(1));

  mrb_define_method_id(mrb, mrb->symbol_class, MRB_SYM(encoding), sym_encoding, MRB_ARGS_NONE());
}

void
mrb_mruby_encoding_gem_final(mrb_state* mrb)
{
}
