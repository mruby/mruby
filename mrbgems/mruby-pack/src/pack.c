/*
 ** pack.c - Array#pack, String#unpack
 */

#include <mruby.h>
#include <mruby/error.h>
#include <mruby/array.h>
#include <mruby/class.h>
#include <mruby/numeric.h>
#include <mruby/string.h>
#include <mruby/variable.h>
#include <mruby/endian.h>
#include <mruby/internal.h>

#include <ctype.h>
#include <string.h>

#define INT_OVERFLOW_P(n)  ((n) < MRB_INT_MIN || (n) > MRB_INT_MAX)
#define UINT_OVERFLOW_P(n) ((n) > MRB_INT_MAX)

/* The bits of an integer element. A big integer keeps its low 64 bits, as
   CRuby keeps the low 8*size bits of every element, so that a value past
   mrb_int (an unsigned 32-bit field on MRB_INT32, such as an NTP timestamp)
   packs instead of raising while it is narrowed to mrb_int. */
static uint64_t
pack_int_bits(mrb_state *mrb, mrb_value o)
{
#ifdef MRB_USE_BIGINT
  if (mrb_bigint_p(o)) {
    /* Integer#& with a 64-bit mask answers the low bits, two's complement
       for a negative value, as a non-negative value below 2**64 that
       mrb_bint_as_uint64() takes without a range check. The mask and the
       result are short-lived objects, so the arena is given back. */
    int ai = mrb_gc_arena_save(mrb);
    mrb_value low = mrb_bint_and(mrb, o, mrb_bint_new_uint64(mrb, UINT64_MAX));
    uint64_t bits = mrb_bigint_p(low) ? mrb_bint_as_uint64(mrb, low)
                                      : (uint64_t)mrb_integer(low);
    mrb_gc_arena_restore(mrb, ai);
    return bits;
  }
#endif
  return (uint64_t)mrb_integer(o);
}

#ifndef EOF
# define EOF (-1) /* for MRB_NO_STDIO */
#endif

struct tmpl {
  mrb_value str;
  int idx;
  mrb_value blk;
};

enum pack_dir {
  PACK_DIR_CHAR,      /* C */
  PACK_DIR_SHORT,     /* S */
  PACK_DIR_LONG,      /* L */
  PACK_DIR_QUAD,      /* Q */
  //PACK_DIR_INT,     /* i */
  //PACK_DIR_VAX,
  PACK_DIR_BER,       /* w */
  PACK_DIR_UTF8,      /* U */
  PACK_DIR_DOUBLE,    /* E */
  PACK_DIR_FLOAT,     /* f */
  PACK_DIR_STR,       /* A */
  PACK_DIR_HEX,       /* h */
  PACK_DIR_BSTR,      /* b */
  PACK_DIR_BASE64,    /* m */
  PACK_DIR_UU,        /* u */
  PACK_DIR_QENC,      /* M */
  PACK_DIR_NUL,       /* x */
  PACK_DIR_BACK,      /* X */
  PACK_DIR_ABS,       /* @ */
  PACK_DIR_NONE,      /* - */
};

enum pack_type {
  PACK_TYPE_INTEGER,
  PACK_TYPE_FLOAT,
  PACK_TYPE_STRING,
  PACK_TYPE_NONE
};

#define PACK_FLAG_s             0x00000001      /* native size ("_" "!") */
#define PACK_FLAG_a             0x00000002      /* null padding ("a") */
#define PACK_FLAG_Z             0x00000004      /* append nul char ("z") */
#define PACK_FLAG_SIGNED        0x00000008      /* native size ("_" "!") */
#define PACK_FLAG_GT            0x00000010      /* big endian (">") */
#define PACK_FLAG_LT            0x00000020      /* little endian ("<") */
#define PACK_FLAG_WIDTH         0x00000040      /* "count" is "width" */
#define PACK_FLAG_LSB           0x00000080      /* LSB / low nibble first */
#define PACK_FLAG_COUNT2        0x00000100      /* "count" is special... */
#define PACK_FLAG_LITTLEENDIAN  0x00000200      /* little endian actually */
#define PACK_FLAG_STAR          0x00000400      /* count was "*" */
#define PACK_FLAG_COUNT         0x00000800      /* count was a number */

#define PACK_BASE64_IGNORE      0xff
#define PACK_BASE64_PADDING     0xfe
#define IGN                     PACK_BASE64_IGNORE
#define PAD                     PACK_BASE64_PADDING

static const unsigned char base64chars[64] = {
  'A', 'B', 'C', 'D', 'E', 'F', 'G', 'H', 'I', 'J', 'K', 'L', 'M', 'N', 'O', 'P',
  'Q', 'R', 'S', 'T', 'U', 'V', 'W', 'X', 'Y', 'Z', 'a', 'b', 'c', 'd', 'e', 'f',
  'g', 'h', 'i', 'j', 'k', 'l', 'm', 'n', 'o', 'p', 'q', 'r', 's', 't', 'u', 'v',
  'w', 'x', 'y', 'z', '0', '1', '2', '3', '4', '5', '6', '7', '8', '9', '+', '/',
};
static const unsigned char base64_dec_tab[128] = {
  IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN,
  IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN,
  IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN, IGN,  62, IGN, IGN, IGN,  63,
   52,  53,  54,  55,  56,  57,  58,  59,  60,  61, IGN, IGN, IGN, PAD, IGN, IGN,
  IGN,   0,   1,   2,   3,   4,   5,   6,   7,   8,   9,  10,  11,  12,  13,  14,
   15,  16,  17,  18,  19,  20,  21,  22,  23,  24,  25, IGN, IGN, IGN, IGN, IGN,
  IGN,  26,  27,  28,  29,  30,  31,  32,  33,  34,  35,  36,  37,  38,  39,  40,
   41,  42,  43,  44,  45,  46,  47,  48,  49,  50,  51, IGN, IGN, IGN, IGN, IGN,
};

/* lookup table for hex character to integer conversion */
static const signed char hex_lookup[256] = {
  /* 0x00-0x0F */ -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1,
  /* 0x10-0x1F */ -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1,
  /* 0x20-0x2F */ -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1,
  /* 0x30-0x3F */  0,  1,  2,  3,  4,  5,  6,  7,  8,  9, -1, -1, -1, -1, -1, -1,
  /* 0x40-0x4F */ -1, 10, 11, 12, 13, 14, 15, -1, -1, -1, -1, -1, -1, -1, -1, -1,
  /* 0x50-0x5F */ -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1,
  /* 0x60-0x6F */ -1, 10, 11, 12, 13, 14, 15, -1, -1, -1, -1, -1, -1, -1, -1, -1,
  /* 0x70-0x7F */ -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1,
  /* 0x80-0x8F */ -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1,
  /* 0x90-0x9F */ -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1,
  /* 0xA0-0xAF */ -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1,
  /* 0xB0-0xBF */ -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1,
  /* 0xC0-0xCF */ -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1,
  /* 0xD0-0xDF */ -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1,
  /* 0xE0-0xEF */ -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1,
  /* 0xF0-0xFF */ -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1, -1
};
/* byte index arrays for endianness optimization */
static const int be_idx16[2] = {1, 0};          /* big-endian 16-bit: MSB, LSB */
static const int le_idx16[2] = {0, 1};          /* little-endian 16-bit: LSB, MSB */
static const int be_idx32[4] = {3, 2, 1, 0};    /* big-endian 32-bit: MSB...LSB */
static const int le_idx32[4] = {0, 1, 2, 3};    /* little-endian 32-bit: LSB...MSB */
static const int be_idx64[8] = {7, 6, 5, 4, 3, 2, 1, 0};  /* big-endian 64-bit: MSB...LSB */
static const int le_idx64[8] = {0, 1, 2, 3, 4, 5, 6, 7};  /* little-endian 64-bit: LSB...MSB */
/* lookup tables for binary string optimization */
/* Each source byte contributes its low bit, as in CRuby. */
static inline uint8_t char_to_bit(unsigned char c) {
  return c & 1;
}

static const char bit_to_char[2] = {'0', '1'};

/* 8-bit batch processing functions for binary strings */
static inline uint8_t
pack_8_bits_msb(const char *src)
{
  uint8_t result = 0;
  result |= char_to_bit((uint8_t)src[0]) << 7;
  result |= char_to_bit((uint8_t)src[1]) << 6;
  result |= char_to_bit((uint8_t)src[2]) << 5;
  result |= char_to_bit((uint8_t)src[3]) << 4;
  result |= char_to_bit((uint8_t)src[4]) << 3;
  result |= char_to_bit((uint8_t)src[5]) << 2;
  result |= char_to_bit((uint8_t)src[6]) << 1;
  result |= char_to_bit((uint8_t)src[7]);
  return result;
}

static inline uint8_t
pack_8_bits_lsb(const char *src)
{
  uint8_t result = 0;
  result |= char_to_bit((uint8_t)src[0]);
  result |= char_to_bit((uint8_t)src[1]) << 1;
  result |= char_to_bit((uint8_t)src[2]) << 2;
  result |= char_to_bit((uint8_t)src[3]) << 3;
  result |= char_to_bit((uint8_t)src[4]) << 4;
  result |= char_to_bit((uint8_t)src[5]) << 5;
  result |= char_to_bit((uint8_t)src[6]) << 6;
  result |= char_to_bit((uint8_t)src[7]) << 7;
  return result;
}

static inline void
unpack_8_bits_msb(uint8_t byte, char *dst)
{
  dst[0] = bit_to_char[(byte >> 7) & 1];
  dst[1] = bit_to_char[(byte >> 6) & 1];
  dst[2] = bit_to_char[(byte >> 5) & 1];
  dst[3] = bit_to_char[(byte >> 4) & 1];
  dst[4] = bit_to_char[(byte >> 3) & 1];
  dst[5] = bit_to_char[(byte >> 2) & 1];
  dst[6] = bit_to_char[(byte >> 1) & 1];
  dst[7] = bit_to_char[byte & 1];
}

static inline void
unpack_8_bits_lsb(uint8_t byte, char *dst)
{
  dst[0] = bit_to_char[byte & 1];
  dst[1] = bit_to_char[(byte >> 1) & 1];
  dst[2] = bit_to_char[(byte >> 2) & 1];
  dst[3] = bit_to_char[(byte >> 3) & 1];
  dst[4] = bit_to_char[(byte >> 4) & 1];
  dst[5] = bit_to_char[(byte >> 5) & 1];
  dst[6] = bit_to_char[(byte >> 6) & 1];
  dst[7] = bit_to_char[(byte >> 7) & 1];
}

/* Quoted-printable optimization lookup table */
/* 0=literal, 1=encode, 2=special (newline) */
static const uint8_t qprint_encode_type[256] = {
  /* 0x00-0x1F: Control characters - encode */
  1,1,1,1,1,1,1,1, 1,0,2,1,1,1,1,1, 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
  /*     \t \n                      */

  /* 0x20-0x3F: Printable ASCII */
  0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0, 0,0,0,0,0,1,0,0,
  /*                                                                 =   */

  /* 0x40-0x5F: Printable ASCII */
  0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0,

  /* 0x60-0x7F: Printable ASCII */
  0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,0, 0,0,0,0,0,0,0,1,
  /*                                                                    DEL*/

  /* 0x80-0xFF: High-bit characters - encode */
  1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
  1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
  1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1,
  1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1, 1,1,1,1,1,1,1,1
};

/* UU-encoding optimization lookup tables */
/* UU-encoding uses 6-bit values mapped to ASCII 32-95, but space (32) -> backtick (96) */
static const char uu_encode_table[64] = {
  '`', '!', '"', '#', '$', '%', '&', '\'', '(', ')', '*', '+', ',', '-', '.', '/',
  '0', '1', '2', '3', '4', '5', '6', '7', '8', '9', ':', ';', '<', '=', '>', '?',
  '@', 'A', 'B', 'C', 'D', 'E', 'F', 'G', 'H', 'I', 'J', 'K', 'L', 'M', 'N', 'O',
  'P', 'Q', 'R', 'S', 'T', 'U', 'V', 'W', 'X', 'Y', 'Z', '[', '\\', ']', '^', '_'
};

/* template parsing optimization structures */
typedef struct {
  enum pack_dir dir;
  enum pack_type type;
  int size;
  unsigned int base_flags;
} format_info_t;

/* Format character lookup function */
static inline format_info_t pack_format_info(unsigned char c) {
  switch (c) {
    case 'A': return (format_info_t){PACK_DIR_STR, PACK_TYPE_STRING, 0, PACK_FLAG_WIDTH | PACK_FLAG_COUNT2};
    case 'a': return (format_info_t){PACK_DIR_STR, PACK_TYPE_STRING, 0, PACK_FLAG_WIDTH | PACK_FLAG_COUNT2 | PACK_FLAG_a};
    case 'B': return (format_info_t){PACK_DIR_BSTR, PACK_TYPE_STRING, 0, PACK_FLAG_WIDTH | PACK_FLAG_COUNT2};
    case 'b': return (format_info_t){PACK_DIR_BSTR, PACK_TYPE_STRING, 0, PACK_FLAG_WIDTH | PACK_FLAG_COUNT2 | PACK_FLAG_LSB};
    case 'C': return (format_info_t){PACK_DIR_CHAR, PACK_TYPE_INTEGER, 1, 0};
    case 'c': return (format_info_t){PACK_DIR_CHAR, PACK_TYPE_INTEGER, 1, PACK_FLAG_SIGNED};
    case 'D': return (format_info_t){PACK_DIR_DOUBLE, PACK_TYPE_FLOAT, 8, PACK_FLAG_SIGNED};
    case 'd': return (format_info_t){PACK_DIR_DOUBLE, PACK_TYPE_FLOAT, 8, PACK_FLAG_SIGNED};
    case 'E': return (format_info_t){PACK_DIR_DOUBLE, PACK_TYPE_FLOAT, 8, PACK_FLAG_SIGNED | PACK_FLAG_LT};
    case 'e': return (format_info_t){PACK_DIR_FLOAT, PACK_TYPE_FLOAT, 4, PACK_FLAG_SIGNED | PACK_FLAG_LT};
    case 'F': return (format_info_t){PACK_DIR_FLOAT, PACK_TYPE_FLOAT, 4, PACK_FLAG_SIGNED};
    case 'f': return (format_info_t){PACK_DIR_FLOAT, PACK_TYPE_FLOAT, 4, PACK_FLAG_SIGNED};
    case 'G': return (format_info_t){PACK_DIR_DOUBLE, PACK_TYPE_FLOAT, 8, PACK_FLAG_SIGNED | PACK_FLAG_GT};
    case 'g': return (format_info_t){PACK_DIR_FLOAT, PACK_TYPE_FLOAT, 4, PACK_FLAG_SIGNED | PACK_FLAG_GT};
    case 'H': return (format_info_t){PACK_DIR_HEX, PACK_TYPE_STRING, 0, PACK_FLAG_WIDTH | PACK_FLAG_COUNT2};
    case 'h': return (format_info_t){PACK_DIR_HEX, PACK_TYPE_STRING, 0, PACK_FLAG_WIDTH | PACK_FLAG_COUNT2 | PACK_FLAG_LSB};
    /* I, i, J, j are handled specially based on sizeof() */
    case 'L': return (format_info_t){PACK_DIR_LONG, PACK_TYPE_INTEGER, 4, 0};
    case 'l': return (format_info_t){PACK_DIR_LONG, PACK_TYPE_INTEGER, 4, PACK_FLAG_SIGNED};
    case 'M': return (format_info_t){PACK_DIR_QENC, PACK_TYPE_STRING, 0, PACK_FLAG_WIDTH | PACK_FLAG_COUNT2};
    case 'm': return (format_info_t){PACK_DIR_BASE64, PACK_TYPE_STRING, 0, PACK_FLAG_WIDTH | PACK_FLAG_COUNT2};
    case 'N': return (format_info_t){PACK_DIR_LONG, PACK_TYPE_INTEGER, 4, PACK_FLAG_GT};
    case 'n': return (format_info_t){PACK_DIR_SHORT, PACK_TYPE_INTEGER, 2, PACK_FLAG_GT};
    case 'Q': return (format_info_t){PACK_DIR_QUAD, PACK_TYPE_INTEGER, 8, 0};
    case 'q': return (format_info_t){PACK_DIR_QUAD, PACK_TYPE_INTEGER, 8, PACK_FLAG_SIGNED};
    case 'S': return (format_info_t){PACK_DIR_SHORT, PACK_TYPE_INTEGER, 2, 0};
    case 's': return (format_info_t){PACK_DIR_SHORT, PACK_TYPE_INTEGER, 2, PACK_FLAG_SIGNED};
    case 'u': return (format_info_t){PACK_DIR_UU, PACK_TYPE_STRING, 0, PACK_FLAG_WIDTH | PACK_FLAG_COUNT2};
    case 'U': return (format_info_t){PACK_DIR_UTF8, PACK_TYPE_INTEGER, 0, 0};
    case 'V': return (format_info_t){PACK_DIR_LONG, PACK_TYPE_INTEGER, 4, PACK_FLAG_LT};
    case 'v': return (format_info_t){PACK_DIR_SHORT, PACK_TYPE_INTEGER, 2, PACK_FLAG_LT};
    case 'w': return (format_info_t){PACK_DIR_BER, PACK_TYPE_INTEGER, 0, PACK_FLAG_SIGNED};
    case 'x': return (format_info_t){PACK_DIR_NUL, PACK_TYPE_NONE, 0, 0};
    case 'X': return (format_info_t){PACK_DIR_BACK, PACK_TYPE_NONE, 0, 0};
    case '@': return (format_info_t){PACK_DIR_ABS, PACK_TYPE_NONE, 0, 0};
    case 'Z': return (format_info_t){PACK_DIR_STR, PACK_TYPE_STRING, 0, PACK_FLAG_WIDTH | PACK_FLAG_COUNT2 | PACK_FLAG_Z};
    default: return (format_info_t){PACK_DIR_NONE, PACK_TYPE_NONE, 0, 0};
  }
}



static int
hex2int(unsigned char ch)
{
  return hex_lookup[ch];
}

/* The buffer pack() fills, whose length is the room in it rather than what
   has been written: the directives write through RSTRING_PTR() at an offset
   of their own and mrb_pack_pack() cuts the string to that offset at the end.
   Until it does, the room past the offset is a live String's contents, which
   a heap walk can reach and print, so it is filled with NUL rather than left
   as whatever the allocator returned.  A directive that raises leaves the
   string at its full length, and that is where the walk finds it. */
static mrb_value
str_len_ensure(mrb_state *mrb, mrb_value str, mrb_int len)
{
  mrb_int n = RSTRING_LEN(str);
  if (len < 0) {
    mrb_raise(mrb, E_RANGE_ERROR, "negative (or overflowed) integer");
  }
  if (len > n) {
    mrb_int was = n;
    while (len > n) {
      if (n <= 0 || n > MRB_INT_MAX / 2) {      /* doubling would not get there */
        n = len;
        break;
      }
      n *= 2;
    }
    str = mrb_str_resize(mrb, str, n);
    memset(RSTRING_PTR(str) + was, 0, (size_t)(n - was));
  }
  return str;
}


static int
pack_char(mrb_state *mrb, mrb_value o, mrb_value str, mrb_int sidx, unsigned int flags)
{
  str = str_len_ensure(mrb, str, sidx + 1);
  RSTRING_PTR(str)[sidx] = (char)pack_int_bits(mrb, o);
  return 1;
}

static int
unpack_char(mrb_state *mrb, const void *src, mrb_int srclen, mrb_value ary, unsigned int flags)
{
  if (flags & PACK_FLAG_SIGNED)
    mrb_ary_push(mrb, ary, mrb_fixnum_value(*(signed char*)src));
  else
    mrb_ary_push(mrb, ary, mrb_fixnum_value(*(unsigned char*)src));
  return 1;
}

static int
pack_short(mrb_state *mrb, mrb_value o, mrb_value str, mrb_int sidx, unsigned int flags)
{
  str = str_len_ensure(mrb, str, sidx + 2);
  uint16_t n = (uint16_t)pack_int_bits(mrb, o);
  char *dptr = RSTRING_PTR(str) + sidx;

  /* use lookup tables to eliminate branching */
  const int *idx = (flags & PACK_FLAG_LITTLEENDIAN) ? le_idx16 : be_idx16;
  dptr[idx[0]] = (char)(n & 0xff);
  dptr[idx[1]] = (char)(n >> 8);

  return 2;
}

static int
unpack_short(mrb_state *mrb, const unsigned char *src, mrb_int srclen, mrb_value ary, unsigned int flags)
{
  /* use lookup tables to eliminate branching */
  const int *idx = (flags & PACK_FLAG_LITTLEENDIAN) ? le_idx16 : be_idx16;
  int n = (src[idx[1]] << 8) | src[idx[0]];

  if ((flags & PACK_FLAG_SIGNED) && (n >= 0x8000)) {
    n -= 0x10000;
  }
  mrb_ary_push(mrb, ary, mrb_fixnum_value(n));
  return 2;
}

static int
pack_long(mrb_state *mrb, mrb_value o, mrb_value str, mrb_int sidx, unsigned int flags)
{
  str = str_len_ensure(mrb, str, sidx + 4);
  uint32_t n = (uint32_t)pack_int_bits(mrb, o);
  char *dptr = RSTRING_PTR(str) + sidx;

  /* use lookup tables to eliminate branching */
  const int *idx = (flags & PACK_FLAG_LITTLEENDIAN) ? le_idx32 : be_idx32;
  dptr[idx[0]] = (char)(n & 0xff);
  dptr[idx[1]] = (char)(n >> 8);
  dptr[idx[2]] = (char)(n >> 16);
  dptr[idx[3]] = (char)(n >> 24);

  return 4;
}

#if !defined(MRB_INT64) && !defined(MRB_USE_BIGINT)
static void
u32tostr(char *buf, size_t len, uint32_t n)
{
#ifdef MRB_NO_STDIO
  char *bufend = buf + len;
  char *p = bufend - 1;

  if (len < 1) {
    return;
  }

  *p-- = '\0';
  len--;

  if (n > 0) {
    for (; len > 0 && n > 0; len --, n /= 10) {
      *p -- = '0' + (n % 10);
    }
    p++;
  }
  else if (len > 0) {
    *p = '0';
    len--;
  }

  memmove(buf, p, bufend - p);
#else
  snprintf(buf, len, "%" PRIu32, n);
#endif /* MRB_NO_STDIO */
}
#endif /* !MRB_INT64 && !MRB_USE_BIGINT */

static int
unpack_long(mrb_state *mrb, const unsigned char *src, mrb_int srclen, mrb_value ary, unsigned int flags)
{
#if !defined(MRB_INT64) && !defined(MRB_USE_BIGINT)
  char msg[60];
#endif
  uint32_t ul;
  mrb_int n;

  /* use lookup tables to eliminate branching */
  const int *idx = (flags & PACK_FLAG_LITTLEENDIAN) ? le_idx32 : be_idx32;
  ul = ((uint32_t)src[idx[3]] << 24) |
       ((uint32_t)src[idx[2]] << 16) |
       ((uint32_t)src[idx[1]] << 8) |
       (uint32_t)src[idx[0]];

  if (flags & PACK_FLAG_SIGNED) {
    n = (int32_t)ul;
  }
  else {
#ifndef MRB_INT64
    if (UINT_OVERFLOW_P(ul)) {
#ifdef MRB_USE_BIGINT
      /* Past mrb_int on a 32-bit build: answered as a big integer. The
         array keeps it; the arena entry would pile up over a "*" count. */
      int ai = mrb_gc_arena_save(mrb);
      mrb_ary_push(mrb, ary, mrb_bint_new_uint64(mrb, ul));
      mrb_gc_arena_restore(mrb, ai);
      return 4;
#else
      u32tostr(msg, sizeof(msg), ul);
      mrb_raisef(mrb, E_RANGE_ERROR, "cannot unpack to Integer: %s", msg);
#endif
    }
#endif
    n = ul;
  }
  mrb_ary_push(mrb, ary, mrb_int_value(mrb, n));
  return 4;
}

static int
pack_quad(mrb_state *mrb, mrb_value o, mrb_value str, mrb_int sidx, unsigned int flags)
{
  str = str_len_ensure(mrb, str, sidx + 8);
  uint64_t n = pack_int_bits(mrb, o);
  char *dptr = RSTRING_PTR(str) + sidx;

  /* use lookup tables to eliminate branching */
  const int *idx = (flags & PACK_FLAG_LITTLEENDIAN) ? le_idx64 : be_idx64;
  dptr[idx[0]] = (char)(n & 0xff);
  dptr[idx[1]] = (char)(n >> 8);
  dptr[idx[2]] = (char)(n >> 16);
  dptr[idx[3]] = (char)(n >> 24);
  dptr[idx[4]] = (char)(n >> 32);
  dptr[idx[5]] = (char)(n >> 40);
  dptr[idx[6]] = (char)(n >> 48);
  dptr[idx[7]] = (char)(n >> 56);

  return 8;
}

#ifndef MRB_USE_BIGINT
static void
u64tostr(char *buf, size_t len, uint64_t n)
{
#ifdef MRB_NO_STDIO
  mrb_assert(len > 0);

  if (n < 10) {
    buf[0] = '0' + n;
    buf[1] = '\0';
    return;
  }

  char *bufend = buf + len;
  char *p = bufend - 1;

  *p-- = '\0';
  len--;

  for (; len > 0 && n > 0; len--, n /= 10) {
    *p-- = '0' + (n % 10);
  }
  p++;
  memmove(buf, p, bufend - p);
#else
  snprintf(buf, len, "%" PRIu64, n);
#endif /* MRB_NO_STDIO */
}
#endif /* MRB_USE_BIGINT */

#if !defined(MRB_INT64) && !defined(MRB_USE_BIGINT)
static void
i64tostr(char *buf, size_t len, int64_t n)
{
#ifdef MRB_NO_STDIO
  mrb_assert(len > 0);

  if (n < 0) {
    *buf++ = '-';
    len--;
    n = -n;
  }

  u64tostr(buf, len, (uint64_t)n);
#else
  snprintf(buf, len, "%" PRId64, n);
#endif /* MRB_NO_STDIO */
}
#endif /* !MRB_INT64 && !MRB_USE_BIGINT */

static int
unpack_quad(mrb_state *mrb, const unsigned char *src, mrb_int srclen, mrb_value ary, unsigned int flags)
{
#ifndef MRB_USE_BIGINT
  char msg[60];
#endif
  mrb_int n;

  /* use lookup tables to eliminate branching */
  const int *idx = (flags & PACK_FLAG_LITTLEENDIAN) ? le_idx64 : be_idx64;
  uint64_t ull = ((uint64_t)src[idx[7]] << 56) |
                 ((uint64_t)src[idx[6]] << 48) |
                 ((uint64_t)src[idx[5]] << 40) |
                 ((uint64_t)src[idx[4]] << 32) |
                 ((uint64_t)src[idx[3]] << 24) |
                 ((uint64_t)src[idx[2]] << 16) |
                 ((uint64_t)src[idx[1]] << 8) |
                 (uint64_t)src[idx[0]];

  if (flags & PACK_FLAG_SIGNED) {
    int64_t sll = ull;
#ifndef MRB_INT64
    if (INT_OVERFLOW_P(sll)) {
#ifdef MRB_USE_BIGINT
      int ai = mrb_gc_arena_save(mrb);
      mrb_ary_push(mrb, ary, mrb_bint_new_int64(mrb, sll));
      mrb_gc_arena_restore(mrb, ai);
      return 8;
#else
      i64tostr(msg, sizeof(msg), sll);
      mrb_raisef(mrb, E_RANGE_ERROR, "cannot unpack to Integer: %s", msg);
#endif
    }
#endif
    n = (mrb_int)sll;
  }
  else {
    if (UINT_OVERFLOW_P(ull)) {
#ifdef MRB_USE_BIGINT
      /* Past mrb_int: answered as a big integer. */
      int ai = mrb_gc_arena_save(mrb);
      mrb_ary_push(mrb, ary, mrb_bint_new_uint64(mrb, ull));
      mrb_gc_arena_restore(mrb, ai);
      return 8;
#else
      u64tostr(msg, sizeof(msg), ull);
      mrb_raisef(mrb, E_RANGE_ERROR, "cannot unpack to Integer: %s", msg);
#endif
    }
    n = (mrb_int)ull;
  }
  mrb_ary_push(mrb, ary, mrb_int_value(mrb, n));
  return 8;
}

static int
pack_BER(mrb_state *mrb, mrb_value o, mrb_value str, mrb_int sidx, unsigned int flags)
{
  /* A big integer has no spelling here and is refused, as before. */
  mrb_int n = mrb_as_int(mrb, mrb_ensure_integer_type(mrb, o));

  if (n < 0) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "can't compress negative numbers");
  }

  /* fast path for 1-byte values (0-127) */
  if (n < 128) {
    str = str_len_ensure(mrb, str, sidx + 1);
    RSTRING_PTR(str)[sidx] = (char)n;
    return 1;
  }

  /* fast path for 2-byte values (128-16383) */
  if (n < 16384) {
    str = str_len_ensure(mrb, str, sidx + 2);
    char *p = RSTRING_PTR(str) + sidx;
    *p++ = (char)((n >> 7) | 0x80);
    *p = (char)(n & 0x7f);
    return 2;
  }

  /* original algorithm for larger values */
  int i;
  for (i = 1; i < (int)sizeof(mrb_int) + 1; i++) {
    /* the shift has to happen in mrb_int: `long` is 32 bits on LLP64, where
       `7 * i` reaches 56 and passes the width of the type being shifted */
    mrb_int mask = ~(((mrb_int)1 << (7 * i)) - 1);
    if ((n & mask) == 0) break;
  }

  str = str_len_ensure(mrb, str, sidx + i);
  char *p = RSTRING_PTR(str) + sidx;

  for (size_t j = i; j > 0; p++, j--) {
    mrb_int x = (n >> (7 * (j - 1))) & 0x7f;
    *p = (char)x;
    if (j > 1) *p |= 0x80;
  }

  return i;
}

static mrb_int
unpack_BER(mrb_state *mrb, const unsigned char *src, mrb_int srclen, mrb_value ary, unsigned int flags)
{
  mrb_int n = 0;
  const unsigned char *p = src;
  const unsigned char *e = p + srclen;

  if (srclen == 0) return 0;

  while (p < e) {
    /* n << 7 | 0x7f still fits while n <= MRB_INT_MAX >> 7 */
    if (n > (MRB_INT_MAX >> 7)) {
      mrb_raise(mrb, E_RANGE_ERROR, "BER unpacking 'w' overflow");
    }

    n <<= 7;
    n |= *p & 0x7f;
    if ((*p++ & 0x80) == 0) {
      mrb_ary_push(mrb, ary, mrb_int_value(mrb, n));
      return p - src;
    }
  }

  /* the string ends before the number does: there is no value */
  return srclen;
}

#ifndef MRB_NO_FLOAT
static int
pack_double(mrb_state *mrb, mrb_value o, mrb_value str, mrb_int sidx, unsigned int flags)
{
  union {
    double d;
    uint64_t u;
  } converter;

  str = str_len_ensure(mrb, str, sidx + 8);
  converter.d = mrb_float(o);
  char *dptr = RSTRING_PTR(str) + sidx;

  /* Use bit shifts for endian-independent byte extraction (same as pack_quad) */
  uint64_t n = converter.u;
  const int *idx = (flags & PACK_FLAG_LITTLEENDIAN) ? le_idx64 : be_idx64;
  dptr[idx[0]] = (char)(n & 0xff);
  dptr[idx[1]] = (char)((n >> 8) & 0xff);
  dptr[idx[2]] = (char)((n >> 16) & 0xff);
  dptr[idx[3]] = (char)((n >> 24) & 0xff);
  dptr[idx[4]] = (char)((n >> 32) & 0xff);
  dptr[idx[5]] = (char)((n >> 40) & 0xff);
  dptr[idx[6]] = (char)((n >> 48) & 0xff);
  dptr[idx[7]] = (char)((n >> 56) & 0xff);

  return 8;
}

static int
unpack_double(mrb_state *mrb, const unsigned char * src, mrb_int srclen, mrb_value ary, unsigned int flags)
{
  union {
    double d;
    uint64_t u;
  } converter;

  /* Use bit shifts for endian-independent byte assembly (same as unpack_quad) */
  const int *idx = (flags & PACK_FLAG_LITTLEENDIAN) ? le_idx64 : be_idx64;
  converter.u = ((uint64_t)src[idx[7]] << 56) |
                ((uint64_t)src[idx[6]] << 48) |
                ((uint64_t)src[idx[5]] << 40) |
                ((uint64_t)src[idx[4]] << 32) |
                ((uint64_t)src[idx[3]] << 24) |
                ((uint64_t)src[idx[2]] << 16) |
                ((uint64_t)src[idx[1]] << 8) |
                ((uint64_t)src[idx[0]]);

  mrb_ary_push(mrb, ary, mrb_float_value(mrb, converter.d));

  return 8;
}

static int
pack_float(mrb_state *mrb, mrb_value o, mrb_value str, mrb_int sidx, unsigned int flags)
{
  union {
    float f;
    uint32_t u;
  } converter;

  str = str_len_ensure(mrb, str, sidx + 4);
  converter.f = (float)mrb_float(o);
  char *dptr = RSTRING_PTR(str) + sidx;

  /* Use bit shifts for endian-independent byte extraction (same as pack_long) */
  uint32_t n = converter.u;
  const int *idx = (flags & PACK_FLAG_LITTLEENDIAN) ? le_idx32 : be_idx32;
  dptr[idx[0]] = (char)(n & 0xff);
  dptr[idx[1]] = (char)((n >> 8) & 0xff);
  dptr[idx[2]] = (char)((n >> 16) & 0xff);
  dptr[idx[3]] = (char)((n >> 24) & 0xff);

  return 4;
}

static int
unpack_float(mrb_state *mrb, const unsigned char * src, mrb_int srclen, mrb_value ary, unsigned int flags)
{
  union {
    float f;
    uint32_t u;
  } converter;

  /* Use bit shifts for endian-independent byte assembly (same as unpack_long) */
  const int *idx = (flags & PACK_FLAG_LITTLEENDIAN) ? le_idx32 : be_idx32;
  converter.u = ((uint32_t)src[idx[3]] << 24) |
                ((uint32_t)src[idx[2]] << 16) |
                ((uint32_t)src[idx[1]] << 8) |
                ((uint32_t)src[idx[0]]);

  mrb_ary_push(mrb, ary, mrb_float_value(mrb, converter.f));

  return 4;
}
#endif

static int
pack_utf8(mrb_state *mrb, mrb_value o, mrb_value str, mrb_int sidx, int count, unsigned int flags)
{
  /* A big integer has no spelling here and is refused, as before. */
  mrb_int c = mrb_as_int(mrb, mrb_ensure_integer_type(mrb, o));

  /* Every value up to 0x7FFFFFFF has a spelling here, over up to six bytes,
     as CRuby writes it: a value past U+10FFFF as well as a surrogate. A
     negative value wraps past the bound. */
  if ((mrb_uint)c > 0x7FFFFFFF) {
    mrb_raise(mrb, E_RANGE_ERROR, "pack(U): value out of range");
  }
  uint32_t uv = (uint32_t)c;
  int len = uv < 0x80 ? 1 : uv < 0x800 ? 2 : uv < 0x10000 ? 3 :
            uv < 0x200000 ? 4 : uv < 0x4000000 ? 5 : 6;

  /* the bytes go straight into the string, from the last one back */
  str = str_len_ensure(mrb, str, sidx + len);
  char *p = RSTRING_PTR(str) + sidx;
  if (len == 1) {
    p[0] = (char)uv;
    return 1;
  }
  for (int i = len - 1; i > 0; i--) {
    p[i] = (char)(0x80 | (uv & 0x3F));
    uv >>= 6;
  }
  /* the lead byte carries len high bits set */
  p[0] = (char)((0xFF00 >> len) | uv);
  return len;
}



/* What a lead byte's second byte may be for unpack("U") to read the
   sequence as a value: the floor of each length alone, as CRuby reads it,
   so that a surrogate and a value past U+10FFFF up to 0x7FFFFFFF are read
   and only a shorter spelling is refused. 0xFE and 0xFF lead nothing and
   never reach the table. */
#define R(lo, hi) {0x##lo, 0x##hi}
static const uint8_t unpack_utf8_bounds[64][2] = {
  R(C0,BF), R(C0,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF),  /* C0..C7 */
  R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF),  /* C8..CF */
  R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF),  /* D0..D7 */
  R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF),  /* D8..DF */
  R(A0,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF),  /* E0..E7 */
  R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF),  /* E8..EF */
  R(90,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF), R(80,BF),  /* F0..F7 */
  R(88,BF), R(80,BF), R(80,BF), R(80,BF), R(84,BF), R(80,BF), R(80,7F), R(80,7F),  /* F8..FF */
};
#undef R

/* The five and six byte lengths, which mrb_utf8_scan() hands back unread:
   the same walk over the claimed length and the same floor on the second
   byte, for the one reader that has to say what it found in them. */
static mrb_int
unpack_utf8_long(const unsigned char *q, mrb_int len, uint32_t *uv)
{
  mrb_int n = q[0] < 0xFC ? 5 : 6;
  if (n > len) return MRB_UTF8_TRUNCATED;
  uint32_t v = q[0] & (0x7F >> n);
  for (mrb_int i = 1; i < n; i++) {
    if ((q[i] & 0xC0) != 0x80) return MRB_UTF8_MALFORMED;
    v = (v << 6) | (q[i] & 0x3F);
  }
  const uint8_t *b = unpack_utf8_bounds[q[0] - 0xC0];
  if (q[1] < b[0]) return MRB_UTF8_REDUNDANT;
  if (q[1] > b[1]) return MRB_UTF8_EXCLUDED;
  *uv = v;
  return n;
}

/* Read up to `count` characters (all of them for -1) and return the bytes
   read. Nothing a push runs moves the bytes of the string, so the loop keeps
   its pointer rather than taking it again for each character. */
static mrb_int
unpack_utf8(mrb_state *mrb, const unsigned char *src, mrb_int srclen, mrb_value ary, mrb_int count)
{
  const unsigned char *p = src;
  const unsigned char *e = src + srclen;

  for (; count != 0 && p < e; count--) {
    if (*p < 0x80) {
      mrb_ary_push(mrb, ary, mrb_fixnum_value(*p));
      p++;
      continue;
    }

    /* A shorter spelling of a value is reported apart from bytes that spell
       nothing, as CRuby reports it. */
    uint32_t uv;
    mrb_int n = mrb_utf8_scan((const char*)p, (const char*)e, &uv, unpack_utf8_bounds);
    if (n == MRB_UTF8_LONG) n = unpack_utf8_long(p, e - p, &uv);
    if (n == MRB_UTF8_REDUNDANT) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "redundant UTF-8 sequence");
    }
    if (n == MRB_UTF8_TRUNCATED) {
      mrb_int want = *p < 0xE0 ? 2 : *p < 0xF0 ? 3 : *p < 0xF8 ? 4 : *p < 0xFC ? 5 : 6;
      mrb_raisef(mrb, E_ARGUMENT_ERROR, "malformed UTF-8 character (expected %i bytes, given %i bytes)",
                 want, (mrb_int)(e - p));
    }
    if (n < 0) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "malformed UTF-8 character");
    }
    /* up to 0x7FFFFFFF, past the fixnums of word boxing on a 32-bit target */
#if MRB_FIXNUM_MAX < 0x7FFFFFFF
    mrb_ary_push(mrb, ary, mrb_int_value(mrb, (mrb_int)uv));
#else
    mrb_ary_push(mrb, ary, mrb_fixnum_value((mrb_int)uv));
#endif
    p += n;
  }
  return p - src;
}

static mrb_int
pack_str(mrb_state *mrb, mrb_value src, mrb_value dst, mrb_int didx, int count, unsigned int flags)
{
  const char *sptr = RSTRING_PTR(src);
  mrb_int slen = RSTRING_LEN(src);
  mrb_int copylen, padlen;
  char pad;

  /* determine padding character based on format */
  if ((flags & PACK_FLAG_a) || (flags & PACK_FLAG_Z))
    pad = '\0';
  else
    pad = ' ';

  if (count == 0) {
    return 0;
  }
  else if (count == -1) {
    copylen = slen;
    padlen = (flags & PACK_FLAG_Z) ? 1 : 0;
  }
  else if (count < slen) {
    copylen = count;
    padlen = 0;
  }
  else {
    copylen = slen;
    padlen = count - slen;
  }

  /* pre-allocate exact buffer size */
  dst = str_len_ensure(mrb, dst, didx + copylen + padlen);
  char *dptr = RSTRING_PTR(dst) + didx;
  char *dptr0 = dptr;

  /* copy string data */
  if (copylen > 0) {
    memcpy(dptr, sptr, copylen);
    dptr += copylen;
  }

  /* bulk padding using memset instead of loop */
  if (padlen > 0) {
    memset(dptr, pad, padlen);
    dptr += padlen;
  }

  return dptr - dptr0;
}

#define CHECK_UNPACK_LEN(mrb, slen, ary) do {\
  if ((slen) <= 0) {\
    mrb_ary_push(mrb, ary, mrb_str_new(mrb, 0, 0));\
    return 0;\
  }\
} while (0)

/* The string a, A, Z, m, M or u has just pushed holds bytes, as CRuby's
   ASCII-8BIT one does: index it by bytes, not by UTF-8 characters. */
static void
unpacked_binary(mrb_state *mrb, mrb_value ary)
{
  mrb_value s = mrb_ary_entry(ary, -1);
  if (mrb_string_p(s)) RSTR_ENCODING_SET(mrb_str_ptr(s), MRB_STR_ENCODING_BINARY);
}

static mrb_int
unpack_str(mrb_state *mrb, const void *src, mrb_int slen, mrb_value ary, int count, unsigned int flags)
{
  CHECK_UNPACK_LEN(mrb, slen, ary);

  const char *sptr = (const char*)src;
  mrb_int copylen;

  if (count != -1 && count < slen) {
    slen = count;
  }
  copylen = slen;

  if (slen >= 0 && flags & PACK_FLAG_Z) {  /* "Z" format */
    const char *cp = (const char*)memchr(sptr, '\0', slen);
    if (cp != NULL) {
      copylen = cp - sptr;
      if (count == -1) {
        slen = copylen + 1;
      }
    }
  }
  else if (!(flags & PACK_FLAG_a)) {  /* "A" format - trim spaces and nulls */
    while (copylen > 0 && (sptr[copylen - 1] == ' ' || sptr[copylen - 1] == '\0')) {
      copylen--;
    }
  }
  /* "a" format does no trimming */

  if (copylen < 0) copylen = 0;

  mrb_value dst = mrb_str_new(mrb, sptr, copylen);
  mrb_ary_push(mrb, ary, dst);
  return slen;
}


/* The four bits a character stands for in "H" and "h". A character that is
   not a hexadecimal digit has a value too, as in CRuby. */
static unsigned int
char_to_nibble(unsigned char c)
{
  if (ISALPHA(c)) return (c + 9) & 15;
  return c & 15;
}

static mrb_int
pack_hex(mrb_state *mrb, mrb_value src, mrb_value dst, mrb_int didx, int count, unsigned int flags)
{
  char *sptr = RSTRING_PTR(src);
  mrb_int slen = RSTRING_LEN(src);

  unsigned int ashift, bshift;
  if (flags & PACK_FLAG_LSB) {
    ashift = 0;
    bshift = 4;
  }
  else {
    ashift = 4;
    bshift = 0;
  }

  mrb_int nchars = count;
  if (count == -1) {
    nchars = slen;
  }
  else if (slen > count) {
    slen = count;
  }

  /* calculate output buffer size needed - one byte per two hex chars */
  /* use nchars/2 + (nchars&1) to avoid overflow when nchars == MRB_INT_MAX */
  mrb_int output_bytes = nchars / 2 + (nchars & 1);
  dst = str_len_ensure(mrb, dst, didx + output_bytes);
  char *dptr = RSTRING_PTR(dst) + didx;
  char *dptr0 = dptr;

  /* one digit at a time: gcc -O3 vectorizes a loop over pairs into 1.5 KB */
  for (mrb_int i=0; i<slen; i++) {
    unsigned int n = char_to_nibble((unsigned char)*sptr++);
    if (i & 1) *dptr++ |= n << bshift;
    else *dptr = n << ashift;
  }
  if (slen & 1) dptr++;

  /* a count is the number of digits to write, whatever the string has */
  if (count != -1) {
    memset(dptr, 0, output_bytes - (dptr - dptr0));
    dptr = dptr0 + output_bytes;
  }

  return dptr - dptr0;
}

static mrb_int
unpack_hex(mrb_state *mrb, const void *src, mrb_int slen, mrb_value ary, int count, unsigned int flags)
{
  CHECK_UNPACK_LEN(mrb, slen, ary);

  int ashift, bshift;
  if (flags & PACK_FLAG_LSB) {
    ashift = 0;
    bshift = 4;
  }
  else {
    ashift = 4;
    bshift = 0;
  }

  const char *sptr = (const char*)src;
  const char *sptr0 = sptr;

  mrb_int nchars = count == -1 ? slen * 2 : count;

  mrb_value dst = mrb_str_new(mrb, NULL, nchars);
  char *dptr = RSTRING_PTR(dst);
  char *dptr0 = dptr;

  const char hexadecimal[] = "0123456789abcdef";

  /* process full bytes when we need pairs of hex characters */
  while (slen > 0 && nchars >= 2) {
    unsigned char byte = *sptr++;
    slen--;

    *dptr++ = hexadecimal[(byte >> ashift) & 0x0f];
    *dptr++ = hexadecimal[(byte >> bshift) & 0x0f];
    nchars -= 2;
  }

  /* handle remaining single character if count is odd */
  if (slen > 0 && nchars > 0) {
    unsigned char byte = *sptr++;
    *dptr++ = hexadecimal[(byte >> ashift) & 0x0f];
  }

  dst = mrb_str_resize(mrb, dst, (mrb_int)(dptr - dptr0));
  mrb_ary_push(mrb, ary, dst);
  return sptr - sptr0;
}

static mrb_int
pack_bstr(mrb_state *mrb, mrb_value src, mrb_value dst, mrb_int didx, int count, unsigned int flags)
{
  const char *sptr = RSTRING_PTR(src);
  mrb_int slen = RSTRING_LEN(src);

  mrb_int padding_bytes = 0;
  if (count != -1) {
    if (slen > count) {
      slen = count;
    }
    else {
      mrb_int missing = count - slen;
      padding_bytes = missing / 2 + (missing & 1);
    }
  }

  /* CRuby pads a short source by one byte per two missing characters. */
  mrb_int output_bytes = (slen + 7) / 8 + padding_bytes;
  dst = str_len_ensure(mrb, dst, didx + output_bytes);
  char *dptr = RSTRING_PTR(dst) + didx;
  char *dptr0 = dptr;

  /* select batch processing function based on bit order */
  uint8_t (*pack_func)(const char *) = (flags & PACK_FLAG_LSB) ? pack_8_bits_lsb : pack_8_bits_msb;

  /* process 8 characters at a time */
  mrb_int full_bytes = slen / 8;
  for (mrb_int i = 0; i < full_bytes; i++) {
    *dptr++ = (char)pack_func(sptr);
    sptr += 8;
  }

  /* handle remaining bits (partial byte) */
  int remaining_bits = (int)(slen % 8);
  if (remaining_bits > 0) {
    char temp_chars[8] = {'0', '0', '0', '0', '0', '0', '0', '0'};
    /* copy remaining characters, padding with '0' */
    for (int i = 0; i < remaining_bits; i++) {
      temp_chars[i] = sptr[i];
    }
    *dptr++ = (char)pack_func(temp_chars);
  }

  memset(dptr, 0, padding_bytes);
  dptr += padding_bytes;
  return dptr - dptr0;
}

static mrb_int
unpack_bstr(mrb_state *mrb, const void *src, mrb_int slen, mrb_value ary, int count, unsigned int flags)
{
  CHECK_UNPACK_LEN(mrb, slen, ary);

  const char *sptr0 = (const char*)src;
  const char *sptr = sptr0;

  mrb_int nbits = count;
  if (count == -1 || count > slen * 8)
    nbits = slen * 8;

  /* pre-allocate exact output size */
  mrb_value dst = mrb_str_new(mrb, NULL, nbits);
  char *dptr = RSTRING_PTR(dst);
  char *dptr0 = dptr;

  /* select batch processing function based on bit order */
  void (*unpack_func)(uint8_t, char *) = (flags & PACK_FLAG_LSB) ? unpack_8_bits_lsb : unpack_8_bits_msb;

  /* process 8 bits (1 byte) at a time */
  mrb_int full_bytes = nbits / 8;
  for (mrb_int i = 0; i < full_bytes; i++) {
    unpack_func((uint8_t)*sptr++, dptr);
    dptr += 8;
  }

  /* handle remaining bits (partial byte) */
  int remaining_bits = (int)(nbits % 8);
  if (remaining_bits > 0) {
    char temp_chars[8];
    unpack_func((uint8_t)*sptr++, temp_chars);
    /* copy only the required number of characters */
    for (int i = 0; i < remaining_bits; i++) {
      *dptr++ = temp_chars[i];
    }
  }

  /* ensure string is properly sized */
  dst = mrb_str_resize(mrb, dst, (mrb_int)(dptr - dptr0));
  mrb_ary_push(mrb, ary, dst);
  return sptr - sptr0;
}

static mrb_int
pack_base64(mrb_state *mrb, mrb_value src, mrb_value dst, mrb_int didx, int count)
{
  char *srcptr = RSTRING_PTR(src);
  mrb_int srclen = RSTRING_LEN(src);

  if (srclen == 0) {
    return 0;
  }

  if (count != 0 && count < 3) {
    count = 45;
  }
  else if (count >= 3) {
    count -= count % 3;
  }

  /* precise memory allocation */
  mrb_int dstlen = (srclen + 2) / 3 * 4;
  if (count > 0) {
    dstlen += (srclen / count) + ((srclen % count) == 0 ? 0 : 1);
  }
  dst = str_len_ensure(mrb, dst, didx + dstlen);
  char *dstptr = RSTRING_PTR(dst) + didx;
  char *dstptr0 = dstptr;

  if (count == 0) {
    /* fast path: no line wrapping */
    while (srclen >= 3) {
      unsigned long l = (unsigned char)*srcptr++ << 16;
      l += (unsigned char)*srcptr++ << 8;
      l += (unsigned char)*srcptr++;
      srclen -= 3;

      *dstptr++ = base64chars[(l >> 18) & 0x3f];
      *dstptr++ = base64chars[(l >> 12) & 0x3f];
      *dstptr++ = base64chars[(l >> 6) & 0x3f];
      *dstptr++ = base64chars[l & 0x3f];
    }
  }
  else {
    /* line wrapping path */
    mrb_int column = 0;
    while (srclen >= 3) {
      unsigned long l = (unsigned char)*srcptr++ << 16;
      l += (unsigned char)*srcptr++ << 8;
      l += (unsigned char)*srcptr++;
      srclen -= 3;

      *dstptr++ = base64chars[(l >> 18) & 0x3f];
      *dstptr++ = base64chars[(l >> 12) & 0x3f];
      *dstptr++ = base64chars[(l >> 6) & 0x3f];
      *dstptr++ = base64chars[l & 0x3f];

      column += 3;
      if (column == count) {
        *dstptr++ = '\n';
        column = 0;
      }
    }

    /* handle remaining 1-2 bytes */
    if (srclen == 1) {
      unsigned long l = (unsigned char)*srcptr << 16;
      *dstptr++ = base64chars[(l >> 18) & 0x3f];
      *dstptr++ = base64chars[(l >> 12) & 0x3f];
      *dstptr++ = '=';
      *dstptr++ = '=';
      column += 3;
    }
    else if (srclen == 2) {
      unsigned long l = (unsigned char)*srcptr++ << 16;
      l += (unsigned char)*srcptr << 8;
      *dstptr++ = base64chars[(l >> 18) & 0x3f];
      *dstptr++ = base64chars[(l >> 12) & 0x3f];
      *dstptr++ = base64chars[(l >> 6) & 0x3f];
      *dstptr++ = '=';
      column += 3;
    }

    if (column > 0) {
      *dstptr++ = '\n';
    }
    return dstptr - dstptr0;
  }

  /* handle remaining 1-2 bytes for fast path */
  if (srclen == 1) {
    unsigned long l = (unsigned char)*srcptr << 16;
    *dstptr++ = base64chars[(l >> 18) & 0x3f];
    *dstptr++ = base64chars[(l >> 12) & 0x3f];
    *dstptr++ = '=';
    *dstptr++ = '=';
  }
  else if (srclen == 2) {
    unsigned long l = (unsigned char)*srcptr++ << 16;
    l += (unsigned char)*srcptr << 8;
    *dstptr++ = base64chars[(l >> 18) & 0x3f];
    *dstptr++ = base64chars[(l >> 12) & 0x3f];
    *dstptr++ = base64chars[(l >> 6) & 0x3f];
    *dstptr++ = '=';
  }

  return dstptr - dstptr0;
}

static mrb_int
unpack_base64(mrb_state *mrb, const void *src, mrb_int slen, mrb_value ary, mrb_bool strict)
{
  CHECK_UNPACK_LEN(mrb, slen, ary);

  const unsigned char *sptr0 = (const unsigned char*)src;
  const unsigned char *sptr = sptr0;
  const unsigned char *send = sptr0 + slen;

  /* estimate buffer size - may be shorter due to padding/whitespace */
  mrb_int dlen = (slen / 4 + 1) * 3;
  mrb_value dst = mrb_str_new(mrb, NULL, dlen);
  char *dptr0 = RSTRING_PTR(dst);
  char *dptr = dptr0;

  /* the characters of the group being read, and how many there are */
  unsigned char ch[4];
  int i = 0;

  if (strict && slen % 4 != 0) goto invalid;
  while (sptr < send) {
    unsigned char c = *sptr < sizeof(base64_dec_tab) ? base64_dec_tab[*sptr] : PACK_BASE64_IGNORE;

    if (c == PACK_BASE64_PADDING && i >= 2) {
      /* the padding is left for the next directive, which skips it */
      if (strict && (send - sptr != 4 - i || send[-1] != '=')) goto invalid;
      break;
    }
    if (c == PACK_BASE64_PADDING || c == PACK_BASE64_IGNORE) {
      if (strict) goto invalid;
      sptr++;
      continue;
    }
    sptr++;
    ch[i++] = c;
    if (i == 4) {
      *dptr++ = (char)(ch[0] << 2 | ch[1] >> 4);
      *dptr++ = (char)(ch[1] << 4 | ch[2] >> 2);
      *dptr++ = (char)(ch[2] << 6 | ch[3]);
      i = 0;
    }
  }

  /* the last group is short: keep the bytes its characters hold */
  if (i >= 2) {
    /* no bit may be set past the last byte */
    if (strict && (i == 2 ? ch[1] & 0xf : ch[2] & 0x3)) goto invalid;
    *dptr++ = (char)(ch[0] << 2 | ch[1] >> 4);
    if (i == 3) *dptr++ = (char)(ch[1] << 4 | ch[2] >> 2);
  }
  dst = mrb_str_resize(mrb, dst, (mrb_int)(dptr - dptr0));
  mrb_ary_push(mrb, ary, dst);
  return (mrb_int)(sptr - sptr0);

invalid:
  mrb_raise(mrb, E_ARGUMENT_ERROR, "invalid base64");
  return 0;                     /* not reached */
}

static mrb_int
pack_qenc(mrb_state *mrb, mrb_value src, mrb_value dst, mrb_int didx, int count)
{
  static const char hex_table[] = "0123456789ABCDEF";
  char buff[1024];
  char *s = RSTRING_PTR(src);
  char *send = s + RSTRING_LEN(src);
  int i = 0, n = 0, prev = EOF;
  mrb_int dlen = 0;

  if (count <= 1) count = 72;

  while (s < send) {
    unsigned char byte = (unsigned char)*s;
    uint8_t encode_type = qprint_encode_type[byte];

    /* ASCII printable fast path - most common case */
    if (encode_type == 0) {
      /* Handle space/tab at line end special case */
      if ((byte == ' ' || byte == '\t') && s + 1 < send && *(s + 1) == '\n') {
        /* Space/tab before newline needs encoding */
        buff[i++] = '=';
        buff[i++] = hex_table[(byte & 0xf0) >> 4];
        buff[i++] = hex_table[byte & 0x0f];
        n += 3;
        prev = EOF;
      }
      else {
        /* Regular printable character - direct copy */
        buff[i++] = byte;
        n++;
        prev = byte;
      }
    }
    /* Newline special handling */
    else if (encode_type == 2) {
      if (prev == ' ' || prev == '\t') {
        buff[i++] = '=';
        buff[i++] = byte;
      }
      buff[i++] = byte;
      n = 0;
      prev = byte;
    }
    /* Character needs encoding */
    else {
      buff[i++] = '=';
      buff[i++] = hex_table[(byte & 0xf0) >> 4];
      buff[i++] = hex_table[byte & 0x0f];
      n += 3;
      prev = EOF;
    }

    /* Check line length limit */
    if (n > count) {
      buff[i++] = '=';
      buff[i++] = '\n';
      n = 0;
      prev = '\n';
    }

    /* Flush buffer if getting full */
    if (i > 1024 - 5) {
      str_len_ensure(mrb, dst, didx+dlen+i);
      memcpy(RSTRING_PTR(dst)+didx+dlen, buff, i);
      dlen += i;
      i = 0;
    }
    s++;
  }

  /* Add final soft line break if needed */
  if (n > 0) {
    buff[i++] = '=';
    buff[i++] = '\n';
  }

  /* Flush remaining buffer */
  if (i > 0) {
    str_len_ensure(mrb, dst, didx+dlen+i);
    memcpy(RSTRING_PTR(dst)+didx+dlen, buff, i);
    dlen += i;
  }

  return dlen;
}

static mrb_int
unpack_qenc(mrb_state *mrb, const void *src, mrb_int slen, mrb_value ary)
{
  CHECK_UNPACK_LEN(mrb, slen, ary);

  mrb_value buf = mrb_str_new(mrb, 0, slen);
  const char *s = (const char*)src;
  const char *send = s + slen;
  char *ptr = RSTRING_PTR(buf);
  const char *ss;  /* the '=' being decoded */
  int c1, c2;

  while (s < send) {
    /* Fast path for non-encoded characters - most common case */
    if (*s != '=') {
      *ptr++ = *s;
      s++;
      continue;
    }

    /* Handle =XX encoded sequences */
    ss = s;
    if (++s == send) goto rest;

    /* Handle soft line breaks: =\r\n or =\n */
    if (s + 1 < send && *s == '\r' && *(s + 1) == '\n') {
      s += 2;  /* Skip \r\n */
      continue;
    }
    if (*s == '\n') {
      s++;     /* Skip \n */
      continue;
    }

    /* Decode =XX hex sequence */
    if ((c1 = hex2int(*s)) == -1) goto rest;
    if (++s == send) goto rest;
    if ((c2 = hex2int(*s)) == -1) goto rest;
    *ptr++ = (char)(c1 << 4 | c2);
    s++;
  }
  goto done;

 rest:
  /* As CRuby: decoding stops at an '=' that starts no escape, and the
     input from that '=' on is kept as it is rather than dropped */
  memcpy(ptr, ss, send - ss);
  ptr += send - ss;

 done:

  buf = mrb_str_resize(mrb, buf, (mrb_int)(ptr - RSTRING_PTR(buf)));
  mrb_ary_push(mrb, ary, buf);
  return slen;
}

static mrb_int
pack_uu(mrb_state *mrb, mrb_value src, mrb_value dst, mrb_int didx, int count)
{
  char *s = RSTRING_PTR(src);
  mrb_int slen = RSTRING_LEN(src);
  mrb_int dlen = 0;

  /* The leading length character holds `count` in six bits, so a line can
   * carry at most 63 bytes, and encoding works on whole 3-byte groups. */
  if (count <= 2) count = 45; /* default line length for UU-encoding */
  else if (count > 63) count = 63;
  count -= count % 3;

  /* Calculate buffer size by accounting for per-line encoding
   * Each line encodes separately, so padding happens per line, not globally
   */
  mrb_int num_lines = slen / count + (slen % count ? 1 : 0);  /* Number of lines */
  mrb_int total_encoded = 0;
  mrb_int temp_slen = slen;

  /* Calculate actual encoded size line by line */
  while (temp_slen > 0) {
    mrb_int line_len = (temp_slen > count) ? count : temp_slen;
    total_encoded += ((line_len + 2) / 3) * 4;  /* Each line's encoded size */
    temp_slen -= line_len;
  }

  /* Total buffer = encoded data + (length char + newline) per line */
  mrb_int buffer_size = total_encoded + num_lines * 2;
  str_len_ensure(mrb, dst, didx + buffer_size);
  char *dptr = RSTRING_PTR(dst) + didx;

  while (slen > 0) {
    int line_len = (slen > count) ? count : (int)slen;

    /* Write line length character */
    *dptr++ = uu_encode_table[line_len & 0x3F];
    dlen++;

    int processed = 0;
    while (processed < line_len) {
      /* Process groups of 3 bytes -> 4 characters */
      uint32_t group = 0;
      int bytes_in_group = 0;

      /* Read up to 3 bytes */
      for (int i = 0; i < 3 && processed < line_len; i++) {
        group = (group << 8) | (unsigned char)s[processed++];
        bytes_in_group++;
      }

      /* Pad incomplete group with zeros */
      group <<= (3 - bytes_in_group) * 8;

      /* Extract 4 groups of 6 bits and encode */
      *dptr++ = uu_encode_table[(group >> 18) & 0x3F];
      *dptr++ = uu_encode_table[(group >> 12) & 0x3F];
      *dptr++ = uu_encode_table[(group >> 6) & 0x3F];
      *dptr++ = uu_encode_table[group & 0x3F];
      dlen += 4;
    }

    /* Add newline */
    *dptr++ = '\n';
    dlen++;

    s += line_len;
    slen -= line_len;
  }

  return dlen;
}

/* The six bits of the next character. None are taken where the line is short
   of them, or the data is, and they are zero then. */
static uint32_t
uu_bits(const unsigned char **sp, const unsigned char *send)
{
  const unsigned char *s = *sp;

  if (s >= send || *s < ' ' || *s > '`') return 0;
  *sp = s + 1;
  return (uint32_t)(*s - ' ') & 0x3F;
}

/* As CRuby, reads lines for as long as one starts with a length, and leaves
   what follows to the next directive. */
static mrb_int
unpack_uu(mrb_state *mrb, const void *src, mrb_int slen, mrb_value ary)
{
  const unsigned char *s = (const unsigned char*)src;
  const unsigned char *send = s + slen;
  mrb_int room = slen / 4 * 3 + slen % 4 * 3 / 4; /* slen * 3 may overflow */
  mrb_value result = mrb_str_new(mrb, NULL, room);
  char *dptr = RSTRING_PTR(result);

  while (s < send && *s > ' ' && *s <= '`') {
    mrb_int len = (*s++ - ' ') & 0x3F;

    /* a length can promise more than there is */
    if (len > room) len = room;
    room -= len;
    while (len > 0) {
      uint32_t group = 0;
      for (int i = 0; i < 4; i++) group = group << 6 | uu_bits(&s, send);
      for (int i = 16; i >= 0 && len > 0; i -= 8, len--) *dptr++ = (char)(group >> i);
    }
    /* one more character can be a checksum */
    if (s < send && *s != '\r' && *s != '\n') s++;
    if (s < send && *s == '\r') s++;
    if (s < send && *s == '\n') s++;
  }

  result = mrb_str_resize(mrb, result, (mrb_int)(dptr - RSTRING_PTR(result)));
  mrb_ary_push(mrb, ary, result);
  return (mrb_int)(s - (const unsigned char*)src);
}

static int
pack_nul(mrb_state *mrb, mrb_value dst, mrb_int didx, int count)
{
  long i;

  dst = str_len_ensure(mrb, dst, didx + count);
  for (i = 0; i < count; i++) {
    RSTRING_PTR(dst)[didx + i] = '\0';
  }
  return count;
}

static void
check_x(mrb_state *mrb, mrb_int a, mrb_int count, char c)
{
  if (a < count) {
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "%c outside of string", c);
  }
}

/* Take the template, the block and the one keyword argument, undef if it is
   not given. */
static mrb_noinline mrb_value
prepare_tmpl(mrb_state *mrb, struct tmpl *tmpl, mrb_sym name)
{
  mrb_value opt = mrb_undef_value();

  tmpl->idx = 0;
  if (!mrb->c->ci->kw) {   /* most calls, which are spared the lookup */
    mrb_get_args(mrb, "S&", &tmpl->str, &tmpl->blk);
  }
  else {
    const mrb_kwargs kw = { 1, 0, &name, &opt, NULL };
    mrb_get_args(mrb, "S:&", &tmpl->str, &kw, &tmpl->blk);
  }
  return opt;
}

static int
has_tmpl(const struct tmpl *tmpl)
{
  return (tmpl->idx < RSTRING_LEN(tmpl->str));
}

static enum pack_dir
read_tmpl(mrb_state *mrb, struct tmpl *tmpl, enum pack_type *typep, mrb_int *sizep, mrb_int *countp, unsigned int *flagsp)
{
  mrb_int t, directive, tlen;
  int ch, size = 0;
  enum pack_dir dir;
  enum pack_type type;
  mrb_int count = 1;
  unsigned int flags = 0;
  const char *tptr;

  tptr = RSTRING_PTR(tmpl->str);
  tlen = RSTRING_LEN(tmpl->str);

 restart:
  if (tmpl->idx >= tlen) return PACK_DIR_NONE;
  directive = t = tptr[tmpl->idx++];
 alias:

  /* Handle whitespace - skip and restart */
  if (ISSPACE((char)t)) {
    goto restart;
  }

  /* Special handling for runtime-dependent formats and special characters */
  switch (t) {
  case 'I':
    switch (sizeof(int)) {
      case 2: t = 'S'; goto alias;
      case 4: t = 'L'; goto alias;
      case 8: t = 'Q'; goto alias;
      default:
        mrb_raisef(mrb, E_RUNTIME_ERROR, "mruby-pack does not support sizeof(int) == %d", (int)sizeof(int));
    }
    break;
  case 'i':
    switch (sizeof(int)) {
      case 2: t = 's'; goto alias;
      case 4: t = 'l'; goto alias;
      case 8: t = 'q'; goto alias;
      default:
        mrb_raisef(mrb, E_RUNTIME_ERROR, "mruby-pack does not support sizeof(int) == %d", (int)sizeof(int));
    }
    break;
  case 'J':
    switch (sizeof(intptr_t)) {
      case 4: t = 'L'; goto alias;
      case 8: t = 'Q'; goto alias;
      default:
        mrb_raisef(mrb, E_RUNTIME_ERROR, "mruby-pack does not support sizeof(uintptr_t) == %d", (int)sizeof(uintptr_t));
    }
    break;
  case 'j':
    switch (sizeof(intptr_t)) {
      case 4: t = 'l'; goto alias;
      case 8: t = 'q'; goto alias;
      default:
        mrb_raisef(mrb, E_RUNTIME_ERROR, "mruby-pack does not support sizeof(intptr_t) == %d", (int)sizeof(intptr_t));
    }
    break;
  case '#':
    while (++tmpl->idx < tlen && tptr[tmpl->idx] != '\n')
      ;
    goto restart;
  case 'p': case 'P':
  case '%':
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "%c is not supported", (char)t);
    break;
  default:
    /* Use O(1) lookup table for standard format characters */
    if (t >= 0 && t < 256) {
      format_info_t info_val = pack_format_info((unsigned char)t);
      const format_info_t *info = &info_val;
      if (info->dir != PACK_DIR_NONE) {
        /* Valid format character found in lookup table */
        dir = info->dir;
        type = info->type;
        size = info->size;
        flags = info->base_flags;
        break;
      }
    }

    /* Handle invalid characters */
    char c = (char)t;
    mrb_value s = mrb_str_new(mrb, &c, 1);
    mrb_raisef(mrb, E_ARGUMENT_ERROR, "unknown unpack directive %!v", s);
  }

  /* read suffix [0-9*_!<>] */
  while (tmpl->idx < tlen) {
    ch = tptr[tmpl->idx];
    if (ISDIGIT(ch)) {
      char *e;
      mrb_int n;
      if (!mrb_read_int(tptr+tmpl->idx, tptr+tlen, &e, &n) || INT_MAX < n) {
        mrb_raise(mrb, E_RUNTIME_ERROR, "too big template length");
      }
      count = n;
      flags |= PACK_FLAG_COUNT;
      tmpl->idx = (int)(e - tptr);
      continue;
    }
    else if (ch == '*')  {
      flags |= PACK_FLAG_STAR;
      if (type == PACK_TYPE_NONE)
        count = 0;
      else
        count = -1;
    }
    else if (ch == '_' || ch == '!' || ch == '<' || ch == '>') {
      if (strchr("sSiIlLqQ", (int)t) == NULL) {
        mrb_raisef(mrb, E_ARGUMENT_ERROR, "'%c' allowed only after types sSiIlLqQ", ch);
      }
      if (ch == '_' || ch == '!') {
        flags |= PACK_FLAG_s;
      }
      else if (ch == '<') {
        flags |= PACK_FLAG_LT;
      }
      else if (ch == '>') {
        flags |= PACK_FLAG_GT;
      }
    }
    else {
      break;
    }
    tmpl->idx++;
  }

  if ((flags & PACK_FLAG_s) && (directive == 'l' || directive == 'L')) {
    switch (sizeof(long)) {
      case 2: dir = PACK_DIR_SHORT; size = 2; break;
      case 4: dir = PACK_DIR_LONG; size = 4; break;
      case 8: dir = PACK_DIR_QUAD; size = 8; break;
      default:
        mrb_raisef(mrb, E_RUNTIME_ERROR, "mruby-pack does not support sizeof(long) == %d", (int)sizeof(long));
    }
  }

  if ((flags & PACK_FLAG_LT) || (!(flags & PACK_FLAG_GT) && littleendian)) {
    flags |= PACK_FLAG_LITTLEENDIAN;
  }

  *typep = type;
  *sizep = size;
  *countp = count;
  *flagsp = flags;
  return dir;
}

/* The string a string directive takes from an element that is not one. As in
   CRuby, `M` writes any object as its to_s; `nil` is an empty string to the
   directives that fill a field (a A Z B b H h), but not to m and u. */
static mrb_value
pack_to_str(mrb_state *mrb, mrb_value o, enum pack_dir dir)
{
  if (dir == PACK_DIR_QENC) return mrb_obj_as_string(mrb, o);
  if (mrb_nil_p(o) &&
      (dir == PACK_DIR_STR || dir == PACK_DIR_HEX || dir == PACK_DIR_BSTR)) {
    return mrb_str_new(mrb, NULL, 0);
  }
  mrb_raisef(mrb, E_TYPE_ERROR, "can't convert %T into String", o);
  return mrb_nil_value();       /* not reached */
}

/*
 * call-seq:
 *   array.pack(template, buffer: nil) -> string
 *
 * Packs the contents of array into a binary string according to the
 * directives in template. Directives are single characters from the
 * table below. Each directive may be followed by a number indicating
 * the number of times to repeat the directive.
 *
 * Template string directives:
 *   C - 8-bit unsigned integer (unsigned char)
 *   c - 8-bit signed integer (signed char)
 *   S - 16-bit unsigned integer, native endian (uint16_t)
 *   s - 16-bit signed integer, native endian (int16_t)
 *   L - 32-bit unsigned integer, native endian (uint32_t)
 *   l - 32-bit signed integer, native endian (int32_t)
 *   Q - 64-bit unsigned integer, native endian (uint64_t)
 *   q - 64-bit signed integer, native endian (int64_t)
 *   n - 16-bit unsigned integer, network byte order
 *   N - 32-bit unsigned integer, network byte order
 *   v - 16-bit unsigned integer, little endian
 *   V - 32-bit unsigned integer, little endian
 *   f - single precision float, native format
 *   d - double precision float, native format
 *   A - ASCII string, space padded
 *   a - ASCII string, null padded
 *   Z - null-terminated string
 *   H - hex string, high nibble first
 *   h - hex string, low nibble first
 *   x - null byte
 *   X - back up one byte
 *   @ - null fill to absolute position
 *
 *   [1, 2, 3].pack("CCC")     #=> "\x01\x02\x03"
 *   [1, 2].pack("S*")         #=> "\x01\x00\x02\x00" (little endian)
 *   ["hello"].pack("A10")     #=> "hello     "
 *
 * With `buffer`, the result is appended to that string, which is returned.
 * `@` counts from its beginning, and `X` can take bytes off its end.
 *
 *   [3].pack("C", buffer: "\x01\x02")  #=> "\x01\x02\x03"
 */
static mrb_value
mrb_pack_pack(mrb_state *mrb, mrb_value ary)
{
  mrb_value o;
  struct tmpl tmpl;
  enum pack_type type;
  mrb_int count;
  mrb_int size;
  unsigned int flags;
  enum pack_dir dir;

  mrb_value buffer = prepare_tmpl(mrb, &tmpl, MRB_SYM(buffer));
  /* The bytes of the buffer that stay before the result: X and @ can go back
     into them. The buffer itself is written only at the end, as the methods
     called for the elements may change it, or raise. */
  mrb_int kept = 0;
  if (mrb_undef_p(buffer)) buffer = mrb_nil_value();
  if (!mrb_nil_p(buffer)) {
    if (!mrb_string_p(buffer)) {
      mrb_raisef(mrb, E_TYPE_ERROR, "buffer must be String, not %T", buffer);
    }
    mrb_check_frozen(mrb, mrb_str_ptr(buffer));
    kept = RSTRING_LEN(buffer);
  }

  /* See str_len_ensure(): the length is the room, and it holds NUL until a
     directive writes over it. */
  mrb_value result = mrb_str_new(mrb, NULL, 128);
  memset(RSTRING_PTR(result), 0, 128);
  mrb_int aidx = 0;
  mrb_int ridx = 0;
  /* As in CRuby, the result holds bytes (ASCII-8BIT) once a directive other
     than U, m, M and u is used; with only those it is text. */
  mrb_bool binary = FALSE;
  while (has_tmpl(&tmpl)) {
    dir = read_tmpl(mrb, &tmpl, &type, &size, &count, &flags);

    if (dir == PACK_DIR_NONE) break;
    if (dir != PACK_DIR_UTF8 && dir != PACK_DIR_BASE64 &&
        dir != PACK_DIR_QENC && dir != PACK_DIR_UU) {
      binary = TRUE;
    }
    if (dir == PACK_DIR_NUL) {
    grow:
      if (ridx > INT_MAX - count) goto overflow;
      ridx += pack_nul(mrb, result, ridx, (int)count);
      continue;
    }
    else if (dir == PACK_DIR_BACK) {
      if (count > ridx) {
        check_x(mrb, kept, count - ridx, 'X');
        kept -= count - ridx;
        count = ridx;
      }
      ridx -= count;
      continue;
    }
    else if (dir == PACK_DIR_ABS) {
      if (count < kept) {
        kept = count;
        ridx = 0;
        continue;
      }
      count -= kept;
      count -= ridx;
      if (count > 0) goto grow;
      ridx += count;
      continue;
    }

    if ((flags & PACK_FLAG_WIDTH) && aidx >= RARRAY_LEN(ary)) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "too few arguments");
    }
    for (; aidx < RARRAY_LEN(ary); aidx++) {
      if (count == 0 && !(flags & PACK_FLAG_WIDTH))
        break;

      /* What converting and packing one element allocates (a Float turned
         into a big integer, a boxed Float) is of no use past the element,
         so the arena is given back after each one. */
      int ai = mrb_gc_arena_save(mrb);
      o = RARRAY_PTR(ary)[aidx];
      if (type == PACK_TYPE_INTEGER) {
        /* Kept whole: a big integer is reduced to the bits of its directive
           by pack_int_bits(), not narrowed to mrb_int here. */
        o = mrb_ensure_integer_type(mrb, o);
      }
#ifndef MRB_NO_FLOAT
      else if (type == PACK_TYPE_FLOAT) {
        if (!mrb_float_p(o)) {
          o = mrb_ensure_float_type(mrb, o);
        }
      }
#endif
      else if (type == PACK_TYPE_STRING) {
        if (!mrb_string_p(o)) {
          o = pack_to_str(mrb, o, dir);
        }
      }

      /* Optimized dispatch using grouped format handling for better branch prediction */
      switch (dir) {
      /* Integer formats - all use (mrb, o, result, ridx, flags) signature */
      case PACK_DIR_CHAR:
        ridx += pack_char(mrb, o, result, ridx, flags);
        break;
      case PACK_DIR_SHORT:
        ridx += pack_short(mrb, o, result, ridx, flags);
        break;
      case PACK_DIR_LONG:
        ridx += pack_long(mrb, o, result, ridx, flags);
        break;
      case PACK_DIR_QUAD:
        ridx += pack_quad(mrb, o, result, ridx, flags);
        break;
      case PACK_DIR_BER:
        ridx += pack_BER(mrb, o, result, ridx, flags);
        break;

#ifndef MRB_NO_FLOAT
      /* Float formats - all use (mrb, o, result, ridx, flags) signature */
      case PACK_DIR_DOUBLE:
        ridx += pack_double(mrb, o, result, ridx, flags);
        break;
      case PACK_DIR_FLOAT:
        ridx += pack_float(mrb, o, result, ridx, flags);
        break;
#endif

      /* String formats with count - use (mrb, o, result, ridx, count, flags) signature */
      case PACK_DIR_HEX:
        ridx += pack_hex(mrb, o, result, ridx, (int)count, flags);
        break;
      case PACK_DIR_BSTR:
        ridx += pack_bstr(mrb, o, result, ridx, (int)count, flags);
        break;
      case PACK_DIR_STR:
        ridx += pack_str(mrb, o, result, ridx, (int)count, flags);
        break;

      /* String formats with count only - use (mrb, o, result, ridx, count) signature */
      case PACK_DIR_BASE64:
        ridx += pack_base64(mrb, o, result, ridx, (int)count);
        break;
      case PACK_DIR_UU:
        ridx += pack_uu(mrb, o, result, ridx, (int)count);
        break;
      case PACK_DIR_QENC:
        ridx += pack_qenc(mrb, o, result, ridx, (int)count);
        break;

      /* UTF8 format - special signature (mrb, o, result, ridx, count, flags) */
      case PACK_DIR_UTF8:
        ridx += pack_utf8(mrb, o, result, ridx, (int)count, flags);
        break;

      default:
        break;
      }
      mrb_gc_arena_restore(mrb, ai);
      if (flags & PACK_FLAG_COUNT2) {
        /* always consumes 1 entry */
        aidx++;
        break;
      }
      if (count > 0) {
        count--;
      }
    }
    if (count > 0 && !(flags & PACK_FLAG_WIDTH)) {
      mrb_raise(mrb, E_ARGUMENT_ERROR, "too few arguments");
    }
    if (ridx < 0) {
    overflow:
      mrb_raise(mrb, E_RANGE_ERROR, "negative (or overflowed) template size");
    }
  }

  if (!mrb_nil_p(buffer)) {
    if (kept < RSTRING_LEN(buffer)) {
      /* in one step, as no byte is to be lost if there is no room */
      mrb_int len;
      if (mrb_int_add_overflow(kept, ridx, &len)) {
        mrb_raise(mrb, E_ARGUMENT_ERROR, "string size too big");
      }
      mrb_str_resize(mrb, buffer, len);
      memcpy(RSTRING_PTR(buffer) + kept, RSTRING_PTR(result), (size_t)ridx);
    }
    else {
      mrb_str_cat(mrb, buffer, RSTRING_PTR(result), ridx);
    }
    /* the bytes of the buffer keep their encoding, unless this is text */
    if (!binary) RSTR_ENCODING_SET(mrb_str_ptr(buffer), MRB_STR_ENCODING_DEFAULT);
    return buffer;
  }

  mrb_str_resize(mrb, result, ridx);
  if (binary) RSTR_ENCODING_SET(mrb_str_ptr(result), MRB_STR_ENCODING_BINARY);
  return result;
}

/* Pass the values read so far to the block, and forget them. */
static void
yield_unpacked(mrb_state *mrb, mrb_value blk, mrb_value ary, int ai)
{
  for (mrb_int i = 0; i < RARRAY_LEN(ary); i++) {
    mrb_yield(mrb, blk, RARRAY_PTR(ary)[i]);
    mrb_gc_arena_restore(mrb, ai);
  }
  mrb_ary_clear(mrb, ary);
}

static mrb_value
pack_unpack(mrb_state *mrb, mrb_value str, mrb_bool single)
{
  struct tmpl tmpl;
  mrb_int count;
  unsigned int flags;
  enum pack_type type;
  mrb_int size;
  const unsigned char *sptr;

  mrb_value offset = prepare_tmpl(mrb, &tmpl, MRB_SYM(offset));
  mrb_int srcidx = mrb_undef_p(offset) ? 0 : mrb_as_int(mrb, offset);
  mrb_int srclen = RSTRING_LEN(str);
  if (srcidx < 0) srcidx += srclen;
  if (srcidx < 0 || srcidx > srclen) {
    mrb_raise(mrb, E_ARGUMENT_ERROR, "offset outside of string");
  }
  mrb_bool block = !single && !mrb_nil_p(tmpl.blk);
  if (block) {
    /* the block may change either string, so read from copies */
    str = mrb_str_dup(mrb, str);
    tmpl.str = mrb_str_dup(mrb, tmpl.str);
  }
  const unsigned char *base = (const unsigned char*)RSTRING_PTR(str);

  mrb_value result = mrb_ary_new(mrb);
  int ai = mrb_gc_arena_save(mrb);
  while (has_tmpl(&tmpl)) {
    if (block) yield_unpacked(mrb, tmpl.blk, result, ai);
    enum pack_dir dir = read_tmpl(mrb, &tmpl, &type, &size, &count, &flags);

    if (dir == PACK_DIR_NONE) break;
    if ((flags & PACK_FLAG_STAR) &&
        (dir == PACK_DIR_NUL || dir == PACK_DIR_BACK || dir == PACK_DIR_ABS)) {
      count = srclen - srcidx;
    }
    else if (dir == PACK_DIR_ABS && !(flags & PACK_FLAG_COUNT)) {
      count = 0;   /* though 1 for pack */
    }
    if (dir == PACK_DIR_NUL) {
      check_x(mrb, srclen-srcidx, count, 'x');
      srcidx += count;
      continue;
    }
    else if (dir == PACK_DIR_BACK) {
      check_x(mrb, srcidx, count, 'X');
      srcidx -= count;
      continue;
    }
    else if (dir == PACK_DIR_ABS) {
      check_x(mrb, srclen, count, '@');
      srcidx = count;
      continue;
    }

    /* unpack1 reads one element, so nothing after its first value can raise */
    mrb_int n = (single && count != 0) ? 1 : count;

    /* Optimized dispatch for PACK_FLAG_COUNT2 formats - grouped by signature */
    sptr = base + srcidx;
    switch (dir) {
    /* String formats with count and flags - (mrb, sptr, len, result, count, flags) */
    case PACK_DIR_HEX:
      srcidx += unpack_hex(mrb, sptr, srclen - srcidx, result, (int)count, flags);
      if (single) goto single_return;
      continue;
    case PACK_DIR_BSTR:
      srcidx += unpack_bstr(mrb, sptr, srclen - srcidx, result, (int)count, flags);
      if (single) goto single_return;
      continue;
    case PACK_DIR_STR:
      srcidx += unpack_str(mrb, sptr, srclen - srcidx, result, (int)count, flags);
      unpacked_binary(mrb, result);
      if (single) goto single_return;
      continue;

    /* String formats without flags - (mrb, sptr, len, result) */
    case PACK_DIR_BASE64:
      srcidx += unpack_base64(mrb, sptr, srclen - srcidx, result, count == 0);
      unpacked_binary(mrb, result);
      if (single) goto single_return;
      continue;
    case PACK_DIR_UU:
      srcidx += unpack_uu(mrb, sptr, srclen - srcidx, result);
      unpacked_binary(mrb, result);
      if (single) goto single_return;
      continue;
    case PACK_DIR_QENC:
      srcidx += unpack_qenc(mrb, sptr, srclen - srcidx, result);
      unpacked_binary(mrb, result);
      if (single) goto single_return;
      continue;

    /* UTF8 format - reads its whole count in one call */
    case PACK_DIR_UTF8:
      if (block) {   /* or a character at a time */
        for (; n != 0 && srcidx < srclen; n--) {
          srcidx += unpack_utf8(mrb, base + srcidx, srclen - srcidx, result, 1);
          yield_unpacked(mrb, tmpl.blk, result, ai);
        }
        continue;
      }
      srcidx += unpack_utf8(mrb, sptr, srclen - srcidx, result, n);
      if (single) goto elements_end;
      continue;

    default:
      break;
    }

    /* The elements to read: the count, cut to what the bytes left hold
       for a fixed size directive and to the bytes left for w, whose
       elements take a byte at least. */
    if (size > 0) {
      mrb_int fit = srcidx < srclen ? (srclen - srcidx) / size : 0;
      if (n < 0 || n > fit) n = fit;
    }
    else if (n < 0 || n > srclen - srcidx) {
      n = srclen - srcidx;
    }
    for (mrb_int i = n; i > 0; i--) {
      sptr = base + srcidx;
      /* Optimized dispatch for element-by-element formats - grouped by signature */
      switch (dir) {
      /* Integer formats - all use (mrb, sptr, len, result, flags) signature */
      case PACK_DIR_CHAR:
        srcidx += unpack_char(mrb, sptr, srclen - srcidx, result, flags);
        break;
      case PACK_DIR_SHORT:
        srcidx += unpack_short(mrb, sptr, srclen - srcidx, result, flags);
        break;
      case PACK_DIR_LONG:
        srcidx += unpack_long(mrb, sptr, srclen - srcidx, result, flags);
        break;
      case PACK_DIR_QUAD:
        srcidx += unpack_quad(mrb, sptr, srclen - srcidx, result, flags);
        break;
      case PACK_DIR_BER:
        if (srcidx >= srclen) goto elements_end;
        srcidx += unpack_BER(mrb, sptr, srclen - srcidx, result, flags);
        break;

#ifndef MRB_NO_FLOAT
      /* Float formats - all use (mrb, sptr, len, result, flags) signature */
      case PACK_DIR_FLOAT:
        srcidx += unpack_float(mrb, sptr, srclen - srcidx, result, flags);
        break;
      case PACK_DIR_DOUBLE:
        srcidx += unpack_double(mrb, sptr, srclen - srcidx, result, flags);
        break;
#endif

      default:
        mrb_raise(mrb, E_RUNTIME_ERROR, "mruby-pack's bug");
      }
      if (block) yield_unpacked(mrb, tmpl.blk, result, ai);
    }
  elements_end:
    if (single) {
      /* a directive short of bytes gives unpack1 no nil, and it goes on */
      if (RARRAY_LEN(result) > 0) return RARRAY_PTR(result)[0];
      continue;
    }
    /* A fixed size directive short of bytes answers nil for each element
       its count still asks for, as CRuby does, whether a piece of one is
       left or nothing is. A block is not given them. */
    if (size > 0 && !block) {
      while (count-- > n) {
        mrb_ary_push(mrb, result, mrb_nil_value());
      }
    }
  }
  if (single) {
  single_return:
    if (RARRAY_LEN(result) > 0) {
      return RARRAY_PTR(result)[0];
    }
    return mrb_nil_value();
  }
  if (block) {
    yield_unpacked(mrb, tmpl.blk, result, ai);
    return mrb_nil_value();
  }
  return result;
}

/*
 * call-seq:
 *   string.unpack(template, offset: 0) -> array
 *   string.unpack(template, offset: 0) {|value| ... } -> nil
 *
 * Unpacks the contents of string according to the template string,
 * returning an array of values. Template uses the same format as
 * Array#pack. See Array#pack for template string format. The first
 * directive reads at the byte `offset`, counted from the end if negative.
 * With a block, each value is passed to it as it is read.
 *
 *   "\x01\x02\x03".unpack("CCC")     #=> [1, 2, 3]
 *   "\x01\x00\x02\x00".unpack("S*")  #=> [1, 2] (little endian)
 *   "hello     ".unpack("A10")       #=> ["hello"]
 *   "\x01\x02\x03".unpack("C*", offset: 1)  #=> [2, 3]
 */
static mrb_value
mrb_pack_unpack(mrb_state *mrb, mrb_value str)
{
  return pack_unpack(mrb, str, FALSE);
}

/*
 * call-seq:
 *   string.unpack1(template, offset: 0) -> object
 *
 * Unpacks the first value from string according to the template string.
 * This is equivalent to string.unpack(template)[0] but more efficient
 * when only the first value is needed.
 *
 *   "\x01\x02\x03".unpack1("C")      #=> 1
 *   "\x01\x00\x02\x00".unpack1("S")  #=> 1 (little endian)
 *   "hello     ".unpack1("A10")      #=> "hello"
 */
static mrb_value
mrb_pack_unpack1(mrb_state *mrb, mrb_value str)
{
  return pack_unpack(mrb, str, TRUE);
}

void
mrb_mruby_pack_gem_init(mrb_state *mrb)
{
  mrb_define_method_id(mrb, mrb->array_class, MRB_SYM(pack), mrb_pack_pack, MRB_ARGS_REQ(1)|MRB_ARGS_KEY(1, 0));
  mrb_define_method_id(mrb, mrb->string_class, MRB_SYM(unpack), mrb_pack_unpack, MRB_ARGS_REQ(1)|MRB_ARGS_KEY(1, 0)|MRB_ARGS_BLOCK());
  mrb_define_method_id(mrb, mrb->string_class, MRB_SYM(unpack1), mrb_pack_unpack1, MRB_ARGS_REQ(1)|MRB_ARGS_KEY(1, 0));
}

void
mrb_mruby_pack_gem_final(mrb_state *mrb)
{
}
