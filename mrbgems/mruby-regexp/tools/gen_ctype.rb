# Generate the character type table the POSIX brackets read above ASCII, from
# the Unicode Character Database.
#
#   ruby mrbgems/mruby-regexp/tools/gen_ctype.rb mrbgems/mruby-regexp/src [UCDDIR]
#
# UCDDIR holds UnicodeData.txt, DerivedCoreProperties.txt and PropList.txt as
# published under https://www.unicode.org/Public/<version>/ucd/, and defaults
# to the copy tools/unicode/ucd.rb names, the same one the case table
# generators read. The files are not in the repository: they are read when the
# table is regenerated and nowhere else. Which characters each type holds is
# tools/unicode/ctype_data.rb's to say; this file only packs the answer.
#
# re_ctype.h holds, for every codepoint above ASCII, which of the types a
# POSIX bracket can name it belongs to, and is compiled only into a build that
# reads its strings as characters and classifies them by Unicode. ASCII is not
# in the table: the compiler sets those bits from a list of its own, which
# every build carries.
#
# The types are held together rather than one table each. Every codepoint has
# one set of answers, and only 11 distinct 11-bit sets occur above ASCII, so
# each run stores a 4-bit index instead of an 11-bit mask: 0..10 index
# re_ctype_masks[], 11 encodes alternating even=upper/odd=lower singletons,
# and 12 encodes even=lower/odd=upper singletons.
#
# Runs below U+20000 are split across 32 pages of 4,096 codepoints indexed by
# re_ctype_page[33], so each entry fits in 16 bits: ((cp & 0xfff) << 4) | idx.
# The few runs at or above U+20000 sit in re_ctype_runs32[] as (cp << 4) | idx.
#
# `cntrl` is not in the set. Above ASCII it is the C1 controls and nothing
# else, one range that a lookup answers from two numbers.

require_relative '../../../tools/unicode/ctype_data'

outdir = ARGV[0] or abort "usage: #{$0} OUTDIR [UCDDIR]"
data = Unicode::CtypeData.load(ARGV[1])
version = data.version

MIN_CP = 0x80
MAX_CP = 0x10FFFF
MASK_BITS = 11
IDX_BITS = 4
PAGE_SHIFT = 12
PAGE_SIZE = 1 << PAGE_SHIFT
PAGE_COUNT = 32
PAGED_END = PAGE_COUNT * PAGE_SIZE  # 0x20000
MAX_RUN32_START = (1 << (32 - IDX_BITS)) - 1

# ------------------------------------------------------------------- gather

# The types with a bit in the table, in bit order, and the one answered from a
# range. The order is what re_internal.h names the bits in; the header spells
# each so that a build in which the two disagree fails to compile.
names = data.types.keys
cntrl = names.delete('cntrl')
abort "expected cntrl among the types" unless cntrl
abort "#{names.size} types do not fit #{MASK_BITS} bits" if names.size > MASK_BITS
cntrl_lo, cntrl_hi = data.cntrl_range

# The mask of every codepoint above ASCII, then the runs it is constant over.
mask = Array.new(MAX_CP + 1, 0)
names.each_with_index do |name, bit|
  data.types[name].each do |lo, hi|
    ([lo, MIN_CP].max..hi).each { |cp| mask[cp] |= 1 << bit }
  end
end

bit_of = ->(n) { 1 << names.index(n) }
mask_upper = %w[alpha upper alnum word graph print].sum(&bit_of)
mask_lower = %w[alpha lower alnum word graph print].sum(&bit_of)

raw_runs = []   # [start, len, mask]
cp = MIN_CP
while cp <= MAX_CP
  m = mask[cp]
  j = cp + 1
  j += 1 while j <= MAX_CP && mask[j] == m
  raw_runs << [cp, j - cp, m]
  cp = j
end

masks = raw_runs.map { |_, _, m| m }.uniq.sort
alt_even_upper = masks.size      # 11 (odd:  ((cp ^ idx) & 1) == 1 when cp even)
alt_even_lower = masks.size + 1  # 12 (even: ((cp ^ idx) & 1) == 0 when cp even)
abort "#{masks.size} masks + 2 alt indices do not fit #{IDX_BITS} bits" if alt_even_lower >= (1 << IDX_BITS)
abort "alt_even_upper (#{alt_even_upper}) must be odd for parity decoding" unless alt_even_upper.odd?
mask_index = masks.each_with_index.to_h

# Collapse consecutive 1-codepoint runs alternating between mask_upper and
# mask_lower into a single alternating run keyed by absolute codepoint parity.
runs = []   # [start, end_cp, idx]
i = 0
while i < raw_runs.size
  start, len, m = raw_runs[i]
  if len == 1 && (m == mask_upper || m == mask_lower) &&
     i + 1 < raw_runs.size && raw_runs[i + 1][1] == 1 &&
     raw_runs[i + 1][2] == (m == mask_upper ? mask_lower : mask_upper)
    j = i + 2
    while j < raw_runs.size && raw_runs[j][1] == 1 &&
          raw_runs[j][2] == (raw_runs[j - 1][2] == mask_upper ? mask_lower : mask_upper)
      j += 1
    end
    even_is_upper = start.even? ? (m == mask_upper) : (m == mask_lower)
    idx = even_is_upper ? alt_even_upper : alt_even_lower
    runs << [start, start + (j - i) - 1, idx]
    i = j
  else
    runs << [start, start + len - 1, mask_index.fetch(m)]
    i += 1
  end
end

# Split runs < PAGED_END across PAGE_COUNT pages of PAGE_SIZE codepoints.
page_offsets = []
runs16 = []
PAGE_COUNT.times do |p|
  page_lo = p == 0 ? MIN_CP : (p << PAGE_SHIFT)
  page_hi = ((p + 1) << PAGE_SHIFT) - 1
  page_offsets << runs16.size
  runs.each do |r_lo, r_hi, idx|
    next if r_hi < page_lo
    break if r_lo > page_hi
    s = [r_lo, page_lo].max
    runs16 << (((s & (PAGE_SIZE - 1)) << IDX_BITS) | idx)
  end
end
page_offsets << runs16.size
abort "#{runs16.size} paged entries do not fit uint16_t" if runs16.size > 0xFFFF

# Runs at or above PAGED_END.
runs32 = []
runs.each do |r_lo, r_hi, idx|
  next if r_hi < PAGED_END
  s = [r_lo, PAGED_END].max
  abort "run at 0x%05X: start does not fit" % s if s > MAX_RUN32_START
  runs32 << [s, idx]
end

# What each type comes to above ASCII, for the header to say.
counts = names.map do |name|
  above = data.types[name].select { |_, hi| hi >= MIN_CP }
  cps = above.sum { |lo, hi| hi - [lo, MIN_CP].max + 1 }
  [name, above.size, cps]
end

# ------------------------------------------------------------------- emit

File.open(File.join(outdir, 're_ctype.h'), 'w') do |out|
  out.puts <<~HEAD
    /*
    ** re_ctype.h - which character types a codepoint above ASCII belongs to
    **
    ** Generated by mrbgems/mruby-regexp/tools/gen_ctype.rb from the Unicode
    ** #{version} character database. Do not edit by hand.
    **
    ** What [[:alpha:]] and the other POSIX brackets hold above ASCII. ASCII is
    ** not in the table: the compiler sets those bits from a list of its own.
    ** The types are as CRuby's regexp engine reads them: alpha, upper and
    ** lower are the derived properties Alphabetic, Uppercase and Lowercase,
    ** digit the decimal digits, word the letters, marks, decimal digits,
    ** connector punctuation and the two joiners U+200C and U+200D, punct the
    ** punctuation categories, space the White_Space property, blank the space
    ** separators, graph everything but the spaces, controls, surrogates and
    ** unassigned, and print that plus the space separators.
    **
    ** See Copyright Notice in mruby.h
    */

    #ifndef MRB_RE_CTYPE_H
    #define MRB_RE_CTYPE_H

    /* The bit each type has in a mask, in the order re_internal.h assigns
       them; re_utf8.c checks that the two agree. */
  HEAD
  names.each_with_index do |name, bit|
    out.puts "#define RE_CTYPE_TABLE_#{name.upcase} 0x%03X" % (1 << bit)
  end
  out.puts <<~MID

    #define RE_CTYPE_MASK_BITS #{MASK_BITS}
    #define RE_CTYPE_MIN 0x#{'%04X' % MIN_CP}

    /* The C1 controls, which is what [[:cntrl:]] holds above ASCII. Not in the
       set: a lookup answers it from these two numbers instead. */
    #define RE_CTYPE_CNTRL_LO 0x#{'%04X' % cntrl_lo}
    #define RE_CTYPE_CNTRL_HI 0x#{'%04X' % cntrl_hi}

    /* Distinct 11-bit ctype masks occurring above ASCII, indexed by 0..#{masks.size - 1}.
       Indices #{alt_even_upper} and #{alt_even_lower} encode alternating upper/lower singleton runs
       decoded via ((cp ^ idx) & 1) ? RE_CTYPE_MASK_UPPER : RE_CTYPE_MASK_LOWER. */
    #define RE_CTYPE_MASK_COUNT #{masks.size}
    #define RE_CTYPE_IDX_BITS #{IDX_BITS}
    #define RE_CTYPE_IDX_MASK 0x#{'%X' % ((1 << IDX_BITS) - 1)}
    #define RE_CTYPE_IDX_ALT_EVEN_UPPER #{alt_even_upper}
    #define RE_CTYPE_IDX_ALT_EVEN_LOWER #{alt_even_lower}
    #define RE_CTYPE_MASK_UPPER 0x#{'%03X' % mask_upper}
    #define RE_CTYPE_MASK_LOWER 0x#{'%03X' % mask_lower}

    static const uint16_t re_ctype_masks[RE_CTYPE_MASK_COUNT] = {
  MID
  masks.each_with_index do |m, idx|
    desc = m == 0 ? "-" : names.each_index.select { |b| m[b] == 1 }.map { |b| names[b] }.join(" ")
    out.puts "  0x%03X,  /* %2d: %s */" % [m, idx, desc]
  end
  out.puts <<~MID
    };

    /* Runs below U+#{'%05X' % PAGED_END} are partitioned into #{PAGE_COUNT} pages of #{PAGE_SIZE} codepoints.
       re_ctype_page[p]..re_ctype_page[p+1] bounds page p's entries in
       re_ctype_runs16[], each packed as ((cp & 0xfff) << #{IDX_BITS}) | idx. */
    #define RE_CTYPE_PAGE_SHIFT #{PAGE_SHIFT}
    #define RE_CTYPE_PAGE_MASK 0x#{'%03X' % (PAGE_SIZE - 1)}
    #define RE_CTYPE_PAGED_END 0x#{'%05X' % PAGED_END}

    static const uint16_t re_ctype_page[#{page_offsets.size}] = {
  MID
  page_offsets.each_slice(11) { |s| out.puts "  " + s.map { |v| "%4d," % v }.join(" ") }
  out.puts <<~MID
    };

    static const uint16_t re_ctype_runs16[] = {
  MID
  runs16.each_slice(8) { |s| out.puts "  " + s.map { |v| "0x%04X," % v }.join(" ") }
  out.puts <<~MID
    };

    /* Runs at or above U+#{'%05X' % PAGED_END}, packed as (cp << #{IDX_BITS}) | idx. */
    static const uint32_t re_ctype_runs32[] = {
  MID
  runs32.each do |s, idx|
    out.puts "  0x%08X,  /* U+%05X idx=%u */" % [(s << IDX_BITS) | idx, s, idx]
  end
  out.puts <<~TAIL
    };
    #define RE_CTYPE_RUNS32_COUNT (sizeof(re_ctype_runs32) / sizeof(re_ctype_runs32[0]))

  TAIL
  total_bytes = masks.size * 2 + page_offsets.size * 2 + runs16.size * 2 + runs32.size * 4
  out.puts "/* #{runs16.size} paged runs + #{runs32.size} high runs (#{total_bytes} bytes). Above ASCII each type holds:"
  counts.each do |name, nranges, cps|
    out.puts "     %-6s %7d codepoints in %4d ranges" % [name, cps, nranges]
  end
  out.puts "   and cntrl the #{cntrl_hi - cntrl_lo + 1} of U+#{'%04X' % cntrl_lo} to U+#{'%04X' % cntrl_hi}. */"
  out.puts
  out.puts "#endif /* MRB_RE_CTYPE_H */"
end

total_bytes = masks.size * 2 + page_offsets.size * 2 + runs16.size * 2 + runs32.size * 4
$stderr.puts "wrote #{File.join(outdir, 're_ctype.h')}: #{runs16.size} paged + #{runs32.size} high runs, #{total_bytes} bytes"
