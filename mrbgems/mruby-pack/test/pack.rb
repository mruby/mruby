PACK_IS_LITTLE_ENDIAN = "\x01\00".unpack('S')[0] == 0x01

def assert_pack tmpl, packed, unpacked
  t = tmpl.inspect
  assert "assert_pack" do
    assert_equal packed, unpacked.pack(tmpl), "#{unpacked.inspect}.pack(#{t})"
    assert_equal unpacked, packed.unpack(tmpl), "#{packed.inspect}.unpack(#{t})"
  end
end

# pack & unpack 'm' (base64)
assert('pack("m")') do
  assert_pack "m", "", [""]
  assert_pack "m", "AA==\n", ["\0"]
  assert_pack "m", "AAA=\n", ["\0\0"]
  assert_pack "m", "AAAA\n", ["\0\0\0"]
  assert_pack "m", "YWJjZGVmZ2hpamtsbW5vcHFyc3R1dnd4eXpBQkNERUZHSElKS0xNTk9QUVJT\nVFVWV1hZWg==\n", ["abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"]

  ary = ["abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"]
  assert_equal ary, "YWJjZGVmZ2hpamtsbW5vcHFyc3R1dnd4eXpBQkNERUZHSElKS0xNTk9QUVJT\nVFVWV1hZWg==\n".unpack("m")
  assert_equal ary, "YWJjZGVmZ2hpamtsbW5vcHFyc3R1dnd4eXpBQkNERUZHSElKS0xNTk9QUVJTVFVWV1hZWg==\n".unpack("m")

  assert_equal "QQ==\n", ["A", "B"].pack("m50")
  assert_equal ["A"], "QQ==\n".unpack("m50")
  assert_equal "YWFh\nYWFh\n", ["aaaaaa"].pack("m3")
  assert_equal "YWFh\nYWFh\nYQ==\n", ["aaaaaaa"].pack("m3")
  assert_equal "YWFh" * 15 + "\n", ["a" * 45].pack("m")
  assert_equal "QQ==Qg==", ["A", "B"].pack("m0 m0")
  assert_equal ["A", "B"], "QQ==Qg==".unpack("m10 m10")
  assert_pack "m0", "YWJjZGVmZ2hpamtsbW5vcHFyc3R1dnd4eXpBQkNERUZHSElKS0xNTk9QUVJTVFVWV1hZWg==", ["abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"]
end

assert('unpack("m0") takes only strict base64') do
  assert_equal [""], "".unpack("m0")
  assert_equal ["abc"], "YWJj".unpack("m0")
  assert_equal ["ab"], "YWI=".unpack("m0")
  assert_equal ["a"], "YQ==".unpack("m0")
  ["YWJj\n", "YW Jj", "-_-_",         # not in the alphabet
   "Y", "YQ", "YQ=", "YWI", "YWJjZA",  # not padded
   "====", "Y===", "YQ=a", "YQ==YQ==", "YWI=YWI=",
   "YR==", "YWJ="                      # bits past the last byte
  ].each do |s|
    assert_raise_with_message(ArgumentError, "invalid base64", s) { s.unpack("m0") }
    assert_raise(ArgumentError) { s.unpack1("m0") }
  end
end

assert('unpack("m") with padding out of place') do
  # skipped where no byte is complete yet, and the end anywhere else
  assert_equal [""], "====".unpack("m")
  assert_equal ["abc"], "=YWJj".unpack("m")
  assert_equal ["abc"], "Y=WJj".unpack("m")
  assert_equal ["a"], "YQ=YWJj".unpack("m")
  assert_equal ["a", "b"], "YQ==Yg==".unpack("m m")
end

# unpack 'm' without padding (unpadded tail groups)
assert('unpack("m") unpadded base64') do
  # negative controls (already correct)
  assert_equal ["abcd"], "YWJjZA==".unpack("m")
  assert_equal ["abc"], "YWJj".unpack("m")

  # final group 2/3 chars without '=' padding
  assert_equal ["a"], "YQ".unpack("m")
  assert_equal ["a"], "YQ=".unpack("m")
  assert_equal ["ab"], "YWI".unpack("m")
  assert_equal ["abcd"], "YWJjZA".unpack("m")
  assert_equal ["abcde"], "YWJjZGU".unpack("m")

  # whitespace / newlines in or after input
  assert_equal ["abcd"], "YWJj ZA".unpack("m")
  assert_equal ["abcd"], "YWJj\nZA".unpack("m")
  assert_equal ["abcd"], "YWJjZA\n".unpack("m")

  # single char, empty, all whitespace
  assert_equal [""], "Y".unpack("m")
  assert_equal [""], "".unpack("m")
  assert_equal [""], " \n\t".unpack("m")

  # multi-field templates (same consume/position semantics as CRuby 3.3)
  assert_equal ["a\x06\x10", ""], "YQYQ".unpack("m m")
  assert_equal ["ab\x18", ""], "YWIYQ".unpack("m a*")

  # round-trip: pack without padding then unpack
  21.times do |n|
    bytes = (0...n).map { |i| (i * 7 + 13) & 0xff }.pack("C*")
    b64 = [bytes].pack("m0").gsub("=", "")
    assert_equal bytes, b64.unpack1("m")
  end
end

# pack & unpack 'M' (Quoted-printable)
assert('pack("M")') do
  assert_pack "M", "123=\n", ["123"]
  assert_pack "M", "=3D\n", ["=\n"]
  assert_pack "M", "=E3=81=82=\n", ["あ"]

  assert_equal ["123"], "123=\n".unpack("M")
  assert_equal ["=\n"], "=3D\n".unpack("M")
  assert_equal ["あ"], "=E3=81=82=\n".unpack("M")
end

assert('pack("M") writes any object as its to_s') do
  assert_equal "12=\n", [12].pack("M")
  assert_equal "sym=\n", [:sym].pack("M")
  assert_equal "", [nil].pack("M")
end

assert('pack takes nil as an empty string') do
  assert_equal "\0\0\0", [nil].pack("a3")
  assert_equal "   ", [nil].pack("A3")
  assert_equal "\0", [nil].pack("Z*")
  assert_equal "\0\0", [nil].pack("H4")
  assert_equal "\0\0", [nil].pack("h4")
  assert_equal "", [nil].pack("B*")
  assert_equal "", [nil].pack("b*")
  assert_equal "ab\0\0cd", ["ab", nil, "cd"].pack("a2a2a2")
  assert_raise(TypeError) { [nil].pack("m") }
  assert_raise(TypeError) { [nil].pack("u") }
end

assert('pack refuses an object that is neither a string nor nil') do
  assert_raise(TypeError) { [1].pack("a") }
  assert_raise(TypeError) { [:a].pack("H*") }
  assert_raise(TypeError) { [1].pack("m") }
end

assert('unpack("M") keeps the input from an = that starts no escape') do
  # decoding stops there, as in CRuby, but the rest is not dropped
  assert_equal ["abcd=zz=41"], "abc=\r\nd=zz=41".unpack("M")
  assert_equal ["x="], "x=".unpack("M")
  assert_equal ["a=4"], "a=4".unpack("M")
  assert_equal ["A=4g"], "=41=4g".unpack("M")
  assert_equal ["a=\r"], "a=\r".unpack("M")
end

assert('unpack("u") leaves what follows the lines') do
  assert_equal ["hey", "rest"], "#:&5Y\nrest".unpack("ua*")
  assert_equal ["heyhey", "rest"], "#:&5Y\r\n#:&5Y\nrest".unpack("ua*")
  assert_equal ["hey", "rest"], "#:&5Y+\nrest".unpack("ua*")   # a checksum
  assert_equal ["hey", "\nrest"], "#:&5Y\n\nrest".unpack("ua*")
  assert_equal ["", "haunboc"], "haunboc".unpack("ua*")
  assert_equal ["", ""], "".unpack("ua*")
  # a line of no bytes
  assert_equal ["", "rest"], "`\nrest".unpack("ua*")

  # what a line is short of is zero, and it is no more than the input has room for
  assert_equal ["h`\0", "rest"], "#:&\nrest".unpack("ua*")
  assert_equal ["hey\0\0\0\0", "rest"], "M:&5Y\nrest".unpack("ua*")
end

# pack & unpack 'u' (UU-encode)
assert('pack("u")') do
  # Basic string test with known good values
  assert_pack "u", "-2&5L;&\\L(%=O<FQD(0``\n", ["Hello, World!"]

  # Empty string test
  assert_pack "u", "", [""]

  # Binary data test with known good values
  assert_pack "u", "%``$\"`_\\`\n", ["\x00\x01\x02\x03\xFF"]

  # Single character test with corrected value
  assert_pack "u", "!00``\n", ["A"]

  # Test with different line lengths
  short_data = "ABCD"
  assert_equal [short_data], [short_data].pack("u").unpack("u")

  # Test longer data (will span multiple lines)
  long_data = "A" * 50
  packed_long = [long_data].pack("u")
  assert_equal [long_data], packed_long.unpack("u")

  # Huge explicit line length must not overflow the buffer size calculation
  assert_equal ["ab"].pack("u"), ["ab"].pack("u2147483647")
  assert_equal ["ab"], ["ab"].pack("x124u2147483647")[124..-1].unpack("u")

  # The leading length character holds six bits, so a line carries at most 63
  # bytes; encoding works on whole 3-byte groups, so the length rounds down to
  # a multiple of 3. Under 3 it falls back to the default 45.
  data = "abcdefghij" * 12
  line_length = ->(n) { [data].pack("u#{n}").getbyte(0) - 32 }
  assert_equal 45, line_length.call(0)
  assert_equal 45, line_length.call(2)
  assert_equal 3, line_length.call(3)
  assert_equal 42, line_length.call(44)
  assert_equal 45, line_length.call(45)
  assert_equal 45, line_length.call(47)
  assert_equal 63, line_length.call(63)
  assert_equal 63, line_length.call(64)
  assert_equal 63, line_length.call(1000)

  # every line length must survive a round trip
  (0..70).each do |n|
    assert_equal [data], [data].pack("u#{n}").unpack("u"), "round trip failed for u#{n}"
  end

  # Encoding a single string must not append a spurious zero-length line;
  # the result is a plain sequence of data lines, matching Ruby's Array#pack.
  assert_equal "$=&5S=```\n", ["test"].pack("u")

  # Multiple 'u' directives must not interleave terminator lines between
  # elements, so the combined stream stays a clean list of data lines.
  assert_equal "\"86(`\n\"8V0`\n", ["ab", "cd"].pack("uu")
end

# pack & unpack 'B'/'b'
assert('pack("B/b")') do
  assert_pack "b*", "\xFF\x00", ["1111111100000000"]
  assert_pack "b*", "\x01\x02", ["1000000001000000"]
  assert_pack "b3", "\x01", ["100"]

  assert_pack "B*", "\xFF\x00", ["1111111100000000"]
  assert_pack "B*", "\x01\x02", ["0000000100000010"]
end

# pack & unpack 'H'
assert('pack("H")') do
  assert_pack "H*", "01", ["3031"]
  assert_pack "H*", "\020", ["10"]
end

assert('pack("H/h") with characters that are not digits') do
  assert_equal "\x03", ["gz"].pack("H*")
  # "-" is 13 and ":" is 10, and the digits after them are kept
  assert_equal "\xd1\xa2", ["-1:2"].pack("H*")
  assert_equal "\x1d\x2a", ["-1:2"].pack("h*")
end

assert('pack("H") with a count past the end of the string') do
  assert_equal "\x61\x60\0\0", ["616"].pack("H8")
  assert_equal "\x16\x06\0", ["616"].pack("h5")
  assert_equal "\x10\0\x20\0", ["1", "2"].pack("H4H4")
  assert_equal "\0", [""].pack("H")
  assert_equal "\x60", ["616"].pack("H")
  assert_equal "\x61\x60", ["616"].pack("H*")
  # over what was there before X
  assert_equal "\x01\x10\0", [1, 2, 3, "1"].pack("CCCX2H4")
end

assert('pack("C")') do
  assert_pack "C*", "\x00\x01\x7F\x80\xFF", [0, 1, 127, 128, 255]
end

assert('pack("a")') do
  assert_equal "a", ["abc"].pack("a")
  assert_equal "abc", ["abc"].pack("a*")
  assert_equal "abc\0", ["abc"].pack("a4")

  assert_equal ["abc\0"], "abc\0".unpack("a4")
  assert_equal ["abc "], "abc ".unpack("a4")
end

assert('pack("A")') do
  assert_equal "a", ["abc"].pack("A")
  assert_equal "abc", ["abc"].pack("A*")
  assert_equal "abc ", ["abc"].pack("A4")

  assert_equal ["abc"], "abc\0".unpack("A4")
  assert_equal ["abc"], "abc ".unpack("A4")
  assert_equal ["abc"], "abc \0 ".unpack("A*")
end

assert('unpack("A") keeps whitespace other than spaces') do
  ["\t", "\n", "\v", "\f", "\r"].each do |c|
    assert_equal ["abc" + c], ("abc" + c).unpack("A*")
    assert_equal ["abc" + c, "d"], ("abc" + c + " d").unpack("A5A")
  end
end

assert('pack with too few arguments') do
  ["C", "nn", "N2", "UU", "w2", "aa", "BB", "HH", "mm"].each do |t|
    args = ["aa", "BB", "HH", "mm"].include?(t) ? ["41"] : [1]
    args = [] if t.size == 1
    assert_raise_with_message(ArgumentError, "too few arguments", t) { args.pack(t) }
  end
  assert_equal "", [].pack("C*n0")
  assert_equal "\x01", [1].pack("CC0C*")
end

assert('pack("B0") and pack("H0") consume an argument') do
  ["B0", "b0", "H0", "h0"].each do |t|
    assert_equal "\x05", ["1", 5].pack(t + "C")
  end
end

assert('pack("B/b") uses each source byte low bit') do
  assert_equal [1], ["a"].pack("b*").unpack("C*")
  assert_equal [128], ["a"].pack("B*").unpack("C*")
  assert_equal [5], ["abc"].pack("b*").unpack("C*")
end

assert('pack("B/b") pads a short source to the requested count') do
  assert_equal "\0", [""].pack("B")
  assert_equal "\0\0", [""].pack("b3")
  assert_equal "\x80" + "\0" * 8, ["1"].pack("B16")
end

assert('unpack position directives with * use the remaining byte count') do
  assert_equal [nil], "abcdef".unpack("@*C")
  assert_equal [97, 102], "abcdef".unpack("C@*C")
  assert_equal [97, nil], "abcdef".unpack("Cx*C")
  assert_equal [97, 98, 99, 100, 99], "abcdef".unpack("CCCCX*C")
  assert_raise(ArgumentError) { "abcdef".unpack("X*C") }
end

assert('unpack("@") without a count goes to the beginning') do
  assert_equal [97, 97, 98], "abc".unpack("C @ C2")
  assert_equal 97, "abc".unpack1("x2 @ C")
  assert_equal [], "".unpack("@")
  assert_equal [97, 98], "abc".unpack("C @1 C")

  # pack takes it for @1
  assert_equal "\x00\x01", [1].pack("@C")
end

assert('pack/unpack native long modifiers on LP64') do
  skip unless [0].pack("j").bytesize == 8
  skip if MRUBY_PLATFORM.include?("mingw") || MRUBY_PLATFORM.include?("mswin") ||
          MRUBY_PLATFORM.include?("windows") || MRUBY_PLATFORM.include?("wasm")

  ["L_", "L!", "l_", "l!"].each do |t|
    assert_equal 8, [0].pack(t).bytesize, t
  end
  assert_equal [-1], ([0xff] * 8).pack("C*").unpack("l!")
end

# regression tests
assert('issue #1') do
  assert_equal "\000\001\000\002", [1, 2].pack("nn")
end

assert 'pack an integer directive with a Float that is not finite' do
  skip unless Object.const_defined?(:Float)
  %w[C s L q n V U w].each do |d|
    assert_raise_with_message(FloatDomainError, "NaN", d) { [Float::NAN].pack(d) }
    assert_raise_with_message(FloatDomainError, "Infinity", d) { [Float::INFINITY].pack(d) }
  end
end

assert 'pack float' do
  skip unless Object.const_defined?(:Float)
  assert_pack 'e', "\x00\x00@@", [3.0]
  assert_pack 'g', "@@\x00\x00", [3.0]

  if PACK_IS_LITTLE_ENDIAN
    assert_pack 'f', "\x00\x00@@", [3.0]
    assert_pack 'F', "\x00\x00@@", [3.0]
  else
    assert_pack 'f', "@@\x00\x00", [3.0]
    assert_pack 'F', "@@\x00\x00", [3.0]
  end
end

assert 'pack double' do
  skip unless Object.const_defined?(:Float)
  assert_pack 'E', "\x00\x00\x00\x00\x00\x00\b@", [3.0]
  assert_pack 'G', "@\b\x00\x00\x00\x00\x00\x00", [3.0]

  if PACK_IS_LITTLE_ENDIAN
    assert_pack 'd', "\x00\x00\x00\x00\x00\x00\b@", [3.0]
    assert_pack 'D', "\x00\x00\x00\x00\x00\x00\b@", [3.0]
  else
    assert_pack 'd', "@\b\x00\x00\x00\x00\x00\x00", [3.0]
    assert_pack 'D', "@\b\x00\x00\x00\x00\x00\x00", [3.0]
  end
end

assert 'unpack a NaN that signals' do
  skip unless Object.const_defined?(:Float)
  # A NaN that signals has every bit it is set in the low payload, which is
  # where a build that keeps no object for a NaN writes what tells one from
  # another. Reading one back has to leave a NaN rather than the infinity an
  # empty payload under that exponent would be, and two reads have to leave
  # two objects, as they do for a NaN made any other way.
  s = "\x01\x00\x00\x00\x00\x00\xf0\x7f"
  a = s.unpack1("E")
  b = s.unpack1("E")

  assert_predicate(a, :nan?)
  assert_predicate(b, :nan?)
  assert_false(a.equal?(b))
end

assert 'pack/unpack "i"' do
  int_size = [0].pack('i').size
  raise "pack('i').size is too small (#{int_size})" if int_size < 2

  if PACK_IS_LITTLE_ENDIAN
    str = "\xC7\xCF" + "\xFF" * (int_size-2)
  else
    str = "\xFF" * (int_size-2) + "\xCF\xC7"
  end
  assert_pack 'i', str, [-12345]
end

assert 'pack/unpack "I"' do
  uint_size = [0].pack('I').size
  raise "pack('I').size is too small (#{uint_size})" if uint_size < 2

  if PACK_IS_LITTLE_ENDIAN
    str = "\x39\x30" + "\0" * (uint_size-2)
  else
    str = "\0" * (uint_size-2) + "\x30\x39"
  end
  assert_pack 'I', str, [12345]
end

assert 'pack/unpack "w"' do
  for x in [0,1,127,128,16383,16384,65535,65536]
    assert_equal [x], [x].pack("w").unpack("w")
  end
end

assert 'pack("w") of a value past 2**28' do
  # The byte count comes from masking the value with ~((1 << (7 * i)) - 1),
  # and the shift has to happen in mrb_int: where it happened in a `long`,
  # an LLP64 build shifted past the width of the type and answered four
  # bytes of the low 28 bits for everything from 2**28 up.
  assert_equal [0xff, 0xff, 0xff, 0x7f], [(1 << 28) - 1].pack("w").unpack("C*")
  assert_equal [0x81, 0x80, 0x80, 0x80, 0x00], [1 << 28].pack("w").unpack("C*")
  assert_equal [1 << 28], [1 << 28].pack("w").unpack("w")
  assert_equal [(1 << 28) + 1], [(1 << 28) + 1].pack("w").unpack("w")

  # 2**35 is a plain mrb_int only where mrb_int is 64 bits; it is built at run
  # time so the literal does not stop this file from compiling on MRB_INT32,
  # and "w" refuses the big integer it is there.
  shift = 35
  big = begin
    v = 1 << shift
    [v].pack("w")
    v
  rescue RangeError
    nil
  end
  if big
    assert_equal 6, [big].pack("w").bytesize
    assert_equal [big], [big].pack("w").unpack("w")
  end
end

assert 'pack/unpack "U"' do
  assert_equal [], "".unpack("U")
  assert_equal [], "".unpack("U*")
  assert_equal [65, 66], "ABC".unpack("U2")
  assert_equal [12371, 12435, 12395, 12385, 12399, 19990, 30028], "こんにちは世界".unpack("U*")

  assert_raise(ArgumentError) { [].pack("U") }
  assert_equal "", [].pack("U*")
  assert_equal "AB", [65, 66, 67].pack("U2")
  assert_equal "こんにちは世界", [12371, 12435, 12395, 12385, 12399, 19990, 30028].pack("U*")

  assert_equal "\000", [0].pack("U")

  assert_raise(RangeError) { [-0x40000000].pack("U") }
  assert_raise(RangeError) { [-1].pack("U") }
end

assert 'pack("U") with a value past U+10FFFF' do
  # CRuby writes every value up to 0x7FFFFFFF, over up to six bytes, and
  # unpack("U") reads each of them back.
  [
    [0x10FFFF,   [0xF4, 0x8F, 0xBF, 0xBF]],
    [0x110000,   [0xF4, 0x90, 0x80, 0x80]],
    [0x1FFFFF,   [0xF7, 0xBF, 0xBF, 0xBF]],
    [0x200000,   [0xF8, 0x88, 0x80, 0x80, 0x80]],
    [0x3FFFFFF,  [0xFB, 0xBF, 0xBF, 0xBF, 0xBF]],
    [0x4000000,  [0xFC, 0x84, 0x80, 0x80, 0x80, 0x80]],
    [0x40000000, [0xFD, 0x80, 0x80, 0x80, 0x80, 0x80]],
    [0x7FFFFFFF, [0xFD, 0xBF, 0xBF, 0xBF, 0xBF, 0xBF]],
  ].each do |v, bytes|
    assert_equal bytes, [v].pack("U").unpack("C*"), v.to_s(16)
    assert_equal [v], [v].pack("U").unpack("U"), v.to_s(16)
  end
  # 0x7FFFFFFF + 1 is added at run time, since the literal does not fit
  # MRB_INT32 without bigint. The encoder's bound sees it only where it is an
  # mrb_int; a big integer is refused while the element is converted.
  top = 0x7FFFFFFF
  above = nil
  wide = begin
    above = top + 1  # RangeError where mrb_int is 32 bits and bigint is absent
    [][above]        # nil for an mrb_int index, RangeError for a big integer
    true
  rescue RangeError
    false
  end
  assert_raise(RangeError) { [above].pack("U") } if wide

  # A value that would land inside the Unicode range if it were truncated to
  # 32 bits must not come out as the character it truncates to.
  # The shift width comes from a variable because `1 << 32` written out is
  # constant folded, and the fold fails while this file is compiled on
  # MRB_INT32 without bigint, dropping every test in it.
  shift = 32
  wrapping = nil
  wide = begin
    wrapping = (1 << shift) + 0x41  # RangeError where mrb_int is 32 bits and bigint is absent
    [][wrapping]                    # nil for an mrb_int index, RangeError for a big integer
    true
  rescue RangeError
    false
  end
  # A big integer is not an mrb_int either: `pack` refuses it while converting
  # the element, so the encoder never sees the value and the truncation this
  # guards against never runs.
  assert_raise(RangeError) { [wrapping].pack("U") } if wide
end

assert 'pack("U") with a UTF-16 surrogate' do
  # A surrogate has a spelling here even though it is not a character: CRuby
  # writes these three bytes too, and refuses the value in Integer#chr rather
  # than here. unpack("U") reads them back, so the two stay a pair whatever
  # the character scanner makes of the bytes.
  assert_equal [0xED, 0xA0, 0x80], [0xD800].pack("U").unpack("C*")
  assert_equal [0xED, 0xBF, 0xBF], [0xDFFF].pack("U").unpack("C*")
  assert_equal [0xD800], [0xD800].pack("U").unpack("U*")
  assert_equal [0xED, 0x9F, 0xBF], [0xD7FF].pack("U").unpack("C*")
  assert_equal [0xEE, 0x80, 0x80], [0xE000].pack("U").unpack("C*")
end

assert 'unpack("U") over every lead byte' do
  # Every lead byte followed by up to five continuation bytes, once with the
  # lowest continuation byte and once with the highest, so that every boundary
  # has a sequence on each side of it: a shorter spelling (C0, C1, E0 80,
  # F0 80, F8 80, FC 80), a surrogate (ED A0 and above), U+10FFFF (F4 90 and
  # above, F5 to F7), and the five and six byte lengths (F8 to FD). A shorter
  # spelling of a value is "redundant" and everything else short of a
  # character is "malformed", which is how CRuby tells the two apart, and
  # a value past U+10FFFF is read up to 0x7FFFFFFF, as CRuby reads it. The
  # next test holds the sequences right on either side of each bound on the
  # second byte.
  min = [0, 128, 2048, 65536, 2097152, 67108864]
  claim = ->(c) {
    if c < 0x80 then 1 elsif c < 0xC0 then 0 elsif c < 0xE0 then 2
    elsif c < 0xF0 then 3 elsif c < 0xF8 then 4 elsif c < 0xFC then 5
    elsif c < 0xFE then 6 else 0 end
  }
  # the fillers are continuation bytes, so only the count and the value can
  # fall short
  expected = ->(bytes) {
    c = bytes[0]
    n = claim.call(c)
    next [c] if n == 1
    next :malformed if n == 0 || bytes.size < n
    v = c & (0x7F >> n)
    (1...n).each {|k| v = (v << 6) | (bytes[k] & 0x3F) }
    next :redundant if v < min[n - 1]
    [v]
  }
  0.upto(255) do |c|
    [0x80, 0xBF].each do |f|
      0.upto(5) do |k|
        bytes = [c] + [f] * k
        got = begin
          bytes.pack("C*").unpack("U")
        rescue ArgumentError => e
          e.message.split(" ").first.to_sym
        end
        assert_equal expected.call(bytes), got, bytes.inspect
      end
    end
  end
end

assert 'unpack("U") on either side of each bound on the second byte' do
  read = ->(s) {
    begin
      s.unpack("U")
    rescue ArgumentError => e
      e.message.split(" ").first.to_sym
    end
  }
  # Each pair differs in the byte after the lead alone, one step across the
  # floor of three to six bytes, the surrogates and U+10FFFF.
  [
    ["\xE0\x9F\xBF", :redundant],             ["\xE0\xA0\x80", [0x800]],
    ["\xED\x9F\xBF", [0xD7FF]],               ["\xED\xA0\x80", [0xD800]],
    ["\xF0\x8F\xBF\xBF", :redundant],         ["\xF0\x90\x80\x80", [0x10000]],
    ["\xF4\x8F\xBF\xBF", [0x10FFFF]],         ["\xF4\x90\x80\x80", [0x110000]],
    ["\xF8\x87\xBF\xBF\xBF", :redundant],     ["\xF8\x88\x80\x80\x80", [0x200000]],
    ["\xFC\x83\xBF\xBF\xBF\xBF", :redundant], ["\xFC\x84\x80\x80\x80\x80", [0x4000000]],
  ].each do |s, v|
    assert_equal v, read.call(s), s.inspect
  end
  # A second byte below the floor says "redundant" only once every byte the
  # lead claims has continued it, as CRuby checks them.
  ["\xE0\x80\x41", "\xF0\x80\x80\x41", "\xF8\x80\x80\x80\x41", "\xFC\x80\x80\x80\x80\x41"].each do |s|
    assert_equal :malformed, read.call(s), s.inspect
  end
end

assert 'unpack("U") of a sequence cut short' do
  # CRuby says how many bytes the lead byte claims and how many are left.
  assert_raise_with_message(ArgumentError, "malformed UTF-8 character (expected 3 bytes, given 2 bytes)") {
    "a\xE3\x81".unpack("U*")
  }
  assert_raise_with_message(ArgumentError, "malformed UTF-8 character (expected 6 bytes, given 1 bytes)") {
    "\xFD".unpack("U")
  }
  assert_raise_with_message(ArgumentError, "malformed UTF-8 character") { "\xE3\x41\x81".unpack("U") }
end

assert 'unpack1' do
  d = 1234
  assert_equal(d, [d].pack("i").unpack1("i"))
  d = "foobar"
  assert_equal(d, [d].pack("a*").unpack1("a*"))
  assert_equal(d, [d].pack("A*").unpack1("A*"))
  assert_equal(d, [d].pack("Z*").unpack1("Z*"))
  assert_equal(d, [d].pack("m").unpack1("m"))
  assert_equal(d, [d].pack("M").unpack1("M"))
  d = "10010101"
  assert_equal(d, [d].pack("b*").unpack1("b*"))
  d = "f00b00"
  assert_equal(d, [d].pack("h*").unpack1("h*"))
end

assert 'unpack1 reads no further than its first value' do
  # As in CRuby, what follows the first value is not read, so it cannot
  # raise, and a directive short of bytes gives no nil to answer with.
  assert_equal 97, "a\xFF".unpack1("CU")
  assert_equal 97, "a".unpack1("Cx2")
  assert_equal 97, "a\xFF".unpack1("U*")
  assert_equal 97, "a".unpack1("nC")
  assert_equal "", "".unpack1("Ca")
  assert_nil "".unpack1("CC")
  # what comes before the first value is still read
  assert_raise(ArgumentError) { "\x01".unpack1("x2C") }
  assert_raise(ArgumentError) { "\xFF".unpack1("UC") }
end

assert 'unpack of a fixed size directive past the end' do
  # CRuby answers nil for each element a count asks for that the bytes left
  # cannot fill, whether a piece of one is left or nothing is, and none for
  # `*`. The position stays where the bytes ran short.
  assert_equal [97, nil], "a".unpack("CC")
  assert_equal [nil], "".unpack("C")
  assert_equal [nil, nil], "".unpack("C2")
  assert_equal [24930, nil], "abc".unpack("n2")
  assert_equal [97], "a".unpack("C*")
  assert_equal [24930], "abc".unpack("n*")
  assert_equal [97, nil, nil], "a".unpack("CnC")
  assert_equal [nil, 97], "a".unpack("nC")
  assert_equal [nil], "".unpack("e") if Object.const_defined?(:Float)
  # a directive without a fixed size answers nothing past the end
  assert_equal [], "".unpack("U")
  assert_equal [], "".unpack("w")
  assert_equal [""], "".unpack("a")
end

assert 'pack and unpack of an unsigned value past mrb_int' do
  # 0x83AA7E80 (the NTP epoch offset) is formed at run time: the literal does
  # not fit MRB_INT32 without bigint and would stop this file from compiling.
  # With bigint it is a big integer there, and a plain mrb_int on MRB_INT64.
  hi = 0x83AA
  value = begin
    (hi << 16) | 0x7E80  # RangeError where mrb_int is 32 bits and bigint is absent
  rescue RangeError
    nil
  end
  if value
    assert_equal [0x83, 0xAA, 0x7E, 0x80], [value].pack("N").unpack("C*")
    assert_equal [0x80, 0x7E, 0xAA, 0x83], [value].pack("V").unpack("C*")
    assert_equal [value], "\x83\xAA\x7E\x80".unpack("N")
    assert_equal [value], "\x80\x7E\xAA\x83".unpack("V")
    assert_equal [value], [value].pack("Q").unpack("Q")
    # the low bits are kept, as CRuby keeps them, for a value past the directive
    shift = 32
    assert_equal [0x41], [(1 << shift) + 0x41].pack("N").unpack("N")
    assert_equal [0x7E80], [value].pack("n").unpack("n")
  else
    assert_raise(RangeError) { "\x83\xAA\x7E\x80".unpack("N") }
  end
  # 2**64 - 1 exists only with bigint, whatever the width of mrb_int
  shift = 64
  top = begin
    (1 << shift) - 1
  rescue RangeError
    nil
  end
  if top
    assert_equal [0xFF] * 8, [top].pack("Q").unpack("C*")
    assert_equal [top], ("\xFF" * 8).unpack("Q")
    assert_equal [-1], ("\xFF" * 8).unpack("q")
    # past 64 bits the low bits are kept, two's complement for a negative value
    assert_equal "A", [top + 66].pack("C")
    assert_equal [-1], [-top - 2].pack("q").unpack("q")
    # one big integer per element over a "*" count must not fill the GC arena
    assert_equal [top] * 128, ("\xFF" * 8 * 128).unpack("Q*")
    # nor one made from each Float element while it is converted
    if Object.const_defined?(:Float)
      assert_equal [0x80, 0, 0, 0] * 128, ([2147483648.0] * 128).pack("N*").unpack("C*")
    end
  end
end

# What unpack hands back for a, A, Z, m, M and u holds bytes, as CRuby's
# ASCII-8BIT strings do: an index counts bytes, even where the bytes would
# read as UTF-8 characters or as none.
assert('unpack gives bytes for a, A, Z, m, M and u') do
  bytes = "\xE3\x81\x82\xFFab"
  %w[a* A* Z*].each do |d|
    s = bytes.unpack1(d)
    assert_equal 6, s.size, d
    assert_equal "\xE3", s[0], d
  end
  m = [bytes].pack("m0").unpack1("m0")
  assert_equal 6, m.size
  assert_equal "\xFFab", m[3..]
  assert_equal 6, [bytes].pack("M").unpack1("M").size
  assert_equal 6, [bytes].pack("u").unpack1("u").size
  assert_equal "e38182", "\xE3\x81\x82".unpack1("H*")
end

assert('pack gives bytes unless only U, m, M and u are used') do
  assert_equal 2, [0xE3, 0x81].pack("C*").size
  assert_equal 3, ["\xE3\x81\x82"].pack("a*").size
  assert_equal 4, [0x3042, 0].pack("Ux").size
  if __ENCODING__ == "UTF-8"
    # U alone is text: a character each
    assert_equal 1, [0x3042].pack("U").size
    assert_equal 2, [0x3042, 0x3044].pack("U*").size
  end
end

assert 'unpack("w") of a number that the string cuts off' do
  assert_equal [], "\x81".unpack("w")
  assert_equal [129], "\x81\x01\x82".unpack("w*")
  assert_equal [5, nil], "\x05\x81".unpack("wwC")
  assert_nil "\x81".unpack1("w")
  # it ends at the end of the string
  assert_equal [1, 1], "\x01\x81\x81".unpack("wwX3w")
end

assert 'unpack("w") of five bytes' do
  # 2**28 takes five bytes, where a 32-bit mrb_int still holds it
  assert_equal [1 << 28], "\x81\x80\x80\x80\x00".unpack("w")
  assert_equal [0x7fffffff], "\x87\xff\xff\xff\x7f".unpack("w")
end

assert('Array#pack with buffer:') do
  buf = "ab".dup
  assert_same buf, [1, 2].pack('C*', buffer: buf)
  assert_equal "ab\x01\x02", buf
  assert_equal "\x01", [1].pack('C', buffer: nil)

  # longer than the room a result starts with
  buf = ''.dup
  100.times { |i| [i, i].pack('Nn', buffer: buf) }
  assert_equal 600, buf.bytesize
  assert_equal [99, 99], buf.unpack('Nn', offset: 594)

  # the string of the caller is not changed through a string that shares it
  long = 'x' * 100
  part = long[10, 60]
  assert_equal "xx\x01", [1].pack('X58C', buffer: part)
  assert_equal 'x' * 100, long

  assert_raise(TypeError) { [1].pack('C', buffer: 1) }
  assert_raise(FrozenError) { [1].pack('C', buffer: 'a'.freeze) }
  assert_raise(ArgumentError) { [1].pack('C', foo: 1) }
end

assert('Array#pack with buffer: and x, X and @') do
  {
    'x2C'   => "abcd\0\0\x07",
    'XC'    => "abc\x07",
    'X4C'   => "\x07",
    'CX3C'  => "ab\x08",
    'x2X3C' => "abc\x07",
    '@0C'   => "\x07",
    '@2C'   => "ab\x07",
    '@4C'   => "abcd\x07",
    '@6C'   => "abcd\0\0\x07",
    'C@2C'  => "ab\x08",
    'C@7C'  => "abcd\x07\0\0\x08",
    'X2@3C' => "ab\0\x07",
  }.each do |template, expected|
    assert_equal expected, [7, 8].pack(template, buffer: 'abcd'.dup), template
  end
  assert_raise(ArgumentError) { [].pack('X5', buffer: 'abcd'.dup) }
  assert_raise(ArgumentError) { [1].pack('CX6', buffer: 'abcd'.dup) }
end

assert('Array#pack with buffer: that the conversion of an element changes') do
  # what is left of the buffer stays before the result
  $pack_buffer = 'abcdef' * 20
  elem = Object.new
  def elem.to_s; $pack_buffer.replace('a'); 'b'; end
  assert_equal "ab=\n", [elem].pack('M', buffer: $pack_buffer)
  $pack_buffer = nil
end

assert('Array#pack with buffer: gives text if only U, m, M and u are used') do
  # the buffer is bytes, and stays so
  bytes = [0xE3, 0x81].pack('C*')
  assert_equal 5, [0xE3, 0x81, 0x82].pack('C*', buffer: bytes).size
  if __ENCODING__ == "UTF-8"
    # the buffer is text, and stays so
    assert_equal 2, [0xE3, 0x81, 0x82].pack('C*', buffer: 'a'.dup).size
    # bytes become text
    assert_equal 2, [0x3042].pack('U', buffer: [97].pack('C')).size
  end
end

assert('String#unpack and String#unpack1 with offset:') do
  assert_equal [98, 99, 100], 'abcd'.unpack('C*', offset: 1)
  assert_equal 'cd', 'abcd'.unpack1('a*', offset: 2)
  assert_equal [nil], 'abc'.unpack('C', offset: 3)
  assert_nil 'abc'.unpack1('C', offset: 3)

  # bytes, and not characters
  assert_equal [0x3044], "\xe3\x81\x82\xe3\x81\x84".unpack('U*', offset: 3)

  # from the end
  assert_equal [99], 'abc'.unpack('C', offset: -1)
  assert_equal 'abc', 'abc'.unpack1('a*', offset: -3)

  # @ is from the beginning of the string, and X can go before the offset
  assert_equal ['c'], 'abcdef'.unpack('@2a', offset: 1)
  assert_equal ['a'], 'abcdef'.unpack('Xa', offset: 1)

  assert_raise(ArgumentError) { 'abc'.unpack('C', offset: 4) }
  assert_raise(ArgumentError) { 'abc'.unpack1('C', offset: -4) }
  assert_raise(TypeError) { 'abc'.unpack('C', offset: nil) }
  assert_raise(ArgumentError) { 'abc'.unpack('C', foo: 1) }
end

assert('String#unpack with a block') do
  unpack = ->(str, template, **opts) do
    a = []
    assert_nil str.unpack(template, **opts) { |x| a << x }
    a
  end

  assert_equal [97, 98, 99], unpack.("abc", "C*")
  assert_equal [98, 99], unpack.("abc", "C*", offset: 1)
  assert_equal [], unpack.("", "C*")
  assert_equal [], unpack.("abc", "")
  assert_equal ["ab", "d"], unpack.("abcd", "a2 x a")
  assert_equal ["abc"], unpack.("YWJj\n", "m")
  assert_equal ["01100001", "01000110"], unpack.("ab", "B8b8")
  assert_equal [127, 128], unpack.("\x7f\x81\x00", "w*")
  assert_equal [0x3042, 97], unpack.("\xE3\x81\x82a", "U*")
  assert_equal [0x3042], unpack.("\xE3\x81\x82a", "U")

  # no nil for what the string is too short for
  assert_equal [97, 98, 99], unpack.("abc", "C5")
  assert_equal [0x6162], unpack.("abc", "n2")

  assert_equal 98, "abc".unpack("C*") { |x| break x if x == 98 }
  assert_equal [97, 98, 99], "abc".unpack("C*", &nil)
end

assert('String#unpack with a block gives the values before an error') do
  a = []
  assert_raise(ArgumentError) { "abc".unpack("C2 x5") { |x| a << x } }
  assert_equal [97, 98], a

  a = []
  assert_raise(ArgumentError) { "ab\xFF".unpack("U*") { |x| a << x } }
  assert_equal [97, 98], a
end

assert('String#unpack with a block that changes the strings') do
  str = "abc" * 20
  template = "a3" * 20
  a = []
  str.unpack(template) do |x|
    a << x
    str.replace("z")
    template.replace("")
  end
  assert_equal ["abc"] * 20, a
end

assert('String#unpack1 takes no notice of a block') do
  assert_equal 97, "abc".unpack1("C*") { flunk }
end
