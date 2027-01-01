assert('sprintf invalid') do
  assert_raise(ArgumentError) { sprintf('%1$*d', 3) }
  assert_raise(ArgumentError) { sprintf('%1$.*d', 3) }
end

assert('String#%') do
  assert_equal "one=1", "one=%d" % 1
  assert_equal "1 one", "%d %s" % [ 1, "one" ]
  assert_equal "123 < 456", "%{num} < %<str>s" % { num: 123, str: "456" }
  assert_equal 15, ("%b" % (1<<14)).size
  skip unless Object.const_defined?(:Float)
  assert_equal "1.0", "%3.1f" % 1.01
  assert_equal " 12345.12", "% 4.2f" % 12345.1234
  assert_equal "12345.12", "%-4.2f" % 12345.12345
  assert_equal "+12345.12", "%+4.2f" % 12345.1234
  assert_equal "12345.12", "%04.2f" % 12345.12345
  assert_equal "0012345.12", "%010.2f" % 12345.1234
end

assert('String#% with the 0 flag and a sign') do
  skip unless Object.const_defined?(:Float)
  assert_equal "-001.500", "%08.3f" % -1.5
  assert_equal "+001.500", "%+08.3f" % 1.5
  assert_equal " 001.500", "% 08.3f" % 1.5
  assert_equal "-1.500", "%05.3f" % -1.5
  assert_equal "-1.5", "%0.1f" % -1.5
  assert_equal "-01.50e+00", "%010.2e" % -1.5
  assert_equal "-00001.5", "%08.3g" % -1.5
  assert_equal "-1.500  ", "%-08.3f" % -1.5
end

assert('String#% of a float with both the + and the space flag') do
  skip unless Object.const_defined?(:Float)
  # the space flag is ignored when + is given too, as for integers
  assert_equal "+1", "%+ g" % 1.0
  assert_equal "+1", "% +g" % 1.0
  assert_equal "+1.500000", "% +f" % 1.5
  assert_equal "+1.000000e+00", "%+ e" % 1.0
  assert_equal "+0003.14", "%+ 08.2f" % 3.14159
  assert_equal "-1", "% +g" % -1.0
end

assert('String#% with the 0 flag and a leading 9') do
  skip unless Object.const_defined?(:Float)
  assert_equal "009.5", "%05.1f" % 9.5
  assert_equal "-009.5", "%06.1f" % -9.5
  assert_equal "+009.5", "%+06.1f" % 9.5
  assert_equal "009.50e+00", "%010.2e" % 9.5
  assert_equal "0099.5", "%06g" % 99.5
end

assert('String#% %#g of zero keeps the decimal point') do
  skip unless Object.const_defined?(:Float)
  assert_equal "0.", "%#.0g" % 0.0
  assert_equal "0.", "%#.1g" % 0.0
  assert_equal "  -0.", "%#5.1g" % -0.0
  assert_equal "0.0", "%#.2g" % 0.0
end

assert('String#% with inf') do
  skip unless Object.const_defined?(:Float)
  inf = Float::INFINITY

  assert_equal "Inf", "%f" % inf
  assert_equal "Inf", "%2f" % inf
  assert_equal "Inf", "%3f" % inf
  assert_equal " Inf", "%4f" % inf
  assert_equal "  Inf", "%5f" % inf

  assert_equal "+Inf", "%+f" % inf
  assert_equal "+Inf", "%+2f" % inf
  assert_equal "+Inf", "%+3f" % inf
  assert_equal "+Inf", "%+4f" % inf
  assert_equal " +Inf", "%+5f" % inf

  assert_equal "Inf", "%-f" % inf
  assert_equal "Inf", "%-2f" % inf
  assert_equal "Inf", "%-3f" % inf
  assert_equal "Inf ", "%-4f" % inf
  assert_equal "Inf  ", "%-5f" % inf

  assert_equal " Inf", "% f" % inf
  assert_equal " Inf", "% 2f" % inf
  assert_equal " Inf", "% 3f" % inf
  assert_equal " Inf", "% 4f" % inf
  assert_equal "  Inf", "% 5f" % inf
end

assert('String#% with nan') do
  skip unless Object.const_defined?(:Float)
  nan = Float::NAN

  assert_equal "NaN", "%f" % nan
  assert_equal "NaN", "%2f" % nan
  assert_equal "NaN", "%3f" % nan
  assert_equal " NaN", "%4f" % nan
  assert_equal "  NaN", "%5f" % nan

  assert_equal "+NaN", "%+f" % nan
  assert_equal "+NaN", "%+2f" % nan
  assert_equal "+NaN", "%+3f" % nan
  assert_equal "+NaN", "%+4f" % nan
  assert_equal " +NaN", "%+5f" % nan

  assert_equal "NaN", "%-f" % nan
  assert_equal "NaN", "%-2f" % nan
  assert_equal "NaN", "%-3f" % nan
  assert_equal "NaN ", "%-4f" % nan
  assert_equal "NaN  ", "%-5f" % nan

  assert_equal " NaN", "% f" % nan
  assert_equal " NaN", "% 2f" % nan
  assert_equal " NaN", "% 3f" % nan
  assert_equal " NaN", "% 4f" % nan
  assert_equal "  NaN", "% 5f" % nan
end

assert("String#% %b") do
  assert_equal("..10115", "%0b5" % -5)
end

assert("String#% %x, %o and %b of a negative number and with a sign flag") do
  assert_equal("..F01", "%X" % -255)
  assert_equal("0X..F01", "%#X" % -255)
  assert_equal("..1011", "%B" % -5)
  assert_equal("+FF", "%+X" % 255)
  assert_equal("-FF", "%+X" % -255)
  assert_equal("+ff", "%+x" % 255)
  assert_equal(" 101", "% b" % 5)
  assert_equal("-10", "% o" % -8)
end

assert("String#% pads the two's complement of a negative number") do
  assert_equal("     ..f", "%8x" % -1)
  assert_equal("..ffffff", "%08x" % -1)
  assert_equal("..ffffffffff", "%.12x" % -1)
  assert_equal("   0x..f", "%#8x" % -1)
  assert_equal("0x..f   ", "%-#8.3x" % -1)
  assert_equal("0X..FF01", "%#08X" % -255)
  assert_equal("..770", "%#.5o" % -8)
  assert_equal("..110   ", "%-8.5B" % -2)
  assert_equal("..f0", "%.3x" % -16)
  assert_equal("0x..f0", "%#x" % -16)
end

assert("String#% %o keeps a leading 1 or 3 digit of a negative number") do
  assert_equal("..71", "%o" % -7)
  assert_equal("..710", "%o" % -56)
  assert_equal("..7177777777", "%o" % -100663297)
  assert_equal("..70", "%o" % -8)
  assert_equal("..7", "%o" % -1)
end

assert("String#% %o keeps other leading digits of a negative big integer") do
  begin
    big = 1 << 93
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_equal("..767777777777777777777777777777770", "%o" % (-big - 8))
end

assert("String#% %o keeps the sign digits of a big integer's two's complement") do
  begin
    big = 3 << 62
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_equal("..76400000000000000000000", "%o" % -big)
  assert_equal("..7777776400000000000000000000", "%.30o" % -big)
end

assert("String#% %d of a big integer with a sign") do
  k = 70
  begin
    big = 1 << k
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_equal("-00000001180591620717411303424", "%030d" % -big)
  assert_equal("+1180591620717411303424", "%+d" % big)
  assert_equal(" 1180591620717411303424", "% d" % big)
  assert_equal("-0001180591620717411303424", "%.25d" % -big)
end

assert("String#% %d") do
  assert_equal("  10",   "%4d" % 10)
  assert_equal("1000",   "%4d" % 1000)
  assert_equal("10000",  "%4d" % 10000)
end

assert("String#% %d of a Float that is not finite") do
  skip unless Object.const_defined?(:Float)
  %w[%d %i %u %x %o %b].each do |f|
    assert_raise_with_message(FloatDomainError, "NaN") { f % Float::NAN }
    assert_raise_with_message(FloatDomainError, "-Infinity") { f % -Float::INFINITY }
  end
end

assert("String#% %f, %e and %g of a string") do
  skip unless Object.const_defined?(:Float)
  assert_equal "1.50", "%.2f" % "1.5"
  assert_equal "-2.000000", "%f" % " -2 "
  assert_equal "10.5", "%g" % "1_0.5"
  assert_equal "1.500000e+00|+3", "%e|%+G" % ["1.5", "3"]
  assert_equal "     1.5", "%*.*f" % [8, 1, "1.5"]
  assert_equal "1.5", "%<a>.1f" % {a: "1.5"}

  # out of range where a float is 32 bits wide
  assert_equal "%010f" % "1e39".to_f, "%010f" % "1e39"

  # what is not a number is refused, not read up to where it stops being one
  ["", "abc", "1.5x", "1__0"].each do |s|
    assert_raise(ArgumentError) { "%f" % s }
  end
  assert_raise(TypeError) { "%f" % nil }
  assert_raise(TypeError) { "%f" % :a }
end

assert("String#% invalid format") do
  assert_raise ArgumentError do
    "%?" % ""
  end
end

assert("String#% with an unterminated name") do
  assert_raise(ArgumentError) { "%{a" % {a: 1} }
  assert_raise(ArgumentError) { "%<a" % {a: 1} }
  assert_raise(ArgumentError) { "%{a}x %{b" % {a: 1, b: 2} }
end

assert("sprintf %g with high precision") do
  # Regression test: precision values larger than double's significand
  # used to cause out-of-bounds reads in fp_uscale's fixed_width().
  skip unless Object.const_defined?(:Float)
  assert_equal "7",                                                "%.*g" % [51, 7]
  assert_equal "7.5",                                              "%.*g" % [51, 7.5]
  assert_equal "7",                                                "%.51g" % 7.0
  assert_equal "7." + "0" * 50,                                    "%#.51g" % 7.0
  assert_equal "7",                                                "%.*g" % [1000, 7.0]
end

assert("sprintf %f writes all the digits of a large Float") do
  skip unless Object.const_defined?(:Float)
  skip "built with MRB_NO_EXACT_FLOAT_CONV" unless Mrbtest::EXACT_FLOAT_CONV
  assert_equal "9223372036854775808.000000", "%f" % (2.0 ** 63)
  skip if 1e39.infinite?
  assert_equal "99999999999999991611392", "%.0f" % 1e23
  assert_equal "1234567890123456708408451792896.00", "%.2f" % 1.2345678901234567e30
end

assert("sprintf %g/%G/%f magnitude buffer sizing") do
  skip unless Object.const_defined?(:Float)
  assert_equal "0.000000", "%f" % 0.0
  assert_equal "0.500000", "%f" % 0.5
  assert_equal "1.000000", "%f" % 1.0
  unless 1e39.infinite?
    assert_equal "1e+308", "%g" % 1e308
    assert_equal "1E+308", "%G" % 1e308
    assert_equal "1e+308", "%.10g" % 1e308
    assert_equal "1.000000000e+308", "%#.10g" % 1e308
    assert_equal "100000000000000000000.000000", "%f" % 1e20
    assert_equal "-100000000000000000000.000000", "%f" % -1e20
  end
end

assert("sprintf with a prefix and an integer precision near INT_MAX") do
  # The prefix takes the width below 0 before the precision comes off it,
  # which once overflowed an int.  Where mrb_int is 32-bit the precision is
  # then refused as too big; where it is wider the answer is a 2GB string,
  # which is not something to build in a test (see the width test below for
  # how the build is told).
  assert_equal "0x001", sprintf("%#.3x", 1)
  narrow =
    begin
      [][2 ** 31]
      false
    rescue RangeError
      true
    end
  skip "mrb_int holds a precision of 2147483647" unless narrow
  assert_raise(ArgumentError) { sprintf("%#.2147483647x", 1) }
  assert_raise(ArgumentError) { sprintf("%+#.2147483647o", 1) }
end

assert("sprintf %s of String.allocate") do
  assert_equal "[]", sprintf("[%s]", String.allocate)
end

assert("sprintf rejects an oversized float precision/width") do
  # A precision/width near INT_MAX used to allocate ~2GB and overflow the
  # formatter's int length into a negative memmove size, segfaulting on input
  # like "%.2147483647e" (clusterfuzz). It must raise instead.
  skip unless Object.const_defined?(:Float)
  assert_raise(ArgumentError) { sprintf("%.2147483647e", 131072) }
  assert_raise(ArgumentError) { sprintf("%2147483647e", 1.0) }
  assert_raise(ArgumentError) { sprintf("%.2147483647f", 1.0) }
  # ordinary precision/width still work
  assert_equal "1.31072e+05", sprintf("%.5e", 131072.0)
  if 1e39.infinite? then
    # MRB_USE_FLOAT32 in effect: the nearest Float to 3.14 is
    # 3.1400001049041748046875, and ten fixed digits of it are its own.
    assert_equal "3.1400001049", sprintf("%.10f", 3.14)
  else
    assert_equal "3.1400000000", sprintf("%.10f", 3.14)
  end
end

assert("sprintf with to_s mutating format string") do
  # The to_s callback must not be able to invalidate sprintf's internal
  # iteration pointers by mutating the format string.
  fmt = "%s" + "B" * 200
  mutator = Object.new
  $sprintf_test_fmt = fmt
  def mutator.to_s
    $sprintf_test_fmt.replace("Z")
    "ok"
  end
  result = sprintf(fmt, mutator)
  assert_equal 202, result.length
  assert_equal "ok", result[0, 2]
  assert_equal "B" * 200, result[2..]
end

assert('sprintf("%c") with an integer that has no UTF-8 encoding') do
  skip unless __ENCODING__ == "UTF-8"
  # Nothing was written to the encoder's buffer for these, and %c used to emit
  # whatever byte the stack happened to hold there.
  assert_raise(ArgumentError) { sprintf("%c", 0x110000) }
  assert_raise(ArgumentError) { sprintf("%c", -1) }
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
  # A big integer is not an mrb_int either: `%c` takes it down the branch for
  # an argument that is not an integer and refuses it there, so the encoder
  # never sees the value and the truncation this guards against never runs.
  assert_raise(ArgumentError) { sprintf("%c", wrapping) } if wide
end

assert('sprintf("%c") with an integer that is not a byte') do
  skip if __ENCODING__ == "UTF-8"
  # As CRuby does for a binary format string: the value is not cut down to
  # its low byte.
  assert_equal "\xFF", sprintf("%c", 255)
  assert_equal "\x00", sprintf("%c", 0)
  assert_raise(RangeError) { sprintf("%c", 256) }
  assert_raise(RangeError) { sprintf("%c", 0x141) }
  assert_raise(ArgumentError) { sprintf("%c", -1) }
end

assert('sprintf("%c") with an integer and a binary format string') do
  skip unless "".respond_to?(:force_encoding)
  # As CRuby does: the integer is a byte, not a code point written in UTF-8,
  # and one past a byte is out of range.
  fmt = "%c".force_encoding(Encoding::BINARY)
  assert_equal [200], (fmt % 200).bytes
  assert_equal [255], (fmt % 255).bytes
  assert_equal "A", fmt % 65
  assert_raise(RangeError) { fmt % 256 }
  assert_raise(RangeError) { fmt % 0x3042 }
  assert_raise(ArgumentError) { fmt % -1 }
  # the same once a byte-read argument has made the result binary
  bin = "\xFF".force_encoding(Encoding::BINARY)
  assert_equal [255, 200], ("%s%c" % [bin, 200]).bytes
end

assert('sprintf("%c") with a UTF-16 surrogate') do
  skip unless __ENCODING__ == "UTF-8"
  # A surrogate has a spelling here even though it is not a character: CRuby
  # writes these three bytes too, and refuses the value in Integer#chr rather
  # than here. So what the encoder writes is wider than what the character
  # scanner reads back, and the string it builds is not valid UTF-8.
  assert_equal "\xED\xA0\x80", sprintf("%c", 0xD800)
  assert_equal "\xED\xBF\xBF", sprintf("%c", 0xDFFF)
  assert_equal "\xED\x9F\xBF", sprintf("%c", 0xD7FF)
  assert_equal "\xEE\x80\x80", sprintf("%c", 0xE000)
end

assert('sprintf("%s") counts its precision and width in characters') do
  skip unless __ENCODING__ == "UTF-8"
  # As CRuby does. A precision counted in bytes cut a character in two, and a
  # width counted in bytes padded less than asked for.
  assert_equal "hé|", sprintf("%.2s|", "héllo")
  assert_equal "あ|", sprintf("%.1s|", "あい")
  assert_equal "😀x|", sprintf("%.2s|", "😀x")
  assert_equal "|", sprintf("%.0s|", "é")
  assert_equal "été|", sprintf("%.5s|", "été")
  assert_equal "    é|", sprintf("%5s|", "é")
  assert_equal "é    |", sprintf("%-5s|", "é")
  assert_equal "    あ|", sprintf("%5.1s|", "あい")
  assert_equal "ét  |", sprintf("%-4.2s|", "été")
  assert_equal "あいうえ|", sprintf("%3s|", "あいうえ")
  # %p does the same with what inspect returns
  assert_equal "\"ét|", sprintf("%.3p|", "été")
  assert_equal "   \"é\"|", sprintf("%6p|", "é")
  # a string read as bytes is still counted in bytes
  if "".respond_to?(:force_encoding)
    bin = "\xC3\xA9a".force_encoding(Encoding::BINARY)
    assert_equal [0xC3, 0x7C], sprintf("%.1s|", bin).bytes
    assert_equal [0x20, 0x20, 0xC3, 0xA9, 0x61, 0x7C], sprintf("%5s|", bin).bytes
  end
end

assert('sprintf("%c") takes a character of more than one byte') do
  skip unless __ENCODING__ == "UTF-8"
  assert_equal "é|", sprintf("%c|", "é")
  assert_equal "  é|", sprintf("%3c|", "é")
  assert_equal "あ    |", sprintf("%-5c|", "あ")
end

assert('sprintf("%c") takes the first character of a string') do
  # As CRuby does; an empty string has none, and the width is all padding
  assert_equal "a|", sprintf("%c|", "abc")
  assert_equal "  a|", sprintf("%3c|", "abc")
  assert_equal "a  |", sprintf("%-3c|", "abc")
  assert_equal "|", sprintf("%c|", "")
  assert_equal "   |", sprintf("%3c|", "")
  assert_equal "   |", sprintf("%-3c|", "")
  assert_equal "ab", sprintf("%c%c", "ax", "by")
  assert_raise(ArgumentError) { sprintf("%c", nil) }
  if __ENCODING__ == "UTF-8"
    assert_equal "é|", sprintf("%c|", "éa")
    assert_equal "  あ|", sprintf("%3c|", "あい")
    assert_equal [0xC3, 0x7C], sprintf("%c|", "\xC3a").bytes
  end
end

assert('what the string sprintf builds claims') do
  # The bytes go through: a byte-read argument lands in the result whole, and
  # a byte-read format string lays its own bytes down as they are. The reading
  # goes with them now: the format string's own reading is what the result is
  # built with, and an argument read as bytes and going above ASCII hands it
  # over the way any appended byte-read bytes do. Whether a string is read as
  # bytes or as UTF-8 is only visible through mruby-encoding, so ask only
  # where it is present.
  skip unless "".respond_to?(:encoding)
  skip unless __ENCODING__ == "UTF-8"
  bin = 171.chr   # a byte spelling no character, read as bytes
  assert_equal [171], ("%s" % [bin]).bytes
  ["%s" % [bin], "[%s]" % [bin], "%10s" % [bin], "%-10s" % [bin],
   "%s %s" % [bin, "x"], "%<x>s" % {x: bin}, "%{x}" % {x: bin},
   "%c" % [bin], sprintf("%s", bin)].each do |s|
    assert_equal Encoding::BINARY, s.encoding
    assert_true s.valid_encoding?
  end
  # what an argument is read as is a property of the argument, so precision
  # cutting the byte above ASCII off the written part moves nothing
  assert_equal Encoding::BINARY, ("%.1s" % ["a\xABb".force_encoding(Encoding::BINARY)]).encoding
  # a byte-read format string, with nothing written into it and with an
  # argument written into it
  assert_equal Encoding::BINARY, ("ab".force_encoding(Encoding::BINARY) % []).encoding
  assert_equal Encoding::BINARY, ("%s".force_encoding(Encoding::BINARY) % ["ab"]).encoding
  # what says nothing about the reading either way: ASCII bytes read the same
  # under any reading, an Integer is a code point, and inspect builds a string
  # of its own
  assert_equal Encoding::UTF_8, ("%s" % ["ab".force_encoding(Encoding::BINARY)]).encoding
  assert_equal Encoding::UTF_8, ("%c" % [171]).encoding
  assert_equal Encoding::UTF_8, ("%d" % [171]).encoding
  assert_equal Encoding::UTF_8, ("%p" % [bin]).encoding
  # A byte-read format string of nothing but ASCII keeps the byte reading even
  # where the argument is UTF-8 and goes above ASCII. CRuby answers UTF-8 here:
  # its rule lets an all-ASCII side yield to the other one, and this one never
  # takes the byte reading back off a string that carries it. `"".b << "あ"`
  # is the same cell, answered the same way on purpose.
  assert_equal Encoding::BINARY, ("%s".force_encoding(Encoding::BINARY) % ["あ"]).encoding
end

assert('sprintf - a width near mrb_int is refused, not wrapped') do
  # CHECK() grows the output buffer, and it used to ask whether blen+(l)
  # reached bsiz.  That sum is evaluated in mrb_int, so a width near the
  # maximum wrapped negative, read as below bsiz, and the resize was skipped:
  # the FILL that followed then wrote about 2GB into a buffer of some 120
  # bytes (CVE-2018-14337, fixed once in 180f39bf4 and reintroduced by
  # b58094c88).  A literal ahead of the directive is what makes blen non-zero
  # and the sum wrap.
  #
  # 2147483647 is the width that wrapped.  Where mrb_int is 32-bit it is past
  # what a String can hold and has to be refused; where mrb_int is wider it is
  # an ordinary request and the answer is a 2GB string, which is not something
  # to allocate in a test.  Asking sprintf which build this is would build that
  # string to find out, so the width is read off an integer instead: an Array
  # index has to be an mrb_int, so `[][2**31]` is nil where mrb_int holds the
  # width, and RangeError where the value is a big integer or, with no wider
  # integer in the build, cannot be made at all.  Identity is not the question:
  # under NaN boxing a 64-bit mrb_int past 32 bits is a heap object of its own,
  # and two of them are never `equal?`.  Spelling the value as a literal would
  # take the whole file down on the builds this guards, so it is computed.
  narrow =
    begin
      [][2 ** 31]
      false
    rescue RangeError
      true
    end
  skip "mrb_int holds a width of 2147483647" unless narrow

  assert_raise(ArgumentError) { sprintf("ab%2147483647c", 65) }
  assert_raise(ArgumentError) { sprintf("ab%2147483647d", 0) }
  assert_raise(ArgumentError) { sprintf("ab%2147483647s", "x") }
  assert_raise(ArgumentError) { sprintf("ab%.2147483647d", 0) }
  assert_raise(ArgumentError) { sprintf("ab%2147483626f", 1.0) } if Object.const_defined?(:Float)
end

assert('sprintf - the widths a buffer can still be asked for keep working') do
  assert_equal "  42", sprintf("%4d", 42)
  assert_equal "00042", sprintf("%.*d", 5, 42)
  assert_equal 1000, sprintf("%1000d", 7).size
  assert_equal 500, sprintf("%500s", "x").size
  assert_equal "     1.000000", sprintf("%13f", 1.0) if Object.const_defined?(:Float)
end

assert('sprintf("%*") takes a width or precision only as an int') do
  # The value was cut to int before it was checked, so 2**32 + 3 was read as
  # 3. Computed rather than written out, as above, for MRB_INT32 builds.
  shift = 32
  big = begin
    (1 << shift) + 3
  rescue RangeError
    nil
  end
  skip "no integer past 32 bits" unless big
  # RangeError where the value is a big integer rather than an mrb_int
  assert_raise(ArgumentError, RangeError) { sprintf("%*d", big, 7) }
  assert_raise(ArgumentError, RangeError) { sprintf("%*d", -big, 7) }
  assert_raise(ArgumentError, RangeError) { sprintf("%.*d", big, 7) }
  assert_raise(ArgumentError, RangeError) { sprintf("%.*d", -big, 7) }
  assert_raise(ArgumentError, RangeError) { sprintf("%.*s", big, "abcdef") }
end

assert('sprintf("%.*") ignores the smallest negative precision') do
  # an ignored precision kept its value, and the ".." of a negative number
  # took 3 from it
  int_min = -(1 << 30) * 2
  assert_equal "..f", sprintf("%.*x", int_min, -1)
  assert_equal "..f", sprintf("%.*x", -1, -1)
end

assert('sprintf keeps the result it builds out of a callback\'s reach') do
  # A %s argument's to_s could find the half-built result through ObjectSpace
  # and replace its buffer with a smaller one, which the next write overran.
  skip unless Object.const_defined?(:ObjectSpace)
  other = "B" * 32
  evil = Object.new
  def evil.other=(o)
    @other = o
  end
  def evil.to_s
    o = @other
    ObjectSpace.each_object(String) do |s|
      s.replace(o) if s.empty? && !s.frozen? && !s.equal?(o)
    end
    "C" * 64
  end
  evil.other = other
  assert_equal "A" * 40 + "C" * 64, sprintf("A" * 40 + "%s", evil)
  assert_equal "A" * 200 + "C" * 64, sprintf("A" * 200 + "%s", evil)
  assert_equal "B" * 32, other
  assert_equal String, sprintf("%s", 1).class
end

assert('sprintf stack buffer boundaries and heap spill') do
  [0, 1, 11, 12, 23, 24, 27, 28, 64, 126, 127, 128, 129, 255, 256, 257, 1024, 12000].each do |n|
    s = "x" * n
    assert_equal s, sprintf("%s", s)
    assert_equal s, sprintf(s)
    assert_equal n, sprintf("%*s", n, "").size
  end
  # Spill right across the 128-byte boundary across multiple specifiers
  assert_equal "a" * 126 + "bc", sprintf("%s%s%s", "a" * 126, "b", "c")
  assert_equal "a" * 127 + "b", sprintf("%s%s", "a" * 127, "b")
  assert_equal "a" * 127 + "42", sprintf("%s%d", "a" * 127, 42)
  assert_equal "a" * 120 + "   1.500", sprintf("%s%8.3f", "a" * 120, 1.5) if Object.const_defined?(:Float)
end

assert('sprintf preserves heap result across GC during %s callbacks') do
  gc_obj = Object.new
  def gc_obj.to_s
    GC.start
    "Y" * 30
  end
  # First %s spills sbuf (> 128 bytes) and runs arena restore; subsequent %s
  # callbacks trigger GC.start while the heap result must stay protected.
  res = sprintf("%s-%s-%s-%s", "X" * 200, gc_obj, gc_obj, gc_obj)
  assert_equal "X" * 200 + "-" + "Y" * 30 + "-" + "Y" * 30 + "-" + "Y" * 30, res
  # Same with width-padded %s
  res2 = sprintf("%s-%40s-%40s", "X" * 200, gc_obj, gc_obj)
  assert_equal "X" * 200 + "-" + (" " * 10 + "Y" * 30) + "-" + (" " * 10 + "Y" * 30), res2
end

assert('sprintf encoding across stack and heap spill') do
  skip unless "".respond_to?(:encoding)
  skip unless __ENCODING__ == "UTF-8"
  bin = 171.chr
  # Binary argument before spill, then spill to heap
  s1 = sprintf("%s%s", bin, "a" * 200)
  assert_equal Encoding::BINARY, s1.encoding
  assert_equal 201, s1.bytesize
  # Spill to heap first, then binary argument
  s2 = sprintf("%s%s", "a" * 200, bin)
  assert_equal Encoding::BINARY, s2.encoding
  assert_equal 201, s2.bytesize
  # Binary format string spilling to heap
  s3 = sprintf(("%s" + "a" * 200).force_encoding(Encoding::BINARY), "ok")
  assert_equal Encoding::BINARY, s3.encoding
  assert_equal 202, s3.bytesize
  # UTF-8 format and arguments spilling to heap
  s4 = sprintf("%s%s", "あ" * 60, "い" * 60)
  assert_equal Encoding::UTF_8, s4.encoding
  assert_equal 120, s4.length
end

assert("sprintf with a name that the hash lacks") do
  h = {a: 1}
  [["%{sprintf_none}", "key{sprintf_none} not found"],
   ["%<sprintf_none>d", "key<sprintf_none> not found"]].each do |f, msg|
    e = assert_raise(KeyError) { sprintf(f, h) }
    assert_equal msg, e.message
    assert_same h, e.receiver
    assert_equal :sprintf_none, e.key
  end
end

assert('sprintf keeps its arguments while it calls back') do
  skip "requires mruby-objectspace" unless Object.const_defined?(:ObjectSpace)
  # the array that many arguments are passed in is replaced from #to_s
  block = Object.new
  def block.to_proc
    ObjectSpace.each_object(Array) { |a| $sprintf_args = a if a[1] == :sprintf_mark }
    $sprintf_args.push(0).pop if $sprintf_args
    Proc.new {}
  end
  v = Object.new
  def v.to_s
    [].replace($sprintf_args) if $sprintf_args
    "v"
  end
  begin
    assert_equal "sprintf_markv" + "1" * 23, sprintf("%s" * 25, :sprintf_mark, v, *[1] * 23, &block)
  ensure
    $sprintf_args = nil
  end
end
