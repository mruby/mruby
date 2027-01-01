##
# String(Ext) Test

UTF8STRING = __ENCODING__ == "UTF-8"
UNICODECASE = "\u00C4".downcase == "\u00E4"

assert('String#valid_encoding? survives what the string goes through') do
  # The answer is remembered on the string, either way it came out, so every
  # way of changing its bytes has to forget it again, and the two places a copy
  # keeps the bytes whole have to carry it along. Each pair asks the same
  # question of the same bytes, once with the answer already remembered and
  # once without. The bases below start out both valid and broken, and the
  # changes below both break and repair, so each remembered answer is asked
  # for after a change that unmakes it.
  if UTF8STRING
    [->(s) { s << "\x80" },
     ->(s) { s.concat("\xC0") },
     ->(s) { s.replace("\xED\xA0\x80") },
     ->(s) { s.insert(0, "\xFE") },
     ->(s) { s.prepend("\x81") },
     ->(s) { s.sub!("あ", "\xE0\x80"); s },
     ->(s) { s.gsub!("あ", "\xF5"); s },
     ->(s) { s.chop!; s },
     ->(s) { s.downcase!; s },
     ->(s) { s * 2 },
     ->(s) { s.dup },
     ->(s) { s.byteslice(0, 1) || s },
     ->(s) { s[0, 1] || s },
     ->(s) { s << "\x82" },
     ->(s) { s.replace("ok") },
     ->(s) { s * 0 },
     ->(s) { s.b },
     ->(s) { s.clear; s }].each do |op|
      ["あ", "あa", "あい", "あ" * 40,
       "\x80", "a\x80b", "\xE3\x81", "\xED\xA0\x80", "\xE3\x81" * 40].each do |base|
        warm = base.dup
        warm.valid_encoding?          # remember the answer before the change
        cold = base.dup
        a = (op.call(warm) rescue warm)
        b = (op.call(cold) rescue cold)
        assert_equal b.bytes, a.bytes
        assert_equal b.valid_encoding?, a.valid_encoding?
      end
    end
  end
end

assert('String#length answers for the bytes it walked') do
  # Counting decodes every sequence of the string, which is the whole of what
  # `valid_encoding?` does, so a string counted first is one that has been read
  # and answers without being read again. What it answers has to be what the
  # same bytes answer when nothing counted them: broken in the middle, cut
  # short at the end, and beginning where a character cannot.
  if UTF8STRING
    ["あいう", "aあ", "あ" * 40, "abc",
     "あ\xFFい", "あ\xE3\x81", "\x82あ", "\xED\xA0\x80", "a\x80b"].each do |base|
      counted = base.dup
      counted.length
      assert_equal base.dup.valid_encoding?, counted.valid_encoding?, base.inspect
      assert_equal base.dup.length, counted.length, base.inspect
    end

    # A write through the buffer takes the reading back, and one that cannot
    # change what the bytes read as leaves it standing.
    m = 'あい'
    m.length
    m << "\xFF"
    assert_false m.valid_encoding?
    assert_equal 3, m.length

    k = 'Aあ'
    k.length
    k.downcase!
    assert_true k.valid_encoding?
    assert_equal 'aあ', k
  end
end

assert('every mutating method leaves an answer the string can stand behind') do
  # The one rule underneath all of this: after a write, what the string says
  # about its own bytes is either true of them or UNKNOWN. A write that keeps a
  # true answer spares the next asker a walk; a write that cannot answer for
  # what it did has to drop the answer instead. Neither is checkable from
  # inside the write, so it is checked here, against every method that can
  # change a receiver: the list is the checklist, and a method missing from it
  # is a method nothing is asking this of.
  #
  # Each case runs the same write twice: once on a string that was read before
  # it, and once on one that was not. The two have to agree afterwards. Where
  # the write raises it has to raise on both, and the two are left as they were.
  if UTF8STRING
    ops = {
      "<<"             => ->(s) { s << "\x80" },
      "concat"         => ->(s) { s.concat("\xC0") },
      "replace"        => ->(s) { s.replace("\xED\xA0\x80") },
      "insert"         => ->(s) { s.insert(0, "\xFE") },
      "prepend"        => ->(s) { s.prepend("\x81") },
      "[]="            => ->(s) { s[0] = "\xF5" },
      "sub!"           => ->(s) { s.sub!("あ", "\xE0\x80") },
      "gsub!"          => ->(s) { s.gsub!("あ", "\xF5") },
      "chop!"          => ->(s) { s.chop! },
      "chomp!"         => ->(s) { s.chomp! },
      "lstrip!"        => ->(s) { s.lstrip! },
      "rstrip!"        => ->(s) { s.rstrip! },
      "strip!"         => ->(s) { s.strip! },
      "upcase!"        => ->(s) { s.upcase! },
      "downcase!"      => ->(s) { s.downcase! },
      "capitalize!"    => ->(s) { s.capitalize! },
      "swapcase!"      => ->(s) { s.swapcase! },
      "reverse!"       => ->(s) { s.reverse! },
      "succ!"          => ->(s) { s.succ! },
      "next!"          => ->(s) { s.next! },
      "tr!"            => ->(s) { s.tr!("a", "\xE3") },
      "tr_s!"          => ->(s) { s.tr_s!("a", "\xE3") },
      "squeeze!"       => ->(s) { s.squeeze! },
      "delete!"        => ->(s) { s.delete!("a") },
      "scrub!"         => ->(s) { s.scrub!("?") },
      "slice!"         => ->(s) { s.slice!(0) },
      "clear"          => ->(s) { s.clear },
      # Both cut one byte off an end, which is where a character can be left
      # standing without its head or its tail.
      "delete_prefix!" => ->(s) { b = s.bytes.first; s.delete_prefix!(b.chr) if b },
      "delete_suffix!" => ->(s) { b = s.bytes.last;  s.delete_suffix!(b.chr) if b },
      # Writes that reach past the core gem. The bitwise pair takes an operand
      # of the receiver's own width, so it has something to do on every base.
      "setbyte"        => ->(s) { s.setbyte(0, 0x80) },
      "bytesplice"     => ->(s) { s.bytesplice(0, 1, "\x80") },
      "bitwise_and!"   => ->(s) { s.bitwise_and!("\x7f" * s.bytesize) },
      "bitwise_or!"    => ->(s) { s.bitwise_or!("\x80" * s.bytesize) },
      "bitwise_xor!"   => ->(s) { s.bitwise_xor!("\xff" * s.bytesize) },
      "bitwise_not!"   => ->(s) { s.bitwise_not! },
      # Not a write at all, but it changes what the bytes are read as, which is
      # the same answer by another route. The round trip is the direction that
      # can turn a string nothing was wrong with into a broken one.
      "force_encoding" => ->(s) { s.force_encoding("BINARY") },
      "force_encoding back" =>
                          ->(s) { s.force_encoding("BINARY"); s.force_encoding("UTF-8") },
    }
    # Valid and broken, ASCII and not, with the whitespace and the repetition
    # that make each write above find something to do.
    bases = ["あ", "あa", "aあ", "  あ  ", "\tあ\n", "\0あ\0", "あ" * 40,
             "abc", "a" * 40, "  abc  ", "",
             "\x80", "a\x80b", "\xE3\x81", "\xED\xA0\x80"]
    # Two readings, because they reach the string by different routes: the walk
    # of `valid_encoding?` starts at the head, and counting starts at the first
    # byte that is not ASCII.
    reads = [->(s) { s.valid_encoding? }, ->(s) { s.length }]

    # The list above is only a checklist while something keeps it honest. A
    # method whose name ends in `!` changes its receiver, so one the build
    # carries and the list does not name is one nothing is asking this of,
    # which is how `delete_prefix!` and `delete_suffix!` stayed broken. The
    # writes that do not announce themselves in their name (`<<`, `setbyte`,
    # `force_encoding` and the rest above) still have to be added by hand.
    #
    # This is the one assertion here that a change elsewhere can turn red: the
    # methods come from whatever gems this gem's tests are built with, so
    # adding a mutating String method to mruby-string-ext or
    # mruby-string-bitops fails a test in mruby-encoding.  That is the point --
    # the coderange cache is this gem's, and a write that forgets to clear it
    # breaks strings that were fine -- so the message says whose turn it is
    # rather than leaving the reader to work out why a file they did not touch
    # is failing.
    untested = String.instance_methods.map { |m| m.to_s }
                     .select { |m| m.end_with?("!") && m != "!" && !ops[m] }
    assert_equal [], untested.sort,
                 "new mutating String method(s) with no coderange case. " \
                 "The cache this gem keeps says what a string's bytes read as, " \
                 "and a write that leaves it saying the old answer breaks a " \
                 "string nothing was wrong with. Add a line per name to `ops` " \
                 "in mrbgems/mruby-encoding/test/string.rb calling it with " \
                 "arguments that make it write, and this passes once the write " \
                 "clears the cache"

    ops.each do |name, op|
      bases.each do |base|
        reads.each do |read|
          warm = base.dup
          read.call(warm)                       # remember an answer first
          wraised = (begin; op.call(warm); nil; rescue => e; e.class; end)
          cold = base.dup
          craised = (begin; op.call(cold); nil; rescue => e; e.class; end)
          where = "#{name} on #{base.inspect}"
          assert_equal craised, wraised, where
          next if wraised
          assert_equal cold.bytes, warm.bytes, where
          assert_equal cold.valid_encoding?, warm.valid_encoding?, where
          assert_equal cold.length, warm.length, where
        end
      end
    end
  end
end

assert('String#valid_encoding? after an append inside a shared buffer') do
  # An append to a string sharing a buffer with room to spare writes in place
  # rather than detaching, and that path forgets the remembered answer on its
  # own rather than through mrb_str_modify(). Nothing else here
  # reaches it: a string built by `*` or from a literal has no spare capacity,
  # so its sharers all take the detaching path instead.
  #
  # The append also has to be the one that makes a broken string valid, by
  # completing a sequence cut short at the end. An append that leaves the
  # string broken agrees with a stale answer and shows nothing.
  if UTF8STRING
    base = ""
    300.times { base << "a" }   # built up, so the allocation is wider than the string
    base << "\xE3\x81"          # a three-byte sequence two bytes in
    warm = base.dup             # shares the buffer, spare capacity and all
    assert_false warm.valid_encoding?
    warm << "\x82"              # completes it: the same bytes now spell a character
    assert_true warm.valid_encoding?
    cold = base.dup
    cold << "\x82"
    assert_equal cold.bytes, warm.bytes
    # and the other way round: an append that breaks a string it shares
    base2 = ""
    300.times { base2 << "a" }
    ok = base2.dup
    assert_true ok.valid_encoding?
    ok << "\xE3\x81"
    assert_false ok.valid_encoding?
  end
end

assert('String#valid_encoding?') do
  assert_true "hello".valid_encoding?
  if UTF8STRING
    assert_true "あ".valid_encoding?
    assert_false "\xfe".valid_encoding?
    assert_false "あ\xfe".valid_encoding?
    assert_true "あ\xfe".b.valid_encoding?

    # Measuring a string counts a byte that spells no character as a position
    # of its own, and marks nothing about the string that this answer is read
    # off.
    s = "a\x80"
    assert_equal 2, s.size
    assert_false s.valid_encoding?

    # RFC 3629 restrictions
    assert_false "\xC0\x80".valid_encoding?          # overlong NUL
    assert_false "\xC1\xBF".valid_encoding?          # overlong (< U+0080)
    assert_false "\xE0\x9F\xBF".valid_encoding?      # overlong (< U+0800)
    assert_false "\xED\xA0\x80".valid_encoding?      # surrogate U+D800
    assert_false "\xED\xBF\xBF".valid_encoding?      # surrogate U+DFFF
    assert_false "\xF0\x8F\xBF\xBF".valid_encoding?  # overlong (< U+10000)
    assert_false "\xF4\x90\x80\x80".valid_encoding?  # above U+10FFFF
    assert_false "\xF5\x80\x80\x80".valid_encoding?  # above U+10FFFF
    assert_true "\u{D7FF}".valid_encoding?           # last code point before surrogates
    assert_true "\u{E000}".valid_encoding?           # first code point after surrogates
    assert_true "\u{10FFFF}".valid_encoding?         # largest valid code point

    # The same sequences, measured before they are asked about
    ["\xC0\x80", "\xED\xA0\x80", "\xF5\x80\x80\x80"].each do |t|
      t.size
      assert_false t.valid_encoding?
    end
  else
    assert_true "\xfe".valid_encoding?
  end
end

assert('String#valid_encoding? over every lead byte') do
  # Every lead byte followed by up to five continuation bytes, once with the
  # lowest continuation byte and once with the highest, so that every boundary
  # RFC 3629 draws has a sequence on each side of it: a shorter spelling (C0,
  # C1, E0 80, F0 80), a surrogate (ED A0 and above), U+10FFFF (F4 90 and
  # above, F5 to F7), and the five and six byte lengths (F8 to FD). The string
  # is valid when one sequence RFC 3629 admits covers it exactly, which the
  # reading of the RFC below decides; over these 3072 strings its answers are
  # CRuby's. The next test holds the sequences right on either side of each
  # bound on the second byte.
  min = [0, 128, 2048, 65536, 2097152, 67108864]
  claim = ->(c) {
    if c < 0x80 then 1 elsif c < 0xC0 then 0 elsif c < 0xE0 then 2
    elsif c < 0xF0 then 3 elsif c < 0xF8 then 4 elsif c < 0xFC then 5
    elsif c < 0xFE then 6 else 0 end
  }
  # whether bytes[i..] is one sequence RFC 3629 admits; the fillers are
  # continuation bytes, so only the count and the value can fall short
  admits = ->(bytes) {
    c = bytes[0]
    n = claim.call(c)
    next true if n == 1 && bytes.size == 1
    next false if n < 2 || n > 4 || bytes.size != n
    v = c & (0x7F >> n)
    (1...n).each {|k| v = (v << 6) | (bytes[k] & 0x3F) }
    v >= min[n - 1] && v <= 0x10FFFF && !(0xD800 <= v && v <= 0xDFFF)
  }
  0.upto(255) do |c|
    [0x80, 0xBF].each do |f|
      0.upto(5) do |k|
        bytes = [c] + [f] * k
        s = "\0" * bytes.size
        bytes.each_with_index {|b, i| s.setbyte(i, b) }
        assert_equal admits.call(bytes), s.valid_encoding?, bytes.inspect
      end
    end
  end
end if UTF8STRING

assert('String#valid_encoding? on either side of each bound on the second byte') do
  # Each pair differs in the byte after the lead alone, one step across the
  # floor of three and four bytes, the surrogates and U+10FFFF.
  [
    ["\xE0\x9F\xBF", false],     ["\xE0\xA0\x80", true],
    ["\xED\x9F\xBF", true],      ["\xED\xA0\x80", false],
    ["\xF0\x8F\xBF\xBF", false], ["\xF0\x90\x80\x80", true],
    ["\xF4\x8F\xBF\xBF", true],  ["\xF4\x90\x80\x80", false],
  ].each do |s, valid|
    assert_equal valid, s.valid_encoding?, s.inspect
  end
end if UTF8STRING

assert('String#valid_encoding? answers the same however the string was read first') do
  # A string read once is marked as holding one character per byte where every
  # byte of it is ASCII, and the answer here is taken off that mark rather than
  # walked for. Nothing else a reading leaves behind may reach it, so ask the
  # same question of the same bytes twice, once after a reading and once not.
  if UTF8STRING
    readings = [->(s) { s.length }, ->(s) { s.chars }, ->(s) { s[0] },
                ->(s) { s.each_char { |c| } }, ->(s) { s.inspect },
                ->(s) { s.ord rescue nil }, ->(s) { s.codepoints rescue nil }]
    ["", "abc", "a" * 40, "あ", "あa", "a" * 40 + "\xfe", "\x80", "a\x80b",
     "\xE3\x81", "\xC0\xAF", "\xED\xA0\x80", "\xF4\x90\x80\x80",
     171.chr, 0xE3.chr, 65.chr].each do |base|
      want = base.dup.valid_encoding?
      readings.each do |read|
        s = base.dup
        read.call(s)
        assert_equal want, s.valid_encoding?, "#{base.inspect} read first"
      end
    end
  end
end

assert('a string that says it is UTF-8 and says it is valid spells its own bytes') do
  # The encoding a string reports and the answer it gives for its own validity
  # are kept apart on it, and either may be settled by a reading that never
  # asked the other. Where the two say the bytes are UTF-8 and read as it, the
  # code points taken off them have to spell those same bytes back.
  if UTF8STRING
    ["", "abc", "あ", "あa\u{1F600}", "\x80", "a\x80b", "\xED\xA0\x80",
     "\xE3\x81", 171.chr, 0xE3.chr, 65.chr, "あ".b, "abc".b].each do |base|
      [->(s) { s }, ->(s) { s.length; s }, ->(s) { s.inspect; s },
       ->(s) { s.chars; s }].each do |read|
        s = read.call(base.dup)
        next unless s.encoding == Encoding::UTF_8 && s.valid_encoding?
        back = s.codepoints.map { |cp| cp.chr("UTF-8") }.join
        assert_equal s.bytes, back.bytes, "#{base.inspect} read first"
      end
    end
  end
end

assert('String#valid_encoding? after a run of ASCII') do
  # The walk skips ASCII a word at a time and decodes only where a byte leaves
  # that range, so a broken byte has to be caught after such a run as well as
  # at the head of the string.
  if UTF8STRING
    assert_true ("a" * 40).valid_encoding?
    assert_true ("a" * 40 + "あ").valid_encoding?
    assert_false ("a" * 40 + "\xfe").valid_encoding?
    assert_false ("a" * 40 + "\xe3\x81").valid_encoding?  # 3-byte sequence cut short
    assert_true ("a" * 40 + "\xe3\x81").b.valid_encoding?
  end
end

assert('String#valid_encoding? at the edges of every sequence length') do
  # The reading goes a block of bytes at a time and looks for an error at the
  # end of each, so each edge RFC 3629 draws is tried at every place in a
  # block, after ASCII and after characters of three bytes.
  if UTF8STRING
    valid = ["\xC2\x80", "\xDF\xBF", "\xE0\xA0\x80", "\xED\x9F\xBF", "\xEE\x80\x80",
             "\xEF\xBF\xBF", "\xF0\x90\x80\x80", "\xF1\x80\x80\x80", "\xF4\x8F\xBF\xBF"]
    broken = ["\xC0\x80", "\xC1\xBF", "\xE0\x9F\xBF", "\xED\xA0\x80", "\xF0\x8F\xBF\xBF",
              "\xF4\x90\x80\x80", "\xF5\x80\x80\x80", "\xFF", "\x80", "\xBF",
              "\xC2", "\xE1\x80", "\xF1\x80\x80", "\xE1\x80a", "\xC2\x80\x80"]
    fresh = ->(str) { str.b.force_encoding("UTF-8") }
    ["a", "\u3042"].each do |pad|
      [0, 1, 2, 3, 4, 9, 13, 29, 30, 31, 32, 33, 40, 41, 42].each do |n|
        head = pad * n
        ["", "z", "\u3042"].each do |tail|
          valid.each do |seq|
            str = head + seq + tail
            where = [pad, n, seq, tail].inspect
            assert_true fresh.(str).valid_encoding?, where
            assert_equal n + 1 + tail.length, fresh.(str).length, where
          end
          broken.each do |seq|
            assert_false fresh.(head + seq + tail).valid_encoding?, [pad, n, seq, tail].inspect
          end
        end
      end
    end
  end
end

assert('String#valid_encoding? of a shared substring') do
  # A substring too long to embed shares the parent's buffer, so the walk has
  # to stop where the substring ends rather than where the parent's bytes do.
  if UTF8STRING
    parent = "あ" * 40 + "\xfe"
    assert_true parent.byteslice(0, 120).valid_encoding?
    assert_false parent.byteslice(0, 121).valid_encoding?
  end
end

assert('String#length of a binary string counts bytes') do
  # A byte-indexed string has one position per byte, which is what indexing it
  # already answered. Measuring it read the same string as UTF-8, so the length
  # disagreed with every index taken off it.
  if UTF8STRING
    s = "\u{1F600}".b   # F0 9F 98 80: four bytes, one character
    assert_equal 4, s.size
    assert_equal 4, s.length
    assert_equal 4, s.bytesize
    assert_equal 4, s.chars.size
    assert_equal "\x9F".b, s[1]
    assert_equal "\x80".b, s[3]
    assert_equal "\x80".b, s[-1]
    assert_equal "\xF0\x9F".b, s[0, 2]
    assert_equal "\x9F\x98".b, s.slice(1, 2)
    # the length is not cached as a property of the bytes: force_encoding can
    # hand the same bytes back to the UTF-8 reading
    s.force_encoding(Encoding::UTF_8)
    assert_equal 1, s.size
    t = "\u{1F600}"
    assert_equal 1, t.size
    t.force_encoding(Encoding::BINARY)
    assert_equal 4, t.size
  end
end

assert('String#reverse! on a binary string reverses bytes') do
  if UTF8STRING
    s = "\u{1F600}".b
    s.reverse!
    assert_equal "\x80\x98\x9F\xF0".b, s
    u = "a\u{1F600}b"
    u.reverse!
    assert_equal "b\u{1F600}a", u
  end
end

assert('String#reverse! leaves what the bytes read as standing') do
  # Reversing puts the same bytes back with every character whole, so a string
  # that read as UTF-8 still does. A string that did not is the one case the
  # reversal can settle either way, since bytes that spell nothing where they
  # stood can spell a character once they are turned around. The reversal is
  # where all of that is decided; asking afterwards is how it is seen.
  if UTF8STRING
    a = "あいうz"
    a.reverse!
    assert_equal "zういあ", a
    assert_equal 4, a.length
    assert_true a.valid_encoding?
    a.reverse!
    assert_equal "あいうz", a
    assert_equal 4, a.length
    assert_true a.valid_encoding?

    b = "abc"
    b.reverse!
    assert_equal 3, b.length
    assert_true b.valid_encoding?

    c = "a\xE3\x81"
    c.reverse!
    assert_equal "\x81\xE3a".b, c.b
    assert_false c.valid_encoding?

    d = "\x80\xC2"   # a trailing byte and then a lead byte, spelling nothing
    assert_false d.valid_encoding?   # asked here, so the answer is on the string
    d.reverse!                       # and the same bytes now spell U+0080
    assert_equal "\xC2\x80".b, d.b
    assert_equal 1, d.length
    assert_true d.valid_encoding?
  end
end

assert('the strip family leaves what the bytes read as standing') do
  # Whitespace is ASCII, so a cut off either end lands where a character ends,
  # and what the rest is read as is still the answer. The three keep it rather
  # than dropping it for the next asker to walk to again; a string already read
  # as broken is the one they cannot answer for, since a cut is as likely to
  # have mended it as to have left it broken. Each string below is read once
  # before the cut, so the answer asked for after it is the kept one.
  if UTF8STRING
    a = "  あい  "
    assert_equal 6, a.length
    a.strip!
    assert_equal "あい", a
    assert_equal 2, a.length
    assert_true a.valid_encoding?

    b = "\tあ\n"
    assert_true b.valid_encoding?
    b.lstrip!
    assert_equal "あ\n", b
    assert_equal 2, b.length
    b.rstrip!
    assert_equal "あ", b
    assert_equal 1, b.length
    assert_true b.valid_encoding?

    # A NUL is whitespace to these three, and an ASCII byte like the rest.
    c = "\0あ\0"
    assert_equal 3, c.length
    c.strip!
    assert_equal "あ", c
    assert_equal 1, c.length
    assert_true c.valid_encoding?

    # Broken before the cut and broken after it: the answer is asked again
    # rather than kept, and comes back the same.
    d = " a\xE3\x81 "
    assert_false d.valid_encoding?
    d.strip!
    assert_equal "a\xE3\x81".b, d.b
    assert_false d.valid_encoding?

    # Nothing to cut is nothing changed, so what the string reads as stands.
    e = "あ"
    assert_true e.valid_encoding?
    assert_nil e.strip!
    assert_nil e.lstrip!
    assert_nil e.rstrip!
    assert_equal 1, e.length
    assert_true e.valid_encoding?
  end
end

assert('String#swapcase! leaves what the bytes read as standing') do
  # The ASCII loop `swapcase!` falls back to is reached for a string that holds
  # nothing but ASCII or is read as bytes, and it puts ASCII where ASCII stood.
  # Where the build has no case tables the loop is the whole of the method, and
  # a byte above ASCII is no letter to it, so it is left alone there too.
  if UTF8STRING
    a = "aB"
    assert_equal 2, a.length
    a.swapcase!
    assert_equal "Ab", a
    assert_equal 2, a.length
    assert_true a.valid_encoding?

    b = "\xC3\x84B".b   # the bytes of "Ä", read as bytes
    b.swapcase!
    assert_equal [195, 132, 98], b.bytes
    assert_equal Encoding::BINARY, b.encoding
    assert_true b.valid_encoding?

    c = "Äb"
    assert_true c.valid_encoding?
    c.swapcase!
    assert_equal 2, c.length
    assert_true c.valid_encoding?
    assert_equal(UNICODECASE ? "äB" : "ÄB", c)

    # Bytes that spell no character are the walk's to refuse where it runs at
    # all; where it does not, the loop finds no letter among them and leaves
    # the string whole.
    d = "\xE3\x81"
    assert_false d.valid_encoding?
    if UNICODECASE
      assert_raise(ArgumentError) { d.swapcase! }
    else
      assert_nil d.swapcase!
    end
    assert_equal "\xE3\x81".b, d.b
    assert_false d.valid_encoding?
  end
end

assert('the prefix and suffix cuts ask again about the bytes they break') do
  # `delete_suffix!`, and `delete_prefix!` given a byte string, match by
  # their bytes with nothing asked about where characters end, so either can
  # cut a character in two and leave its head or its tail standing on its
  # own. Where the cut lands on a byte that begins a character it leaves whole
  # characters on both sides and what the rest is read as still stands; where
  # it lands inside one, the answer has to be asked again. Each string below
  # is read once before the cut, so the answer asked for after it is the one
  # the cut left behind.
  if UTF8STRING
    a = "あ"
    assert_true a.valid_encoding?
    a.delete_suffix!("\x82")   # cuts one byte off a three-byte character
    assert_equal "\xE3\x81".b, a.b
    assert_false a.valid_encoding?

    b = "あ"
    assert_true b.valid_encoding?
    b.delete_prefix!("\xE3".b)
    assert_equal "\x81\x82".b, b.b
    assert_false b.valid_encoding?

    # The same cut on the branch that slides the start of a shared buffer,
    # which writes no byte and so reaches no write helper of its own.
    base = "あ" * 100
    c = base.dup
    assert_true c.valid_encoding?
    c.delete_prefix!("\xE3".b)
    assert_false c.valid_encoding?
    assert_true base.valid_encoding?

    # A cut landing where a character begins leaves the answer standing, and
    # the answer it leaves is the right one.
    d = "あい"
    assert_true d.valid_encoding?
    d.delete_prefix!("あ")
    assert_equal "い", d
    assert_equal 1, d.length
    assert_true d.valid_encoding?

    e = "あ\n"
    assert_true e.valid_encoding?
    e.delete_suffix!("\n")
    assert_equal "あ", e
    assert_equal 1, e.length
    assert_true e.valid_encoding?

    # A string already read as broken is the one neither can answer for, since
    # a cut is as likely to have mended it as to have left it broken.
    f = "\xE3\x81あ"
    assert_false f.valid_encoding?
    f.delete_prefix!("\xE3\x81")
    assert_equal "あ", f
    assert_true f.valid_encoding?

    # Nothing matched is nothing cut, so what the string reads as stands.
    g = "あ"
    assert_true g.valid_encoding?
    assert_nil g.delete_prefix!("\x82")
    assert_nil g.delete_suffix!("\xE3")
    assert_equal 1, g.length
    assert_true g.valid_encoding?
  end
end

assert('String#encoding') do
  if UTF8STRING
    a = "あ"
    assert_equal Encoding::UTF_8, a.encoding
    assert_equal Encoding::BINARY, a.b.encoding
    assert_equal a, a.force_encoding(Encoding::BINARY)
    assert_equal a, a.force_encoding(Encoding::BINARY)
    assert_equal Encoding::BINARY, a.encoding
  else
    a = "hello"
    assert_equal Encoding::BINARY, a.encoding
  end
end

assert('String.new with encoding:') do
  s = String.new("abc", encoding: Encoding::BINARY)
  assert_equal "abc", s
  assert_equal Encoding::BINARY, s.encoding
  assert_equal Encoding::BINARY, String.new(encoding: "BINARY").encoding
  s = String.new("abc", encoding: "BINARY", capacity: 100)
  assert_equal Encoding::BINARY, s.encoding
  assert_raise(ArgumentError) { String.new("abc", encoding: "nope") }
  assert_raise(TypeError) { String.new("abc", encoding: nil) }
  assert_raise(ArgumentError) { String.new("abc", encoding: "BINARY", foo: 1) }
  # capacity: is still taken
  s = String.new("abc", encoding: Encoding::UTF_8, capacity: 1024)
  assert_equal "abc", s
  assert_raise(TypeError) { String.new(capacity: nil, encoding: "BINARY") }
  # without keywords, as before
  assert_equal "abc", String.new("abc")
  assert_equal "", String.new
  assert_equal Encoding::UTF_8, String.new.encoding
  if UTF8STRING
    # the source string keeps its encoding
    src = "\u3042"
    s = String.new(src, encoding: Encoding::BINARY)
    assert_equal 3, s.size
    assert_equal Encoding::UTF_8, src.encoding
    assert_equal 1, src.size
    s = String.new("\u3042".b, encoding: Encoding::UTF_8)
    assert_equal Encoding::UTF_8, s.encoding
    assert_equal 1, s.size
  end
end

assert('String#encoding survives a copy') do
  # A copy holds the same bytes, so it is byte-indexed exactly when the string
  # it copies is. The copy used to come back UTF-8, which made `size` and every
  # offset computed from it read the bytes as characters again.
  if UTF8STRING
    a = "\u{1F600}".b   # F0 9F 98 80: four bytes, one character
    assert_equal Encoding::BINARY, a.dup.encoding
    assert_equal Encoding::BINARY, a.clone.encoding
    assert_equal Encoding::BINARY, a.freeze.dup.encoding
    b = "hello"
    b.replace(a)
    assert_equal Encoding::BINARY, b.encoding
    # and a copy of a UTF-8 string is still UTF-8: the flag is copied, not set
    c = "\u{1F600}"
    assert_equal Encoding::UTF_8, c.dup.encoding
    d = "x".b
    d.replace(c)
    assert_equal Encoding::UTF_8, d.encoding
  end
end

assert('what a string built out of a byte-read string claims') do
  # A copy carries the byte reading with the bytes, and so does everything
  # else here that builds a string out of them: the pieces cut out of the
  # string, its repetitions and sums, and the strings its bytes are shoveled
  # or spliced into, the pads included.
  if UTF8STRING
    b = "\xE3\x81\x82".b   # the bytes of a three-byte character, read as bytes
    assert_equal Encoding::BINARY, b.dup.encoding
    assert_equal Encoding::BINARY, b.reverse.encoding
    # a piece cut out of the string, and a repetition of it
    assert_equal Encoding::BINARY, b[0].encoding
    assert_true b[0].valid_encoding?
    assert_equal Encoding::BINARY, b.chars[0].encoding
    assert_equal Encoding::BINARY, (171.chr * 2).encoding
    assert_true (171.chr * 2).valid_encoding?
    # a sum with a byte-read operand on either side
    assert_equal Encoding::BINARY, (171.chr + 171.chr).encoding
    assert_true (171.chr + 171.chr).valid_encoding?
    assert_equal Encoding::BINARY, ("abc" + 171.chr).encoding
    # a string the bytes were shoveled or spliced into
    s = ""
    s << 171.chr
    assert_equal Encoding::BINARY, s.encoding
    assert_true s.valid_encoding?
    assert_equal Encoding::BINARY, [171.chr, 171.chr].join.encoding
    assert_equal Encoding::BINARY, "ab".gsub("a", 171.chr).encoding
    # the receiver's bytes in wider clothes are read the way the receiver was
    assert_equal Encoding::BINARY, 171.chr.ljust(3).encoding
    assert_equal Encoding::BINARY, 171.chr.rjust(3).encoding
  end
end

assert('a string cut out of a byte-read string') do
  # A subrange of a byte-read string holds nothing but bytes of it, so it is
  # read the same way. Every piece used to come back UTF-8, handing bytes that
  # spell no character a claim they could not honor.
  if UTF8STRING
    b = "\xE3\x81\x82".b   # the bytes of a three-byte character, read as bytes
    each_char_pieces = []
    b.each_char { |c| each_char_pieces << c }
    [b[0], b[0, 2], b[1..-1], b.chars[1], each_char_pieces[2],
     b.byteslice(0, 2), b.dup.slice!(0)].each do |piece|
      assert_equal Encoding::BINARY, piece.encoding
      assert_true piece.valid_encoding?
    end
    assert_equal [0xE3], b[0].bytes
    assert_equal [0x81, 0x82], b[1..-1].bytes
    # what Integer#chr hands back for a stray byte stays byte-read when cut
    assert_equal Encoding::BINARY, 171.chr[0].encoding
    # splitting on a byte-read separator cuts byte-read pieces, and so does
    # splitting on line ends
    assert_equal Encoding::BINARY, b.split(b[1])[0].encoding
    assert_equal Encoding::BINARY, "a\nb".b.lines[0].encoding
    # a piece of a string read as UTF-8 goes on reading as UTF-8
    assert_equal Encoding::UTF_8, "あい"[1].encoding
    assert_equal "い", "あい"[1]
  end
end

assert('a string built by repeating a byte-read string') do
  # `*` lays the same bytes down over again, so what it builds is read the
  # way the receiver was.
  if UTF8STRING
    s = 171.chr * 2
    assert_equal [171, 171], s.bytes
    assert_equal Encoding::BINARY, s.encoding
    assert_true s.valid_encoding?
    assert_equal Encoding::BINARY, ("abc".b * 2).encoding
    assert_equal Encoding::UTF_8, ("あ" * 2).encoding
  end
end

assert('String#+ with a byte-read operand') do
  if UTF8STRING
    bin = 171.chr   # a byte spelling no character, read as bytes
    # a byte-read operand carrying a byte above ASCII hands the sum bytes no
    # other reading holds, so its reading wins
    [bin + bin, "abc" + bin, bin + "abc", "" + bin].each do |s|
      assert_equal Encoding::BINARY, s.encoding
      assert_true s.valid_encoding?
    end
    assert_equal [97, 98, 99, 171], ("abc" + bin).bytes
    # CRuby refuses these pairs outright; here the sum says nothing rather
    # than something false
    assert_equal Encoding::BINARY, ("あ" + bin).encoding
    assert_equal Encoding::BINARY, (bin + "あ").encoding
    # a byte-read operand of ASCII bytes reads as the other operand as it
    # stands, so it yields to it
    assert_equal Encoding::UTF_8, ("abc".b + "あ").encoding
    assert_equal Encoding::UTF_8, ("あ" + "abc".b).encoding
    assert_true ("abc".b + "あ").valid_encoding?
    # two byte-read operands stay byte-read even over ASCII bytes
    assert_equal Encoding::BINARY, ("abc".b + "def".b).encoding
    # and two UTF-8 operands are what they were
    assert_equal Encoding::UTF_8, ("あ" + "い").encoding
  end
end

assert('String#+ over two all-ASCII operands is not CRuby') do
  # Where both operands hold nothing but ASCII, CRuby keeps the receiver's
  # encoding and answers ASCII-8BIT for the first case below. The rule here is
  # symmetric in the operands instead: the one bit tracked says "bytes read as
  # bytes landed here", and ASCII bytes never say that, whichever side they
  # came from.
  #
  # This is where + and << part company, and on purpose. << changes a string
  # that was already being read some way and never takes that reading back
  # off; + builds one that was not being read at all. Following CRuby on +
  # alone would put it at odds with join, which builds a fresh string the same
  # way, and following it on join too would mean dropping the byte reading off
  # a string that carries it.
  if UTF8STRING
    assert_equal Encoding::UTF_8, ("abc".b + "def").encoding
    assert_equal Encoding::UTF_8, ("abc" + "def".b).encoding
    assert_equal Encoding::UTF_8, ["abc".b, "def"].join.encoding
    # the receiver of << keeps what it had, for the same pair
    s = "abc".b
    s << "def"
    assert_equal Encoding::BINARY, s.encoding
    # none of this moves once a byte above ASCII is in play on the byte-read
    # side, which is the case the rule exists for
    assert_equal Encoding::BINARY, ("a\xABz".b + "def").encoding
    assert_equal Encoding::BINARY, ("abc" + "a\xABz".b).encoding
    assert_equal Encoding::BINARY, ["a\xABz".b, "def"].join.encoding
  end
end

assert('bytes shoveled or spliced into a string') do
  # Bytes that were read as bytes and go above ASCII spell no character in
  # the string they are appended or spliced into, so they hand it the byte
  # reading along with themselves. ASCII bytes read the same under any
  # reading and move nothing.
  if UTF8STRING
    s = ""
    s << 171.chr
    assert_equal Encoding::BINARY, s.encoding
    assert_true s.valid_encoding?
    assert_equal [171], s.bytes
    # concat and interpolation reach the same append
    t = "abc"
    t.concat(171.chr)
    assert_equal Encoding::BINARY, t.encoding
    assert_equal Encoding::BINARY, "<#{171.chr}>".encoding
    # so do join and the replacement gsub splices in
    assert_equal Encoding::BINARY, [171.chr, 171.chr].join.encoding
    assert_equal Encoding::BINARY, ["a", 171.chr].join("-").encoding
    assert_equal Encoding::BINARY, "a\x80b".b.gsub("a", "-").encoding
    assert_equal Encoding::BINARY, "ab".gsub("a", 171.chr).encoding
    # ASCII bytes say nothing about the reading
    u = ""
    u << "abc".b
    assert_equal Encoding::UTF_8, u.encoding
    # an Integer is read as a code point, and a code point is a character
    v = ""
    v << 171
    assert_equal Encoding::UTF_8, v.encoding
    assert_equal [0xC2, 0xAB], v.bytes
    # a byte-read receiver reads everything as bytes already; CRuby lifts one
    # of ASCII bytes to the argument's reading, which is a claim this string
    # never makes, so it stays as it is
    w = "".b
    w << "あ"
    assert_equal Encoding::BINARY, w.encoding
    assert_equal [0xE3, 0x81, 0x82], w.bytes
    # a splice into the middle or the front is the same landing
    x = "ab"
    x.insert(1, 171.chr)
    assert_equal Encoding::BINARY, x.encoding
    assert_equal [97, 171, 98], x.bytes
    y = "ab"
    y.prepend(171.chr)
    assert_equal Encoding::BINARY, y.encoding
    z = "ab"
    z[0, 1] = 171.chr
    assert_equal Encoding::BINARY, z.encoding
    assert_true z.valid_encoding?
    # and a splice of ASCII bytes moves nothing, wherever it lands
    za = "ab"
    za.insert(1, "x".b)
    za.prepend("y".b)
    za[0, 1] = "z".b
    assert_equal Encoding::UTF_8, za.encoding
  end
end

assert('String#append_as_bytes leaves the reading alone') do
  # append_as_bytes takes only the bytes of what it is given; the receiver's
  # reading does not move, whatever lands in it. CRuby specifies exactly this.
  if UTF8STRING
    s = "あ"
    s.append_as_bytes(171)
    assert_equal Encoding::UTF_8, s.encoding
    assert_false s.valid_encoding?
    assert_equal [0xE3, 0x81, 0x82, 171], s.bytes
    t = "あ"
    t.append_as_bytes(171.chr)
    assert_equal Encoding::UTF_8, t.encoding
    assert_equal [0xE3, 0x81, 0x82, 171], t.bytes
  end
end

assert('a byte-read string padded to width') do
  # ljust, rjust and center hand back the receiver's bytes in wider clothes,
  # so the result is read the way the receiver was, ASCII bytes and all. A
  # pad read as bytes marks the result the way any appended byte-read bytes
  # do.
  if UTF8STRING
    s = 171.chr
    [s.ljust(3), s.rjust(3), s.center(4)].each do |padded|
      assert_equal Encoding::BINARY, padded.encoding
      assert_true padded.valid_encoding?
    end
    assert_equal [171, 32, 32], s.ljust(3).bytes
    assert_equal [32, 32, 171], s.rjust(3).bytes
    assert_equal [32, 171, 32, 32], s.center(4).bytes
    # an ASCII receiver read as bytes keeps the byte reading too
    assert_equal Encoding::BINARY, "abc".b.ljust(5).encoding
    assert_equal Encoding::BINARY, "abc".b.rjust(5).encoding
    assert_equal Encoding::BINARY, "abc".b.center(5).encoding
    # a byte-read pad above ASCII marks a plain receiver's result
    assert_equal Encoding::BINARY, "ab".center(4, 255.chr).encoding
    # a byte-read pad of ASCII bytes moves nothing
    assert_equal Encoding::UTF_8, "ab".center(4, "-".b).encoding
    assert_equal Encoding::UTF_8, "あ".center(3).encoding
  end
end

assert('a byte-read string converted case') do
  # Bytes read as bytes spell no characters, so a case conversion has nothing
  # above ASCII to map and hands back the bytes it was given, still read as
  # bytes. The same bytes read as UTF-8 spell "Ä", which maps where the
  # build holds a table for it; where case follows ASCII there is nothing to
  # map and the two readings answer alike.
  if UTF8STRING
    s = "\xC3\x84B".b
    assert_equal [195, 132, 98], s.downcase.bytes
    assert_equal [195, 132, 66], s.upcase.bytes
    assert_equal [195, 132, 98], s.capitalize.bytes
    assert_equal Encoding::BINARY, s.downcase.encoding
    # swapcase and casecmp? reach the same byte-read arm through their own
    # readers, one by the walk and the other by mrb_str_single_byte_p.
    assert_equal [195, 132, 98], s.swapcase.bytes
    assert_true s.casecmp?("\xC3\x84b".b)
    if UNICODECASE
      assert_equal [195, 164, 98], "\xC3\x84B".downcase.bytes
    else
      assert_equal [195, 132, 98], "\xC3\x84B".downcase.bytes
    end
  end
end

assert('a byte-read string cut in three') do
  # `partition` and `rpartition` cut their pieces out of the receiver's bytes,
  # so the head and the tail are read the way the receiver was. The middle
  # piece is the separator that was handed in and is read the way that was;
  # where no separator is found there is none to hand back, and the empty
  # pieces stand for places in the receiver instead.
  if UTF8STRING
    b = "a\xABb".b
    bin = Encoding::BINARY
    utf = Encoding::UTF_8
    assert_equal ["", "a", "\xABb"], b.partition("a")
    assert_equal ["a\xAB", "b", ""], b.rpartition("b")
    assert_equal [bin, utf, bin], b.partition("a").map { |piece| piece.encoding }
    assert_equal [bin, utf, bin], b.rpartition("b").map { |piece| piece.encoding }
    assert_true b.partition("a")[2].valid_encoding?
    # where the separator is found nowhere, the two empty pieces stand for
    # places in the receiver and are read the way it is
    assert_equal [bin, bin, bin], b.partition("x").map { |piece| piece.encoding }
    assert_equal [bin, bin, bin], b.rpartition("x").map { |piece| piece.encoding }
    # an empty separator cuts nothing off either end
    assert_equal [bin, utf, bin], b.partition("").map { |piece| piece.encoding }
    assert_equal [bin, utf, bin], b.rpartition("").map { |piece| piece.encoding }
    # a separator read as bytes hands its own reading to the middle piece alone
    assert_equal [utf, bin, utf], "aあb".partition("a".b).map { |piece| piece.encoding }
    assert_equal [utf, bin, utf], "aあb".rpartition("b".b).map { |piece| piece.encoding }
    # a receiver read as UTF-8 goes on being read that way
    assert_equal [utf, utf, utf], "あい".partition("あ").map { |piece| piece.encoding }
  end
end

assert('minrepro') do
  [->(s) { s << "z" }].each do |op|
    ["abc", "a" * 100, "", "a" * 31, "a" * 32].each do |base|
      warm = base.dup
      warm.length
      cold = base.dup
      op.call(warm)
      op.call(cold)
      assert_equal cold.chars.size, warm.chars.size
    end
  end
end

assert('Encoding::US_ASCII') do
  assert_equal "US-ASCII", Encoding::US_ASCII
end

assert("String#force_encoding with US-ASCII") do
  s = "ab".dup
  assert_same s, s.force_encoding("US-ASCII")
  assert_equal Encoding::BINARY, s.encoding
  assert_equal Encoding::BINARY, "ab".dup.force_encoding(Encoding::US_ASCII).encoding
  assert_equal Encoding::BINARY, "ab".dup.force_encoding("ascii").encoding
  # read a byte at a time, as CRuby reads US-ASCII
  assert_equal 2, "\xffa".dup.force_encoding("US-ASCII").length
end

assert('String#force_encoding on a frozen string') do
  s = "frozen literal".freeze
  enc = s.encoding
  assert_raise(FrozenError) { s.force_encoding("BINARY") }
  assert_equal enc, s.encoding
end
