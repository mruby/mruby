# A pattern may hold more than 256 character classes: the table grows to what
# the pattern needs. Built at run time and as a literal, each matching as
# CRuby's does.

assert('Regexp holds more than 256 character classes') do
  skip unless __ENCODING__ == "UTF-8"
  alts = (0...400).map { |i| "[#{(0x4E00 + i).chr("UTF-8")}#{(0x3041 + i % 80).chr("UTF-8")}]q" }
  re = Regexp.new(alts.join("|"))
  s = "a#{(0x4E00 + 399).chr("UTF-8")}q b#{(0x4E00 + 7).chr("UTF-8")}q cぁq"
  assert_equal ["侏q", "万q", "ぁq"], s.scan(re)
  assert_nil "nothing" =~ re
end

assert('Regexp literal of many character classes') do
  lit = /[a1][b2][c3][d4][e5][f6][g7][h8][i9][j0]|[k1][l2][m3][n4][o5][p6][q7][r8][s9][t0]/
  assert_equal [], "a1b2c3d4e5f6g7h8i9j0 k1".scan(lit)
  assert_equal ["abcdefghij", "k2m4o6q8s0"], "abcdefghij k2m4o6q8s0".scan(lit)
end

assert('Regexp deduplicates positive and negated identical classes') do
  re = /\A[a-z][^a-z][a-z][^a-z]\z/
  assert_equal 0, re =~ "a1b!"
  assert_nil re =~ "1a2b"
  assert_nil re =~ "aabb"
  assert_nil re =~ "A1b!"

  # Same spelling under (?i:) and (?-i:) produces different classes and must not collide
  re_ci = /\A(?i:[a-z])(?-i:[a-z])(?i:[^a-z])(?-i:[^a-z])\z/
  assert_equal 0, re_ci =~ "Aa1B"
  assert_nil re_ci =~ "AA1B"
  assert_nil re_ci =~ "AaBB"
  assert_nil re_ci =~ "Aa1b"
end

assert('Regexp caches repeated shorthand classes') do
  re = /\A\d\D\w\W\s\S\h\H\d\D\w\W\s\S\h\H[0-9][0-9a-fA-F]\z/
  assert_equal 0, re =~ "1a_! xfz2b9@ yaG5F"
  assert_nil re =~ "11_! xfz2b9@ yaG5F"
  assert_nil re =~ "1a_! xfz2b9@ yaG5G"

  # Repeated shorthands alongside /i literals do not interfere with literal_cp
  re_mix = Regexp.new('\d' * 40 + 'abcdef' + '\w' * 40 + 'abcdef', Regexp::IGNORECASE)
  assert_equal 0, re_mix =~ ('1' * 40 + 'AbCdEf' + 'z' * 40 + 'aBcDeF')
  assert_nil re_mix =~ ('1' * 40 + 'AbCdEg' + 'z' * 40 + 'aBcDeF')
end

assert('Regexp deduplicates repeated POSIX brackets without colliding across (?i:)') do
  re_posix = /\A(?i:[[:upper:]])(?-i:[[:upper:]])(?i:[[:upper:]])(?-i:[[:upper:]])\z/
  assert_equal 0, re_posix =~ "aAbB"
  assert_nil re_posix =~ "aabB"
  assert_nil re_posix =~ "aAbb"
end

assert('Regexp deduplicates classes across inline-to-heap growth (>256 distinct)') do
  skip unless __ENCODING__ == "UTF-8"
  # 300 distinct classes followed by duplicates of early and late classes, plus /i literals
  distinct = (0...300).map { |i| "[#{(0x4E00 + i).chr("UTF-8")}#{(0x3041 + i % 80).chr("UTF-8")}]" }
  re = Regexp.new("(?i:abc)" + distinct.join("|") + "|" + distinct[0] + distinct[299] + "(?i:abc)")
  c0 = 0x4E00.chr("UTF-8")
  c299 = (0x4E00 + 299).chr("UTF-8")
  assert_equal "#{c0}#{c299}AbC", "#{c0}#{c299}AbC"[re]
  assert_equal "ABC#{c0}", "ABC#{c0}"[re]
  assert_equal c299, c299[re]
  assert_nil "zzz" =~ re
end

assert('Regexp spills literal_cp (>32) and hash buckets (>64) cleanly') do
  # >32 and >64 distinct ASCII classes (pure ASCII so it runs on non-UTF-8 builds too)
  classes = (0...75).map { |i| "[#{('a'.ord + (i % 26)).chr}#{('0'.ord + (i / 26)).chr}#{(33 + i % 15).chr}]" }
  re = Regexp.new("\\A(?:" + classes.join("|") + "|" + classes[0] + classes[35] + classes[74] + ")\\z")
  assert_true re.match?("!")
  assert_true re.match?("a")
  assert_true re.match?("j")
  assert_true re.match?("a1w")
  assert_false re.match?("ZZZZ")

  # All 52 ASCII letters under /i (52 distinct literal_class entries > 32 inline cap,
  # plus collisions mod 64 since 'A'=65 == 1 mod 64 and 'a'=97 == 33 mod 64)
  pat52 = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"
  re52 = Regexp.new("\\A" + pat52 + pat52 + "\\z", Regexp::IGNORECASE)
  assert_true re52.match?(pat52.downcase + pat52.upcase)
  assert_false re52.match?(pat52 + pat52.chop + "!")

  # Nested groups (>8 inline levels) and nested char classes (>2 inline class levels)
  deep_grp = "(" * 12 + "abc" + ")" * 12
  assert_equal 0, Regexp.new(deep_grp) =~ "abc"
  deep_cls = "[a[b[c[d&&[c-e]]]]]"
  re_cls = Regexp.new("\\A" + deep_cls + "\\z")
  assert_true re_cls.match?("a")
  assert_true re_cls.match?("d")
  assert_false re_cls.match?("e")

  # >64 distinct /i Unicode letters (forces literal_head bucket collisions mod 64)
  if __ENCODING__ == "UTF-8" && "Ā".downcase == "ā"
    # 26 ASCII + 24 Latin Extended-A (U+0100..U+012E step 2) + 32 Cyrillic (U+0410..U+042F) = 82 distinct
    lat = (0...24).map { |i| (0x0100 + i * 2).chr("UTF-8") }.join
    cyr = (0...32).map { |i| (0x0410 + i).chr("UTF-8") }.join
    src = "abcdefghijklmnopqrstuvwxyz" + lat + cyr
    re_uni = Regexp.new("\\A" + src + "\\z", Regexp::IGNORECASE)
    assert_true re_uni.match?(src.downcase)
    assert_true re_uni.match?(src.upcase)
    assert_false re_uni.match?(src.downcase.chop + "!")
  end
end
