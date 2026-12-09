# A pattern whose program runs past 65535 instructions -- an alternation of
# 12,000 three-character words, each character three UTF-8 bytes -- compiles
# and matches as CRuby's does. Its jumps reach past 16 bits.

assert('Regexp program past 65535 instructions') do
  skip unless __ENCODING__ == "UTF-8"
  words = (0...12000).map do |i|
    [0x4E00 + i % 4000, 0x4E00 + (i * 7) % 4000, 0x4E00 + i / 4000].map { |c| c.chr("UTF-8") }.join
  end
  re = Regexp.new("(?:" + words.join("|") + ")!")
  assert_equal 48004, re.source.size
  s = "x#{words[0]}! y#{words[11999]}! z#{words[5000]}? #{words[7777]}!"
  assert_equal [4, 4, 4], s.scan(re).map(&:size)
  assert_nil "nothing here" =~ re
  assert_equal 1, s =~ re
  lit = Regexp.union(words[0, 3000] + ["end"])
  assert_equal 4, "the end" =~ lit
end

assert('Regexp compilation with many quantifiers, alternations, and multi-branch lookbehinds') do
  # Many sequential optional / star / ranged / possessive quantifiers
  re_q = Regexp.new((1..300).map { |i| "a#{i % 10}?b*c{0,2}" }.join)
  assert_true re_q.match?("a1" + ("a" * 300))
  assert_true re_q.match?("a" * 300)
  assert_false re_q.match?("z" * 10)

  # Many alternations inside a long sequence
  re_alt = Regexp.new((1..200).map { |i| "(?:x#{i}|y#{i}|z#{i})" }.join)
  sample = (1..200).map { |i| (i % 3 == 0 ? "x" : (i % 3 == 1 ? "y" : "z")) + i.to_s }.join
  assert_equal 0, (sample =~ re_alt)
  assert_equal sample, $~[0]
  assert_nil ("nope" =~ re_alt)

  # Multi-branch variable-width lookbehind after preceding code (fixup_from = sub_start)
  need_backtracking_stack
  prefix_part = (1..40).map { |i| "k#{i}?" }.join
  lb_re = Regexp.new("(?:" + prefix_part + ")?(?<=a|bc|def|ghij)TARGET")
  assert_equal "TARGET", "aTARGET"[lb_re]
  assert_equal "TARGET", "bcTARGET"[lb_re]
  assert_equal "TARGET", "defTARGET"[lb_re]
  assert_equal "TARGET", "ghijTARGET"[lb_re]
  assert_nil "zzTARGET"[lb_re]

  # Possessive quantifier + {0} with capture group + deferred lookbehind
  re_mix = Regexp.new("(?<g>ab){0}(?<=\\g<g>)(?:c?)*+d*e")
  assert_equal "ccde", "abccde"[re_mix]
  assert_nil "xxccde"[re_mix]
end
