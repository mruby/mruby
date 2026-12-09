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

assert('Regexp compile fast paths: literals, named-group guard, and no-RE_CHAR') do
  # Pure literals skip first-set, end-anchor, required, and empty-loop passes
  assert_equal 6, "hello world!" =~ /world/
  assert_nil "hello" =~ /world/
  assert_equal 0, "" =~ //

  # has_named_group memchr guard edge cases
  m1 = "ab".match(/(a)(b)/)
  assert_equal ["a", "b"], m1.captures
  m2 = "ab".match(/a?(b)/)
  assert_equal ["b"], m2.captures
  m3 = "ab".match(/(?<x>a)(b)/)
  assert_equal ["a"], m3.captures
  assert_equal "a", m3[:x]
  m4 = "ab".match(/(?'x'a)(b)/)
  assert_equal ["a"], m4.captures
  m5 = "(ab".match(/[(](?<x>a)(b)/)
  assert_equal ["a"], m5.captures

  # No-RE_CHAR patterns bail out of compute_required with zero heap allocation
  assert_equal "123", "abc123def"[/\d+/]
  assert_nil "abcdef"[/\d+/]
  assert_equal "ab 12", "--ab 12--"[/[a-z]+\s+[0-9]+/]
end

assert('Regexp compile fast paths: lookbehind with named-group guard and no-RE_CHAR') do
  need_backtracking_stack
  m6 = "ab".match(/(?<=a)(b)/)
  assert_equal ["b"], m6.captures
  assert_equal "99", "foo99"[/((?<=foo))\d+/]
  assert_nil "bar99"[/((?<=foo))\d+/]
end

assert('Regexp compile fast paths: loop and >200-instruction heap fallback') do
  # No-loop patterns return 0 from mark_empty_loops without allocation
  assert_equal "bar", "xxbaryy"[/foo|bar|baz/]
  assert_equal "a1", "a1"[/\A[a-z][0-9]\z/]

  # Short inline empty-body loops (n <= 128)
  assert_equal "aaab", "aaab"[/(a*)*b/]
  assert_equal "c", "c"[/((?:a?)*)*c/]
  assert_equal "", "zzz"[/(a*)*/]

  # Large >200-instruction program with required literal AND empty-body loops
  # forces heap fallback in compute_required and mark_empty_loops
  prefix_alts = (0...60).map { |i| "k#{i}:" }.join("|")
  re_large = Regexp.new("(?:" + prefix_alts + ")(?:a*)*END\\d+")
  assert_equal "k59:aaaEND7", "xxx k59:aaaEND7 yyy"[re_large]
  assert_equal "k0:END0", "k0:END0"[re_large]
  assert_nil "xxx k59:aaa yyy" =~ re_large
  assert_nil "xxx END7 yyy" =~ re_large

  # Large >200-instruction program with NO loops and required literal
  re_noloop = Regexp.new("(?:" + prefix_alts + ")TAIL")
  assert_equal "k42:TAIL", "zz k42:TAIL zz"[re_noloop]
  assert_nil "zz k42:HEAD zz" =~ re_noloop
end
