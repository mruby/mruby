# A search that finds no byte a match can start with ends before its first
# step. The next search on the same pattern goes on from the keys that one
# was given, and still reads the marks earlier searches left as unvisited:
# a run of such searches between matches leaves every match where it was.
# (Each pattern below has an empty-matching loop, so a search reserves more
# than one key per step.)

assert('Regexp searches that skip every position keep later matches') do
  [
    [/(?:x*)*(?:a|b)/,       [0, 6, 0, 0, 2, 2]],
    [/(x*)*(a|b)/,           [0, 6, 0, 0, 2, 2]],
    [/(?:(?:y?)*z?)+[ab]c?/, [2, 6, 2, 0, 3, 2]],
  ].each do |re, expected|
    first = "xxa" =~ re
    hits = 0
    3000.times do |i|
      hits += 1 if "zzzz" =~ re
      hits += 1 if i % 500 == 0 && "xxb" =~ re
    end
    assert_equal expected, [first, hits, "xxa" =~ re, "b" =~ re,
                            re.match("qqxa")&.begin(0), "zz-a-zz-b".scan(re).size]
  end
end

assert('Regexp visited generation reuse on unanchored runs and loops') do
  # Unanchored greedy/non-greedy runs where existing threads revisit pc=1
  s = ("x" * 200) + "needle"
  assert_equal 0, (s =~ /.*needle/)
  assert_equal [0, 206], s.match(/.*needle/).offset(0)
  assert_nil(("x" * 200) =~ /.*needle/)
  assert_equal ["x" * 200, "needle"], s.match(/(.*)(needle)/).captures
  assert_equal ["x" * 200, "needle"], s.match(/(.*?)(needle)/).captures

  # Unanchored run where earlier attempt dies and later attempt must still seed
  t = "aaaaXaaab"
  assert_equal [5, 9], t.match(/a+b/).offset(0)
  assert_equal ["aaa", "b"], t.match(/(a+)(b)/).captures

  # Empty-matchable loops (loop_depth > 0) during unanchored runs
  assert_equal [6, 10], "zzzaaXaaab".match(/(?:a?)+b/).offset(0)
  assert_equal ["", "b"], "zzzaaXaaab".match(/(a*)*(b)/).captures
  assert_equal ["aaa", "b"], "zzzaaXaaab".match(/(a*)*?(b)/).captures
  assert_equal ["", "b"], "xab".match(/((?:a?)*)+(b)/).captures

  # Zero-width assertions at interior positions and at str_end
  assert_equal [4, 7], "foo bar".match(/\bbar/).offset(0)
  assert_equal [4, 7], "foo bar".match(/\w*\bbar/).offset(0)
  assert_equal [3, 3], "abc".match(/z*$/).offset(0)
  assert_equal [0, 3], "abc".match(/a*bc$/).offset(0)
  assert_equal [3, 5], "ab\ncd".match(/^cd/).offset(0)
  assert_equal [3, 5], "ab\ncd".match(/(?:x+|^)cd/).offset(0)

  # Multibyte chars interleaved with ASCII (deferred multibyte threads)
  if "あ".size == 1
    u = "xxああyyいzzb"
    assert_equal [0, u.size], u.match(/.*いzzb/).offset(0)
    assert_equal [2, u.size], u.match(/あ.+b/).offset(0)
    assert_equal "いzzb", u.match(/[いz]+b/)[0]
    assert_nil u.match(/.*う/)
  end
end
