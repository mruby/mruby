# The groups a match answers with, over subjects long enough that the
# searches hold many threads, or many backtracking entries, for many
# positions: what each thread captured stays its own however the state that
# holds it is laid out.

assert('Regexp capture slots: leftmost-first among threads') do
  assert_equal ["abcd", "a", "bcd", ""], "abcd".match(/(a|ab)(c|bcd)(d*)/).to_a
  assert_equal ["abcd", "ab", "c", "d"], "abcd".match(/(ab|a)(c|bcd)(d*)/).to_a
  assert_equal ["xyz", "x", "y", nil, "z"], "xyz".match(/(x)(y)?(q)?(z)/).to_a
end

assert('Regexp capture slots: a long run of iterations') do
  s = ("ab" * 150) + "c"
  m = s.match(/((a)|(b))+c/)
  assert_equal 0, m.begin(0)
  assert_equal "b", m[1]
  assert_equal "a", m[2]
  assert_equal "b", m[3]
  m = s.match(/(?:(a)(b))*(c)/)
  assert_equal 0, m.begin(0)
  assert_equal ["a", "b", "c"], m.captures
  assert_equal ["a", "bc"], s.match(/(a|ab|b)*?(bc)/).captures
end

assert('Regexp capture slots: many threads alive at once') do
  t = ("a" * 120) + "b"
  assert_equal ["a", "b"], t.match(/(a|aa|aaa)*(b)/).captures
  assert_equal [117, 3], t.match(/(a+)(a{3})b/).captures.map(&:size)
  assert_equal [[50, 70, 1]], t.scan(/(a{50})(a*)(b)/).map { |g| g.map(&:size) }
end

assert('Regexp capture slots: more groups than the inline pool') do
  g17 = /(a)(b)(c)(d)(e)(f)(g)(h)(i)(j)(k)(l)(m)(n)(o)(p)(q)/
  u = ("z" * 100) + "abcdefghijklmnopq" + ("z" * 100)
  assert_equal "abcdefghijklmnopq", u.match(g17).captures.join
  assert_equal 100, u.match(g17).begin(0)
  assert_equal 120, u.sub(/(z+)(a)(b)/) { "#{$1.size}#{$2}#{$3}" }.size
  v = (1..200).map { |i| "k#{i}=v#{i}" }.join(";")
  w = v.gsub(/k(\d+)=v(\d+)/) { $1 == $2 ? "ok" : "ng" }
  assert_equal [], w.split(";").reject { |e| e == "ok" }
  assert_equal 599, w.size
end

assert('Regexp capture slots: the backtracker holding many entries') do
  need_backtracking_stack
  x = ("ab" * 100) + "ab"
  assert_equal [1, 199], x.match(/(\w)(.*)\1/).captures.map(&:size)
  assert_equal 202, x.match(/(ab)(?:\1)+$/)[0].size
  y = ("x" * 80) + "q" + ("x" * 80)
  assert_equal 80, y.match(/(x+)q\1/)[1].size
  assert_equal [79, 1], y.match(/(x*)(x+)q\2/).captures.map(&:size)
end

assert('Regexp capture slots: capture-free alternations, empty loops, and \K') do
  # Capture-free patterns (ncap == 2): group 0 start/end carried by value
  m = "xxxyyyzzz".match(/(?:a|b|yyy|yy)+z/)
  assert_equal [3, 7], m.offset(0)
  assert_equal "yyyz", m[0]

  m = "aaab".match(/(?:a*)*b/)
  assert_equal [0, 4], m.offset(0)

  m = "xxab".match(/(?:a|ab)*?b/)
  assert_equal [2, 4], m.offset(0)

  # \K without explicit capture groups still allocates keep_slot (ncap == 4)
  m = "foobar".match(/foo\Kbar/)
  assert_equal "bar", m[0]
  assert_equal [3, 6], m.offset(0)
  assert_equal 0, ("foobar" =~ /foo\Kbar/)

  m = "xxfoo123bar".match(/(?:foo|bar)+\K\d+/)
  assert_equal "123", m[0]
  assert_equal 2, ("xxfoo123bar" =~ /(?:foo|bar)+\K\d+/)

  m = "abc".match(/(?:a\Kb|a)c/)
  assert_equal "bc", m[0]
  assert_equal [1, 3], m.offset(0)
end

assert('Regexp capture slots: COW sharing and compaction under wide forks') do
  # Many forked threads sharing the same capture slot before mutating
  s = ("a" * 80) + "b"
  m = s.match(/(a?)(?:a|aa|aaa|aaaa|aaaaa)*?(a+)(b)/)
  assert_equal ["a", "a" * 79, "b"], m.captures

  # Branches sharing a parent capture must not clobber each other on RE_SAVE
  m = "abcd".match(/(a)(?:(b)(c)x|(b)c(d))/)
  assert_equal ["a", nil, nil, "b", "d"], m.captures

  # Empty-matchable loop with capture and non-greedy fork
  m = "aab".match(/(a*)*(b)/)
  assert_equal ["", "b"], m.captures
  m = "aab".match(/(a*)*?(b)/)
  assert_equal ["aa", "b"], m.captures

  # Wide alternation before a capture triggers compaction when curr.count > pool_next
  pat = Regexp.new("(?:" + (1..40).map { |i| "a{#{i}}" }.join("|") + ")(b+)(c)")
  t = ("a" * 50) + "bbbc"
  m = t.match(pat)
  assert_equal ["bbb", "c"], m.captures
  assert_equal 10, m.begin(0)
end
