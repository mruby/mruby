# A pattern the Pike VM can run is tried with the backtracker first, within a
# step budget, and searched again with the Pike VM when the trial runs out.
# The limits the trial reaches are never the search's answer.

assert('Regexp trial falls back on a long subject instead of raising') do
  n = 2 * Regexp::STACK_LIMIT
  # (a|b)* over n a's holds a choice point per byte, past the stack limit
  re = /(a|b)*c/
  m = re.match("a" * n + "c")
  assert_equal 0, m.begin(0)
  assert_equal "a", m[1]
  m = re.match("a" * n + "xc")
  assert_equal n + 1, m.begin(0)
  assert_nil m[1]
  # the same pattern still answers a short subject after the fallback
  assert_equal ["abc", "b"], re.match("xabc").to_a
end

assert('Regexp trial and Pike VM answer the same captures') do
  pad = "-" * (2 * Regexp::STACK_LIMIT) + "?!"
  [
    ['(x|xy)(z|yzw)(w*)', ["xyzw", "xyzwww", "xzw"]],
    ['(\w+)\s+(\w+)?', ["xy zz", "x  ", "z x y"]],
    ['((x)|y)+', ["xyxy", "yx", "yyy"]],
    ['(x+)(y*)(x*)', ["xxyyxx", "yx", "zx"]],
    ['(?:(x)|(y)|(z))+', ["xyz", "zyx", "zz"]],
    ['(x{1,3})(x{0,2})y', ["xxxxxy", "xy", "xxxy"]],
    ['^(\w+)$|(z)', ["xy\nz", "zz", "x y"]],
  ].each do |src, subjects|
    # The second alternative makes the trial run out on `pad`, which leaves
    # `piked` with the Pike VM alone; `tried` has not met it. The group makes
    # it another source, as a Regexp of the same one shares its pattern.
    whole = "#{src}|(?:-|=)*!"
    piked = Regexp.new(whole)
    assert_equal 2 * Regexp::STACK_LIMIT + 1, piked.match(pad).begin(0)
    subjects.each do |s|
      tried = Regexp.new("(?:#{whole})")
      assert_equal piked.match(s)&.to_a, tried.match(s)&.to_a, "#{src} =~ #{s.inspect}"
    end
  end
end

assert('Regexp trial does not raise on a nested quantifier') do
  # exponential for a backtracker, linear for the Pike VM
  assert_nil(/(x+x+)+y/ =~ "x" * 40 + "zy")
  assert_equal 41, (/(x|x)*y/ =~ "x" * 40 + "zy")
  assert_equal 41, (/(x+x+)+y/ =~ "x" * 40 + "zxxy")
end

assert('Regexp empty iteration that sets a capture goes round again in both engines') do
  # Onigmo counts an iteration that consumed nothing as one when it changed
  # the state of a capture; the answers are CRuby's.
  pad = "-" * (2 * Regexp::STACK_LIMIT) + "?!"
  [
    ['(?:^()|..)+$', "ab", ["ab", ""]],
    ['(^()|..)+$', "ab", ["ab", "ab", ""]],
    ['(?:(^|^\b)?|b)*$', "b", ["b", ""]],
    ['(b(b?)+|b?)*$', "bb", ["bb", "", ""]],
    ['(b(b?)+)*$', "bb", ["bb", "bb", ""]],
    ['(b()+)*$', "bb", ["bb", "b", ""]],
  ].each do |src, s, expected|
    whole = "#{src}|(?:-|=)*!"
    piked = Regexp.new(whole)
    piked.match(pad)
    assert_equal expected, piked.match(s).to_a, "Pike VM: #{src} =~ #{s.inspect}"
    tried = Regexp.new("(?:#{whole})")
    assert_equal expected, tried.match(s).to_a, "backtracker: #{src} =~ #{s.inspect}"
  end
end

assert('Regexp nested empty iterations answer the captures of CRuby 4.0') do
  # CRuby 3.2 reported group 1 as the text here; 4.0 reports the empty
  # iteration that ended the outer repetition, and so do both engines.
  pad = "-" * (2 * Regexp::STACK_LIMIT) + "?!"
  a = '((?:(?:){1,1}|ab(?:))(^|^^\b)+|a*)+((?:){1,2}b|b)*$'
  b = '((a^|.?^)+(?:)(?:)|(b{1,1}|^)*.*$)+$'
  [
    [a, "a", ["a", "", "", nil]],
    [a, "ab", ["ab", "", "", "b"]],
    [a, "aab", ["aab", "", "", "b"]],
    [a, "abb", ["abb", "", "", "b"]],
    [a, "aaaa", ["aaaa", "", "", nil]],
    [b, "b", ["b", "", "", "b"]],
    [b, "bab\na", ["bab", "", "", "b"]],
  ].each do |src, s, expected|
    whole = "#{src}|(?:-|=)*!"
    piked = Regexp.new(whole)
    piked.match(pad)
    assert_equal expected, piked.match(s).to_a, "Pike VM: #{src} =~ #{s.inspect}"
    tried = Regexp.new("(?:#{whole})")
    assert_equal expected, tried.match(s).to_a, "backtracker: #{src} =~ #{s.inspect}"
    assert_equal expected, Regexp.new(src).match(s).to_a, "plain: #{src} =~ #{s.inspect}"
  end
end
