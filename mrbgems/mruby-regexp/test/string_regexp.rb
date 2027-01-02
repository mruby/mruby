assert("String#scan return shape") do
  # No capture group: an array of the matched strings.
  assert_equal ["a", "b", "c"], "abc".scan(/\w/)
  # Any capture group: an array per match holding that match's captures, so a
  # single group still yields one-element arrays (not bare strings).
  assert_equal [["x"], ["x"]], "xyxy".scan(/(x|xy)+/)
  assert_equal [["a", "1"], ["b", "2"]], "a1b2".scan(/(\w)(\d)/)
  assert_equal [["cat"], ["dog"]], "cats dogs".scan(/(cat|dog)s?/)
  # A group that did not participate is nil inside the per-match array.
  assert_equal [[nil]], "".scan(/(a|ab)*/)
  collected = []
  "foo".scan(/(o)/) { |m| collected << m }
  assert_equal [["o"], ["o"]], collected
end

assert("String#scan hands its block the globals of the match it is given") do
  # The block form used to collect every match before yielding any, so the
  # globals stood at the last match for every call of the block and $1 was the
  # same string throughout.
  seen = []
  "a1b2c3".scan(/(\d)/) { seen << [$~.begin(0), $&, $`, $', $1] }
  assert_equal [[1, "1", "a", "b2c3", "1"],
                [3, "2", "a1b", "c3", "2"],
                [5, "3", "a1b2c", "", "3"]], seen
  # a pattern with no group publishes the same way
  seen = []
  "aXbXc".scan(/X/) { seen << [$~.begin(0), $`, $'] }
  assert_equal [[1, "a", "bXc"], [3, "aXb", "c"]], seen
  # and the last match stays published after the call, as it does without a
  # block, while a scan that matched nothing leaves the globals cleared
  "a1b2".scan(/(\d)/) { }
  assert_equal 3, $~.begin(0)
  assert_equal "2", $1
  "a1b2".scan(/(z)/) { }
  assert_nil $~
  assert_nil $1
  # the block form answers the receiver, the bare form the matches
  assert_equal "abc", "abc".scan(/\w/) { }
end

assert("String#scan of a multibyte subject reports byte-correct globals") do
  skip unless __ENCODING__ == "UTF-8"
  seen = []
  "あXいXう".scan(/X/) { seen << [$~.begin(0), $`, $'] }
  assert_equal [[1, "あ", "いXう"], [3, "あXい", "う"]], seen
end

assert("String#scan with a block that changes the receiver") do
  # `rb_str_scan` searches for the next match in the receiver as the block
  # left it, and the match it leaves behind is a search once more from the
  # offset the last match was found from, so a block that writes the match
  # away leaves nil where the loop used to republish the match it had.
  s = "hello"
  seen = []
  s.scan(/l/) { |m| seen << m; s.upcase! }
  assert_equal ["l"], seen
  assert_equal "HELLO", s
  assert_nil $~
  s = "hello"
  n = 0
  seen = []
  s.scan(/l/) { |m| seen << m; n += 1; s.upcase! if n == 2 }
  assert_equal ["l", "l"], seen
  assert_nil $~
  # a change that leaves the match where it was leaves it behind, on the
  # changed string
  s = "hello"
  s.scan(/(l)/) { s.tr!("h", "H") }
  assert_equal "l", $&
  assert_equal "l", $1
  assert_equal "Hel", $`
  assert_equal "o", $'
  assert_equal "Hello", $~.string
  # a match the block writes in after the current one is found
  s = "abcd"
  seen = []
  s.scan(/b/) { |m| seen << m; s[3] = "b" }
  assert_equal ["b", "b"], seen
  assert_equal "abc", $`
  s = "abc"
  seen = []
  s.scan(//) { |m| seen << m; s.upcase! }
  assert_equal ["", "", "", ""], seen
  assert_equal "ABC", $`
  # a quoted String pattern goes the same way
  s = "hello"
  seen = []
  s.scan("l") { |m| seen << m; s.upcase! }
  assert_equal ["l"], seen
  assert_nil $~
  # a block that changes the length is refused, as in `gsub`
  s = "hello"
  assert_raise_with_message(RuntimeError, "string modified") { s.scan(/l/) { s << "z" } }
  assert_equal "helloz", s
  s = "hello"
  assert_raise_with_message(RuntimeError, "string modified") { s.scan("l") { s << "z" } }
  s = "ab"
  assert_raise_with_message(RuntimeError, "string modified") { s.scan(/x*/) { s.clear } }
  # a change made on the last match is refused too, though no search follows
  # it: the match left behind is where CRuby refuses it, and so here
  s = "ab"
  assert_raise_with_message(RuntimeError, "string modified") { s.scan(/$/) { s << "x" } }
  assert_equal "abx", s
end

assert("String#gsub - regexp search position is byte-based internally") do
  skip unless __ENCODING__ == "UTF-8"
  assert_equal "あ-い-う", "あ,い,う".gsub(/,/, "-")
end

assert("String#split - regexp search position is byte-based internally") do
  skip unless __ENCODING__ == "UTF-8"
  assert_equal ["あ", "い", "う"], "あ,い,う".split(/,/)
  assert_equal ["あ", ",", "い", ",", "う"], "あ,い,う".split(/(,)/)
end

assert("String#split - a byte-indexed subject is split by byte") do
  skip unless __ENCODING__ == "UTF-8"
  # An empty match steps to the next position, and `String#b` makes every byte
  # one. The step read the subject as UTF-8 and cleared a whole character,
  # so a four-byte string came back in one piece.
  s = "\u{1F600}".b   # F0 9F 98 80: four bytes, one character
  assert_equal ["\xF0".b, "\x9F".b, "\x98".b, "\x80".b], s.split(//)
  assert_equal 4, s.split(//).size
  assert_equal ["a".b, "\xC3".b, "\xA9".b, "b".b], "a\u{E9}b".b.split(//)
  # a subject read as UTF-8 is still split by character
  assert_equal ["\u{1F600}"], "\u{1F600}".split(//)
  # and the limit still counts fields, not bytes
  assert_equal ["\xF0".b, "\x9F\x98\x80".b], s.split(//, 2)
end

assert("String#match") do
  md = "hello world".match(Regexp.new("(\\w+)\\s(\\w+)"))
  assert_equal "hello", md[1]
  assert_equal "world", md[2]
end

assert("String#match - block") do
  assert_equal "L", "hello".match(Regexp.new("l")) { |md| md[0].upcase }
  assert_equal "ll", "hello".match("l+") { |md| md[0] }

  called = false
  assert_nil("hello".match(Regexp.new("z")) { called = true })
  assert_false called

  called = false
  assert_nil("hello".match(Regexp.new("l"), 4) { called = true })
  assert_false called

  called = false
  result = "hello".match("l+") do
    called = true
    nil
  end
  assert_nil result
  assert_true called
end

assert("String#match - break out of the block") do
  assert_equal :broke, "hello".match("l+") { break :broke }
end

assert("String#match - block sees the match globals") do
  assert_equal "ll", "hello".match("l+") { $~[0] }
  assert_equal "ll", "hello".match("l+") { Regexp.last_match(0) }
end

assert("String#=~") do
  assert_equal 1, "abc" =~ Regexp.new("b")
  assert_nil "abc" =~ Regexp.new("z")
end

assert("String#=~ with a String argument raises TypeError") do
  assert_raise(TypeError) { "abc" =~ "b" }
  assert_raise(TypeError) { "abc" !~ "b" }
end

assert("String#=~ dispatches to the argument") do
  # A non-Regexp, non-String argument is answered by its own `=~`, so `nil`
  # gets a value from `NilClass#=~` and everything else without one raises.
  assert_nil "abc" =~ nil
  assert_true "abc" !~ nil
  assert_raise(NoMethodError) { "abc" =~ 1 }
  assert_raise(NoMethodError) { "abc" =~ Object.new }
end

class StringMatchIsALiar
  def is_a?(klass)
    true
  end
end

class StringMatchClassLiar
  def class
    Regexp
  end
end

class StringMatchToStr
  def to_str
    "b"
  end
end

class StringMatchRegexp < Regexp
end

class StringMatchString < String
end

class StringMatchStringDenier < String
  def is_a?(klass)
    false
  end

  def nil?
    true
  end
end

class StringMatchHelperOverride < String
  private def __check_pattern(re)
    Regexp.new(re.to_s)
  end
end

assert("String#match / #match? with a non-Regexp argument raise TypeError") do
  # nil, true and false are named by value, everything else by class.
  assert_raise_with_message(TypeError, "wrong argument type nil (expected Regexp)") do
    "abc".match(nil)
  end
  assert_raise_with_message(TypeError, "wrong argument type true (expected Regexp)") do
    "abc".match(true)
  end
  assert_raise_with_message(TypeError, "wrong argument type false (expected Regexp)") do
    "abc".match(false)
  end
  assert_raise_with_message(TypeError, "wrong argument type Symbol (expected Regexp)") do
    "abc".match(:b)
  end
  assert_raise_with_message(TypeError, "wrong argument type Integer (expected Regexp)") do
    "abc".match(1)
  end
  assert_raise_with_message(TypeError, "wrong argument type Array (expected Regexp)") do
    "abc".match([])
  end

  assert_raise_with_message(TypeError, "wrong argument type nil (expected Regexp)") do
    "abc".match?(nil)
  end
  assert_raise_with_message(TypeError, "wrong argument type Symbol (expected Regexp)") do
    "abc".match?(:b)
  end

  # An argument claiming to be a Regexp through `is_a?` is still rejected.
  liar = StringMatchIsALiar.new
  assert_raise_with_message(TypeError, "wrong argument type StringMatchIsALiar (expected Regexp)") do
    "abc".match(liar)
  end
  assert_raise_with_message(TypeError, "wrong argument type StringMatchIsALiar (expected Regexp)") do
    "abc".match?(liar)
  end

  # The type name in the message comes from the real class, so an argument
  # redefining `class` cannot make the message name something else.
  class_liar = StringMatchClassLiar.new
  assert_raise_with_message(TypeError, "wrong argument type StringMatchClassLiar (expected Regexp)") do
    "abc".match(class_liar)
  end
  assert_raise_with_message(TypeError, "wrong argument type StringMatchClassLiar (expected Regexp)") do
    "abc".match?(class_liar)
  end

  # CRuby converts an argument responding to `to_str` and matches with it.
  # mruby has no implicit String conversion in core, so the gem names such an
  # argument by class like any other, and this row stays an intentional
  # difference rather than a gap to close.
  to_str = StringMatchToStr.new
  assert_raise_with_message(TypeError, "wrong argument type StringMatchToStr (expected Regexp)") do
    "abc".match(to_str)
  end
  assert_raise_with_message(TypeError, "wrong argument type StringMatchToStr (expected Regexp)") do
    "abc".match?(to_str)
  end

  # The pattern is rejected before pos is looked at.
  assert_raise_with_message(TypeError, "wrong argument type nil (expected Regexp)") do
    "abc".match(nil, Object.new)
  end
  assert_raise_with_message(TypeError, "wrong argument type nil (expected Regexp)") do
    "abc".match?(nil, Object.new)
  end

  # The check lives in C (check_pattern() in src/regexp.c) and no helper for
  # it is defined on String, so a subclass defining a method by such a name
  # cannot widen what `match` and `match?` accept.
  assert_raise_with_message(TypeError, "wrong argument type Symbol (expected Regexp)") do
    StringMatchHelperOverride.new("abc").match(:abc)
  end
  assert_raise_with_message(TypeError, "wrong argument type Symbol (expected Regexp)") do
    StringMatchHelperOverride.new("abc").match?(:abc)
  end

  # The accepted types still work.
  assert_equal "b", "abc".match(Regexp.new("b"))[0]
  assert_equal "b", "abc".match("b")[0]
  assert_true "abc".match?("b")

  # The check is by kind, so subclasses are accepted too.
  assert_equal "b", "abc".match(StringMatchRegexp.new("b"))[0]
  assert_true "abc".match?(StringMatchRegexp.new("b"))
  assert_equal "b", "abc".match(StringMatchString.new("b"))[0]
  assert_true "abc".match?(StringMatchString.new("b"))
end

assert("String#sub") do
  assert_equal "hXllo", "hello".sub(Regexp.new("e"), "X")
end

assert("String#gsub") do
  assert_equal "h-ll-", "hello".gsub(Regexp.new("[eo]"), "-")
end

assert("String#sub/#gsub - replacement string takes precedence over the block") do
  assert_equal "aXc", "abc".sub(/b/, "X") { "Y" }
  assert_equal "aXcX", "abcb".gsub(/b/, "X") { "Y" }
  # The block is only used when no replacement argument is given.
  assert_equal "aYc", "abc".sub(/b/) { "Y" }
  assert_equal "aYcY", "abcb".gsub(/b/) { "Y" }
end

assert("String#sub/#gsub with a Hash replacement") do
  # A Hash is a table the match is looked up in, not text to substitute.
  assert_equal "aB", "ab".sub(/b/, "b" => "B")
  assert_equal "aBcB", "abcb".gsub(/b/, "b" => "B")
  # A String pattern is looked up the same way.
  assert_equal "aBc", "abc".sub("b", "b" => "B")
  assert_equal "aBcB", "abcb".gsub("b", "b" => "B")
  # A key the Hash does not hold answers nil, which `to_s` spells as the empty
  # string, and a value that is no String is asked for its `to_s` too.
  assert_equal "B", "abc".gsub(/[abc]/, "b" => "B")
  assert_equal "a1c", "abc".gsub(/b/, "b" => 1)
  # A default is the answer where there is no key, as for any other lookup.
  h = Hash.new("?")
  h["b"] = "B"
  assert_equal "?B?", "abc".gsub(/[abc]/, h)
  # `\1` in the value stands for itself: only a String replacement names
  # groups.
  assert_equal "a<\\1>c", "abc".gsub(/(b)/, "b" => '<\1>')
  # A Hash wins over the block, as a String replacement does.
  assert_equal "aB", "ab".sub(/b/, {"b" => "B"}) { "Z" }
  assert_equal "aB", "ab".gsub(/b/, {"b" => "B"}) { "Z" }
  # The whole match is the key, groups or no groups.
  assert_equal "aX", "abc".gsub(/(b)(c)/, "bc" => "X")
  # A zero-width match looks the empty string up.
  assert_equal "-a-b-", "ab".gsub(/x*/, "" => "-")
  # Nothing matched, nothing looked up.
  assert_equal "abc", "abc".sub(/z/, "z" => "Z")
  assert_equal "abc", "abc".gsub(/z/, "z" => "Z")
  # The match left behind is the last one, as with any other replacement.
  "abcb".gsub(/b/, "b" => "B")
  assert_equal 3, $~.begin(0)
end

assert("String#sub - wrong number of arguments") do
  # Without a block CRuby demands exactly 2 arguments, and says so.
  assert_raise_with_message(ArgumentError, "wrong number of arguments (given 0, expected 2)") do
    "abc".sub
  end
  assert_raise_with_message(ArgumentError, "wrong number of arguments (given 1, expected 2)") do
    "abc".sub(/b/)
  end
  assert_raise_with_message(ArgumentError, "wrong number of arguments (given 3, expected 2)") do
    "abc".sub(/b/, "X", "Y")
  end
  assert_raise_with_message(ArgumentError, "wrong number of arguments (given 3, expected 1..2)") do
    "abc".sub(/b/, "X", "Y") { "Z" }
  end
end

assert("String#gsub - wrong number of arguments") do
  assert_raise_with_message(ArgumentError, "wrong number of arguments (given 0, expected 1..2)") do
    "abc".gsub
  end
  assert_raise_with_message(ArgumentError, "wrong number of arguments (given 3, expected 1..2)") do
    "abc".gsub(/b/, "X", "Y")
  end
  assert_raise_with_message(ArgumentError, "wrong number of arguments (given 3, expected 1..2)") do
    "abc".gsub(/b/, "X", "Y") { "Z" }
  end
end

assert("String#gsub without a block returns an enumerator") do
  skip "Enumerator is not available" unless Object.const_defined?(:Enumerator)
  assert_equal ["b", "b"], "abcb".gsub(/b/).to_a
  assert_equal ["b", "b"], "abcb".gsub("b").to_a
  # Iterating the enumerator with a block performs the substitution.
  assert_equal "aBcB", "abcb".gsub(/b/).each { |m| m.upcase }
end

assert("String#sub! / #gsub! with a Regexp pattern") do
  # The core definitions decide whether a substitution happened with
  # `String#index`, which only takes a String, so every form below used to
  # raise TypeError once the pattern reached it.
  s = "hello world"
  assert_equal "hell0 world", s.sub!(/o/, "0")
  assert_equal "hell0 world", s
  s = "hello world"
  assert_equal "hell0 w0rld", s.gsub!(/o/, "0")
  assert_equal "hell0 w0rld", s

  s = "hello"
  assert_equal "heLlo", s.sub!(/l/) { |m| m.upcase }
  s = "hello"
  assert_equal "heLLo", s.gsub!(/l/) { |m| m.upcase }

  s = "John Smith"
  assert_equal "Smith John", s.sub!(/(\w+) (\w+)/, '\2 \1')
  s = "a1b2"
  assert_equal "1a2b", s.gsub!(/([a-z])(\d)/, '\2\1')

  # The receiver itself comes back, not a copy of it.
  s = "abc"
  assert_same s, s.sub!(/b/, "X")
  s = "abcb"
  assert_same s, s.gsub!(/b/, "X")

  # A replacement argument wins over the block, as in `sub`/`gsub`.
  assert_equal "aYc", "abc".sub!(/b/, "Y") { "X" }
  assert_equal "aYcY", "abcb".gsub!(/b/, "Y") { "X" }
end

assert("String#sub! / #gsub! rewrite the receiver's character reading") do
  # Only a build reading its strings as characters has two readings to tell
  # apart; a byte-indexed build answers by byte either way.
  skip unless __ENCODING__ == "UTF-8"
  # The receiver takes the result's bytes and how they are read, both:
  # str_assign() copies encoding and coderange together the way `replace`
  # (str_replace() in src/string.c) carries them, so a receiver whose
  # single-byte reading was already cached answers character questions for
  # the bytes it now holds, in either direction.
  s = "abc"
  assert_equal 3, s.length  # caches the single-byte answer
  s.gsub!(/b/, "あ")
  assert_equal 3, s.length
  t = "aあc"
  assert_equal 3, t.length
  t.sub!(/あ/, "b")
  assert_equal "abc", t
  assert_equal 3, t.length
end

assert("String#sub! / #gsub! with a Hash replacement") do
  s = "ab"
  assert_same s, s.sub!(/b/, "b" => "B")
  assert_equal "aB", s
  s = "abab"
  assert_same s, s.gsub!(/b/, "b" => "B")
  assert_equal "aBaB", s
  # A String pattern carries the Hash down the same way: the literal
  # replacement path is no place for a table.
  s = "abc"
  assert_equal "aBc", s.sub!("b", "b" => "B")
  s = "abcb"
  assert_equal "aBcB", s.gsub!("b", "b" => "B")
  # A key the Hash does not hold is still a match, and still a substitution.
  s = "abc"
  assert_same s, s.sub!("b", "x" => "B")
  assert_equal "ac", s
  # Nothing matched, nothing replaced.
  s = "abc"
  assert_nil s.sub!(/z/, "z" => "Z")
  assert_nil s.gsub!(/z/, "z" => "Z")
  assert_nil s.sub!("z", "z" => "Z")
  assert_nil s.gsub!("z", "z" => "Z")
  assert_equal "abc", s
  # A match is a match even where the lookup leaves the string as it was.
  s = "aaa"
  assert_same s, s.sub!(/a/, "a" => "a")
  assert_same s, s.gsub!(/a/, "a" => "a")
  assert_equal "aaa", s
  # A frozen receiver is refused before anything is looked up.
  message = "can't modify frozen String"
  assert_raise_with_message(FrozenError, message) { "abc".freeze.sub!(/a/, "a" => "X") }
  assert_raise_with_message(FrozenError, message) { "abc".freeze.gsub!(/a/, "a" => "X") }
end

assert("String#sub / #sub! / #gsub! with a Hash default proc that reaches the receiver") do
  # A Hash replacement goes down the tail the block form goes down, so a
  # default proc that reaches the receiver is answered the way a block is:
  # `sub!` builds its result from the receiver as the lookup left it, where
  # `sub` builds from the string it matched.
  s = "hello"
  h = Hash.new { |_h, _k| s.upcase!; "X" }
  assert_equal "heXlo", s.sub(/l/, h)
  assert_equal "HELLO", s
  s = "hello"
  assert_equal "HEXLO", s.sub!(/l/, h)
  s = "hello"
  assert_equal "HEXLO", s.gsub!(/l/, h)
  # One that changed the length is refused, as a block that did is.
  s = "hello"
  grow = Hash.new { |_h, _k| s << "!"; "X" }
  assert_raise_with_message(RuntimeError, "string modified") { s.sub!(/l/, grow) }
  s = "hello"
  assert_raise_with_message(RuntimeError, "string modified") { s.gsub(/l/, grow) }
end

assert("String#sub! / #gsub! return nil only when nothing matched") do
  s = "abc"
  assert_nil s.sub!(/z/, "X")
  assert_nil s.gsub!(/z/, "X")
  assert_nil s.sub!("z", "X")
  assert_nil s.gsub!("z", "X")
  assert_equal "abc", s
  # The block is not called for a pattern that does not match.
  assert_nil "abc".sub!(/z/) { flunk "block called" }

  # A match is a match even where the replacement leaves the string as it was,
  # so the answer cannot come from comparing the result with the receiver.
  s = "aaa"
  assert_same s, s.sub!(/a/, "a")
  assert_same s, s.gsub!(/a/, "a")
  assert_equal "aaa", s
end

assert("String#sub! / #gsub! quote a String pattern") do
  # A String is a literal here, as it is for `sub`/`gsub`: `.` matches only `.`.
  s = "a.c.e"
  assert_equal "aXc.e", s.sub!(".", "X")
  s = "a.c.e"
  assert_equal "aXcXe", s.gsub!(".", "X")

  # Anything that is neither a Regexp nor a String is rejected, rather than
  # reaching a match with the operands reversed.
  [["nil", nil], ["true", true], ["Symbol", :b], ["Integer", 1]].each do |name, pat|
    message = "wrong argument type #{name} (expected Regexp)"
    assert_raise_with_message(TypeError, message) { "abc".sub!(pat, "X") }
    assert_raise_with_message(TypeError, message) { "abc".gsub!(pat, "X") }
    assert_raise_with_message(TypeError, message) { "abc".sub!(pat) { "X" } }
    assert_raise_with_message(TypeError, message) { "abc".gsub!(pat) { "X" } }
  end
end

assert("String#sub! / #gsub! - wrong number of arguments") do
  assert_raise_with_message(ArgumentError, "wrong number of arguments (given 0, expected 2)") do
    "abc".sub!
  end
  assert_raise_with_message(ArgumentError, "wrong number of arguments (given 1, expected 2)") do
    "abc".sub!(/b/)
  end
  assert_raise_with_message(ArgumentError, "wrong number of arguments (given 3, expected 2)") do
    "abc".sub!(/b/, "X", "Y")
  end
  assert_raise_with_message(ArgumentError, "wrong number of arguments (given 3, expected 1..2)") do
    "abc".sub!(/b/, "X", "Y") { "Z" }
  end
  assert_raise_with_message(ArgumentError, "wrong number of arguments (given 0, expected 1..2)") do
    "abc".gsub!
  end
  assert_raise_with_message(ArgumentError, "wrong number of arguments (given 3, expected 1..2)") do
    "abc".gsub!(/b/, "X", "Y")
  end
end

assert("String#gsub! without a block returns an enumerator") do
  skip "Enumerator is not available" unless Object.const_defined?(:Enumerator)
  assert_equal Enumerator, "abc".gsub!(/a/).class
  # Iterating it performs the substitution on the original receiver.
  s = "abcb"
  assert_equal "aBcB", s.gsub!(/b/).each { |m| m.upcase }
  assert_equal "aBcB", s
  # As with `gsub`, the pattern is examined on the first iteration, not at the
  # call.
  enum = "abc".gsub!(:b)
  assert_raise_with_message(TypeError, "wrong argument type Symbol (expected Regexp)") do
    enum.each { "X" }
  end
end

assert("String#sub! / #gsub! on a frozen string") do
  message = "can't modify frozen String"
  assert_raise_with_message(FrozenError, message) { "abc".freeze.sub!(/a/, "X") }
  assert_raise_with_message(FrozenError, message) { "abc".freeze.gsub!(/a/, "X") }
  # Before the no-match check: the receiver is rejected whether or not a
  # substitution would have taken place.
  assert_raise_with_message(FrozenError, message) { "abc".freeze.sub!(/z/, "X") }
  assert_raise_with_message(FrozenError, message) { "abc".freeze.gsub!(/z/, "X") }
  # And before the enumerator, which CRuby does not hand back here either.
  assert_raise_with_message(FrozenError, message) { "abc".freeze.gsub!(/a/) }

  # `sub!` reads its arguments first, though, as CRuby does.
  assert_raise_with_message(ArgumentError, "wrong number of arguments (given 1, expected 2)") do
    "abc".freeze.sub!(/z/)
  end
  assert_raise_with_message(TypeError, "wrong argument type Symbol (expected Regexp)") do
    "abc".freeze.sub!(:z, "X")
  end
end

assert("String#sub! / #gsub! leave the match behind") do
  $~ = nil
  s = "hello world"
  s.sub!(/o/, "0")
  assert_equal "o", $~[0]
  # The subject is the string as it was matched, not the replaced one: a
  # MatchData snapshots it, so overwriting the receiver afterwards is safe.
  assert_equal "hello world", $~.string
  assert_equal "hell", $~.pre_match
  assert_equal " world", $~.post_match

  # `gsub!` leaves the last match, as `gsub` does.
  $~ = nil
  s = "hello world"
  s.gsub!(/o/, "0")
  assert_equal "hello world", $~.string
  assert_equal "hello w", $~.pre_match

  $~ = nil
  s = "hello"
  s.gsub!(/l/) { "X" }
  assert_equal "hello", $~.string
  assert_equal "hel", $~.pre_match

  # Matching nothing clears it, which is why the check is `match` and not
  # `match?`.
  /b(c)/ =~ "abcd"
  assert_nil "hello".sub!(/z/, "X")
  assert_nil $~
  /b(c)/ =~ "abcd"
  assert_nil "hello".gsub!(/z/, "X")
  assert_nil $~
end

assert("String#sub / #gsub / #scan / #split with a non-Regexp pattern raise TypeError") do
  # The same check `match` uses, so the naming matches: nil, true and false by
  # value, everything else by class.
  [
    ["nil", nil], ["true", true], ["false", false],
    ["Symbol", :b], ["Integer", 1], ["Array", []],
  ].each do |name, pat|
    message = "wrong argument type #{name} (expected Regexp)"
    assert_raise_with_message(TypeError, message) { "abc".sub(pat, "X") }
    assert_raise_with_message(TypeError, message) { "abc".gsub(pat, "X") }
    assert_raise_with_message(TypeError, message) { "abc".sub(pat) { "X" } }
    assert_raise_with_message(TypeError, message) { "abc".gsub(pat) { "X" } }
    assert_raise_with_message(TypeError, message) { "abc".scan(pat) }
    # split delegates nil to the core implementation instead of raising.
    assert_raise_with_message(TypeError, message) { "abc".split(pat) } unless pat.nil?
  end

  # An argument claiming to be a Regexp through `is_a?` or `class` is still
  # rejected, and still named by its real class.  `split` routes nil and String
  # patterns to the core implementation, so it has to reach the same check
  # without asking the argument what it is.
  liar = StringMatchIsALiar.new
  assert_raise_with_message(TypeError, "wrong argument type StringMatchIsALiar (expected Regexp)") do
    "abc".sub(liar, "X")
  end
  assert_raise_with_message(TypeError, "wrong argument type StringMatchIsALiar (expected Regexp)") do
    "abc".split(liar)
  end
  class_liar = StringMatchClassLiar.new
  assert_raise_with_message(TypeError, "wrong argument type StringMatchClassLiar (expected Regexp)") do
    "abc".gsub(class_liar, "X")
  end
  assert_raise_with_message(TypeError, "wrong argument type StringMatchClassLiar (expected Regexp)") do
    "abc".split(class_liar)
  end

  # A Symbol answers `match`, which the block form of `sub` used to reach: it
  # matched with the operands reversed and returned a string built from the
  # symbol's name instead of raising.
  assert_raise_with_message(TypeError, "wrong argument type Symbol (expected Regexp)") do
    "ab".sub(:xaby) { "Z" }
  end
end

assert("String#sub / #gsub / #scan / #split accept a Regexp subclass, and quote a String") do
  assert_equal "aXc", "abc".sub(StringMatchRegexp.new("b"), "X")
  assert_equal "aXcX", "abcb".gsub(StringMatchRegexp.new("b"), "X")
  assert_equal ["b", "b"], "abcb".scan(StringMatchRegexp.new("b"))
  assert_equal ["a", "c"], "abc".split(StringMatchRegexp.new("b"))

  # A String pattern is a literal here, not a pattern: `.` matches only `.`.
  assert_equal "aXc", "a.c".sub(".", "X")
  assert_equal "aXc", "a.c".gsub(".", "X")
  assert_equal ["."], "a.c".scan(".")
  assert_equal "a[.]c", "a.c".gsub(".") { |m| "[#{m}]" }
  # A String subclass is accepted on the same terms.
  assert_equal "aXc", "a.c".sub(StringMatchString.new("."), "X")
  # Even one denying that it is a String, or claiming to be nil: `split` reads
  # the real type before choosing between the core implementation and the
  # regexp path.
  assert_equal ["a", "c"], "a.c".split(StringMatchStringDenier.new("."))
end

assert("String#=~ reads the real type of a String argument") do
  # `=~` dispatches everything but a String to the argument, so a String
  # subclass denying its own type used to pass the guard and dispatch back
  # here, recursing until the stack ran out instead of raising.
  denier = StringMatchStringDenier.new("b")
  assert_raise_with_message(TypeError, "type mismatch: String given") do
    "abc" =~ denier
  end
  assert_raise_with_message(TypeError, "type mismatch: String given") do
    denier =~ denier
  end
end

assert("String#gsub / #split examine the pattern only where CRuby does") do
  # gsub without a block builds the enumerator first, so the TypeError is
  # raised on the first iteration rather than at the call.
  if Object.const_defined?(:Enumerator)
    enum = "abc".gsub(:b)
    assert_raise_with_message(TypeError, "wrong argument type Symbol (expected Regexp)") do
      enum.to_a
    end
  end

  # split returns before looking at the pattern when the limit is 1.
  assert_equal ["abc"], "abc".split(true, 1)
  assert_equal [], "".split(:b, 1)
end

assert("String#sub with \\& \\` \\' specials") do
  # \& = full match
  assert_equal "a[bc]d", "abcd".sub(/bc/, '[\\&]')
  # \` = pre_match
  assert_equal "a[a]d", "abcd".sub(/bc/, '[\\`]')
  # \' = post_match
  assert_equal "a[d]d", "abcd".sub(/bc/, "[\\']")
  # \+ = last capture
  assert_equal "a[c]d", "abcd".sub(/(b)(c)/, '[\\+]')
  # \\ = literal backslash
  assert_equal "a\\d", "abcd".sub(/bc/, "\\\\")
  # \1 still works
  assert_equal "abbd", "abcd".sub(/(b)c/, '\\1\\1')
end

assert("String#sub \\' post-match uses byte length, not strlen (issue #6892)") do
  # An embedded NUL before the match end used to make \' compute its length
  # with strlen(), underflowing into a wild memcpy and crashing.
  s = "A\0" + ("B" * 40) + "MATCH"
  assert_equal 44, s.sub(/MATCH/, "X\\'Y").length
  assert_equal "A\0" + ("B" * 40) + "XY", s.sub(/MATCH/, "X\\'Y")

  # A shared substring whose logical end is not NUL-terminated must not let
  # \' copy bytes past the substring into the parent's buffer.
  parent = ("Q" * 200) + "MATCHzzzzzzzzzzzzzzzz"
  assert_equal ("Q" * 100) + "[]", parent[100, 105].sub(/MATCH/, "[\\']")
end

assert("String#gsub with \\& special") do
  assert_equal "[a][b][c]", "abc".gsub(/./, '[\\&]')
end

assert("String#sub / #gsub expand \\k<name> in the replacement") do
  assert_equal "ab!", "ab".sub(/(?<x>b)/, '\k<x>!')
  assert_equal "acb", "abc".sub(/(?<x>b)(?<y>c)/, '\k<y>\k<x>')
  assert_equal "abb", "ab".sub(/(?<x>b)/, '\k<x>\k<x>')
  assert_equal "a<b>a<b>", "abab".gsub(/(?<x>b)/, '<\k<x>>')
  assert_equal "aBb", "ab".dup.sub!(/(?<x>b)/, 'B\k<x>')
  # A group that took no part in the match stands for nothing, the way a
  # numbered reference to one does.
  assert_equal "a[]", "ab".sub(/(?<x>c)?b/, '[\k<x>]')
  # A name the pattern gives to several groups reaches the last one that took
  # part in the match, nothing when none of them did.
  assert_equal "a", "xa".sub(/x(?<y>a)|(?<y>b)/, '\k<y>')
  assert_equal "xb", "xb".sub(/x(?<y>a)|(?<y>b)/, '\k<y>')
  assert_equal "", "c".sub(/(?<y>a)(?<y>b)|c/, '\k<y>')
  # The name is the bytes between the angles, so a multibyte one reaches its
  # group without the replacement being read as characters.
  assert_equal "ab!", "ab".sub(/(?<あ>b)/, '\k<あ>!')
  # Only `\k<` opens a reference: every other spelling is the literal it was,
  # `\k'name'` among them, which the pattern side does accept as a backref.
  assert_equal "a\\kx", "ab".sub(/(?<x>b)/, '\kx')
  assert_equal "az\\k", "ab".sub(/(?<x>b)/, 'z\k')
  assert_equal "a\\k'x'", "ab".sub(/(?<x>b)/, "\\k'x'")
  assert_equal "a\\k<x>", "ab".sub(/(?<x>b)/, '\\\\k<x>')
end

assert("String#sub / #gsub raise for a replacement that names no group") do
  msg = "undefined group name reference: y"
  assert_raise_with_message(IndexError, msg) { "ab".sub(/(?<x>b)/, '\k<y>') }
  assert_raise_with_message(IndexError, msg) { "abab".gsub(/(?<x>b)/, '\k<y>') }
  assert_raise_with_message(IndexError, msg) { "ab".dup.sub!(/(?<x>b)/, '\k<y>') }
  # A pattern that names no group at all, and a literal String pattern, which
  # has no groups to name.
  assert_raise_with_message(IndexError, msg) { "ab".sub(/b/, '\k<y>') }
  assert_raise_with_message(IndexError, msg) { "ab".sub("b", '\k<y>') }
  assert_raise_with_message(IndexError, msg) { "abab".gsub("b", '\k<y>') }
  # Group 0 is a number, and no name at all is no name.
  assert_raise_with_message(IndexError, "undefined group name reference: 0") do
    "ab".sub(/(?<x>b)/, '\k<0>')
  end
  assert_raise_with_message(IndexError, "undefined group name reference: ") do
    "ab".sub(/(?<x>b)/, '\k<>')
  end
  # Nothing matched, so nothing expanded the replacement and nothing asked
  # the pattern for the name.
  assert_equal "zz", "zz".sub(/(?<x>b)/, '\k<y>')
  assert_equal "zz", "zz".gsub("b", '\k<y>')
end

assert("String#sub / #gsub raise for a replacement whose \\k< is unclosed") do
  msg = "invalid group name reference format"
  assert_raise_with_message(RuntimeError, msg) { "ab".sub(/(?<x>b)/, '\k<x') }
  assert_raise_with_message(RuntimeError, msg) { "ab".sub(/(?<x>b)/, '\k<') }
  assert_raise_with_message(RuntimeError, msg) { "abab".gsub(/(?<x>b)/, '\k<x') }
  assert_raise_with_message(RuntimeError, msg) { "ab".sub("b", '\k<x') }
  assert_equal "zz", "zz".sub(/(?<x>b)/, '\k<x')
end

assert("String#sub / #gsub turn \\1-\\9 off where the pattern names a group") do
  # Naming a group is what stops a plain `(...)` from taking a number, and it
  # stops a replacement from spending one too: the escape stands for nothing,
  # not for the named group that carries that number.
  assert_equal "a[]", "ab".sub(/(?<x>b)/, '[\1]')
  assert_equal "a[]a[]", "abab".gsub(/(?<x>b)/, '[\1]')
  assert_equal "[]", "ab".sub(/(?<a>a)(?<b>b)/, '[\1\2]')
  assert_equal "a[]", "ab".dup.sub!(/(?<x>b)/, '[\1]')
  # The number is still the group's own, so `md[1]` and `\k<x>` reach what
  # `\1` no longer does.
  assert_equal "b", /(?<x>b)/.match("ab")[1]
  assert_equal "a[b]", "ab".sub(/(?<x>b)/, '[\k<x>]')
  # A plain group beside a named one has no number left to reach either, and
  # the named one's number reaches nothing.
  assert_equal "[]", "ab".sub(/(?<a>a)(b)/, '[\2]')
  assert_equal "[]", "ab".sub(/(?<a>a)(b)/, '[\1]')
  # The escapes that name no group are untouched: `\0` and `\&` are the whole
  # match, `\+` the last group that took part, and `` \` `` and `\'` the text
  # around the match.
  assert_equal "a[b]", "ab".sub(/(?<x>b)/, '[\0]')
  assert_equal "a[b]", "ab".sub(/(?<x>b)/, '[\&]')
  assert_equal "a[b]", "ab".sub(/(?<x>b)/, '[\+]')
  assert_equal "a[a]", "ab".sub(/(?<x>b)/, '[\`]')
  assert_equal "a[]", "ab".sub(/(?<x>b)/, "[\\']")
  # A pattern that names nothing keeps every number it hands out.
  assert_equal "a[b]", "ab".sub(/(b)/, '[\1]')
  assert_equal "a[b]a[b]", "abab".gsub(/(b)/, '[\1]')
  # A literal String pattern has no group for a number to reach, named or not.
  assert_equal "a[]", "ab".sub("b", '[\1]')
  assert_equal "a[]a[]", "abab".gsub("b", '[\1]')
end

assert("String#scan") do
  assert_equal ["1", "2", "3"], "a1b2c3".scan(Regexp.new("\\d"))
end

assert("String#sub with block") do
  assert_equal "HELLO world", "hello world".sub(/\w+/) { |m| m.upcase }
end

assert("String#gsub with block") do
  assert_equal "HELLO WORLD", "hello world".gsub(/\w+/) { |m| m.upcase }
end

assert("String#gsub with block and zero-width match") do
  assert_equal "!abc", "abc".gsub(/^/) { "!" }
  assert_equal "!a!b!c!", "abc".gsub(//) { "!" }
  assert_equal "!\n", "\n".gsub(/^/m) { "!" }
  assert_equal "!a\n", "a\n".gsub(/^/m) { "!" }
  assert_equal "!a\n!b", "a\nb".gsub(/^/m) { "!" }
  if __ENCODING__ == "UTF-8"
    assert_equal "！いろは", "いろは".gsub(/^/) { "！" }
    assert_equal "！い！ろ！は！", "いろは".gsub(//) { "！" }
  end
  bin = "\xC3\xA9x".b
  assert_equal [45, 195, 45, 169, 45, 120, 45], bin.gsub(//, "-").bytes
  assert_equal [45, 195, 45, 169, 45, 120, 45], bin.gsub(//) { "-" }.bytes
end

assert("String#gsub with a zero-width lookahead") do
  need_backtracking_stack
  # The same walk over empty matches, with a lookahead as the pattern: what
  # is under test is the walk, and the lookahead is what routes the search
  # to the backtracking engine.
  assert_equal "a!bc", "abc".gsub(/(?=b)/) { "!" }
  if __ENCODING__ == "UTF-8"
    assert_equal "い！ろは", "いろは".gsub(/(?=ろ)/) { "！" }
  end
  bin = "\xC3\xA9x".b
  assert_equal [45, 195, 45, 169, 45, 120], bin.gsub(/(?=.)/, "-").bytes
  assert_equal [45, 195, 45, 169, 45, 120], bin.gsub(/(?=.)/) { "-" }.bytes
end

assert("String#gsub and #scan finish after repeated zero-width assertions") do
  need_backtracking_stack
  re = Regexp.new('(\\A{0,}${2}(?i:a)*(\\0*+|\\z??|\\s{,3}|(?!a){,3}){2}){,3}(?i:a)')
  str = "AAayaB11Ab"

  assert_equal "AAAyAB11Ab", str.gsub(re) { |match| match.upcase }
  assert_equal [[nil, nil], [nil, nil], [nil, nil], [nil, nil], [nil, nil]], str.scan(re)
end

assert("String#gsub date reformat") do
  result = "2026-03-21".gsub(/(\d+)-(\d+)-(\d+)/) { "#{$~[3]}/#{$~[2]}/#{$~[1]}" }
  assert_equal "21/03/2026", result
end

assert("String#scan with captures") do
  assert_equal [["1","a"],["2","b"]], "1a2b".scan(/(\d)(\w)/)
end

assert("String#split with regexp") do
  assert_equal ["a", "b", "c"], "a, b, c".split(/,\s*/)
end

assert("String#split delegates non-regexp patterns") do
  assert_equal ["a", "b"], " a  b ".split
  assert_equal ["a", "b"], " a  b ".split(nil)
  assert_equal ["a", "b", "c"], "a,b,c".split(",")
  assert_equal ["a", "b", "c"], "abc".split("")
  assert_equal ["a", "b", "c", ""], "abc".split("", -1)
  assert_equal ["a", "b"], "a\\b".split("\\")
end

assert("String#split with regexp limit") do
  assert_equal ["a"], "a,".split(/,/, 0)
  assert_equal ["a", ""], "a,".split(/,/, -1)
  assert_equal ["a", ""], "a,".split(/,/, 2)
  assert_equal ["a,b,"], "a,b,".split(/,/, 1)
  assert_raise(TypeError) { "a,b".split(/,/, nil) }
  assert_equal ["a,b"], "a,b".split(/,/, 1.5) if Object.const_defined?(:Float)

  # mruby has no implicit conversion protocol, so an object defining `to_int`
  # is rejected here exactly as `Array.new(obj)` and `ary[obj]` reject it. The
  # limit is never asked what it responds to, so an object overriding
  # `respond_to?` reaches the same TypeError rather than a NoMethodError.
  limit = Object.new
  def limit.to_int; 2; end
  assert_raise(TypeError) { "a,b".split(/,/, limit) }

  limit = Object.new
  def limit.respond_to?(name, include_all = false); true; end
  assert_raise(TypeError) { "a,b".split(/,/, limit) }
end

class StringSplitLimitIsALiar
  def is_a?(klass)
    true
  end
end

class StringSplitLimitComparable
  def is_a?(klass)
    true
  end

  def ==(other)
    false
  end

  def >(other)
    true
  end

  def -(other)
    1
  end
end

assert("String#split limit cannot pose as an Integer") do
  # `is_a?` is redefinable, so a limit claiming to be an Integer used to skip
  # the conversion and reach the split loop as itself.
  assert_raise(TypeError) { "a,b,c".split(/,/, StringSplitLimitIsALiar.new) }
  # The String pattern delegates to __split, which converts the limit again in
  # C, so this one held before the fix too. Asserted so that the two halves of
  # the method stay pinned to the same answer.
  assert_raise(TypeError) { "a,b,c".split(",", StringSplitLimitIsALiar.new) }

  # Answering the operators the loop uses used to produce a wrong result
  # instead of an error.
  assert_raise(TypeError) { "a,b,c".split(/,/, StringSplitLimitComparable.new) }
end

assert("String#split with a Bigint limit") do
  # A Bigint is an Integer, so a check on the class let one through unconverted
  # and the split loop ran with a limit that does not fit `mrb_int`, while the
  # String pattern raised in `__split`. The exponent is a variable because a
  # constant power out of `mrb_int` range fails the build rather than raising.
  exp = 70
  begin
    limit = 2 ** exp
  rescue RangeError
    skip "requires mruby-bigint"
  end
  assert_raise(RangeError) { "a,b,c".split(/,/, limit) }
  assert_raise(RangeError) { "a,b,c".split(",", limit) }
  assert_raise(RangeError) { "a,b,c".split(/,/, -limit) }
end

assert("String#split with empty regexp") do
  assert_equal ["a", "b", "c"], "abc".split(//)
  assert_equal ["a", "bc"], "abc".split(//, 2)
  assert_equal ["a", "b", "c"], "abc".split(//, 3)
  assert_equal ["a", "b", "c", ""], "abc".split(//, 4)
  assert_equal ["a", "b", "c", ""], "abc".split(//, -1)
  assert_equal [], "".split(//, -1)
  assert_equal ["a", ""], "a".split(//, -1)
  # An empty pattern splits at every position the subject has, which is one
  # per character where the build reads characters and one per byte where it
  # does not.
  if __ENCODING__ == "UTF-8"
    assert_equal ["あ", "い"], "あい".split(//)
    assert_equal ["あ", "い"], "あい".split(//, 2)
    assert_equal ["あ", "い", ""], "あい".split(//, -1)
  else
    bytes = ["\xE3", "\x81", "\x82", "\xE3", "\x81", "\x84"]
    assert_equal bytes, "あい".split(//)
    assert_equal ["\xE3", "\x81\x82\xE3\x81\x84"], "あい".split(//, 2)
    assert_equal bytes + [""], "あい".split(//, -1)
  end
end

assert("String#split with invalid regexp pattern type") do
  assert_raise(TypeError) { "abc".split(1) }
  assert_equal ["abc"], "abc".split(1, 1)
end

assert("String#split with regexp captures") do
  assert_equal ["a1b2c"], "a1b2c".split(/(\d)/, 1)
  assert_equal ["a", "1", "b", "2", "c"], "a1b2c".split(/(\d)/)
  assert_equal ["a", "1", "b2c"], "a1b2c".split(/(\d)/, 2)
  assert_equal ["a", "1", "b", "2", "c"], "a1b2c".split(/(\d)/, 3)
  assert_equal ["a", "1", "b", "2", "c"], "a1b2c".split(/(\d)/, -1)
  assert_equal ["hell"], "hello".split(/(x)?o/)
  assert_equal ["hell", ""], "hello".split(/(x)?o/, -1)
end

assert("String#split at a zero-width anchor") do
  assert_equal ["abc"], "abc".split(/^/)
  assert_equal ["abc", ""], "abc".split(/$/, -1)
end

assert("String#split with zero-width regexp") do
  need_backtracking_stack
  assert_equal ["ab"], "ab".split(/(?=b)/, 1)
  assert_equal ["a", "b"], "ab".split(/(?=b)/, 2)
  assert_equal ["a", "b"], "ab".split(/(?=b)/, 3)
  assert_equal ["a", "bc"], "abc".split(/(?=b)/)
  assert_equal ["a", "bc"], "abc".split(/(?=b)/, -1)
  assert_equal ["abc"], "abc".split(/(?=a)/)
  assert_equal ["abc"], "abc".split(/(?=a)/, -1)
  assert_equal ["ab", "c"], "abc".split(/(?=c)/)
  assert_equal ["a", "b", "bc"], "abc".split(/(?=(b))/)
end

assert("String#split with multibyte regexp") do
  assert_equal ["", "あ", "い"], "あい".split(/(あ)/)
  assert_equal ["", "あ", "い"], "あい".split(/(あ)/, -1)
end

assert("String#split with a multibyte zero-width regexp") do
  need_backtracking_stack
  assert_equal ["あ", "い"], "あい".split(/(?=い)/)
  assert_equal ["あ", "い"], "あい".split(/(?=い)/, -1)
  assert_equal ["あ", "い", "い"], "あい".split(/(?=(い))/)
end

assert("String#gsub with block leaves the last match behind") do
  # The block form drives the search from mrblib, and the failed match that
  # ends the loop used to clear the match the loop was supposed to leave.
  $~ = nil
  "hello".gsub(/l/) { |m| m }
  assert_equal "l", $~[0]

  # every name a match publishes, not just $~
  $~ = nil
  "a1b22c".gsub(/([a-c])(\d+)/) { |m| m }
  assert_equal "b22", $~[0]
  assert_equal "b22", $&
  assert_equal "a1", $`
  assert_equal "c", $'
  assert_equal "b", $1
  assert_equal "22", $2
  assert_equal "22", $+

  # a block that matches on its own does not get the last word
  $~ = nil
  "hello".gsub(/l/) { |m| /z+/ =~ "zzz"; m }
  assert_equal "l", $~[0]

  # a zero-width match at the end of the subject ends the loop on the
  # `pos <= len` test rather than a failed match, and lands the same way
  $~ = nil
  "ab".gsub(/x*/) { "-" }
  assert_equal "", $~[0]
  assert_equal 2, $~.begin(0)

  # matching nothing clears, as it does everywhere else
  /b(c)/ =~ "abcd"
  "hello".gsub(/z/) { |m| m }
  assert_nil $~
  assert_nil $&
  assert_nil $`
  assert_nil $'
  assert_nil $1
  assert_nil $+
end

assert("String#sub / #gsub search a String pattern without compiling one") do
  # A String pattern is a literal, and the search for it walks the subject's
  # bytes rather than a pattern compiled to walk them: `.` matches only `.`.
  assert_equal "aXc.e", "a.c.e".sub(".", "X")
  assert_equal "aXcXe", "a.c.e".gsub(".", "X")
  assert_equal "a.c.e", "a.c.e".gsub("z", "X")
  assert_equal "abcabc", "abcabc".gsub("abcabcabc", "X")
  assert_equal "X", "abc".gsub("abc", "X")
  assert_equal "--", "aaaa".gsub("aa", "-")

  # What a compiled pattern is still asked for is the Regexp the match names,
  # which is the quoted literal as CRuby's is.
  "a.c".gsub(".", "X")
  assert_equal "\\.", $~.regexp.source
  assert_equal ".", $~[0]
  assert_equal 1, $~.begin(0)
  assert_equal "a", $`
  assert_equal "c", $'
  assert_equal ".", $&

  # The last match, not the first, as everywhere else.
  "a.c.e".gsub(".", "X")
  assert_equal 3, $~.begin(0)

  # Matching nothing clears, as it does everywhere else.
  /b(c)/ =~ "abcd"
  "abc".gsub("z", "X")
  assert_nil $~
  assert_nil $&
  assert_nil $`
  assert_nil $1
end

assert("String#sub / #gsub with a String pattern leave the subject unread") do
  # CRuby searches for a literal byte by byte and reads the subject as UTF-8
  # nowhere along the way, so a subject that spells no character is answered
  # for here where the same call with a Regexp is refused.
  s = "a\x80b"
  assert_equal "a\x80!", s.sub("b", "!")
  assert_equal "a\x80!", s.gsub("b", "!")
  assert_equal "a\x80!", s.dup.sub!("b", "!")
  assert_equal "a\x80!", s.dup.gsub!("b", "!")
  if __ENCODING__ == "UTF-8"
    assert_raise(ArgumentError) { s.sub(/b/, "!") }
    assert_raise(ArgumentError) { s.gsub(/b/, "!") }
    assert_raise(ArgumentError) { s.gsub(/b/) { "!" } }
  end
end

assert("String#gsub with an empty String pattern steps one character") do
  assert_equal "-a-b-", "ab".gsub("", "-")
  assert_equal "-", "".gsub("", "-")
  assert_equal "-a-", "a".sub("", "-") + "-"
  # A character and not a byte, where the subject is read as characters, and a
  # byte where it is read as bytes.
  if "あ".length == 1
    assert_equal "-a-あ-b-", "aあb".gsub("", "-")
  end
  assert_equal "-a-\xE3-\x81-\x82-b-", "aあb".b.gsub("", "-")
end

assert("String#sub / #gsub expand the replacement of a String pattern") do
  assert_equal "a[b]c", "abc".sub("b", "[\\0]")
  assert_equal "a[b]c", "abc".sub("b", "[\\&]")
  assert_equal "a<a>c", "abc".sub("b", "<\\`>")
  assert_equal "a<c>c", "abc".sub("b", "<\\'>")
  assert_equal "a\\c", "abc".sub("b", "\\\\")
  assert_equal "a[b]c[b]", "abcb".gsub("b", "[\\&]")
  # A literal has no groups, so a group reference names nothing and stands for
  # nothing, as in CRuby.
  assert_equal "ac", "abc".sub("b", "\\1")
  assert_equal "ac", "abc".sub("b", "\\+")
end

assert("String#sub! / #gsub! with a String pattern answer the one search they make") do
  s = "a.c.e"
  assert_equal "aXc.e", s.sub!(".", "X")
  assert_equal "aXc.e", s
  s = "a.c.e"
  assert_equal "aXcXe", s.gsub!(".", "X")
  assert_equal "aXcXe", s

  # nil for nothing matched, and self even where the substitution changed no
  # byte: the question is about the match, not the result.
  assert_nil "abc".dup.sub!("z", "X")
  assert_nil "abc".dup.gsub!("z", "X")
  s = "aaa"
  assert_equal "aaa", s.dup.gsub!("a", "a")

  # A miss clears the globals, and a hit leaves the last match behind.
  /b(c)/ =~ "abcd"
  assert_nil "abc".dup.gsub!("z", "X")
  assert_nil $~
  "a.c.e".dup.gsub!(".", "X")
  assert_equal 3, $~.begin(0)
end

assert("String#gsub with a block that changes the receiver") do
  # CRuby's `str_gsub` reads the stretch before each match, the next match
  # and the step over an empty match from the receiver as the block left it,
  # so a change the block makes in place shows in the answer from the first
  # match on.  The stretch before a match used to be copied before the block
  # ran, so a change there was lost.
  s = "hello"
  assert_equal "HeXXo", s.gsub(/l/) { s.tr!("h", "H"); "X" }
  s = "hello"
  assert_equal "HEXLO", s.gsub(/l/) { s.upcase!; "X" }
  # long enough not to sit inside the string object, so that the write moves
  # the receiver off the buffer the match was made on
  s = "abcb" * 20
  assert_equal "A-CB" + ("ABCB" * 19), s.gsub(/b/) { s.upcase!; "-" }
  s = "hello"
  n = 0
  assert_equal "heXXO", s.gsub(/l/) { n += 1; s.upcase! if n == 2; "X" }
  s = "abc"
  assert_equal "x!z", s.gsub(/b/) { s.replace("xyz"); "!" }
  s = "abcb"
  assert_equal "Z!c!", s.gsub(/b/) { s[0] = "Z"; "!" }
  # the next match is searched for in the changed string, so a match the block
  # writes in after the current one is found, and one it writes away is not
  s = "abcd"
  assert_equal "a!c!", s.gsub(/b/) { s[3] = "b"; "!" }
  s = "abcb"
  assert_equal "a!cz", s.gsub(/b/) { s[3] = "z"; "!" }
  s = "abc"
  assert_equal "-A-B-C-", s.gsub(//) { s.upcase!; "-" }
  # a quoted String pattern goes the same way
  s = "hello"
  assert_equal "HeXXo", s.gsub("l") { s.tr!("h", "H"); "X" }
  # `gsub!` replaces the receiver with the same answer
  s = "hello"
  assert_equal "HeXXo", s.gsub!(/l/) { s.tr!("h", "H"); "X" }
  assert_equal "HeXXo", s

  # A block that changes the length is refused, as `str_mod_check` refuses
  # it, since the offsets of the match no longer name the bytes they named.
  # The length is compared in bytes, and against the receiver as it was when
  # the loop began, so a change undone before the block returns passes.
  s = "abc"
  assert_raise_with_message(RuntimeError, "string modified") { s.gsub(/b/) { s << "zz"; "!" } }
  s = "abc"
  assert_raise_with_message(RuntimeError, "string modified") { s.gsub(/b/) { s.replace("xy"); "!" } }
  s = "abc"
  assert_raise_with_message(RuntimeError, "string modified") { s.gsub(/b/) { s.clear; "!" } }
  s = "aébé"
  assert_raise_with_message(RuntimeError, "string modified") { s.gsub(/é/) { s.replace("aebe"); "!" } }
  s = "hello"
  assert_raise_with_message(RuntimeError, "string modified") { s.gsub("l") { s << "z"; "X" } }
  # an empty match reads the receiver for the character it steps over
  # before the next search, so a block that shrank it is refused there too
  s = "ab"
  assert_raise_with_message(RuntimeError, "string modified") { s.gsub(/x*/) { s.clear; "!" } }
  s = "ab"
  assert_raise_with_message(RuntimeError, "string modified") { s.gsub(/x*/) { s.chop!; "!" } }
  s = "abc"
  assert_equal "a!c", s.gsub(/b/) { s << "z"; s.chop!; "!" }
  # the receiver keeps what the block did to it, and the last match stays
  # published, since the loop ends on the raise and not on a failed search
  s = "abc"
  assert_raise(RuntimeError) { s.gsub!(/b/) { s << "zz"; "!" } }
  assert_equal "abczz", s
  assert_equal "b", $&
  assert_equal "abc", $~.string

  # `sub` builds its answer from a copy of the receiver, as `rb_str_sub`
  # does, so the block reaches nothing it reads and no length is checked.
  s = "hello"
  assert_equal "heXlo", s.sub(/l/) { s.upcase!; "X" }
  s = "abc"
  assert_equal "a!c", s.sub(/b/) { s << "zz"; "!" }
end

assert("String#gsub reads the receiver again after a block that moved it") do
  need_backtracking_stack
  # What the walk takes after the block is what the block left, which needs
  # the bytes read again rather than the pointer the search was made with. A
  # replacement of the same length moves the buffer without changing the
  # length, so this stands whatever a check on the length would say: reading
  # the old pointer keeps one byte of the subject as it was. The lookahead
  # is what makes the match empty, so that the byte the walk steps over is
  # read from the receiver rather than from the match.
  s = "a" * 200
  assert_equal "-" + "b" * 200, s.gsub(/(?=a)/) { s.replace("b" * 200); "-" }
end

assert("String#sub! with a block that changes the receiver") do
  # `rb_str_sub_bang` splices the replacement into the receiver as the block
  # left it, where `sub` reads the copy it made before the block ran.
  s = "hello"
  assert_equal "HEXLO", s.sub!(/l/) { s.upcase!; "X" }
  assert_equal "HEXLO", s
  s = "hello"
  assert_equal "HeXlo", s.sub!(/l/) { s.tr!("h", "H"); "X" }
  s = "abc"
  assert_equal "x!z", s.sub!(/b/) { s.replace("xyz"); "!" }
  # $~ is the match the replacement was made for, on the subject as matched
  assert_equal "b", $&
  assert_equal "abc", $~.string
  # a change of length is refused here too, and the receiver keeps it
  s = "abc"
  assert_raise_with_message(RuntimeError, "string modified") { s.sub!(/b/) { s << "zz"; "!" } }
  assert_equal "abczz", s
  s = "abc"
  assert_raise_with_message(RuntimeError, "string modified") { s.sub!(/b/) { s.replace("ab"); "!" } }
  assert_equal "ab", s
  # a receiver the block freezes cannot take the replacement
  s = "abc"
  assert_raise(FrozenError) { s.sub!(/b/) { s.freeze; "!" } }
  assert_equal "abc", s
  s = "abc"
  assert_raise(FrozenError) { s.gsub!(/b/) { s.freeze; "!" } }
  assert_equal "abc", s
end

assert("MatchData#regexp compiles a literal pattern only when asked for one") do
  # Nothing compiled a pattern to search with, so the Regexp the match names is
  # built out of the bytes it matched, the first time something asks. The same
  # literal asked for twice running answers the same object, which is what
  # CRuby's `rb_reg_regcomp` answers for the same quoted pattern.
  "abc".gsub("b", "X")
  first = $~.regexp
  "zbz".gsub("b", "Y")
  assert_true first.equal?($~.regexp)

  # One entry, as CRuby keeps one: a literal asked for in between drops it.
  "abc".gsub("b", "X")
  first = $~.regexp
  "abc".gsub("c", "Y")
  $~.regexp
  "zbz".gsub("b", "Z")
  assert_false first.equal?($~.regexp)

  # A call that never asks compiles nothing, so it cannot drop what the entry
  # holds either.
  "abc".gsub("b", "X")
  first = $~.regexp
  "abc".gsub("c", "Y")
  "zbz".gsub("b", "Z")
  assert_true first.equal?($~.regexp)

  # A match answers the same Regexp however often it is asked, the entry
  # behind it having moved on.
  "abc".gsub("b", "X")
  md = $~
  first = md.regexp
  "abc".gsub("c", "Y")
  $~.regexp
  assert_true first.equal?(md.regexp)

  # The literal reaches the entry as it was matched, so a pattern modified
  # afterwards cannot answer for what it used to spell.
  pattern = "b".dup
  "abc".gsub(pattern, "X")
  first = $~.regexp
  pattern << "c"
  "zbz".gsub("b", "Y")
  assert_true first.equal?($~.regexp)
  assert_equal "b", first.source

  # A literal has no groups, so a name reaches none, as in CRuby.
  "a.c".sub(".", "-")
  assert_equal({}, $~.named_captures)
  assert_raise(IndexError) { $~[:x] }
  "abc".sub("", "-")
  assert_equal "", $~.regexp.source
end

assert("String#sub / #gsub / #scan / #split raise where a search hits a limit") do
  need_backtracking_stack
  # A walk over the subject raises from the middle of it rather than hand
  # back what it had: the matches before the limit are no more the answer
  # than the shorter match a search itself used to settle for. The first
  # search here matches the `b`; the second gives up on the run of `a`, an
  # entry of backtracking state an iteration and longer than the stack limit
  # allows entries, and the walk used to go on past it to the tail of
  # the run that fit before the `c`. A build that puts the stack limit out of
  # the step limit's reach is left out, as it is where the two limits are
  # pinned (see regexp_syntax.rb).
  if Regexp::STACK_LIMIT * 8 > Regexp::STEP_LIMIT
    skip "the stack limit stands out of the step limit's reach here"
  end
  over = "a" * (2 * Regexp::STACK_LIMIT)
  fits = "a" * (Regexp::STACK_LIMIT / 32)
  s = "b" + over + "c"
  re = /b|(?:(?>a))*c/
  assert_raise(RegexpError) { s.gsub(re, "x") }    # was "x" + most of the run + "x", CRuby "xx"
  assert_raise(RegexpError) { s.scan(re) }         # was ["b", the tail of the run + "c"]
  assert_raise(RegexpError) { s.split(re) }        # was ["", most of the run], CRuby []
  assert_raise(RegexpError) { s.sub(/(?:(?>a))*c/, "x") }
  n = 0
  assert_raise(RegexpError) { s.gsub(re) { n += 1; "x" } }
  assert_equal 1, n
  # Inside the limits the walk goes through, as in CRuby.
  t = "b" + fits + "c"
  assert_equal "xx", t.gsub(re, "x")
  assert_equal ["b", fits + "c"], t.scan(re)
  assert_equal [], t.split(re)
end

assert("String#split at \\K with matches side by side") do
  assert_equal ["a\n", "\n", "\n", "b\n"], "a\n\n\nb\n".split(/\n\K/)
  assert_equal ["1", "2", "3", "x4", "5"], "123x45".split(/\d\K/)
  assert_equal ["1", "2", "3", ""], "123".split(/\d\K/, -1)
  assert_equal ["1", "2", "345"], "12345".split(/\d\K/, 3)
  assert_equal ["1", "1", "2", "2"], "12".split(/(\d)\K/)
  assert_equal ["ab", "b", "b"], "abbb".split(/b\K|/)
  assert_equal ["a", "b", "c"], "abc".split(/\K/)
end

assert("String#split updates $~ across limit, capture, zero-width, and \\K edge cases") do
  # limit == 0 and limit < 0 end on a miss and clear $~
  "seed" =~ /seed/
  assert_equal ["a", "b", "c"], "a,b,c".split(/,/)
  assert_nil $~

  "seed" =~ /seed/
  assert_equal ["a", "b", ""], "a,b,".split(/,/, -1)
  assert_nil $~

  # limit == 1 returns without searching and leaves $~ untouched
  "seed" =~ /seed/
  assert_equal ["a,b,c"], "a,b,c".split(/,/, 1)
  assert_equal "seed", $~[0]

  # limit > 1 stops early and publishes the last separator match
  assert_equal ["a", "b,c"], "a,b,c".split(/,/, 2)
  assert_equal ",", $~[0]
  assert_equal 1, $~.begin(0)
  assert_equal 2, $~.end(0)

  # captures (including unmatched optional groups) and $~
  assert_equal ["a", ",", "b", ";", "c"], "a,b;c".split(/(,)|(;)/)
  assert_nil $~

  assert_equal ["a", ",", "b;c"], "a,b;c".split(/(,)|(;)/, 2)
  assert_equal ",", $~[0]
  assert_equal ",", $~[1]
  assert_nil $~[2]

  # a walk that ends on an empty match at the end clears $~ too: CRuby
  # searches once more from past the end, and misses
  "seed" =~ /seed/
  assert_equal ["a"], "a".split(/$/)
  assert_nil $~

  "seed" =~ /seed/
  assert_equal ["a", "b"], "ab".split(/(?:)/)
  assert_nil $~

  "seed" =~ /seed/
  assert_equal [], "abc".split(/.*/)
  assert_nil $~

  "seed" =~ /seed/
  assert_equal [], "".split(/x*/)
  assert_nil $~

  # \K preserves match start/end on early stop and clears on miss
  assert_equal ["a", ",cd"], "ab,cd".split(/a\Kb/, 2)
  assert_equal "b", $~[0]
  assert_equal 1, $~.begin(0)
  assert_equal 2, $~.end(0)

  "seed" =~ /seed/
  assert_equal ["a", ",cd"], "ab,cd".split(/a\Kb/)
  assert_nil $~

  # mutating source after split does not affect returned captures or fields
  src = ("x" * 40) + "," + ("y" * 40) + "," + ("z" * 40)
  parts = src.split(/(,)/)
  src.replace("mutated")
  assert_equal [("x" * 40), ",", ("y" * 40), ",", ("z" * 40)], parts
end

assert("String#sub! / #gsub! single-pass miss, match, captures, and argument conversion") do
  # miss clears $~ and returns nil without mutating
  "seed" =~ /seed/
  s = "hello world".dup
  assert_nil s.sub!(/xyz/, "!")
  assert_equal "hello world", s
  assert_nil $~

  "seed" =~ /seed/
  assert_nil s.gsub!(/xyz/, "!")
  assert_equal "hello world", s
  assert_nil $~

  "seed" =~ /seed/
  assert_nil s.gsub!(/xyz/) { flunk "block called on miss" }
  assert_equal "hello world", s
  assert_nil $~

  "seed" =~ /seed/
  assert_nil s.gsub!(/xyz/, "xyz" => "!")
  assert_equal "hello world", s
  assert_nil $~

  # match publishes captures in $~ and returns self
  s = "a1 b2 c3".dup
  assert_same s, s.sub!(/([a-z])(\d)/, '\2\1')
  assert_equal "1a b2 c3", s
  assert_equal "a1", $~[0]
  assert_equal "a", $~[1]
  assert_equal "1", $~[2]

  s = "a1 b2 c3".dup
  assert_same s, s.gsub!(/([a-z])(\d)/, '\2\1')
  assert_equal "1a 2b 3c", s
  assert_equal "c3", $~[0]
  assert_equal "c", $~[1]
  assert_equal "3", $~[2]

  # non-String replacement converted via to_s even on miss, after frozen check
  calls = 0
  rep = Object.new
  rep.define_singleton_method(:to_s) do
    calls += 1
    "X"
  end
  assert_nil "abc".dup.sub!(/z/, rep)
  assert_equal 1, calls
  assert_nil "abc".dup.gsub!(/z/, rep)
  assert_equal 2, calls
  assert_raise(FrozenError) { "abc".freeze.sub!(/z/, rep) }
  assert_raise(FrozenError) { "abc".freeze.gsub!(/z/, rep) }
  assert_equal 2, calls
  s = "abc".dup
  assert_same s, s.sub!(/b/, 9)
  assert_equal "a9c", s
  s = "aba".dup
  assert_same s, s.gsub!(/a/, 9)
  assert_equal "9b9", s

  # raising during replacement expansion preserves $~ / $& for the successful match
  "seed" =~ /seed/
  assert_raise(IndexError) { "abc".dup.sub!(/(b)/, '\k<missing>') }
  assert_equal "b", $&
  assert_equal "b", $~[1]

  "seed" =~ /seed/
  assert_raise(IndexError) { "abc".dup.gsub!(/(b)/, '\k<missing>') }
  assert_equal "b", $&
  assert_equal "b", $~[1]

  "seed" =~ /seed/
  assert_raise(RuntimeError) { "abc".dup.sub!(/(b)/, '\k<unclosed') }
  assert_equal "b", $&

  "seed" =~ /seed/
  assert_raise(RuntimeError) { "abc".dup.gsub!(/(b)/, '\k<unclosed') }
  assert_equal "b", $&

  # raising on a later execution-limit error preserves $~ / $& from the last match
  if Regexp.const_defined?(:STACK_LIMIT)
    boom = "b" + ("a" * (2 * Regexp::STACK_LIMIT)) + "c"
    pat = /b|(?:(?>a))*c/
    "seed" =~ /seed/
    assert_raise(RegexpError) { boom.split(pat) }
    assert_equal "b", $&

    "seed" =~ /seed/
    assert_raise(RegexpError) { boom.dup.gsub!(pat, "X") }
    assert_equal "b", $&
  end
end

assert("Regexp.escape batched fast path preserves plain, special, and embedded NUL") do
  assert_equal "", Regexp.escape("")
  assert_equal "abcdef0123_", Regexp.escape("abcdef0123_")
  assert_equal "a\0b", Regexp.escape("a\0b")
  assert_equal "a\\.\0b\\nc", Regexp.escape("a.\0b\nc")
  assert_equal "\\n\\t\\r\\f\\v", Regexp.escape("\n\t\r\f\v")
  assert_equal "\\\\\\.\\*\\+\\?\\|\\(\\)\\[\\]\\{\\}\\^\\$\\#\\-\\ ",
               Regexp.escape("\\.*+?|()[]{}^$#- ")
  assert_equal "\\.start", Regexp.escape(".start")
  assert_equal "end\\.", Regexp.escape("end.")
  assert_equal "a\\ b\\-c\\#d", Regexp.escape("a b-c#d")
end

assert("String#gsub literal uses two-end search on repetitive subjects") do
  s = "a" * 10000
  assert_equal s, s.gsub("aaaaaab", "x")
  assert_nil $~
  assert_equal ("a" * 9994) + "x", (s + "b").gsub("aaaaaab", "x")
  assert_equal "aaaaaab", $~[0]
end

assert("String#scan with literal String fast path") do
  # Normal, non-overlapping, metacharacters, $~, MatchData#regexp
  assert_equal ["ab", "ab"], "abxab".scan("ab")
  assert_equal 3, $~.begin(0)
  assert_equal 5, $~.end(0)
  assert_equal(/ab/, $~.regexp)

  assert_equal ["aa"], "aaa".scan("aa")
  assert_equal [".*", ".*"], ".*foo.*".scan(".*")
  assert_equal(/\.\*/, $~.regexp)

  # Miss clears $~
  "abc" =~ /b/
  assert_equal [], "abc".scan("z")
  assert_nil $~

  # Empty literal pattern
  assert_equal ["", "", "", ""], "abc".scan("")
  assert_equal 3, $~.begin(0)
  assert_equal(//, $~.regexp)
  assert_equal [""], "".scan("")
  assert_equal 0, $~.begin(0)

  # Many matches (exercises GC arena restore inside loop)
  many = ("ab" * 300).scan("ab")
  assert_equal 300, many.size
  assert_equal "ab", many[299]

  if __ENCODING__ == "UTF-8"
    assert_equal ["あ", "あ"], "あいうあ".scan("あ")
    assert_equal 3, $~.begin(0)
    assert_equal(/あ/, $~.regexp)
    assert_equal ["", "", "", ""], "あいう".scan("")
    assert_equal 3, $~.begin(0)

    # Binary subject and raw-byte / invalid UTF-8 literals
    assert_equal ["", "", "", ""], "あ".b.scan("")
    assert_equal ["\x81".b], "あ".b.scan("\x81")
    assert_equal ["\x81".b], "あ".b.scan("\x81".b)
    assert_equal [], "あ".scan("\x81")
    assert_equal [], "あ".scan("\x81".b)
    assert_equal [], "あ".scan("\xE3".b)
    assert_equal ["あ"], "あ".scan("\xE3\x81\x82".b)

    # Invalid UTF-8 subject still raises ArgumentError
    assert_raise(ArgumentError) { "\xFF".scan("a") }
    assert_raise(ArgumentError) { ("a" + "\xFF").scan("a") }
  end
end

assert("String#sub and String#sub! block/Hash forms without temp subseqs") do
  # Block: shorter, equal, longer replacements
  assert_equal "hXo", "hello".sub(/ell/) { "X" }
  assert_equal "hELLo", "hello".sub(/ell/) { |m| m.upcase }
  assert_equal "h123456o", "hello".sub(/ell/) { "123456" }
  assert_equal "Xhello", "hello".sub(/\A/) { "X" }
  assert_equal "helloX", "hello".sub(/\z/) { "X" }

  # Hash: hit and miss
  assert_equal "h1o", "hello".sub(/ell/, { "ell" => "1" })
  assert_equal "ho", "hello".sub(/ell/, {})

  # sub! with block and Hash
  s = "hello".dup
  assert_equal "h123456o", s.sub!(/ell/) { "123456" }
  assert_equal "h123456o", s
  s = "hello".dup
  assert_equal "h1o", s.sub!(/ell/, { "ell" => "1" })
  assert_equal "h1o", s

  # sub! block changing receiver content and encoding in place (same byte length)
  if __ENCODING__ == "UTF-8" && "".respond_to?(:encoding)
    s = "あxい".dup
    s.sub!(/x/) { s.replace(s.b); "Y" }
    assert_equal "あYい".b, s
    assert_equal Encoding::BINARY, s.encoding

    # Binary source with high bytes in sub (block) preserves BINARY
    b = "\xFFx\xFE".b
    r = b.sub(/x/) { "Y" }
    assert_equal "\xFFY\xFE".b, r
    assert_equal Encoding::BINARY, r.encoding
  end
end

assert("String#sub/gsub/sub!/gsub!, start_with?, Regexp.union, and MatchData tail captures") do
  # sub/sub! with longer, shorter, and empty non-backslash replacements (re_sub_build path)
  s = ("a" * 50 + "X" + "b" * 50)
  assert_equal ("a" * 50 + "YYYYYYYYYY" + "b" * 50), s.sub(/X/, "YYYYYYYYYY")
  assert_equal ("a" * 50 + "YYYYYYYYYY" + "b" * 50), s.sub("X", "YYYYYYYYYY")
  assert_equal ("a" * 50 + "b" * 50), s.sub(/X/, "")
  assert_equal ("a" * 50 + "b" * 50), s.sub("X", "")

  # sub! and gsub! on large shared strings + frozen check (mrb_str_replace_str path)
  base = "hello world " * 40
  a = base.dup
  assert_equal base.sub("world", "mruby"), a.sub!("world", "mruby")
  assert_equal base.sub("world", "mruby"), a
  b = base.dup
  assert_equal base.gsub("world", "mruby"), b.gsub!("world", "mruby")
  assert_equal base.gsub("world", "mruby"), b
  assert_equal "hello world " * 40, base
  # Frozen receiver raises before/during sub!/gsub!
  f = "hello world".dup.freeze
  assert_raise(FrozenError) { f.sub!(/world/, "x") }
  assert_raise(FrozenError) { f.gsub!(/world/, "x") }
  # Frozen mid-block raises in str_assign
  m = "hello world".dup
  assert_raise(FrozenError) { m.sub!(/world/) { m.freeze; "x" } }

  # Encoding preservation on binary subjects (re_mark_spliced after re_sub_build)
  if "".respond_to?(:b) && "".respond_to?(:encoding)
    r1 = "\xFF".b.sub("\xFF", "a")
    assert_equal "a".b, r1
    assert_equal Encoding::BINARY, r1.encoding

    r2 = "\xFF".b.sub(/\xFF/n, "a")
    assert_equal "a".b, r2
    assert_equal Encoding::BINARY, r2.encoding

    r3 = "\xFF".b.dup
    r3.sub!("\xFF", "longer_ascii")
    assert_equal "longer_ascii".b, r3
    assert_equal Encoding::BINARY, r3.encoding

    r4 = "\xFFx\xFF".b.gsub("\xFF", "a")
    assert_equal "axa".b, r4
    assert_equal Encoding::BINARY, r4.encoding

    r5 = "abc".sub("b", "\xFF".b)
    assert_equal "a\xFFc".b, r5
    assert_equal Encoding::BINARY, r5.encoding

    if __ENCODING__ == "UTF-8"
      r6 = "abc".sub("b", "x".b)
      assert_equal "axc", r6
      assert_equal Encoding::UTF_8, r6.encoding
    end
  end

  # start_with? single Regexp fast path (no RArray allocation) + multi-arg fallback
  assert_true "foobar".start_with?(/foo/)
  assert_equal "foo", $~[0]
  assert_false "foobar".start_with?(/bar/)
  assert_nil $~
  assert_true "foobar".start_with?("baz", /foo/)
  assert_false "foobar".start_with?("baz", /bar/)

  # Regexp.union direct escaping via re_escape_cat
  u = Regexp.union("a.b", "c+d\n\t", /e\d+/, "plain")
  assert_true u.match?("a.b")
  assert_false u.match?("axb")
  assert_true u.match?("c+d\n\t")
  assert_true u.match?("e42")
  assert_true u.match?("plain")

  # MatchData tail captures[] array across dup/clone/equality/many groups
  md = "a1b2c3d4".match(/(a)(1)(b)(2)(c)(3)(d)(4)/)
  dup_md = md.dup
  assert_equal md, dup_md
  assert_equal ["a", "1", "b", "2", "c", "3", "d", "4"], dup_md.captures
  assert_equal "a1b2c3d4", dup_md[0]
  assert_equal [0, 8], dup_md.offset(0)
  assert_equal [7, 8], dup_md.offset(8)
end

assert('String#split by a pattern with a block') do
  str = "a,b,,c,"
  got = []
  assert_same str, str.split(/,/) { |s| got << s }
  assert_equal ["a", "b", "", "c"], got
  got = []
  str.split(/(,)/, 2) { |s| got << s }
  assert_equal ["a", ",", "b,,c,"], got
  assert_equal "b", str.split(/,/) { |s| break s if s == "b" }
  str.split(/,/, 1) { |s| s.replace("z") }
  assert_equal "a,b,,c,", str
  str.split(/,/, 1)[0].replace("z")
  assert_equal "a,b,,c,", str
end
