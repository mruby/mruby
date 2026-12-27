assert("MatchData cannot be constructed") do
  # A match builds the only MatchData there is. The class defines no
  # `initialize`, so `new` and `allocate` used to hand back an instance with
  # no data behind it, and every method on it raised TypeError instead. CRuby
  # has neither constructor; a subclass inherits the absence.
  assert_raise(NoMethodError) { MatchData.new }
  assert_raise(NoMethodError) { MatchData.allocate }
  assert_raise(NoMethodError) { Class.new(MatchData).new }
  assert_raise(NoMethodError) { Class.new(MatchData).allocate }

  # and matching itself is untouched
  md = /(\w)(\d)/.match("a1")
  assert_equal MatchData, md.class
  assert_equal ["a1", "a", "1"], md.to_a
end

assert("MatchData#captures") do
  re = Regexp.new("(a)(b)(c)")
  md = re.match("abc")
  assert_equal ["a", "b", "c"], md.captures
end

assert("MatchData captures across alternation branches") do
  # The branch that matches must record its own capture, whichever side of
  # the alternation it is on (regression: the left branch used to come back
  # nil because the Pike VM clobbered its capture slot during compaction).
  md = /(\d)|(x)/.match("1")
  assert_equal "1", md[1]
  assert_nil md[2]
  md = /(\d)|(x)/.match("x")
  assert_nil md[1]
  assert_equal "x", md[2]
  md = /(cat)|(dog)/.match("cat")
  assert_equal ["cat", nil], md.captures
end

assert("MatchData#pre_match / #post_match") do
  re = Regexp.new("bc")
  md = re.match("abcde")
  assert_equal "a", md.pre_match
  assert_equal "de", md.post_match
end

assert("MatchData#string") do
  md = Regexp.new("bc").match("abcde")
  assert_equal "abcde", md.string
end

assert("MatchData - subject is snapshotted at match time") do
  # Regression: source used to alias the subject, so mutating it afterwards
  # retroactively changed what an already-created MatchData reported.
  s = "hello"
  md = /l/.match(s)
  s.upcase!
  assert_equal "l", md[0]
  assert_equal "hello", md.string
  assert_equal "he", md.pre_match
  assert_equal "lo", md.post_match
  assert_true md.string.frozen?

  s2 = "hello"
  s2 =~ /l/
  s2.upcase!
  assert_equal "l", $~[0]
  assert_equal "hello", $~.string
end

assert("MatchData - the match a gsub block leaves behind is a fresh search") do
  # CRuby's `str_gsub` searches once more when the loop is over, from the
  # offset the last match was found at and on the subject as it stands then,
  # and that search is what $~ and the names derived from it describe.  A
  # block that changes the subject in place can therefore leave nil behind,
  # where the loop used to republish the MatchData of the last match it had.
  t = "hello"
  n = 0
  t.gsub(/l/) { n += 1; t.upcase! if n == 2; "X" }
  assert_nil $~
  assert_nil $&
  assert_nil $`
  assert_nil $'

  # A change that leaves the last match where it was leaves a match behind,
  # and its subject is the changed string, not the one that was matched.
  t = "hello"
  t.gsub(/l/) { t.tr!("h", "H"); "X" }
  assert_equal "l", $&
  assert_equal "Hel", $`
  assert_equal "o", $'
  assert_equal "Hello", $~.string
  assert_true $~.string.frozen?

  # The search runs from the offset the last match was found from, so a
  # match the block writes in before that offset goes unseen, and one at or
  # after it is the match left behind.
  s = "abcbd"
  n = 0
  s.gsub(/b/) { n += 1; s[0] = "b" if n == 2; "!" }
  assert_equal 3, $~.begin(0)
  assert_equal "bbc", $`
  s = "abcd"
  s.gsub(/b/) { s[0] = "b"; "!" }
  assert_equal 0, $~.begin(0)
  assert_equal "bcd", $'
  assert_equal "bbcd", $~.string
end

assert("MatchData#regexp") do
  re = Regexp.new("bc")
  md = re.match("abcde")
  assert_equal re, md.regexp
end

assert("MatchData#to_s") do
  md = Regexp.new("bc").match("abcde")
  assert_equal "bc", md.to_s
end

assert("MatchData#inspect") do
  assert_equal '#<MatchData "ab">', /ab/.match("ab").inspect
  assert_equal '#<MatchData "ab" 1:"a" 2:"b">', /(a)(b)/.match("ab").inspect
  # a group that took no part in the match shows nil
  assert_equal '#<MatchData "a" 1:"a" 2:nil>', /(a)(z)?/.match("a").inspect
  # the values go through String#inspect, so a quote in one is escaped
  assert_equal '#<MatchData "a\"b" 1:"a\"b" 2:"\"b">',
               /(a("b))/.match('a"b').inspect
end

assert("MatchData#inspect - named groups") do
  # a group a name reaches is labeled with the name instead of its number
  assert_equal '#<MatchData "ab" x:"a" y:"b">', /(?<x>a)(?<y>b)/.match("ab").inspect
  # several groups of one name each show it, matched or not
  assert_equal '#<MatchData "b" a:nil a:"b">', /(?<a>x)|(?<a>b)/.match("b").inspect
  assert_equal '#<MatchData "c" a:nil a:nil>', /(?:(?<a>x)|(?<a>b))?c/.match("c").inspect
end

assert("MatchData#inspect - a match a literal String pattern made") do
  # such a match carries no Regexp until MatchData#regexp builds one, and
  # CRuby renders it as the whole match raw, switching to the group listing
  # once the memo is filled
  "a\tb x".sub("a\tb", "z")
  md = $~
  assert_equal "#<MatchData: a\tb>", md.inspect
  md.regexp
  assert_equal '#<MatchData "a\tb">', md.inspect

  # every literal search leaves the same regexp-less match behind, the block
  # and Hash walks and scan included, though those quote a Regexp to search
  # with; a Regexp pattern is recorded as itself
  "ab x".sub("ab") { "z" }
  assert_equal "#<MatchData: ab>", $~.inspect
  "ab ab".gsub("ab", "ab" => "z")
  assert_equal "#<MatchData: ab>", $~.inspect
  "ab ab".scan("ab")
  assert_equal "#<MatchData: ab>", $~.inspect
  "ab ab".scan("ab") { }
  assert_equal "#<MatchData: ab>", $~.inspect
  "ab x".sub(/ab/) { "z" }
  assert_equal '#<MatchData "ab">', $~.inspect
end

assert("MatchData#==, #eql? and #hash") do
  a = /(a)(b)?/.match("zab")
  b = /(a)(b)?/.match("zab")
  assert_true a == b
  assert_true a.eql?(b)
  assert_equal a.hash, b.hash
  assert_true a == /(a)(b)?/.match("zab", 1)
  assert_false a == /(a)(b)?/.match("yab")
  assert_false a == /(a)(b)?/i.match("zab")
  assert_false a == /(a)(b)/.match("zab")
  assert_false a == 1
  assert_true a == a.dup
  "ab".sub("ab") { }
  lit = $~
  "ab".sub(/ab/) { }
  assert_true lit == $~
  assert_equal lit.hash, $~.hash
end

assert("MatchData#dup and #clone carry the match") do
  m = /(a)(?<x>b)?/.match("zab")
  [m.dup, m.clone].each do |d|
    assert_equal '#<MatchData "ab" x:"b">', d.inspect
    assert_equal ["ab", "b"], d.to_a
    assert_equal "z", d.pre_match
    assert_equal "b", d[:x]
    assert_equal 1, d.begin(0)
  end
  l = "zab".match("ab")
  assert_equal "ab", l.dup[0]
  assert_equal(/ab/, l.dup.regexp)
end

assert("MatchData#begin / #end") do
  re = Regexp.new("bc")
  md = re.match("abcde")
  assert_equal 1, md.begin(0)
  assert_equal 3, md.end(0)
end

assert("MatchData#begin / #end - group name") do
  md = /(?<x>b)(?<y>c)/.match("abcde")
  assert_equal 1, md.begin(:x)
  assert_equal 2, md.end(:x)
  assert_equal 2, md.begin("y")
  assert_equal 3, md.end("y")
  assert_raise(IndexError) { md.begin(:zz) }
  assert_raise(IndexError) { md.end("zz") }
  # a pattern without any named group raises just the same
  assert_raise(IndexError) { /(a)/.match("a").begin(:zz) }
  # a name the pattern gives to several groups reads the last one that took
  # part in the match, nil when none of them did
  assert_equal [0, 2], [/(?<y>ab)|(?<y>c)/.match("ab").begin(:y),
                        /(?<y>ab)|(?<y>c)/.match("ab").end(:y)]
  assert_equal 1, /(?<y>ab)|(?<y>c)/.match("c").end(:y)
  assert_nil /(?<y>a)(?<y>b)|c/.match("c").begin(:y)
end

assert("MatchData#begin / #end - index out of matches") do
  # An offset has no nil to fall back on, so an index naming no group raises
  # here where MatchData#[] returns nil.
  md = /(a)(b)/.match("ab")
  assert_raise(IndexError) { md.begin(3) }
  assert_raise(IndexError) { md.end(3) }
  assert_raise(IndexError) { md.begin(-1) }
  assert_raise(IndexError) { md.end(-1) }
  # a group that exists but did not participate is still nil
  md = /(a)|(b)/.match("a")
  assert_nil md.begin(2)
  assert_nil md.end(2)
end

assert("MatchData#offset") do
  md = /(a)(b)/.match("ab")
  assert_equal [0, 2], md.offset(0)
  assert_equal [0, 1], md.offset(1)
  assert_equal [1, 2], md.offset(2)
  # a name reaches its group, as it does in begin and end
  md = /(?<x>b)(?<y>c)/.match("abcde")
  assert_equal [1, 2], md.offset(:x)
  assert_equal [2, 3], md.offset("y")
end

assert("MatchData#offset - a group that took no part in the match") do
  # Neither offset exists, and the pair is [nil, nil]: an array of two comes
  # back whatever the group did, where begin and end each answer nil.
  assert_equal [nil, nil], /(a)|(b)/.match("a").offset(2)
  assert_equal [nil, nil], /(?<y>a)(?<y>b)|c/.match("c").offset(:y)
end

assert("MatchData#offset - an argument that reaches no group") do
  # The argument is read the way begin and end read theirs, so an index out of
  # range raises rather than answering [nil, nil].
  md = /(a)(b)/.match("ab")
  assert_raise(IndexError) { md.offset(3) }
  assert_raise(IndexError) { md.offset(-1) }
  assert_raise(IndexError) { md.offset(:zz) }
  assert_raise(IndexError) { /(a)/.match("a").offset(:zz) }
end

assert("$~ global variable") do
  /(\w+)@(\w+)/ =~ "user@host"
  assert_kind_of MatchData, $~
  assert_equal "user", $~[1]
  assert_equal "host", $~[2]
end

assert("$~ is nil on no match") do
  /xyz/ =~ "abc"
  assert_nil $~
end

assert("Regexp.last_match") do
  /(\d+)/ =~ "abc123"
  assert_equal "123", Regexp.last_match(1)
  assert_equal "123", Regexp.last_match(0)
end

assert("Regexp.last_match reads one group, never a slice") do
  # the argument goes to the single-index read MatchData#[] keeps behind its
  # slice forms, so a Range raises TypeError here where $~[0..1] answers an
  # array, and there is no (start, length) form at all
  "ab" =~ /(a)(b)/
  assert_equal ["ab", "a"], $~[0..1]
  assert_equal ["ab", "a"], $~[0, 2]
  assert_raise(TypeError) { Regexp.last_match(0..1) }
  assert_raise(ArgumentError) { Regexp.last_match(0, 2) }
end

assert("Regexp.last_match - an explicit nil is not an omitted argument") do
  "lm" =~ /lm/
  assert_equal "lm", Regexp.last_match[0]
  assert_raise(TypeError) { Regexp.last_match(nil) }
  "lm" =~ /nomatch/
  assert_nil Regexp.last_match(nil)
end

assert("MatchData#[] - negative index") do
  md = /(a)(b)/.match("ab")
  assert_equal "b", md[-1]
  assert_equal "a", md[-2]
  # -num_captures and below are nil: a negative index never reaches group 0
  assert_nil md[-3]
  assert_nil md[-4]
  # a group that did not participate is nil either way
  assert_nil(/(a)|(b)/.match("a")[-1])
  # out of range upwards stays nil
  assert_nil md[5]
end

assert("MatchData#[] - undefined group name") do
  md = /(?<x>a)/.match("a")
  assert_equal "a", md[:x]
  assert_raise(IndexError) { md[:zz] }
  assert_raise(IndexError) { md["zz"] }
  # a pattern without any named group raises just the same
  assert_raise(IndexError) { /(a)/.match("a")[:zz] }
end

assert("MatchData#[] - a name given to several groups") do
  # a name the pattern gives to several groups reads the last one that took
  # part in the match, nil when none of them did
  assert_equal "b", /(?<x>a)|(?<x>b)/.match("b")[:x]
  assert_equal "a", /(?<x>a)|(?<x>b)/.match("a")[:x]
  assert_nil /(?<x>a)(?<y>b)|c/.match("c")[:x]
end

assert("MatchData#[] - group name longer than a uint16 length") do
  # Regression: the length test truncated the requested length to uint16_t
  # while the memcmp() next to it did not, so (uint16_t)65539 == 3 ==
  # "abc".length let a 65539-byte read run off a 3-byte arena. The result is
  # unchanged either way; only a sanitizer build fails on it.
  md = /(?<abc>x)/.match("x")
  assert_raise(IndexError) { md["abc" + "A" * 65536] }
  assert_equal "x", md[:abc]
end

assert("MatchData#[] - start and length") do
  md = /(a)(b)/.match("ab")
  assert_equal ["ab", "a"], md[0, 2]
  assert_equal [], md[0, 0]
  # the slice reads like Array#[] on to_a: truncated at the last group, empty
  # at the index one past it, nil beyond that or for a negative length
  assert_equal ["ab", "a", "b"], md[0, 5]
  assert_equal [], md[3, 1]
  assert_nil md[4, 1]
  assert_nil md[0, -1]
  # a negative start counts back from the last group and, unlike a negative
  # single index, does reach the whole match
  assert_equal ["ab", "a"], md[-3, 2]
  assert_nil md[-4, 2]
  # a group that did not take part in the match reads nil in place
  assert_equal ["a", nil, "a"], /(b)?(a)/.match("a")[0, 3]
  # an explicit nil length selects the single-index form
  assert_equal "ab", md[0, nil]
end

assert("MatchData#[] - Range") do
  md = /(a)(b)/.match("ab")
  assert_equal ["ab", "a"], md[0..1]
  assert_equal ["ab", "a"], md[0...2]
  assert_equal ["ab", "a", "b"], md[0..-1]
  assert_equal ["a", "b"], md[1..]
  assert_equal ["ab", "a"], md[..1]
  assert_equal ["ab", "a", "b"], md[0..10]
  # bounds read like Array#[]: starting at the index one past the last group
  # is empty, further out is nil, and so is a start before -num_captures;
  # a backwards range is empty
  assert_equal [], md[3..4]
  assert_nil md[4..5]
  assert_nil md[-5..-4]
  assert_equal [], md[2..1]
  assert_equal ["a", nil, "a"], /(b)?(a)/.match("a")[0..2]
end

assert("MatchData#[] - a length argument forces integer conversion") do
  md = /(?<x>a)(b)/.match("ab")
  # with a length present, the first argument is an index, never a name or a
  # Range, and the length is an integer, never a name
  assert_raise(TypeError) { md["x", 2] }
  assert_raise(TypeError) { md[:x, 2] }
  assert_raise(TypeError) { md[0..1, 1] }
  assert_raise(TypeError) { md[0, "2"] }
end

assert("MatchData#values_at") do
  md = /(a)(b)/.match("ab")
  assert_equal [], md.values_at
  assert_equal ["a", "b"], md.values_at(1, 2)
  assert_equal ["ab"], md.values_at(0)
  assert_equal ["ab", "a", "b"], md.values_at(0, 1, 2)
  # an index out of range and a group that did not participate both read nil
  assert_equal ["b", nil, nil], md.values_at(-1, 3, 5)
  assert_equal ["a", nil], /(a)|(b)/.match("a").values_at(1, 2)
  # a group that took part in the match with an empty string reads "", not
  # the nil a group that did not take part reads
  assert_equal ["b", ""], /(a?)b/.match("b").values_at(0, 1)
  # a negative index counts back the way MatchData#[] does, never reaching
  # the whole match
  assert_equal ["a", nil, nil], md.values_at(-2, -3, -4)
  # a Float reads the group its integer part names
  if Object.const_defined?(:Float)
    assert_equal ["a"], md.values_at(1.5)
    assert_equal ["a", "ab"], md.values_at(1.5, 0)
  end
  # a pattern without capture groups carries only the whole match, so a
  # negative index reads nil where a range still reaches the match
  m = /a/.match("a")
  assert_equal ["a"], m.values_at(0)
  assert_equal [nil, nil], m.values_at(1, -1)
  assert_equal ["a"], m.values_at(0..-1)
  assert_raise(RangeError) { m.values_at(-2..-1) }
end

assert("MatchData#values_at - group name") do
  md = /(?<x>a)(?<y>b)/.match("ab")
  assert_equal ["a", "b"], md.values_at(:x, :y)
  assert_equal ["b", "a"], md.values_at(:y, "x")
  # a String is a group name, not a number
  assert_raise(IndexError) { md.values_at("1") }
  # a name the pattern does not carry raises, as in MatchData#[]
  assert_raise(IndexError) { md.values_at(:zz) }
  assert_raise(IndexError) { /(a)/.match("a").values_at(:zz) }
  # a named group that did not take part in the match reads nil
  assert_equal ["b", nil], /(?<x>a)|(?<y>b)/.match("b").values_at(:y, :x)
  # a name the pattern gives to several groups reads the last one that took
  # part in the match, the way MatchData#[] does
  assert_equal ["b"], /(?<x>a)|(?<x>b)/.match("b").values_at(:x)
  assert_equal ["a"], /(?<x>a)|(?<x>b)/.match("a").values_at(:x)
  assert_equal [nil], /(?<x>a)(?<y>b)|c/.match("c").values_at(:x)
end

assert("MatchData#values_at - range") do
  md = /(a)(b)/.match("ab")
  assert_equal ["a", "b"], md.values_at(1..2)
  # an exclusive end stops before its bound, negative or not
  assert_equal ["a"], md.values_at(1...2)
  assert_equal ["ab", "a"], md.values_at(-3...-1)
  # positions past the last group pad nil, as Array#values_at does
  assert_equal ["a", "b", nil, nil, nil], md.values_at(1..5)
  assert_equal [nil, nil, nil], md.values_at(5..7)
  assert_equal [], md.values_at(2..1)
  assert_equal [], md.values_at(4..)
  # a negative bound counts back the way an Array index does, so a range can
  # reach the whole match where a negative index cannot
  assert_equal ["ab", "a", "b"], md.values_at(-3..-1)
  assert_equal ["ab", "a", "b"], md.values_at(0..-1)
  assert_equal [], md.values_at(-2..0)
  assert_equal ["b"], md.values_at(-1..)
  assert_equal ["b", nil, nil, nil], md.values_at(-1..5)
  assert_equal ["a"], md.values_at(-2..-2)
  assert_equal ["a", nil], /(a)|(b)/.match("a").values_at(1..2)
  # a range that starts before the match raises, as Array#[] does
  assert_raise(RangeError) { md.values_at(-4..-1) }
  assert_raise(RangeError) { md.values_at(-10..-3) }
end

assert("MatchData#values_at - a bad argument") do
  md = /(a)(b)/.match("ab")
  assert_raise(TypeError) { md.values_at(nil) }
  assert_raise(TypeError) { md.values_at([1, 2]) }
  assert_raise(TypeError) { md.values_at(true) }
end

assert("MatchData#begin / #end - group name longer than a stored name") do
  # begin/end share the name lookup with MatchData#[], so the bound that keeps
  # the memcmp() from being handed a length larger than what was measured
  # covers them too.
  md = /(?<abc>x)/.match("x")
  assert_raise(IndexError) { md.begin("abc" + "A" * 65536) }
  assert_raise(IndexError) { md.end("abc" + "A" * 65536) }
  assert_equal 0, md.begin(:abc)
end

assert("MatchData#named_captures") do
  md = /(?<a>\w+)@(?<b>\w+)/.match("user@host")
  nc = md.named_captures
  assert_equal "user", nc["a"]
  assert_equal "host", nc["b"]
end

assert("MatchData#named_captures - a name given to several groups") do
  # The name appears once and reads the group MatchData#[] reads, the one
  # that took part in the match, whichever side of the alternation it was
  # spelled on; when none of the name's groups took part it reads nil.
  re = /(?<a>x)|(?<a>b)/
  assert_equal({"a" => "x"}, re.match("x").named_captures)
  assert_equal({"a" => "b"}, re.match("b").named_captures)
  assert_equal({"a" => nil}, /(?:(?<a>x)|(?<a>b))?c/.match("c").named_captures)
end

assert("MatchData#names") do
  assert_equal ["a", "b"], /(?<a>\w+)@(?<b>\w+)/.match("user@host").names
  assert_equal [], /\w+/.match("user").names
end

assert("$1-$9 global variables") do
  /(\w+)\s(\w+)/ =~ "hello world"
  assert_equal "hello", $1
  assert_equal "world", $2
  assert_nil $3
end

assert("$1-$9 cleared on no match") do
  /(\w+)/ =~ "hello"
  assert_equal "hello", $1
  /xyz/ =~ "abc"
  assert_nil $1
end

assert("$&, $`, $' and $+ global variables") do
  /b(c)/ =~ "abcd"
  assert_equal "bc", $&
  assert_equal "a", $`
  assert_equal "d", $'
  assert_equal "c", $+

  # $+ is the last group that participated, not the last group in the pattern
  /(a)|(b)/ =~ "a"
  assert_equal "a", $+

  # a pattern without groups has no $+
  /cd/ =~ "abcd"
  assert_equal "cd", $&
  assert_nil $+
end

assert("$&, $`, $' and $+ cleared on no match") do
  /b(c)/ =~ "abcd"
  assert_equal "bc", $&
  /xyz/ =~ "abc"
  assert_nil $&
  assert_nil $`
  assert_nil $'
  assert_nil $+
end

assert("$&, $`, $', $+ and $1 onward read $~ as it stands") do
  # Each is a reading of $~ at the moment it is read, as in CRuby, where
  # they are derived from the backref and not kept as variables of their
  # own, so assigning $~ moves all of them at once and clearing it clears
  # them, whichever search last published.
  /(b)(c)?/ =~ "abz"
  md = $~
  assert_equal ["b", "a", "z", "b", "b", nil], [$&, $`, $', $+, $1, $2]

  $~ = nil
  assert_nil $&
  assert_nil $`
  assert_nil $'
  assert_nil $+
  assert_nil $1

  $~ = md
  assert_equal ["b", "a", "z", "b", "b", nil], [$&, $`, $', $+, $1, $2]

  # a match made by one search and assigned after another is the one read
  /z/ =~ "z"
  $~ = /(x)(y)/.match("wxyz")
  assert_equal ["xy", "w", "z", "y", "x", "y"], [$&, $`, $', $+, $1, $2]
end

assert("$10 and beyond read the group of that number") do
  /(a)(b)(c)(d)(e)(f)(g)(h)(i)(j)(k)/ =~ "abcdefghijk"
  assert_equal "j", $10
  assert_equal "k", $11
  assert_nil $12
end

assert("the five names stand wherever a read of a global stands") do
  # Each compiles to a read of `$~`, a jump and a send, where it used to be
  # one `OP_GETGV`, so it has to leave the stack as it found it wherever it
  # is written: beside other values, inside a literal, in a call and under
  # a block that has locals of its own.
  /(x)(y)/ =~ "xy"
  assert_equal ["x", "y"], [$1, $2]
  assert_equal "a-x-b-y-xy", ["a", $1, "b", $2, $&].join("-")
  assert_equal({:a => "x", :b => "y"}, {:a => $1, :b => $2})
  assert_equal "x/xy//", "#{$1}/#{$&}/#{$`}/#{$'}"
  assert_equal [[1, "x", "y"]], [1].map {|i| [i, $1, $2]}
end

assert("MatchData#__group reads the group of that number") do
  # What `$&` (0) and `$1` onward are derived with. It answers a number and
  # nothing else: a group that did not take part, one past the last and a
  # negative one all read as nil, where `[]` counts a negative back from the
  # last group.
  /(b)(c)?/ =~ "abz"
  md = $~
  assert_equal "b", md.__group(0)
  assert_equal "b", md.__group(1)
  assert_nil md.__group(2)
  assert_nil md.__group(3)
  assert_nil md.__group(-1)
end

assert("MatchData answers the private readings the compiler sends") do
  # The roster the names other than `$&` and `$n` are compiled into.
  # `__pre_match` and `__post_match` are `pre_match` and `post_match` under
  # names of the compiler's own, so that redefining the public pair moves
  # `$~.pre_match` and `$~.post_match` alone; `$+` has only `__last_group`,
  # Ruby having no method that reads it.
  /(b)(c)?/ =~ "abz"
  md = $~
  assert_equal "a", md.__pre_match
  assert_equal "z", md.__post_match
  assert_equal "b", md.__last_group
end

assert("the five names read the match, not the methods that read it") do
  # CRuby derives them from the backref with rb_reg_nth_match and the like
  # rather than by sending anything, so redefining the methods that read the
  # same things in Ruby moves `$~[n]`, `$~.pre_match` and `$~.post_match` and
  # leaves the names where they were. They send private readings here for
  # the same reason.
  class MatchData
    alias __aref_before_this_test []
    alias __pre_before_this_test pre_match
    alias __post_before_this_test post_match
    def [](n)
      :redefined
    end
    def pre_match
      :redefined
    end
    def post_match
      :redefined
    end
  end
  begin
    /(b)(c)?/ =~ "abz"
    assert_equal ["b", "a", "z", "b", "b"], [$&, $`, $', $+, $1]
    assert_equal [:redefined, :redefined, :redefined],
                 [$~[1], $~.pre_match, $~.post_match]
  ensure
    class MatchData
      alias [] __aref_before_this_test
      alias pre_match __pre_before_this_test
      alias post_match __post_before_this_test
    end
    # mruby-metaprog owns `remove_method`; a build without it keeps the
    # parked names, which nothing after this reads.
    if MatchData.respond_to?(:remove_method)
      MatchData.remove_method(:__aref_before_this_test)
      MatchData.remove_method(:__pre_before_this_test)
      MatchData.remove_method(:__post_before_this_test)
    end
  end
end

assert("the five names read whatever answers the private names") do
  # They are sends, so they read what the `$~` in hand answers. The setter
  # refuses anything that is not a MatchData (below), so the private names
  # buy one thing: a redefined `MatchData#[]` is not read as a match.
  # Rewriting the readings themselves is still asking for what comes back.
  /(b)(c)?/ =~ "abz"
  md = $~
  def md.__group(n)
    "PWNED#{n}"
  end
  assert_equal "PWNED0", $&
  assert_equal "PWNED1", $1
  assert_equal "a", $`
  assert_equal "b", $+
end

assert("$& and $1 onward cannot see a $~ that is not a MatchData") do
  # The names are derived from `$~`, and the setter is what stands between
  # them and a wrong value: like CRuby's, it refuses anything but a
  # MatchData or nil with TypeError at the write, so a `$~` holding an Array
  # is a state the readers never see, and the refused write changes nothing.
  /(b)(c)?/ =~ "abz"
  assert_raise(TypeError) { $~ = [10, 20, 30] }
  assert_equal "b", $&
  assert_equal "b", $1
end

assert("a piece cut from a subject is its own string") do
  # The pieces a match hands back share the subject's buffer where they are
  # too long to embed, rather than copying its bytes. Sharing is only sound
  # while nothing can see through it, so each of these writes through one name
  # and reads back another. A piece has to be long enough not to embed for the
  # sharing to be what is under test.
  s = ("abcdefghij" * 10) + "MARK" + ("klmnopqrst" * 10)
  snapshot = s.dup
  assert_equal 100, (s =~ /MARK/)
  pre, match, post = $`, $&, $'
  pre_was, post_was = pre.dup, post.dup

  # writing through a piece reaches neither the subject nor the other pieces
  pre << "written"
  assert_equal snapshot, s
  assert_equal post_was, post
  assert_equal "MARK", match

  post.upcase!
  assert_equal snapshot, s
  assert_equal pre_was + "written", pre

  # writing through the subject reaches none of the pieces
  s << "appended"
  s.upcase!
  assert_equal post_was.upcase, post
  assert_equal pre_was + "written", pre

  # and a MatchData holds the bytes it matched, whatever becomes of the subject
  t = ("mn" * 60) + "Q" + ("op" * 60)
  md = /(\w)Q(\w)/.match(t)
  whole, before, after = md[0], md.pre_match, md.post_match
  t.replace("gone")
  assert_equal "nQo", whole
  assert_equal 119, before.bytesize
  assert_equal 119, after.bytesize
  assert_equal "m", before[-1]
end

assert("a piece cut from a frozen subject is writable") do
  # A frozen subject can be shared from without any copy, so the piece has to
  # be the one that copies when it is written to.
  f = (("qr" * 60) + "K" + ("st" * 60)).freeze
  assert_equal 120, (f =~ /K/)
  piece = $`
  assert_equal 120, piece.bytesize
  piece << "z"
  assert_equal 121, piece.bytesize
  assert_equal 241, f.bytesize
  assert_true f.frozen?
end

assert("MatchData#initialize_copy refuses a MatchData that holds a match") do
  # MatchData#regexp held the match across Regexp#initialize, so a copy into
  # the same MatchData from there freed what it then wrote into.
  m = "abc".match(/b/)
  assert_raise(TypeError) { m.__send__(:initialize_copy, "xyz".match(/y/)) }
  assert_equal "b", m[0]
  victim = "abc".sub("b", "B") && $~
  other = "xyz".match(/y/)
  Regexp.class_eval do
    alias_method :__md_test_init, :initialize
    define_method(:initialize) do |*a|
      begin
        victim.__send__(:initialize_copy, other)
      rescue TypeError
      end
      __md_test_init(*a)
    end
  end
  begin
    assert_equal(/b/, victim.regexp)
  ensure
    Regexp.class_eval do
      alias_method :initialize, :__md_test_init
      remove_method :__md_test_init
    end
  end
end

class SvarAfterBareVisibility
  private
  "ab" =~ /b/
  R1 = $~ && $~[0]
  R2 = [1].map { $~ && $~[0] }
  public
  "cd" =~ /c/
  R3 = $~ && $~[0]
end
module SvarAfterBareModuleFunction
  module_function
  "ef" =~ /f/
  R4 = $~ && $~[0]
end

assert('MatchData#deconstruct and #deconstruct_keys') do
  m = /(?<a>\d+)-(?<b>\d+)(?<c>z)?/.match('12-34')
  assert_equal ['12', '34', nil], m.deconstruct
  assert_equal({a: '12', b: '34', c: nil}, m.deconstruct_keys(nil))
  assert_equal({c: nil, a: '12'}, m.deconstruct_keys([:c, :a]))
  assert_equal({}, m.deconstruct_keys([]))
  # up to the first name that the pattern does not have
  assert_equal({a: '12'}, m.deconstruct_keys([:a, :zz, :b]))
  assert_equal({}, m.deconstruct_keys([:a, :b, :c, :d]))
  assert_raise(TypeError) { m.deconstruct_keys(1) }
  assert_raise(TypeError) { m.deconstruct_keys(['a']) }

  case m
  in {a:, b:}
    assert_equal ['12', '34'], [a, b]
  end
  assert_equal :none, (case m; in {zz:} then zz; else :none; end)

  # a name that two groups have
  m = /(?<a>x)|(?<a>y)/.match('y')
  assert_equal [nil, 'y'], m.deconstruct
  assert_equal({a: 'y'}, m.deconstruct_keys([:a]))

  # a name too long for a Symbol is no matter until it is asked for
  m = Regexp.new("(?<a>x)(?<#{'n' * 65535}>y)").match('xy')
  assert_equal({}, m.deconstruct_keys([]))
  assert_equal({a: 'x'}, m.deconstruct_keys([:a]))

  # no names
  case /(\d+)-(\d+)/.match('12-34')
  in [a, b]
    assert_equal ['12', '34'], [a, b]
  end
  assert_equal({}, /(a)/.match('a').deconstruct_keys(nil))
  assert_equal({}, /(a)/.match('a').deconstruct_keys([:a]))
end

assert('$~ in a class body that wrote a bare visibility') do
  # The body is given its own frame's env to keep the visibility in, and is
  # still the scope its special variables belong to.
  assert_equal "b", SvarAfterBareVisibility::R1
  assert_equal ["b"], SvarAfterBareVisibility::R2
  assert_equal "c", SvarAfterBareVisibility::R3
  assert_equal "f", SvarAfterBareModuleFunction::R4
end
