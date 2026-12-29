assert("Regexp.new with string") do
  re = Regexp.new("abc")
  assert_kind_of Regexp, re
end

assert("Regexp.new with regexp") do
  r1 = Regexp.new("abc", Regexp::IGNORECASE)
  r2 = Regexp.new(r1)
  assert_equal r1.source, r2.source
  assert_equal r1.options, r2.options
  assert_true r2.match?("ABC")
end

assert("Regexp.new refuses what is neither a String nor a Regexp") do
  [nil, 1, :abc, [], true].each do |arg|
    assert_raise(TypeError, arg.inspect) { Regexp.new(arg) }
  end
end

assert("Regexp.new of the same source") do
  # a pattern compiled before is used again, under a Regexp of its own
  r1 = Regexp.new("a(b)?")
  r2 = Regexp.new("a(b)?")
  assert_false r1.equal?(r2)
  r1.instance_variable_set(:@foo, 1)
  assert_nil r2.instance_variable_get(:@foo)
  assert_equal "ab", r2.match("xab")[0]

  # the options and the encoding are part of it
  assert_nil Regexp.new("a(b)?") =~ "AB"
  assert_equal 0, Regexp.new("a(b)?", Regexp::IGNORECASE) =~ "AB"
  assert_nil Regexp.new("a(b)?") =~ "AB"
  assert_equal 0, Regexp.new("a b", Regexp::EXTENDED) =~ "ab"
  assert_nil Regexp.new("a b") =~ "ab"

  # what an escape adds to the flags comes along
  2.times do
    re = Regexp.new("\\u3042")
    assert_true re.fixed_encoding?
    assert_equal 0, re =~ "\u3042"
  end

  # an error is raised each time
  2.times { assert_raise(RegexpError) { Regexp.new("(a") } }

  # and the patterns outlive the Regexps that go first
  res = (0...100).map { |i| Regexp.new("k#{i}(\\d)") }
  100.times { |i| assert_equal "7", Regexp.new("k#{i}(\\d)").match("k#{i}7")[1] }
  GC.start
  res.each_with_index { |re, i| assert_equal "7", re.match("k#{i}7")[1] }
end

class RegexpInitializedTwice < Regexp
  def initialize(first, second)
    super(first)
    super(second)
  end
end

assert("Regexp#initialize - second call") do
  assert_raise(TypeError) { RegexpInitializedTwice.new("abc", "xyz") }
end

assert("Regexp#match - simple") do
  re = Regexp.new("abc")
  md = re.match("xabcy")
  assert_kind_of MatchData, md
  assert_equal "abc", md[0]
end

assert("Regexp#match - no match") do
  re = Regexp.new("xyz")
  assert_nil re.match("abc")
end

assert("Regexp#match - nil argument") do
  $~ = /abc/.match("abc")
  assert_nil /abc/.match(nil)
  assert_nil $~
end

assert("Regexp#match - block") do
  result = /bc/.match("abcd") { |md| [md[0], md.begin(0)] }
  assert_equal ["bc", 1], result
  assert_nil(/xyz/.match("abcd") { |md| md[0] })
end

assert("Regexp#match - break out of the block") do
  assert_equal :broke, /l+/.match("hello") { break :broke }
end

assert("Regexp#match?") do
  re = Regexp.new("abc")
  assert_true re.match?("xabcy")
  assert_false re.match?("xyz")
  assert_false re.match?(nil)
end

assert("Regexp#match? - does not update last match") do
  $~ = /matched/.match("matched")
  assert_true /abc/.match?("abc")
  assert_equal "matched", $~[0]
  assert_false /xyz/.match?("abc")
  assert_equal "matched", $~[0]
end

assert("Regexp#=~") do
  re = Regexp.new("bc")
  assert_equal 1, re =~ "abcd"
  assert_nil re =~ "xyz"
  assert_equal __ENCODING__ == "UTF-8" ? 1 : 3, /い/ =~ "あい"
end

assert("Regexp#=~ - nil argument clears last match") do
  $~ = /abc/.match("abc")
  assert_nil(/abc/ =~ nil)
  assert_nil $~
end

assert("Regexp#===") do
  re = Regexp.new("abc")
  assert_true re === "abc"
  assert_false re === "xyz"
  re = Regexp.new("hello (theo)")
  assert_true re === "hello theo"
  assert_equal "theo", $1
end

assert("Regexp#match - Symbol argument") do
  md = /a(b)/.match(:xaby)
  assert_kind_of MatchData, md
  assert_equal "ab", md[0]
  assert_equal "b", md[1]
  assert_equal "xaby", md.string
  assert_equal "x", md.pre_match
  assert_equal "ab", $~[0]
  assert_equal "b", /(?<x>b)/.match(:ab)[:x]
  assert_equal "A", (/a/.match(:ab) { |m| m[0].upcase })
  assert_nil /z/.match(:ab)
end

assert("Regexp#match - Symbol argument with pos") do
  assert_equal 3, /a/.match(:abxay, 1).begin(0)
  assert_nil /a/.match(:ab, 2)
end

assert("Regexp#match - multibyte Symbol argument") do
  # a multibyte name never fits the inline symbol representation, so this is
  # the shared-buffer path, with a subject the offset conversion has to walk
  assert_equal "い", /(い)/.match(:あいう)[1]
  assert_equal __ENCODING__ == "UTF-8" ? 1 : 3, /い/ =~ :あい
  assert_true /う/.match?(:あいう, 2)
  assert_false /あ/.match?(:あいう, 1)
  assert_true(/^あ/ === :あい)
end

assert("Regexp#match - Symbol argument does not alias the symbol table") do
  # A symbol long enough to miss the inline representation shares the symbol
  # table's buffer, and a dup keeps sharing it, so a destructive update has to
  # copy first.
  s = /a/.match(:abcdefghijklmnop).string.dup
  s << "Z"
  assert_equal "abcdefghijklmnopZ", s
  assert_equal "abcdefghijklmnop", :abcdefghijklmnop.to_s
end

assert("Regexp#match? - Symbol argument") do
  assert_true /a/.match?(:ab)
  assert_false /z/.match?(:ab)
  assert_false /a/.match?(:ab, 1)
  assert_true /b/.match?(:ab, 1)
end

assert("Regexp#=~ - Symbol argument") do
  assert_equal 1, (/b/ =~ :ab)
  assert_equal "b", $~[0]
  assert_nil(/z/ =~ :ab)
  assert_nil $~
end

assert("Regexp#=== - Symbol argument") do
  assert_true(/^to_/ === :to_s)
  assert_false(/^to_/ === :size)
  # Enumerable#grep is the motivating case: it dispatches through #===, so it
  # used to answer [] rather than raise
  assert_equal %i[to_s to_i], %i[to_s to_i size].grep(/^to_/)
  result = case :hello123
           when /\d+/ then "has digits"
           else "no digits"
           end
  assert_equal "has digits", result
end

assert("Regexp#=== - value pattern in a hash value") do
  # a pattern in value position is the receiver of #===, and the hash value its
  # argument; the operands used to come out the other way around, which a
  # regexp cannot survive
  case {a: "value"}
  in {a: /\Avalue\z/}
    assert_true true
  else
    flunk "the regexp did not match the hash value"
  end

  case {a: "other"}
  in {a: /\Avalue\z/}
    flunk "the regexp matched a value it does not describe"
  else
    assert_true true
  end
end

assert("Regexp - match operand rejects other types") do
  assert_raise(TypeError) { /a/.match(1) }
  assert_raise(TypeError) { /a/.match?(1) }
  assert_raise(TypeError) { /a/ =~ 1 }
  # #=== answers false rather than raising, for symbols and everything else
  assert_false(/a/ === 1)
  assert_false(/a/ === Object.new)
  assert_false(/a/ === nil)
end

assert("backward search - the match the globals describe is the answered one") do
  # `rindex` searches backward through re_byte_rsearch(), and the match it
  # answers with is the one `$~` and `$1` describe, as in every other search.
  assert_equal 4, "abcabc".rindex(/b(c)/)
  assert_equal "c", $1
  assert_equal "bc", Regexp.last_match(0)
end

assert("Regexp.escape - a BINARY String stays BINARY") do
  skip unless Object.const_defined?(:Encoding) && "".respond_to?(:force_encoding)
  str = "a.\xFF".dup.force_encoding("ASCII-8BIT")
  assert_equal Encoding::BINARY, Regexp.escape(str).encoding
  assert_equal 2, (/#{Regexp.escape(str)}/n =~ "xya.\xFF".dup.force_encoding("ASCII-8BIT"))
end

assert("Regexp.escape") do
  assert_equal "a\\.b\\*c", Regexp.escape("a.b*c")

  # characters that are only special under the x flag or inside [...]
  assert_equal "a\\ b", Regexp.escape("a b")
  assert_equal "a\\#b", Regexp.escape("a#b")
  assert_equal "a\\-b", Regexp.escape("a-b")

  # control characters become printable two-character escapes
  assert_equal "a\\nb", Regexp.escape("a\nb")
  assert_equal "a\\tb", Regexp.escape("a\tb")
  assert_equal "a\\rb", Regexp.escape("a\rb")
  assert_equal "a\\fb", Regexp.escape("a\fb")
  assert_equal "a\\vb", Regexp.escape("a\vb")

  # non-ASCII bytes pass through untouched
  assert_equal "あ\\-い", Regexp.escape("あ-い")

  # the escaped pattern matches the original literally in every mode
  [" ", "#", "-", "\n", "\t", "\r", "\f", "\v"].each do |c|
    src = Regexp.escape(c)
    assert_true Regexp.new(src).match?(c)
    assert_true Regexp.new(src, Regexp::EXTENDED).match?(c)
  end
  assert_true Regexp.new(Regexp.escape("a b"), Regexp::EXTENDED).match?("a b")
  assert_true Regexp.new(Regexp.escape("a # b"), Regexp::EXTENDED).match?("a # b")
end

assert("Regexp.union") do
  assert_equal(/a|b/, Regexp.union("a", "b"))
  assert_equal 1, Regexp.union("a", "b") =~ "xby"

  # strings are quoted so they match literally
  assert_equal(/a\+b|c/, Regexp.union("a+b", "c"))
  assert_true Regexp.union("a+b", "c").match?("a+b")

  # a Regexp contributes its to_s form, so its flags stay its own
  assert_equal(/(?i-mx:a)|(?-mix:b)/, Regexp.union(/a/i, /b/))
  assert_equal(/a|(?i-mx:b)/, Regexp.union("a", /b/i))
  assert_true Regexp.union("a", /b/i).match?("B")
  assert_false Regexp.union("a", /b/i).match?("A")
  assert_equal 0, Regexp.union(/a/im, /b/).options

  # non-ASCII bytes pass through the quoting untouched and match literally,
  # on a UTF-8 build and a byte build alike
  assert_equal(/あ|い/, Regexp.union("あ", "い"))
  assert_true Regexp.union("あ", "い").match?("い")
  assert_true Regexp.union("あ+い", "う").match?("あ+い")

  # no pattern is a pattern that never matches
  assert_equal(/(?!)/, Regexp.union)

  # one pattern: a Regexp is answered as itself, a String is quoted
  re = /a/i
  assert_true Regexp.union(re).equal?(re)
  assert_equal(/a\+b/, Regexp.union("a+b"))

  # a single Array argument stands for its elements
  assert_equal(/a|b/, Regexp.union(["a", "b"]))
  assert_equal(/(?!)/, Regexp.union([]))
  assert_true Regexp.union([re]).equal?(re)

  # everything else is refused, an Array among other arguments included
  assert_raise(TypeError) { Regexp.union(nil) }
  assert_raise(TypeError) { Regexp.union("a", :b) }
  assert_raise(TypeError) { Regexp.union(["a"], "b") }
end

assert("Regexp.union of no patterns matches nothing") do
  need_backtracking_stack
  # What union answers with there is a lookaround, so the search runs on the
  # backtracking stack rather than the Pike VM, and the assertion's barrier
  # is what it asks the build for.
  assert_nil Regexp.union =~ ""
end

assert("Regexp#inspect") do
  re = Regexp.new("abc", Regexp::IGNORECASE)
  assert_equal "/abc/i", re.inspect
  # several flags are written in the m, i, x order, whatever order they
  # were given in
  assert_equal "/abc/mi", Regexp.new("abc", Regexp::IGNORECASE | Regexp::MULTILINE).inspect
  assert_equal "/abc/mix", Regexp.new("abc", Regexp::IGNORECASE | Regexp::MULTILINE | Regexp::EXTENDED).inspect
end

assert("Regexp#to_s") do
  assert_equal "(?-mix:abc)", Regexp.new("abc").to_s
  assert_equal "(?i-mx:abc)", Regexp.new("abc", Regexp::IGNORECASE).to_s
  assert_equal "(?m-ix:abc)", Regexp.new("abc", Regexp::MULTILINE).to_s
  assert_equal "(?mi-x:abc)", Regexp.new("abc", Regexp::IGNORECASE | Regexp::MULTILINE).to_s
  # the '-' run is dropped only when no flag is off
  assert_equal "(?mix:abc)", Regexp.new("abc", Regexp::IGNORECASE | Regexp::MULTILINE | Regexp::EXTENDED).to_s

  # the form recompiles, and the flags it names do not leak either way
  assert_true Regexp.new(Regexp.new("abc", Regexp::IGNORECASE).to_s).match?("ABC")
  assert_false Regexp.new(Regexp.new("abc").to_s + "d", Regexp::IGNORECASE).match?("ABCd")

  # an extended pattern round-trips too: the "(?x-mi:" it prints is read
  # back as free-spacing over the source it wraps
  assert_equal "(?x-mi:a b)", Regexp.new("a b", Regexp::EXTENDED).to_s
  assert_true Regexp.new(Regexp.new("a b", Regexp::EXTENDED).to_s).match?("ab")
  assert_false Regexp.new(Regexp.new("a b", Regexp::EXTENDED).to_s).match?("a b")
  # a `#` comment in the source rides along and is still a comment inside the
  # "(?x-mi:", so its newline has to come before the closing ")"
  assert_true Regexp.new(Regexp.new("a # c\nb", Regexp::EXTENDED).to_s).match?("ab")
  assert_true(/#{Regexp.new("a b", Regexp::EXTENDED)}c d/.match?("abc d"))
end

assert("Regexp#to_s - a leading option group folds into the printed flags") do
  # a toggle governs everything after it, so its letters are the flags of the
  # whole and the group is gone: the two spellings of /a/i print alike
  assert_equal "(?i-mx:a)", Regexp.new("(?i)a").to_s
  assert_equal Regexp.new("a", Regexp::IGNORECASE).to_s, Regexp.new("(?i)a").to_s
  assert_equal "(?x-mi:a b)", Regexp.new("(?x)a b").to_s
  assert_equal "(?mi-x:a)", Regexp.new("(?i)(?m)a").to_s
  # a '-' run turns letters off, including one the object carries
  assert_equal "(?-mix:a)", Regexp.new("(?-i)a", Regexp::IGNORECASE).to_s
  assert_equal "(?i-mx:)", Regexp.new("(?i)").to_s

  # a scoped group governs only what it encloses, so it folds only when that
  # is the whole source
  assert_equal "(?i-mx:a)", Regexp.new("(?i:a)").to_s
  assert_equal "(?i-mx:a)", Regexp.new("(?i-m:a)").to_s
  assert_equal "(?-mix:)", Regexp.new("(?:)").to_s
  assert_equal "(?mi-x:a)", Regexp.new("(?i:a)", Regexp::MULTILINE).to_s
  # one level only: the group inside is text like any other
  assert_equal "(?i-mx:(?m:a))", Regexp.new("(?i:(?m:a))").to_s
  # a toggle ahead of it folds first, and then it does
  assert_equal "(?mi-x:a)", Regexp.new("(?i)(?m:a)").to_s

  # what the group does not enclose stays outside it, so nothing folds
  assert_equal "(?-mix:(?i:a)b)", Regexp.new("(?i:a)b").to_s
  # the ')' at the end closes the second group, not the first: only trying
  # the text between them as a pattern of its own tells the two apart
  assert_equal "(?-mix:(?i:a)(b))", Regexp.new("(?i:a)(b)").to_s
  assert_equal "(?-mix:a(?i:b))", Regexp.new("a(?i:b)").to_s

  # a group that is not an option group is not one to fold, and the toggles
  # already peeled ahead of it are printed again with it
  assert_equal "(?-mix:(?=a))", Regexp.new("(?=a)").to_s
  assert_equal "(?-mix:(?i)(?=a))", Regexp.new("(?i)(?=a)").to_s
  assert_equal "(?-mix:(?#c)a)", Regexp.new("(?#c)a").to_s
  assert_equal "(?-mix:(?<n>a))", Regexp.new("(?<n>a)").to_s

  # inspect prints the source as written either way
  assert_equal "/(?i)a/", Regexp.new("(?i)a").inspect
  assert_equal "/(?i:a)/m", Regexp.new("(?i:a)", Regexp::MULTILINE).inspect
  # and == compares source and options, which the fold does not touch
  assert_false Regexp.new("(?i)a") == Regexp.new("a", Regexp::IGNORECASE)
end

assert("Regexp#to_s - a folded form matches what it was folded from") do
  ["(?i)a", "(?i:a)", "(?i:a)b", "(?i:a)(b)", "(?x)a b", "(?i)(?m)a",
   "(?i:a|b)", "(?i:a)|b", "(?m)a.b", "(?i:(?m:a))"].each do |src|
    re = Regexp.new(src)
    round = Regexp.new(re.to_s)
    ["a", "A", "ab", "AB", "a b", "a\nb", "b", "a.b"].each do |input|
      assert_equal re.match?(input), round.match?(input), "#{src.inspect} on #{input.inspect}"
      # and carries only its own flags into a pattern that has others
      assert_equal re.match?(input), /#{re}/m.match?(input), "#{src.inspect} nested, on #{input.inspect}"
    end
  end
end

assert("Regexp#to_s - interpolation") do
  inner = Regexp.new("abc", Regexp::IGNORECASE)
  # the inner Regexp keeps its own flags where the outer has none
  assert_true(/#{inner}d/.match?("ABCd"))
  assert_false(/#{inner}d/.match?("ABCD"))
  # and does not pick up the outer ones
  assert_false(/#{Regexp.new("abc")}d/i.match?("ABCd"))
end

assert("Regexp#== and Regexp#eql?") do
  r1 = Regexp.new("abc", Regexp::IGNORECASE)
  r2 = Regexp.new("abc", Regexp::IGNORECASE)
  r3 = Regexp.new("abc")
  r4 = Regexp.new("def", Regexp::IGNORECASE)
  assert_true r1 == r2
  assert_true r1.eql?(r2)
  assert_false r1 == r3       # different flags
  assert_false r1 == r4       # different source
  assert_false r1 == "abc"    # not a Regexp
end

assert("Regexp#hash") do
  r1 = Regexp.new("abc", Regexp::IGNORECASE)
  r2 = Regexp.new("abc", Regexp::IGNORECASE)
  r3 = Regexp.new("abc")
  assert_equal r1.hash, r2.hash
  assert_not_equal r1.hash, r3.hash
end

assert("Regexp readers on an uninitialized regexp") do
  # Regexp.allocate hands out an object with no @source, no @flags and no
  # compiled pattern; every reader is a reading of that missing state and
  # raises TypeError rather than crashing on it or answering from nothing.
  r = Regexp.allocate
  assert_raise(TypeError) { r.source }
  assert_raise(TypeError) { r.options }
  assert_raise(TypeError) { r.casefold? }
  assert_raise(TypeError) { r.names }
  assert_raise(TypeError) { r.named_captures }
  assert_raise(TypeError) { r.hash }
  assert_raise(TypeError) { r.to_s }
  assert_raise(TypeError) { r == Regexp.allocate }
  assert_raise(TypeError) { r == Regexp.new("abc") }
  assert_raise(TypeError) { Regexp.new(r) }
  # identity answers without reading either source
  assert_true r == r
  # and a non-Regexp is unequal before the source is looked at
  assert_false r == "abc"
  # inspect is the one reader that answers, so the object stays displayable
  assert_kind_of String, r.inspect
  assert_not_equal "//", r.inspect
end

class RegexpFailedCompile < Regexp
  def initialize
    super("(")
  rescue RegexpError
  end
end

assert("Regexp readers on a regexp whose compile raised") do
  # regexp_init() sets @source and @flags before it compiles, so this object
  # has a source to answer from where the allocated one has none; it must
  # keep answering the readers that do not need the compiled pattern.
  r = RegexpFailedCompile.new
  assert_equal "(", r.source
  assert_equal 0, r.options
  assert_false r.casefold?
  assert_equal [], r.names
  assert_equal({}, r.named_captures)
  assert_kind_of Integer, r.hash
  assert_equal "/(/", r.inspect
  assert_equal "(?-mix:()", r.to_s
  assert_true r == RegexpFailedCompile.new
  assert_false r == Regexp.new("abc")
  # but matching against it is still refused
  assert_raise(ArgumentError) { r =~ "(" }
end

assert("Regexp#dup and Regexp#clone") do
  # The compiled pattern cannot be shared with the copy, since one pattern is
  # owned by one object, so the copy compiles its own from the same source and
  # flags. Without that it answered the readers and refused every match.
  r = Regexp.new("ab(?<n>c)", Regexp::IGNORECASE)
  [r.dup, r.clone].each do |c|
    assert_equal r.source, c.source
    assert_equal r.options, c.options
    assert_equal r.to_s, c.to_s
    assert_equal r.names, c.names
    assert_equal r.named_captures, c.named_captures
    assert_true c == r
    assert_equal r.hash, c.hash
    assert_true c.match?("xABCy")
    assert_equal 1, c =~ "xABCy"
    assert_equal "C", c.match("xABCy")[:n]
    assert_equal "x-y", "xABCy".gsub(c, "-")
  end
  # the copy owns its own pattern, so the original outlives it and vice versa
  c = r.dup
  100.times { r.dup }
  GC.start
  assert_true c.match?("ABC")
  assert_true r.match?("ABC")
  # a copy of a subclass instance is compiled the same way
  sub = Class.new(Regexp).new("a+")
  assert_true sub.dup.match?("aaa")
  # the capture names belong to the pattern the copy compiled, not to the
  # table it inherited, so a source that names nothing leaves it none
  n = Regexp.new("(?<n>a)")
  n.instance_variable_set(:@source, "b")
  assert_equal [], n.dup.names
  assert_equal({}, n.dup.named_captures)
  m = Regexp.new("(?<n>a)")
  m.instance_variable_set(:@source, "(?<z>b)")
  assert_equal ["z"], m.dup.names
  # clone carries the frozen state, and a frozen original still copies
  frozen = Regexp.new("a", Regexp::IGNORECASE).freeze
  assert_true frozen.clone.frozen?
  assert_true frozen.clone.match?("A")
  assert_false frozen.dup.frozen?
end

assert("Regexp readers on a copy that never reached initialize_copy") do
  # A subclass can override initialize_copy and never call super, which leaves
  # the copy holding the original's @source and @flags and no pattern at all.
  # The readers answer from the compiled pattern, so they refuse it the way
  # they refuse Regexp.allocate: what says the object was initialized is
  # DATA_PTR, which no IV copy carries over, not the source it inherited.
  c = Class.new(Regexp) do
    def initialize_copy(other)
      self
    end
  end
  d = c.new("(?<n>a)").dup
  assert_raise(TypeError) { d.source }
  assert_raise(TypeError) { d.options }
  assert_raise(TypeError) { d.casefold? }
  assert_raise(TypeError) { d.to_s }
  assert_raise(TypeError) { d.hash }
  assert_raise(TypeError) { d.names }
  assert_raise(TypeError) { d.named_captures }
  assert_raise(TypeError) { d == Regexp.new("a") }
  assert_raise(TypeError) { d.match?("a") }
  # inspect answers rather than raising, but it answers about the object it
  # has, not about the source it inherited
  assert_true d.inspect.start_with?("#<")

  # nor can an IV write alone make an uninitialized Regexp answer
  a = Regexp.allocate
  a.instance_variable_set(:@source, "a")
  a.instance_variable_set(:@flags, 0)
  assert_raise(TypeError) { a.to_s }
  assert_raise(TypeError) { a.source }
  assert_raise(TypeError) { a.hash }
  assert_true a.inspect.start_with?("#<")

  # and an initialized Regexp whose @source was replaced raises rather than
  # reading whatever was put there as a String
  r = Regexp.new("a")
  r.instance_variable_set(:@source, nil)
  assert_raise(TypeError) { r.to_s }
  assert_raise(TypeError) { r.source }
  assert_kind_of String, r.inspect
end

assert("Regexp#initialize_copy") do
  # an original with no source has nothing to compile the copy from
  assert_raise(TypeError) { Regexp.allocate.dup }
  assert_raise(TypeError) { Regexp.allocate.clone }
  # reachable directly, so it refuses what dup and clone cannot hand it
  assert_raise(TypeError) { Regexp.new("a").dup.send(:initialize_copy, Regexp.new("b")) }
  assert_raise(TypeError) { Regexp.new("a").dup.send(:initialize_copy, "b") }
  # copying onto itself is a no-op, not a second compile
  r = Regexp.new("a")
  assert_true r.send(:initialize_copy, r).match?("a")
end

assert("Regexp#options") do
  assert_equal 0, Regexp.new("abc").options
  assert_equal Regexp::IGNORECASE, Regexp.new("abc", Regexp::IGNORECASE).options
  assert_equal Regexp::MULTILINE, Regexp.new("abc", Regexp::MULTILINE).options
  assert_equal Regexp::EXTENDED, Regexp.new("abc", Regexp::EXTENDED).options
  assert_equal Regexp::IGNORECASE | Regexp::MULTILINE,
               Regexp.new("abc", Regexp::IGNORECASE | Regexp::MULTILINE).options
  assert_equal Regexp::IGNORECASE | Regexp::EXTENDED | Regexp::MULTILINE,
               Regexp.new("abc", Regexp::IGNORECASE | Regexp::EXTENDED | Regexp::MULTILINE).options
end

assert("Regexp#casefold?") do
  assert_true Regexp.new("abc", Regexp::IGNORECASE).casefold?
  assert_false Regexp.new("abc").casefold?
end

assert("Regexp literal /regex/") do
  assert_true /abc/.match?("abc")
  assert_equal "123", /\d+/.match("abc123")[0]
  assert_true /hello/i.match?("HELLO")
end

assert("Regexp literal - an encoding flag") do
  # n and u are options, NOENCODING and FIXEDENCODING; e and s name
  # encodings mruby does not have, and the literal compiles as if they were
  # not there. The pattern matches the same, in every shape it comes in.
  tail = "bc"
  assert_true /abc/n.match?("abc")
  assert_true /abc/u.match?("abc")
  assert_true /a#{tail}/n.match?("abc")
  assert_true /a#{tail}/e.match?("abc")
  assert_true /a#{tail}/s.match?("abc")
  assert_equal Regexp::NOENCODING, /abc/n.options
  assert_equal Regexp::FIXEDENCODING, /a#{tail}/u.options
  assert_equal 0, /a#{tail}/e.options
  # the flags that are not an encoding stay in effect beside one
  assert_true /abc/in.match?("ABC")
  assert_true /a#{tail}/ni.match?("ABC")
  assert_equal Regexp::IGNORECASE | Regexp::FIXEDENCODING, /abc/ui.options
  assert_equal Regexp::IGNORECASE | Regexp::MULTILINE | Regexp::NOENCODING, /a#{tail}/nim.options
end

assert("Regexp - the encoding options") do
  assert_equal 16, Regexp::FIXEDENCODING
  assert_equal 32, Regexp::NOENCODING
  # A pattern of ASCII alone is fixed to no encoding, //n or not; a character
  # past ASCII fixes it to UTF-8, however it is spelled.
  assert_equal [0, false], [/a/.options, /a/.fixed_encoding?]
  assert_equal [32, false], [/a/n.options, /a/n.fixed_encoding?]
  assert_equal [16, true], [/a/u.options, /a/u.fixed_encoding?]
  assert_equal 16, /é/.options
  assert_equal 16, /\u3042/.options
  # escapes that spell a character are one only where strings are UTF-8
  assert_equal 16, /\xE3\x81\x82/.options if __ENCODING__ == "UTF-8"
  assert_equal 16, Regexp.new("é").options
  assert_equal 16, Regexp.new("a", Regexp::FIXEDENCODING).options
  # A byte past ASCII that an escape spells fixes a //n pattern to BINARY;
  # one within ASCII does not.
  assert_equal 48, /\xFF/n.options
  assert_equal 48, /[\x80-\xBF]/n.options
  assert_equal 48, /\377/n.options
  assert_equal 32, /\x41/n.options
  assert_equal 48, Regexp.new('\xff', Regexp::NOENCODING).options
  assert_equal 33, /a/in.options
  # \R spells U+0085 for itself, which fixes nothing
  assert_equal 32, /\R/n.options
  assert_equal 0, /\R/.options
  # what a copy or a recompile of one carries
  assert_equal 48, /\xFF/n.dup.options
  assert_equal 48, Regexp.new(/\xFF/n).options
  assert_equal 0, Regexp.new(/a/n.to_s).options
end

assert("Regexp - a //n pattern refuses a character past ASCII") do
  assert_raise(RegexpError) { Regexp.new("é", Regexp::NOENCODING) }
  assert_raise(RegexpError) { Regexp.new("\\u3042", Regexp::NOENCODING) }
  assert_raise(RegexpError) { Regexp.new("\\u{e9}", Regexp::NOENCODING) }
end

assert("Regexp - the encoding options in ==, hash and inspect") do
  # equal where the options and the encoding are: /a/ and /a/n are both
  # US-ASCII, /a/u is UTF-8
  assert_true(/a/ == /a/n)
  assert_true(/a/.eql?(/a/n))
  assert_equal(/a/.hash, /a/n.hash)
  assert_false(/a/ == /a/u)
  assert_true(/é/ == /é/u)
  assert_true(/\xFF/n == Regexp.new('\xFF', Regexp::NOENCODING))
  assert_equal "/a/n", /a/n.inspect
  assert_equal "/a/in", /a/in.inspect
  assert_equal "/a/xn", /a/xn.inspect
  assert_equal "/a/", /a/u.inspect
  assert_equal "(?-mix:a)", /a/n.to_s
  # a BINARY pattern writes its bytes past ASCII as escapes
  assert_equal "/\\xFF\\x80a/", Regexp.new("\xff\x80a".b).inspect
  assert_equal "/a\\xFF/i", Regexp.new("a\xff".b, Regexp::IGNORECASE).inspect
  assert_equal "/\\xFF|a/", Regexp.union("\xFF".b, "a").inspect
end

assert("Regexp.union - BINARY over a BINARY operand") do
  # a BINARY operand makes the union BINARY and fixed, with no //n of its own
  assert_equal 16, Regexp.union(/\xFF/n, "a").options
  assert_equal 16, Regexp.union("\xFF".b, "a").options
  assert_equal 0, "\xFFa".b =~ Regexp.union("\xFF".b, "a")
  assert_equal 0, Regexp.union(/a/n, "b").options
  assert_equal 0, Regexp.union(/a/u, "b").options
  assert_equal 16, Regexp.union("é", "b").options
  assert_equal 16, Regexp.new(Regexp.union(/\xFF/n, "a")).options
end

assert("Regexp#encoding") do
  skip "needs mruby-encoding" unless Object.const_defined?(:Encoding)
  assert_equal Encoding::US_ASCII, /a/.encoding
  assert_equal Encoding::US_ASCII, /a/n.encoding
  assert_equal Encoding::US_ASCII, /\x41/n.encoding
  assert_equal Encoding::UTF_8, /a/u.encoding
  assert_equal Encoding::UTF_8, /é/.encoding
  assert_equal Encoding::BINARY, /\xFF/n.encoding
  assert_equal Encoding::BINARY, Regexp.new("\xff".b).encoding
  assert_equal Encoding::US_ASCII, Regexp.new("a".b).encoding
  assert_equal Encoding::BINARY, Regexp.new("a", Regexp::FIXEDENCODING | Regexp::NOENCODING).encoding
  assert_equal Encoding::BINARY, Regexp.union(/\xFF/n, "a").encoding
  assert_equal Encoding::BINARY, Regexp.union("\xFF".b, "a").encoding
  assert_equal Encoding::UTF_8, Regexp.union("é", "b").encoding
  assert_equal Encoding::US_ASCII, Regexp.union.encoding
end

assert('Regexp - a literal is found wherever the scan on its ends leaves it') do
  # The search scans for the literal's first byte, and where the last byte is
  # not at the offset it would then stand at, for that byte instead. These put
  # a match where each of the two scans is the one that has to find it, and at
  # the ends of the subject, where neither may propose a position the subject
  # is too short to hold.
  run = 'a' * 100

  # the first byte is every byte of the subject and only the last one differs
  assert_nil (run + 'aaaa').index(/aaaaab/)
  assert_equal 100, (run + 'aaaaab').index(/aaaaab/)
  assert_equal 0, 'aaaaab'.index(/aaaaab/)

  # a literal of two bytes, which has nothing between its ends to compare
  assert_equal 100, (run + 'ab').index(/ab/)
  assert_nil run.index(/ab/)

  # the ends both stand where they would and the bytes between them do not
  assert_equal 3, 'axcabcabc'.index(/abc/)

  # a match at the last position the subject can hold one, and a subject one
  # byte too short to hold any
  assert_equal 3, 'xxxab'.index(/ab/)
  assert_nil 'xxxa'.index(/ab/)

  # the second scan is the one that gets there
  assert_equal 6, ('ab' * 3 + 'ac').index(/ac/)

  # every match in turn, so the search resumes from each
  assert_equal ['ab', 'ab', 'ab'], 'abXabXab'.scan(/ab/)

  # the same scan feeds the NFA engines, which run at each position it names
  assert_equal 100, (run + 'aaaaabbb').index(/aaaaab+/)
  assert_nil (run + 'aaaa').index(/aaaaab+/)

  # A subject holding both of the literal's ends all through it, never at the
  # distance the literal puts them, is where the scan on the last byte skips
  # nothing and is dropped. What is left has to answer for the whole subject
  # just the same, so ask it for a subject with no match and for one whose
  # match is past where the scan was dropped.
  weave = ('a' + 'x' * 3 + 'b' + 'x' * 3) * 64
  assert_nil weave.index(/ab/)
  assert_equal 512, (weave + 'ab').index(/ab/)
  assert_equal 513, (weave + 'zab').index(/ab/)
end

assert("Regexp#=~ binds named captures to locals") do
  a = :old
  assert_equal 1, /(?<a>x)(?<b>y)?/ =~ "zx"
  assert_equal "x", a
  # a group that took no part in the match binds nil
  assert_nil b

  # a failed match binds every name to nil
  a = :old
  assert_nil(/(?<a>x)/ =~ "q")
  assert_nil a
  assert_nil(/(?<n>\d+)/ =~ nil)
  assert_nil n

  # a name given to several groups binds the one that matched
  /(?<d>x)|(?<d>y)/ =~ "y"
  assert_equal "y", d

  # as a statement too, and in a block, to a local of the scope around it
  s = nil
  [1].each { /(?<s>.)/ =~ "k" }
  assert_equal "k", s
  [1].each { /(?<inner>.)/ =~ "j"; assert_equal "j", inner }
end

assert("Regexp#=~ binds named captures by $~, not by what =~ answers") do
  /q/ =~ "z"  # leaves $~ nil
  class Regexp
    alias_method :__named_capture_test_match, :=~
    def =~(str); 1; end
  end
  begin
    x = :old
    r = /(?<x>a)/ =~ "a"
  ensure
    class Regexp
      alias_method :=~, :__named_capture_test_match
      remove_method :__named_capture_test_match
    end
  end
  assert_equal 1, r
  assert_nil x
end

assert('Regexp reads @flags only as an Integer') do
  r = /a b/
  skip unless r.respond_to?(:instance_variable_set)
  r.instance_variable_set(:@flags, "x" * 3)
  assert_raise(TypeError) { Regexp.new(r) }
  assert_raise(TypeError) { r.options }
end

assert("Regexp lazy VM cache allocation on first pike_vm search") do
  # Compiled-only patterns (never searched) and literal/backtracking patterns
  # work cleanly alongside pike_vm patterns whose cache initializes on first search.
  unused = Regexp.new((1..100).map { |i| "u#{i}" }.join("|"))
  assert_equal Regexp, unused.class

  lit = /hello_world/
  assert_true lit.match?("xx hello_world yy")
  assert_false lit.match?("xx goodbye yy")

  bt = /(\w+)-\1/
  assert_equal "aa-aa", "xx aa-aa yy"[bt]
  assert_nil "xx aa-bb yy"[bt]

  word = /(\w+)-(\d+)/
  later = /b+c/
  assert_equal [["aa", "1"], ["bb", "22"]], "aa-1 bb-22".scan(word)

  # Re-matching the same Regexp inside a gsub block
  res = "aa-1 bb-22 cc-333".gsub(word) do
    inner = $~[0] =~ word ? [$1, $2] : nil
    inner.inspect
  end
  assert_equal '["aa", "1"] ["bb", "22"] ["cc", "333"]', res

  # Large alternation + many character classes after shrinking code/classes
  words = (1..300).map { |i| "w#{i}x" }
  long_re = Regexp.new("\\A(?:" + words.join("|") + ")\\z")
  assert_true long_re.match?("w1x")
  assert_true long_re.match?("w300x")
  assert_false long_re.match?("w301x")
  assert_equal 0, ("w150x" =~ long_re)
  assert_equal "w150x", $~[0]

  cls_re = Regexp.new((0...20).map { |i| "[a-f#{i % 10}]" }.join)
  assert_true cls_re.match?("0123456789abcdef6789")
  assert_false cls_re.match?("zzzzzzzzzzzzzzzzzzzz")

  assert_equal "bbbc", "xxabbbcd"[later]
  assert_equal "a", later.match("abc").pre_match
end

assert("Regexp and MatchData are told by their data, not by the constants") do
  # The constants can name another class; a check through them handed an
  # Integer to DATA_PTR() and read it as a Regexp.
  re = Object.send(:remove_const, :Regexp)
  begin
    Object.const_set(:Regexp, Integer)
    assert_raise(TypeError) { re.new(40) }
    assert_false re.new("a") == 40
    assert_raise(TypeError) { "abc".match?(40) }
    assert_raise(TypeError) { "abc".sub(40, "x") }
    assert_equal "a.c", re.new(re.new("a.c")).source
  ensure
    Object.send(:remove_const, :Regexp)
    Object.const_set(:Regexp, re)
  end

  md = "abc".match(/b/)
  mdc = Object.send(:remove_const, :MatchData)
  begin
    Object.const_set(:MatchData, Integer)
    assert_false md == 40
  ensure
    Object.send(:remove_const, :MatchData)
    Object.const_set(:MatchData, mdc)
  end
end

assert('Regexp word boundaries, /i backrefs, and failed-anchor empty steps') do
  # \b / \B around every ASCII word-class edge character
  ["A", "Z", "a", "z", "0", "9", "_"].each do |w|
    assert_equal 1, ("-" + w + "-") =~ /\b.\b/
    assert_nil ("a" + w + "a") =~ /\b#{w}\b/
    assert_equal 1, ("a" + w + "a") =~ /\B.\B/
  end
  ["@", "[", "`", "{", "/", ":"].each do |nw|
    assert_nil ("-" + nw + "-") =~ /\b#{Regexp.escape(nw)}\b/
    assert_equal 1, ("-" + nw + "-") =~ /\B#{Regexp.escape(nw)}\B/
  end

  # /i backreferences: ASCII letters, non-letters differing by 0x20, and cross-ASCII Unicode folds
  assert_equal 0, "AbC-aBc" =~ /([a-z]+)-\1/i
  assert_equal 0, "aBc_09:AbC_09" =~ /([a-z0-9_]+):\1/i
  assert_nil "@-`" =~ /(.)-\1/i
  assert_nil "[-{" =~ /(.)-\1/i
  assert_nil "0-P" =~ /(.)-\1/i
  if __ENCODING__ == "UTF-8"
    long_s = "\u017F"
    kelvin = "\u212A"
    assert_equal 0, ("s-" + long_s) =~ /(.)-\1/i
    assert_equal 0, ("S-" + long_s) =~ /(.)-\1/i
    assert_equal 0, (long_s + "-s") =~ /(.)-\1/i
    assert_equal 0, (long_s + "-S") =~ /(.)-\1/i
    assert_equal 0, ("k-" + kelvin) =~ /(.)-\1/i
    assert_equal 0, ("K-" + kelvin) =~ /(.)-\1/i
    assert_equal 0, (kelvin + "-k") =~ /(.)-\1/i
    assert_equal 0, (kelvin + "-K") =~ /(.)-\1/i
  end

  # Failed-anchor empty steps in pike_vm (curr.count == 0 after add_thread)
  assert_equal 501, ("a" * 500 + " foo") =~ /\bfoo\b/
  assert_nil ("a" * 500) =~ /\bfoo\b/
  assert_equal 2, ("  foo") =~ /\Bfoo/ ? nil : ("aafoo" =~ /\Bfoo/)
  assert_nil "foo" =~ /\Bfoo/
  if __ENCODING__ == "UTF-8"
    assert_equal 101, ("あ" * 100 + " foo") =~ /\bfoo\b/
    assert_nil ("あ" * 100) =~ /\bfoo\b/
  end
end

assert("Regexp#named_captures and Regexp#names in C edge cases") do
  # Duplicate named groups preserve first-appearance order and deduplicate names
  re = /(?<first>a)(?<second>b)(?<first>c)(?<third>d)(?<second>e)/
  assert_equal ["first", "second", "third"], re.names
  assert_equal({ "first" => [1, 3], "second" => [2, 5], "third" => [4] }, re.named_captures)

  # Mutating returned Hash/Arrays/Strings does not affect subsequent calls
  h = re.named_captures
  h["first"] << 99
  h["extra"] = [0]
  assert_equal({ "first" => [1, 3], "second" => [2, 5], "third" => [4] }, re.named_captures)
  ns = re.names
  ns[0] << "!"
  ns << "extra"
  assert_equal ["first", "second", "third"], re.names

  # No @named_captures IV is stored eagerly
  assert_false re.instance_variables.include?(:@named_captures)

  # Half-initialized Regexp whose compile failed AFTER parsing a named group
  failed_named = Class.new(Regexp) do
    def initialize
      super("(?<ok>a)(")
    rescue RegexpError
    end
  end.new
  assert_equal [], failed_named.names
  assert_equal({}, failed_named.named_captures)

  # Subclass with named captures + dup/clone + MatchData#names
  sub_cls = Class.new(Regexp)
  sub = sub_cls.new("(?<a>x)(?<b>y)(?<a>z)")
  assert_equal ["a", "b"], sub.names
  assert_equal({ "a" => [1, 3], "b" => [2] }, sub.named_captures)
  assert_equal ["a", "b"], sub.match("xyz").names

  # UTF-8 capture names and encoding of returned strings
  if __ENCODING__ == "UTF-8"
    u = /(?<名前>a)(?<値>b)(?<名前>c)/
    assert_equal ["名前", "値"], u.names
    assert_equal({ "名前" => [1, 3], "値" => [2] }, u.named_captures)
    if defined?(Encoding)
      assert_equal Encoding::UTF_8, u.names[0].encoding
      assert_equal Encoding::UTF_8, u.named_captures.keys[0].encoding
    end
  end
end

assert('Regexp POSIX classes and shorthands exact ASCII and UTF-8 membership') do
  ascii = (0..127).map { |b| b.chr }
  digits = ('0'..'9').to_a
  upper = ('A'..'Z').to_a
  lower = ('a'..'z').to_a
  alpha = upper + lower
  alnum = alpha + digits
  word = alnum + ['_']
  space = [' ', "\t", "\n", "\r", "\f", "\v"]
  blank = [' ', "\t"]
  xdigit = digits + ('a'..'f').to_a + ('A'..'F').to_a
  cntrl = (0..0x1f).map { |b| b.chr } + [0x7f.chr]
  print_c = (0x20..0x7e).map { |b| b.chr }
  graph = (0x21..0x7e).map { |b| b.chr }
  punct = graph.reject { |c| alnum.include?(c) }

  expected = {
    'digit'  => digits,
    'word'   => word,
    'space'  => space,
    'xdigit' => xdigit,
    'alpha'  => alpha,
    'alnum'  => alnum,
    'upper'  => upper,
    'lower'  => lower,
    'blank'  => blank,
    'cntrl'  => cntrl,
    'print'  => print_c,
    'graph'  => graph,
    'ascii'  => ascii,
    'punct'  => punct,
  }

  expected.each do |name, set|
    want = ascii.select { |c| set.include?(c) }
    want_neg = ascii.reject { |c| set.include?(c) }
    pos_re = Regexp.new("\\A[[:#{name}:]]\\z")
    neg_re = Regexp.new("\\A[[:^#{name}:]]\\z")
    assert_equal want, ascii.select { |c| pos_re.match?(c) }, "[:#{name}:]"
    assert_equal want_neg, ascii.select { |c| neg_re.match?(c) }, "[:^#{name}:]"
  end

  # Shorthands standalone and inside [...]
  shorthands = [
    ['d', 'D', digits],
    ['w', 'W', word],
    ['s', 'S', space],
    ['h', 'H', xdigit],
  ]
  shorthands.each do |lo, hi, set|
    want = ascii.select { |c| set.include?(c) }
    want_neg = ascii.reject { |c| set.include?(c) }
    re_lo = Regexp.new("\\A\\#{lo}\\z")
    re_hi = Regexp.new("\\A\\#{hi}\\z")
    re_lo_cls = Regexp.new("\\A[\\#{lo}]\\z")
    re_hi_cls = Regexp.new("\\A[\\#{hi}]\\z")
    assert_equal want, ascii.select { |c| re_lo.match?(c) }, "\\#{lo}"
    assert_equal want_neg, ascii.select { |c| re_hi.match?(c) }, "\\#{hi}"
    assert_equal want, ascii.select { |c| re_lo_cls.match?(c) }, "[\\#{lo}]"
    assert_equal want_neg, ascii.select { |c| re_hi_cls.match?(c) }, "[\\#{hi}]"
  end

  # \p{Punct} drops ASCII symbols "$+<=>^`|~", \P{Punct} includes them
  syms = "$+<=>^`|~".chars
  p_punct_want = punct.reject { |c| syms.include?(c) }
  p_npunct_want = ascii.reject { |c| p_punct_want.include?(c) }
  p_punct = /\A\p{Punct}\z/
  p_npunct = /\A\P{Punct}\z/
  assert_equal p_punct_want, ascii.select { |c| p_punct.match?(c) }
  assert_equal p_npunct_want, ascii.select { |c| p_npunct.match?(c) }

  # UTF-8 behavior: negated shorthands match non-ASCII, [:ascii:] and \w stay ASCII under /i
  if __ENCODING__ == "UTF-8"
    ['D', 'W', 'S', 'H'].each do |hi|
      assert_true Regexp.new("\\A\\#{hi}\\z").match?("あ")
      assert_true Regexp.new("\\A[\\#{hi}]\\z").match?("あ")
    end
    ['d', 'w', 's', 'h'].each do |lo|
      assert_false Regexp.new("\\A\\#{lo}\\z").match?("あ")
      assert_false Regexp.new("\\A[\\#{lo}]\\z").match?("あ")
    end
    assert_false(/\A[[:ascii:]]\z/i.match?("\u017F"))
    assert_false(/\A[[:ascii:]]\z/i.match?("\u212A"))
    assert_false(/\A[\w]\z/i.match?("\u017F"))
    assert_false(/\A[\w]\z/i.match?("\u212A"))
    assert_true(/\A[[:^ascii:]]\z/.match?("あ"))
    assert_true(/\A[[:^xdigit:]]\z/.match?("あ"))
    assert_true(/\A[[:lower:]]\z/i.match?("\u017F"))
    assert_true(/\A[[:lower:]]\z/i.match?("\u212A"))
    if "Ā".downcase == "ā"
      assert_true(/\A[[:alpha:]]\z/.match?("Ā"))
      assert_true(/\A[[:word:]]\z/.match?("Ā"))
      assert_true(/\A\p{Alpha}\z/.match?("Ā"))
      assert_true(/\A\p{Punct}\z/.match?("。"))
    end
  end
end

assert('Regexp compact pattern RAM: literals, inline prefix/required, first_bytes, named arena, pike_list_capa') do
  # Pure literals with freed bytecode: short (inline <= 8B) and long (heap > 8B)
  [1, 4, 5, 8, 9, 16].each do |n|
    s = "a" * n
    re = Regexp.new(s)
    assert_equal 2, ("xx" + s + "yy") =~ re
    assert_equal 2 + n + 2, ("xx" + s + "yy" + s).rindex(re)
    assert_true (s + "z").start_with?(re)
    assert_false ("z" + s).start_with?(re)
  end

  # Prefix and required literals across inline/heap boundary (4, 5, 8, 9 bytes)
  [4, 5, 8, 9].each do |n|
    p = "p" * n
    r = "r" * n
    re_pre = Regexp.new(p + "\\d+")
    assert_equal 1, ("x" + p + "42") =~ re_pre
    assert_true (p + "9").start_with?(re_pre)
    assert_false ("x" + p + "9").start_with?(re_pre)

    re_req = Regexp.new("\\w+" + r)
    assert_equal 0, ("abc" + r) =~ re_req
    assert_nil "abcdef" =~ re_req
  end

  # first_byte_count 1..3 (inline, first_bytes == NULL) vs >= 4 (heap bitmap)
  re1 = /a\d|a[x-z]/
  re2 = /a\d|b\d/
  re3 = /a\d|b\d|c\d/
  re4 = /[a-f]\d/
  assert_true "a1".start_with?(re1)
  assert_false "b1".start_with?(re1)
  assert_true "b2".start_with?(re2)
  assert_false "c2".start_with?(re2)
  assert_true "c3".start_with?(re3)
  assert_false "d3".start_with?(re3)
  assert_true "f4".start_with?(re4)
  assert_false "g4".start_with?(re4)
  assert_equal 2, "xxc3" =~ re3
  assert_equal 2, "xxf4" =~ re4

  # Empty-match / zero-consuming patterns (ncons == 0)
  assert_equal 0, "abc" =~ //
  assert_equal 0, "" =~ /^$/
  assert_equal 0, "" =~ /\A\z/
  assert_equal 0, "a" =~ /(?=a)/

  # Dense alternation loop + extra branch testing tight pike_list_capa (seeded + carried)
  re_dense = /(?:a|b|c)+x|d/
  assert_equal 1, "ad" =~ re_dense
  assert_equal 3, "aaad" =~ re_dense
  assert_equal 0, "abcx" =~ re_dense
  assert_nil "aaabbbccc" =~ re_dense

  # Re-entrant pike_vm on the same Regexp object (exercises non-cached single-block fallback)
  re_reent = /[a-z]+/
  out = "foo bar".gsub(re_reent) { |w| w.gsub(re_reent, w.upcase) }
  assert_equal "FOO BAR", out

  # Consolidated named_captures arena (single, multiple, duplicate, long names)
  re_named = /(?<alpha_long_name_one>\w+)-(?<beta_long_name_two>\d+)-(?<alpha_long_name_one>\w+)/
  m = re_named.match("foo-42-bar")
  assert_equal "bar", m[:alpha_long_name_one]
  assert_equal "42", m[:beta_long_name_two]
  assert_equal({ "alpha_long_name_one" => [1, 3], "beta_long_name_two" => [2] }, re_named.named_captures)

  # UTF-8 multi-byte deferred threads & shrunk class ranges
  if __ENCODING__ == "UTF-8"
    re_mb = /(?:[あ-ん]|.)+x|漢/
    assert_equal 3, "あいう漢" =~ re_mb
    assert_equal 0, "あいうx" =~ re_mb
    # Deeply nested empty-capable loop (loop_depth >= 3) with multi-byte char
    re_mb_deep = /(?:(?:(?:(?:(?:é|.)|a|b|c|d|e|f|g|h)?)*)*)*Z/
    assert_equal 0, "éZ" =~ re_mb_deep
    assert_equal "éZ", re_mb_deep.match("éZ")[0]
    # Empty range intersection shrinks cc->ranges to NULL
    re_empty_range = /[[À-ÿ]&&[0-9]]/
    assert_nil "À" =~ re_empty_range
    assert_nil "5" =~ re_empty_range
  end
end

assert('Regexp case-insensitive ASCII literal fast path') do
  re = /content-type/i
  assert_equal 0, "Content-Type: text/html" =~ re
  assert_equal "Content-Type", $~[0]
  assert_equal 10, ("0123456789CONTENT-TYPE") =~ re
  assert_nil "Content-Typ" =~ re
  assert_true "Content-Type: text/html".start_with?(re)
  assert_false "X-Content-Type: text/html".start_with?(re)
  assert_false "short".start_with?(re)
  assert_equal ["Content-Type", "content-type", "CONTENT-TYPE"],
               "a Content-Type b content-type c CONTENT-TYPE".scan(re)
  assert_equal "a CT b CT", "a Content-Type b content-type".gsub(re, "CT")
  assert_equal ["a ", " b ", " c"], "a Content-Type b content-type c".split(re)
  assert_equal 14, "Content-Type: content-type".rindex(re)
  assert_equal 0, "Content-Type: content-type".rindex(re, 13)

  # Non-letter leading byte with /i letters
  dash = /-foo/i
  assert_equal 2, "ab-FoOcd" =~ dash
  assert_equal "-FoO", $~[0]
  assert_true "-FOO".start_with?(dash)
  assert_false "x-FOO".start_with?(dash)

  # Overlapping rindex
  assert_equal 1, "AAA".rindex(/aa/i)
  assert_equal 0, "AAA".rindex(/aa/i, 0)

  # 255-byte (fast path max) and 256-byte (fallback) /i literals
  s255 = "a" * 254 + "z"
  re255 = Regexp.new(s255, Regexp::IGNORECASE)
  assert_equal 1, ("x" + s255.upcase + "y") =~ re255
  assert_equal s255.upcase, $~[0]
  s256 = "a" * 255 + "z"
  re256 = Regexp.new(s256, Regexp::IGNORECASE)
  assert_equal 1, ("x" + s256.upcase + "y") =~ re256

  # Mixed case-sensitive and case-insensitive must NOT be misclassified
  mixed = /a(?i:b)/
  assert_equal 0, "ab" =~ mixed
  assert_equal 0, "aB" =~ mixed
  assert_nil "Ab" =~ mixed
  assert_nil "AB" =~ mixed
  # Non-letter followed by (?i:...)
  assert_equal 0, "1B" =~ /1(?i:b)/
  assert_equal 0, "1b" =~ /1(?i:b)/

  # Explicit [kK] / [sS] without /i must NOT fold Unicode counterparts
  if __ENCODING__ == "UTF-8"
    long_s = "\u017F"
    kelvin = "\u212A"
    assert_nil kelvin =~ /[kK]/
    assert_nil long_s =~ /[sS]/

    # /s/i and /k/i match U+017F and U+212A with multi-byte match spans
    assert_equal 1, ("a" + long_s + "b") =~ /s/i
    assert_equal long_s, $~[0]
    assert_equal 1, ("a" + kelvin + "b") =~ /k/i
    assert_equal kelvin, $~[0]
    assert_equal 0, ("A" + long_s + "B") =~ /asb/i
    assert_equal ("A" + long_s + "B"), $~[0]
    assert_equal 0, (kelvin + "EY") =~ /key/i
    assert_equal (kelvin + "EY"), $~[0]
    assert_true long_s.start_with?(/s/i)
    assert_true kelvin.start_with?(/k/i)
    assert_equal [long_s, "S", "s"], (long_s + "xSxs").scan(/s/i)
    assert_equal [kelvin, "K", "k"], (kelvin + "xKxk").scan(/k/i)
    assert_equal "X-X-X", (long_s + "-S-s").gsub(/s/i, "X")
    assert_equal "X-X-X", (kelvin + "-K-k").gsub(/k/i, "X")
    assert_equal ["a", "b", "c"], ("a" + long_s + "bSc").split(/s/i)
    assert_equal ["a", "b", "c"], ("a" + kelvin + "bKc").split(/k/i)
    assert_equal 2, ("sx" + long_s).rindex(/s/i)
    assert_equal 2, ("kx" + kelvin).rindex(/k/i)
    assert_equal 1, ("あ" + long_s + "S") =~ /s/i
    assert_equal 1, ("あ" + kelvin + "K") =~ /k/i

    # Non-ASCII /i patterns
    assert_true "日本".match?(/日本/i)
    assert_true "k".match?(/\u212A/i)
    assert_true "K".match?(/\u212A/i)
  end

  if "".respond_to?(:b)
    # Binary strings must NOT match UTF-8 bytes of U+017F / U+212A against /s/i or /k/i
    assert_nil "\xC5\xBF".b =~ /s/i
    assert_nil "\xE2\x84\xAA".b =~ /k/i
    assert_equal 0, "Content-Type".b =~ /content-type/i
    assert_equal 2, "\xC5\xBFs".b =~ /s/i
    assert_equal 3, "\xE2\x84\xAAk".b =~ /k/i
  end
end

assert('Regexp first-byte set found across scan chunks') do
  # one member absent, the other spread over chunks of growing size
  s = "bxx" * 30000
  assert_false s.match?(/(?:a|b)\d/)
  assert_equal 90000, (s + "a1") =~ /(?:a|b)\d/
  assert_equal 30000, s.scan(/(?:a|b)x/).size
  assert_equal 299, (("x" * 299) + "b1" + "a2") =~ /(?:a|b)\d/
  assert_equal 300, (("x" * 300) + "a1") =~ /(?:a|b|c)\d/
  assert_equal ["a1", "c2", "b3"], ("x" * 100 + "a1" + "x" * 1000 + "c2" + "x" * 70000 + "b3").scan(/[abc]\d/)
end

assert('Regexp#inspect and #to_s escape what a literal cannot hold') do
  [
    ['a/b', 'a\/b'], ['a\/b', 'a\/b'], ['a\\\\/b', 'a\\\\\/b'], ['[/]', '[\/]'],
    ['//', '\/\/'], ["\x01/", '\x01\/'], ["\x7f", '\x7F'], ["\0", '\x00'],
    ["a\n\tb", "a\n\tb"], ["\u3042/", "\u3042\\/"], ["\\\u3042/", "\\\u3042\\/"]
  ].each do |source, escaped|
    re = Regexp.new(source)
    assert_equal "/#{escaped}/", re.inspect
    assert_equal "(?-mix:#{escaped})", re.to_s
    assert_equal source, re.source
  end
  assert_equal '/\xFF\//', Regexp.new("\xff/".b).inspect

  # the escapes match what they stand for
  assert_true Regexp.new(%r{a/b}.to_s).match?('a/b')
  assert_true Regexp.new(Regexp.new("\x01/").to_s).match?("\x01/")

  # Regexp.union makes a source, which keeps the slash
  assert_equal '(?-mix:a/)|b/', Regexp.union(%r{a/}, 'b/').source
  assert_equal ['a/b'], Regexp.union(Regexp.new('(?<a/b>x)'), 'y').names
end
