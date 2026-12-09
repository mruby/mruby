# Only compiled into mrbtest when the build classifies characters by Unicode,
# which is where a build reading its strings as characters stands unless it
# says otherwise; see the gem's mrbgem.rake. Classifying by ASCII, every
# bracket below holds ASCII and nothing above it; ascii_ctype.rb asserts that.
assert("Regexp - POSIX brackets classify by Unicode above ASCII") do
  # Every character here lies above ASCII, so it is a character to classify
  # only where the pattern and the subject are read as characters. A build
  # that reads its strings by byte has the table and nothing to spend it on.
  skip unless __ENCODING__ == "UTF-8"
  # Each bracket, members and non-members above ASCII. The members are picked
  # to be what the type is and not merely what its name suggests: [:upper:]
  # holds a Roman numeral and a circled letter and [:lower:] a feminine
  # ordinal, since Uppercase and Lowercase are the properties and not the
  # letter categories, [:alpha:] holds the combining ypogegrammeni U+0345 the
  # property counts as a letter, [:word:] the zero width joiner, and [:cntrl:]
  # both ends of the C1 range it is above ASCII. What is spelled as an escape
  # is a character that would not show on the page: a space, a control, a
  # format character, a mark or an unassigned codepoint.
  members = {
    "alpha" => ["あ", "Ā", "ª", "\u{345}", "Ⅷ", "Ⓐ"],
    "digit" => ["１", "𝟎"],
    "alnum" => ["あ", "１"],
    "upper" => ["Ā", "Ⅷ", "Ⓐ"],
    "lower" => ["ā", "ª", "ʰ", "\u{345}"],
    "space" => ["\u{A0}", "\u{2028}", "\u{85}", "\u{1680}"],
    "blank" => ["\u{A0}", "\u{1680}"],
    "word"  => ["あ", "\u{300}", "‿", "１", "\u{200D}"],
    "cntrl" => ["\u{80}", "\u{85}", "\u{9F}"],
    "punct" => ["‿", "「", "«"],
    "graph" => ["あ", "€", "\u{200B}", "\u{AD}", "\u{E000}"],
    "print" => ["あ", "\u{A0}", "\u{200B}", "\u{E000}"],
  }
  others = {
    "alpha" => ["１", "\u{300}", "‿", "€", "\u{A0}"],
    "digit" => ["²", "あ", "Ⅷ"],
    "alnum" => ["²", "\u{300}", "€"],
    "upper" => ["ā", "ǅ", "あ", "ª"],
    "lower" => ["Ā", "ǅ", "あ", "Ⅷ"],
    "space" => ["\u{200B}", "\u{AD}", "あ"],
    "blank" => ["\u{2028}", "\u{85}", "あ"],
    "word"  => ["²", "€", "「", "\u{A0}", "\u{200B}"],
    "cntrl" => ["\u{A0}", "\u{200B}", "あ"],
    "punct" => ["€", "あ", "\u{200B}"],
    "graph" => ["\u{A0}", "\u{2028}", "\u{85}", "\u{378}", "\u{10FFFF}"],
    "print" => ["\u{2028}", "\u{85}", "\u{378}", "\u{10FFFF}"],
  }
  members.each do |name, chars|
    yes = Regexp.new("[[:#{name}:]]")
    not_yes = Regexp.new("[[:^#{name}:]]")
    outside = Regexp.new("[^[:#{name}:]]")
    chars.each do |ch|
      assert_true yes.match?(ch), "[:#{name}:] holds U+#{ch.ord.to_s(16)}"
      assert_false not_yes.match?(ch), "[:^#{name}:] does not hold U+#{ch.ord.to_s(16)}"
      assert_false outside.match?(ch), "[^[:#{name}:]] does not hold U+#{ch.ord.to_s(16)}"
    end
    others[name].each do |ch|
      assert_false yes.match?(ch), "[:#{name}:] does not hold U+#{ch.ord.to_s(16)}"
      assert_true not_yes.match?(ch), "[:^#{name}:] holds U+#{ch.ord.to_s(16)}"
      assert_true outside.match?(ch), "[^[:#{name}:]] holds U+#{ch.ord.to_s(16)}"
    end
  end
  # A run of characters, and the same run under a negated bracket, since a
  # bracket that admits a character has to consume the whole of it.
  assert_equal "あいう", "123あいう456".match(/[[:alpha:]]+/)[0]
  assert_equal "あいう", "123あいう456".match(/[[:^digit:]]+/)[0]
  assert_equal "１２３", "abc１２３def".match(/[[:digit:]]+/)[0]
  assert_equal ["あ", "い"], "あ\u{3000}い".scan(/[[:^space:]]/)
  # [:xdigit:] and [:ascii:] are sets ASCII defines, so they hold nothing
  # above it on any build and their negations hold everything.
  assert_false "Ａ".match?(/[[:xdigit:]]/)
  assert_true "Ａ".match?(/[[:^xdigit:]]/)
  assert_false "あ".match?(/[[:ascii:]]/)
  assert_true "あ".match?(/[[:^ascii:]]/)
end

assert("Regexp - a lookbehind steps back over a character a bracket admits") do
  need_backtracking_stack
  # The rewind counts the whole of the character, as the forward match above
  # consumes the whole of it. A lookbehind is what puts this on the
  # backtracking stack, where the brackets above run on the Pike VM.
  skip unless __ENCODING__ == "UTF-8"
  assert_equal 1, "あx" =~ /(?<=[[:alpha:]])x/
  assert_nil "あx" =~ /(?<![[:alpha:]])x/
end

assert("Regexp - POSIX brackets combine above ASCII") do
  skip unless __ENCODING__ == "UTF-8"
  # Two brackets in one class hold the union.
  assert_equal "あ１", "あ１€".match(/[[:alpha:][:digit:]]+/)[0]
  # Two negated brackets hold every character that lacks either type, which
  # here is every character: あ is no digit and １ no letter.
  assert_equal "あ１€", "あ１€".match(/[[:^alpha:][:^digit:]]+/)[0]
  # Ā is a letter and upper case, so it lacks neither and is left out; ā is a
  # letter alone.
  assert_false "Ā".match?(/[[:^alpha:][:^upper:]]/)
  assert_true "ā".match?(/[[:^alpha:][:^upper:]]/)
  assert_true "€".match?(/[[:^alpha:][:^upper:]]/)
  # A bracket beside a written member or range.
  assert_equal "あ€", "あ€!".match(/[€[:alpha:]]+/)[0]
  assert_equal "あĀ", "あĀ!".match(/[Ā-ā[:alpha:]]+/)[0]
  # And the negated class over all of it.
  assert_equal "!", "あ€!".match(/[^€[:alpha:]]/)[0]
end

assert("Regexp - nested classes each holding a bracket join their types") do
  skip unless __ENCODING__ == "UTF-8"
  # Two nested classes each carrying a bracket hold what either bracket
  # holds, which is what the two brackets written flat hold, so the answer
  # has to come out the same however it is spelled.
  nested = Regexp.new("[[[:alpha:]][[:digit:]]]+")
  flat = Regexp.new("[[:alpha:][:digit:]]+")
  assert_equal "٣a1", nested.match("-٣a1!")[0]
  assert_equal "٣a1", flat.match("-٣a1!")[0]
  assert_equal "あ１", nested.match("あ１€")[0]
  assert_nil nested =~ "-€!"
  # one bracket nested beside one written flat, either way round
  assert_equal "٣a1", Regexp.new("[[:alpha:][[:digit:]]]+").match("-٣a1!")[0]
  assert_equal "٣a1", Regexp.new("[[[:alpha:]][:digit:]]+").match("-٣a1!")[0]
end

assert("Regexp - POSIX brackets fold above ASCII under /i") do
  skip unless __ENCODING__ == "UTF-8"
  upper = Regexp.new("[[:upper:]]", Regexp::IGNORECASE)
  lower = Regexp.new("[[:lower:]]", Regexp::IGNORECASE)
  # A bracket under /i holds a character whenever it holds one sharing its
  # folding: [:upper:] reaches ā through Ā, and [:lower:] Ā through ā.
  assert_true upper.match?("ā")
  assert_true lower.match?("Ā")
  assert_true upper.match?("ⅷ")
  assert_true lower.match?("Ⅷ")
  # A title case letter is neither, and folds with a letter that is each:
  # ǅ reaches [:upper:] through Ǆ and [:lower:] through ǆ.
  assert_false Regexp.new("[[:upper:]]").match?("ǅ")
  assert_false Regexp.new("[[:lower:]]").match?("ǅ")
  assert_true upper.match?("ǅ")
  assert_true lower.match?("ǅ")
  # A folding that reaches ASCII: U+017F folds with 's', so [:upper:] under
  # /i holds it through 'S', and U+212A with 'k'.
  assert_true upper.match?("ſ")
  assert_true lower.match?("K")
  # A negated bracket folds the same way, so [:^upper:] under /i holds Ā
  # through ā, and both letters of an ASCII pair.
  not_upper = Regexp.new("[[:^upper:]]", Regexp::IGNORECASE)
  assert_true not_upper.match?("Ā")
  assert_true not_upper.match?("A")
  assert_true not_upper.match?("K")
  # The negated class is the closed class turned around, so [^[:upper:]]
  # under /i rejects what [:upper:] reached.
  assert_false Regexp.new("[^[:upper:]]", Regexp::IGNORECASE).match?("ā")
  assert_false Regexp.new("[^[:lower:]]", Regexp::IGNORECASE).match?("Ā")
  # A type without case does not grow under /i.
  assert_false Regexp.new("[[:punct:]]", Regexp::IGNORECASE).match?("ſ")
  assert_false Regexp.new("[[:digit:]]", Regexp::IGNORECASE).match?("Ā")
  # Nor does one that holds both cases already.
  assert_true Regexp.new("[[:alpha:]]", Regexp::IGNORECASE).match?("ẞ")
  assert_false Regexp.new("[[:^alpha:]]", Regexp::IGNORECASE).match?("K")
end

assert("Regexp - POSIX brackets read a byte above 127 as no character") do
  # A byte-indexed subject hands out bytes, and a byte has no type: it is in
  # no positive bracket and in every negated one, whatever it would spell as
  # part of a character. This is what CRuby answers for an ASCII-8BIT subject.
  bytes = "Ā".b
  assert_nil bytes =~ /[[:alpha:]]/
  assert_nil bytes =~ /[[:print:]]/
  assert_equal 0, bytes =~ /[[:^alpha:]]/
  assert_equal 0, bytes =~ /[[:^print:]]/
  assert_equal 0, bytes =~ /[^[:alpha:]]/
end

assert("Regexp - a negated nested class carries one bracket type and no more") do
  # A negated nested class is complemented at compile time, and a class holds
  # a bracket type as a question put to the table rather than as members.
  # class_match() reads its terms as one OR, so the complement is an AND of
  # their negations, which this structure can only write where one term is
  # there to negate. One type alone changes polarity: [[^[:alpha:]]x] is a
  # character that is no letter, or `x`, which is what [[:^alpha:]x] holds and
  # what CRuby answers there.
  re = Regexp.new("[[^[:alpha:]]x]")
  assert_equal 0, re =~ "1"
  assert_equal 0, re =~ "x"
  assert_nil re =~ "a"
  assert_nil re =~ "é"
  # /i reads it as the negated bracket too, both here and in CRuby.
  folded = Regexp.new("[[^[:upper:]]x]", Regexp::IGNORECASE)
  assert_equal 0, folded =~ "a"
  assert_equal 0, folded =~ "A"
  # A second type, or a member beside the type, is the AND that cannot be
  # written, and is refused rather than answered with another set. CRuby holds
  # both.
  ["[[^[:alpha:][:digit:]]x]", "[[^[:alpha:]é]x]"].each do |src|
    assert_raise_with_message(RegexpError,
      "this negated nested character class is not supported: /#{src}/", src) do
      Regexp.new(src)
    end
  end
end

assert("Regexp - `&&` puts the brackets either side of it as one question") do
  skip unless __ENCODING__ == "UTF-8"
  # An intersection of brackets is a conjunction where a union is the
  # disjunction the class is otherwise written with, and both come to one
  # question the class puts about a character's type.
  re = Regexp.new("[[:alpha:]&&[:^lower:]]")
  assert_equal 0, re =~ "Ā"
  assert_equal 0, re =~ "あ"
  assert_nil re =~ "ā"
  assert_nil re =~ "１"
  # as many of them as are written, and a disjunction on one side of the `&&`
  assert_equal 0, Regexp.new("[[:alpha:]&&[:^lower:]&&[:^upper:]]") =~ "あ"
  assert_nil Regexp.new("[[:alpha:]&&[:^lower:]&&[:^upper:]]") =~ "Ā"
  both = Regexp.new("[[:alpha:][:digit:]&&[:^lower:]]")
  assert_equal 0, both =~ "Ā"
  assert_equal 0, both =~ "１"
  assert_nil both =~ "ā"

  # A bracket meeting a range is written out as the part of the range it
  # holds, since the class carries no list of what a bracket names.
  span = Regexp.new("[\u{100}-\u{200}&&[:^lower:]]")
  assert_equal 0, span =~ "Ā"
  assert_nil span =~ "ā"
  assert_nil span =~ "Ⅷ"

  # A conjunction still joins a union of members, and negates.
  assert_equal 0, Regexp.new("[[[:alpha:]&&[:^lower:]]x]") =~ "x"
  assert_equal 0, Regexp.new("[[[:alpha:]&&[:^lower:]]x]") =~ "Ā"
  assert_equal 0, Regexp.new("[[^[:alpha:]&&[:alpha:]]]") =~ "１"
  assert_nil Regexp.new("[[^[:alpha:]&&[:alpha:]]]") =~ "Ā"

  # What it cannot join is a second bracket, a disjunction and a conjunction
  # being one question apiece where the class has room for one. CRuby holds
  # both; refused rather than answered with another set.
  ["[[[:alpha:]&&[:^lower:]][:digit:]]", "[[:digit:][[:alpha:]&&[:^lower:]]]"].each do |src|
    assert_raise_with_message(RegexpError,
      "this character class union is not supported: /#{src}/", src) do
      Regexp.new(src)
    end
  end
  # nor a disjunction on both sides of the `&&`, which is two questions to put
  # together where the class puts one
  assert_raise_with_message(RegexpError,
    "this character class intersection is not supported: /[[:alpha:][:digit:]&&[:alpha:][:digit:]]/") do
    Regexp.new("[[:alpha:][:digit:]&&[:alpha:][:digit:]]")
  end
end

assert("Regexp - `&&` between a bracket and a range through the C1 controls") do
  skip unless __ENCODING__ == "UTF-8"
  # A range that starts inside the C1 controls (U+0080 to U+009F) and
  # reaches past them meets a bracket the way any range does: what is kept
  # is the members the bracket admits, on both sides of U+009F.
  assert_equal ["\u{85}"], "\u{85}\u{a0}\u{e9}".scan(/[\u{80}-\u{100}&&[[:cntrl:]]]/)
  assert_equal ["\u{e9}"], "\u{85}\u{a0}\u{e9}".scan(/[\u{90}-\u{100}&&[[:alpha:]]]/)
end

assert("Regexp - class deduplication distinguishes ctype_fold") do
  skip unless __ENCODING__ == "UTF-8"
  # Both classes have identical bitmap (A-Za-z), ranges (U+017F, U+212A),
  # utf8_any, and ctype masks; only ctype_fold differs.
  re = /\A(?i:[[:upper:]a-z\u017f\u212a])(?-i:[[:upper:]a-z\u017f\u212a])\z/
  assert_equal 0, re =~ "āĀ"
  assert_nil re =~ "āā"
  assert_equal 0, re =~ "ĀĀ"

  re_rev = /\A(?-i:[[:upper:]a-z\u017f\u212a])(?i:[[:upper:]a-z\u017f\u212a])\z/
  assert_equal 0, re_rev =~ "Āā"
  assert_nil re_rev =~ "āā"
end

assert("Regexp - paged ctype table alternating runs, page boundaries, and high planes") do
  skip unless __ENCODING__ == "UTF-8"
  # Even-start alternating upper/lower run (U+0100..U+0105) and intersections
  alt_even = "\u0100\u0101\u0102\u0103\u0104\u0105"
  assert_equal ["\u0100", "\u0102", "\u0104"], alt_even.scan(/[\u0100-\u0105&&[[:upper:]]]/)
  assert_equal ["\u0101", "\u0103", "\u0105"], alt_even.scan(/[\u0100-\u0105&&[[:lower:]]]/)
  assert_equal alt_even, alt_even[/[\u0100-\u0105&&[[:alpha:]]]+/]

  # Odd-start alternating upper/lower run (U+0139..U+013E)
  alt_odd = "\u0139\u013A\u013B\u013C\u013D\u013E"
  assert_equal ["\u0139", "\u013B", "\u013D"], alt_odd.scan(/[\u0139-\u013E&&[[:upper:]]]/)
  assert_equal ["\u013A", "\u013C", "\u013E"], alt_odd.scan(/[\u0139-\u013E&&[[:lower:]]]/)

  # U+0130 (Turkish dotted I) inside alternating range has no 1:1 case fold
  assert_equal ["\u012E", "\u012F", "\u0131"],
               "\u012E\u012F\u0130\u0131".scan(/[\u012E-\u0131&&[[:lower:]]]/i)

  # Page boundaries (0x0FFF/0x1000, 0x1FFF/0x2000, 0x1FFFF/0x20000) and >= 0x20000 runs
  assert_false(/[[:alpha:]]/.match?("\u0FFF"))
  assert_true(/[[:alpha:]]/.match?("\u1000"))
  assert_true(/[[:space:]]/.match?("\u2000"))
  assert_false(/[[:alpha:]]/.match?("\u{1FFFF}"))
  assert_true(/[[:alpha:]]/.match?("\u{20000}"))
  assert_true(/[[:word:]]/.match?("\u{E0100}"))
  assert_true(/[[:graph:]]/.match?("\u{F0000}"))
  assert_false(/[[:print:]]/.match?("\u{10FFFF}"))

  # Word boundaries across paged and high-plane characters
  assert_equal ["Āā", "\u{20000}"], " Āā \u{20000}!".scan(/\b[[:alpha:]]+\b/)
end
