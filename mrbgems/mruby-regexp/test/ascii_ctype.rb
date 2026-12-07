# Only compiled into mrbtest when the build classifies characters by ASCII,
# whether by MRB_USE_ASCII_CTYPE or by reading its strings as bytes; see the
# gem's mrbgem.rake. Where it classifies by Unicode, every bracket below holds
# the character it is asked about, and unicode_ctype.rb asserts that.
assert("Regexp - POSIX brackets hold ASCII and nothing above it") do
  # A bracket holds the ASCII of its type and no character above ASCII, so its
  # negation holds every one: this build has no table to say what a character
  # above ASCII is, and a build reading its strings by byte has no character
  # to ask about. The same rows in unicode_ctype.rb answer the other way.
  %w[alpha digit alnum upper lower space blank word cntrl print graph punct].each do |name|
    yes = Regexp.new("[[:#{name}:]]")
    not_yes = Regexp.new("[[:^#{name}:]]")
    outside = Regexp.new("[^[:#{name}:]]")
    ["あ", "Ā", "１", "\u{A0}", "\u{85}"].each do |ch|
      assert_false yes.match?(ch), "[:#{name}:] does not hold U+#{ch.ord.to_s(16)}"
      assert_true not_yes.match?(ch), "[:^#{name}:] holds U+#{ch.ord.to_s(16)}"
      assert_true outside.match?(ch), "[^[:#{name}:]] holds U+#{ch.ord.to_s(16)}"
    end
  end
  # The ASCII of each is what every build holds.
  assert_equal "abc", "あabc".match(/[[:alpha:]]+/)[0]
  assert_equal "12", "１12".match(/[[:digit:]]+/)[0]
  # /i folds nothing across the boundary that the table would have supplied:
  # [:upper:] under /i is [A-Za-z] and the two sources that fold to ASCII.
  assert_false Regexp.new("[[:upper:]]", Regexp::IGNORECASE).match?("ā")
  assert_true Regexp.new("[[:^upper:]]", Regexp::IGNORECASE).match?("ā")
end

assert("Regexp - a negated nested bracket is ASCII here") do
  # Without the type table a bracket is the ASCII it bounds and nothing more,
  # so a negated nested one is complemented as members and no type stands in
  # the way of a second bracket beside it. The unicode_ctype.rb row refuses
  # the two patterns below, where the type is a question the complement
  # cannot turn around.
  re = Regexp.new("[[^[:alpha:]]x]")
  assert_equal 0, re =~ "1"
  assert_equal 0, re =~ "x"
  assert_nil re =~ "a"
  assert_equal 0, Regexp.new("[[^[:alpha:][:digit:]]x]") =~ "-"
  assert_nil Regexp.new("[[^[:alpha:][:digit:]]x]") =~ "1"
end

assert("Regexp - \\p holds the POSIX names and refuses the rest here") do
  # A POSIX name is its bracket, which holds ASCII here. The general
  # categories, the emoji properties and the scripts need the tables this
  # build leaves out, and are refused rather than answered from ASCII alone.
  assert_equal "a", "1a"[/\p{Alpha}/]
  assert_false(/\p{Alpha}/.match?("é"))
  assert_true(/\P{Alpha}/.match?("é"))
  ["\\p{Lu}", "\\P{L}", "[\\p{Nd}]", "\\p{Emoji}", "\\p{Letter}", "\\p{LC}",
   "\\p{Latin}", "\\p{Hira}"].each do |src|
    assert_raise(RegexpError, src) { Regexp.new(src) }
  end
end
