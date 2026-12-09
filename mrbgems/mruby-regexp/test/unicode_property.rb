# Only compiled into mrbtest when the build classifies characters by Unicode;
# see the gem's mrbgem.rake. Elsewhere the general categories, the emoji
# properties and the scripts are refused, and ascii_ctype.rb asserts that.

assert("Regexp - \\p reads the general categories") do
  skip unless __ENCODING__ == "UTF-8"
  s = "Aa1 _-€é́あ🔔"
  assert_equal ["A"], s.scan(/\p{Lu}/)
  assert_equal "aé", s.scan(/\p{Ll}/).join
  assert_equal "Aaéあ", s.scan(/\p{L}/).join
  assert_equal ["1"], s.scan(/\p{Nd}/)
  assert_equal ["_", "-"], s.scan(/\p{Pc}/) + s.scan(/\p{Pd}/)
  assert_equal ["_", "-"], s.scan(/\p{P}/)
  assert_equal ["€"], s.scan(/\p{Sc}/)
  assert_equal [" "], s.scan(/\p{Zs}/)
  assert_equal 1, s.scan(/\p{Mn}/).length

  # One of each of the rest, and a codepoint of each that is not one.
  {
    "Lt" => "ǅ", "Lm" => "ʰ", "Lo" => "あ", "Mc" => "\u0903", "Me" => "\u20dd",
    "Nl" => "Ⅷ", "No" => "²", "Ps" => "(", "Pe" => ")", "Pi" => "«", "Pf" => "»",
    "Po" => "!", "Sm" => "+", "Sk" => "^", "So" => "©", "Zl" => "\u2028",
    "Zp" => "\u2029", "Cc" => "\t", "Cf" => "\u00ad", "Co" => "\ue000",
    "Cn" => "\u0378", "M" => "\u0301", "N" => "Ⅷ", "S" => "©", "Z" => "\u2028",
    "C" => "\u0378",
  }.each do |name, ch|
    assert_true Regexp.new("\\p{#{name}}").match?(ch), "\\p{#{name}} holds U+#{ch.ord.to_s(16)}"
    assert_false Regexp.new("\\p{#{name}}").match?("a"), "\\p{#{name}} does not hold a"
  end
  # The surrogates spell no character, so nothing a subject holds is one.
  assert_false(/\p{Cs}/.match?("a\u{d7ff}\u{e000}"))
end

assert("Regexp - \\p reads the emoji properties") do
  skip unless __ENCODING__ == "UTF-8"
  assert_true(/\A(\p{Emoji_Presentation}|\p{Extended_Pictographic})+\z/.match?("🔔🎉"))
  assert_false(/\A(\p{Emoji_Presentation}|\p{Extended_Pictographic})+\z/.match?("🔔x"))
  # Emoji holds the digits and '#', which have an emoji form; only a character
  # shown as emoji by default has Emoji_Presentation.
  assert_equal "1#", "a1#"[/\p{Emoji}+/]
  assert_true(/\p{Emoji}/.match?("©"))
  assert_false(/\p{Emoji_Presentation}/.match?("©"))
  assert_true(/\p{Emoji_Presentation}/.match?("\u{1f600}"))
  assert_true(/\p{extended pictographic}/.match?("🔔"))
  assert_true(/\p{EXTENDED_PICTOGRAPHIC}/.match?("🔔"))
  assert_true(/\p{Extended-Pictographic}/.match?("🔔"))
end

assert("Regexp - \\p in a class and against it") do
  skip unless __ENCODING__ == "UTF-8"
  s = "Aa1 _-€é́あ🔔"
  assert_equal 7, s.scan(/\P{L}/).length
  assert_equal 7, s.scan(/\p{^L}/).length
  assert_equal 7, s.scan(/[^\p{L}]/).length
  assert_equal 7, s.scan(/[\P{L}]/).length
  assert_equal ["A", "1", "_"], s.scan(/[\p{Lu}\p{Nd}_]/)
  assert_equal "Aa1éあ", s.scan(/[\p{Alpha}[:digit:]]/).join
  assert_equal 6, s.scan(/[^\p{L}\p{N}]/).length
  assert_equal "aé", s.scan(/[\p{L}&&\p{Ll}]/).join
  assert_equal "Aあ", s.scan(/[\p{L}&&\P{Ll}]/).join
  assert_equal "Wörld", "Wörld! 123"[/\A\p{Lu}\p{Ll}+/]
  assert_equal "WÖRLD! 123", "Wörld! 123".gsub(/\p{L}+/) { |w| w.upcase }
end

assert("Regexp - \\p under /i") do
  skip unless __ENCODING__ == "UTF-8"
  # A category folds as a class of its members does, so \p{Lu} under /i
  # holds the lower case letters as well, U+212A KELVIN SIGN among them.
  assert_true(/\p{Lu}/i.match?("e"))
  assert_true(/\p{Ll}/i.match?("É"))
  assert_true(/\p{Lu}/i.match?("\u{212a}"))
  assert_true(/\p{Lower}/i.match?("É"))
  # A property alone negates after the fold, as [^\p{Lu}] does, and so holds
  # no cased letter; one in a class is a set the fold closes, and holds them
  # all. CRuby draws the same line.
  %w[K k].each do |ch|
    assert_false(/\P{Lu}/i.match?(ch), "\\P{Lu}/i against #{ch}")
    assert_false(/\p{^Lu}/i.match?(ch), "\\p{^Lu}/i against #{ch}")
    assert_false(/[^\p{Lu}]/i.match?(ch), "[^\\p{Lu}]/i against #{ch}")
    assert_true(/[\P{Lu}]/i.match?(ch), "[\\P{Lu}]/i against #{ch}")
  end
  assert_true(/\P{Lu}/i.match?("1"))
end

assert("Regexp - \\p reads the long names of the general categories") do
  skip unless __ENCODING__ == "UTF-8"
  # CRuby reads each long name as its short one; LC (Lc, Cased_Letter) is Lu,
  # Ll and Lt together, which no category is on its own.
  s = "Aa1 _-€é́あ🔔ǅʰⅧ²(«»!+^©ः⃝  \t­͸)"
  {
    "Letter" => "L", "Uppercase_Letter" => "Lu", "Lowercase_Letter" => "Ll",
    "Titlecase_Letter" => "Lt", "Modifier_Letter" => "Lm", "Other_Letter" => "Lo",
    "Mark" => "M", "Combining_Mark" => "M", "Nonspacing_Mark" => "Mn",
    "Spacing_Mark" => "Mc", "Enclosing_Mark" => "Me", "Number" => "N",
    "Decimal_Number" => "Nd", "Letter_Number" => "Nl", "Other_Number" => "No",
    "Punctuation" => "P", "Connector_Punctuation" => "Pc",
    "Dash_Punctuation" => "Pd", "Open_Punctuation" => "Ps",
    "Close_Punctuation" => "Pe", "Initial_Punctuation" => "Pi",
    "Final_Punctuation" => "Pf", "Other_Punctuation" => "Po", "Symbol" => "S",
    "Math_Symbol" => "Sm", "Currency_Symbol" => "Sc", "Modifier_Symbol" => "Sk",
    "Other_Symbol" => "So", "Separator" => "Z", "Space_Separator" => "Zs",
    "Line_Separator" => "Zl", "Paragraph_Separator" => "Zp", "Other" => "C",
    "Control" => "Cc", "Format" => "Cf", "Private_Use" => "Co",
    "Surrogate" => "Cs", "Unassigned" => "Cn",
  }.each do |long, short|
    assert_equal s.scan(Regexp.new("\\p{#{short}}")), s.scan(Regexp.new("\\p{#{long}}")), long
    assert_equal s.scan(Regexp.new("\\P{#{short}}")), s.scan(Regexp.new("\\P{#{long}}")), long
  end
  assert_equal "Aaéǅ", s.scan(/\p{LC}/).join
  assert_equal "Aaéǅ", s.scan(/\p{Lc}/).join
  assert_equal "Aaéǅ", s.scan(/\p{cased-letter}/).join
  assert_equal s.scan(/[\p{Lu}\p{Ll}\p{Lt}]/), s.scan(/\p{Cased_Letter}/)
  assert_equal ["a", "_", "1"], "a_1!".scan(/[\p{Nd}\p{Lc}\p{Pc}]/)
  assert_true(/\p{TITLECASE_LETTER}/.match?("ǅ"))
  assert_true(/\b\p{letter}[^.\/:]++\./.match?("see RDoc.new"))
end

assert("Regexp - \\p{RI} reads the regional indicators") do
  skip unless __ENCODING__ == "UTF-8"
  s = "flags \u{1F1EF}\u{1F1F5} and \u{1F1FA}\u{1F1F8}! a"
  assert_equal 4, s.scan(/\p{RI}/).size
  assert_equal ["\u{1F1EF}\u{1F1F5}", "\u{1F1FA}\u{1F1F8}"], s.scan(/\p{RI}{2}/)
  assert_equal 0, s =~ /\P{RI}/
  assert_equal 7, s.scan(/[\p{RI}a]/).size
  assert_nil "x" =~ /\p{Regional_Indicator}/
  assert_equal 0, "\u{1F1E6}" =~ /\p{regional-indicator}/
end

assert("Regexp - \\p reads the scripts") do
  skip unless __ENCODING__ == "UTF-8"
  s = "Ruby ルビー るびー 松本 루비 Ωμέγα Привет שלום ไทย ۩ 1."
  assert_equal ["るび"], s.scan(/\p{Hiragana}+/)
  assert_equal ["ルビ"], s.scan(/\p{Katakana}+/)
  assert_equal ["松本"], s.scan(/\p{Han}+/)
  assert_equal ["루비"], s.scan(/\p{Hangul}+/)
  assert_equal ["Ωμέγα"], s.scan(/\p{Greek}+/)
  assert_equal ["Привет"], s.scan(/\p{Cyrillic}+/)
  assert_equal ["שלום"], s.scan(/\p{Hebrew}+/)
  assert_equal ["ไทย"], s.scan(/\p{Thai}+/)
  assert_equal ["۩"], s.scan(/\p{Arabic}/)
  assert_equal ["Ruby"], s.scan(/\p{Latin}+/)
  assert_equal 10, s.scan(/\p{Common}+/).size
  # The prolonged sound mark is shared by both kana, so it is Common.
  assert_equal 0, "ー" =~ /\p{Common}/
  assert_nil "ー" =~ /\p{Katakana}/
  # Unknown is every codepoint no script holds; Inherited the marks that take
  # the script of what they follow.
  assert_equal 0, "\u0378" =~ /\p{Unknown}/
  assert_equal 1, "a\u0301" =~ /\p{Inherited}/
  # one added in Unicode 16
  assert_equal 0, "\u{16D40}" =~ /\p{Kirat_Rai}/
end

assert("Regexp - \\p reads a script by its short name and in any spelling") do
  skip unless __ENCODING__ == "UTF-8"
  s = "Ruby るびー"
  assert_equal s.scan(/\p{Hiragana}+/), s.scan(/\p{Hira}+/)
  assert_equal ["Ruby"], s.scan(/\p{Latn}+/)
  assert_equal 2, s.scan(/\p{Zyyy}/).size
  assert_equal 0, "\u0378" =~ /\p{Zzzz}/
  assert_equal 0, "\u0301" =~ /\p{Zinh}/
  assert_equal 0, "\u0301" =~ /\p{Qaai}/
  assert_equal 0, "\u{16D40}" =~ /\p{Krai}/
  ["Old_Italic", "OLD_italic", "Old Italic", "old-italic", "Ital"].each do |name|
    assert_equal 0, "\u{10300}" =~ Regexp.new("\\p{#{name}}"), name
  end
  # Katakana_Or_Hiragana is a script name with no codepoint, which CRuby
  # refuses.
  assert_raise(RegexpError) { Regexp.new("\\p{Katakana_Or_Hiragana}") }
  assert_raise(RegexpError) { Regexp.new("\\p{Hrkt}") }
end

assert("Regexp - \\p of a script in a class, against it and under /i") do
  skip unless __ENCODING__ == "UTF-8"
  assert_equal ["Ω"], "aΩ".scan(/[^\p{Latin}]/)
  assert_equal ["Ω"], "aΩ".scan(/\P{Latin}/)
  assert_equal ["Ω"], "aΩ".scan(/\p{^Latin}/)
  assert_equal ["Ω", "1"], "aΩ1".scan(/[\p{Greek}\d]/)
  assert_equal 0, "ǅ" =~ /\p{latin}/i
  assert_equal 0, "Ω" =~ /\p{greek}/i
end

assert("Regexp - binary search over large class ranges, invalid UTF-8, and RE_CLASS_BYTE") do
  skip unless __ENCODING__ == "UTF-8"

  # \p{L} and \p{Lu} have hundreds of ranges: test low, mid, high, and gap boundaries
  assert_equal ["A", "ª", "µ", "À", "Ω", "Ж", "あ", "漢", "\u{1D400}"],
               "AªµÀ\u00D7ΩЖあ漢\u{1D400}0!".scan(/\p{L}/)
  assert_equal ["A", "À", "Ω", "Ж", "\u{1D400}"],
               "AªµÀa\u00D7ΩωЖжあ漢\u{1D400}0!".scan(/\p{Lu}/)
  assert_equal ["\u00D7", "0", "!"],
               "AªµÀ\u00D7ΩЖあ漢\u{1D400}0!".scan(/\P{L}/)

  # Same via backtracker (RE_CLASS / RE_NCLASS with dlen advance)
  assert_equal ["漢", "漢"], "a漢漢b".match(/(\p{L})\1/).to_a[0..1].map { |s| s[0] }
  assert_equal "漢漢", "a漢漢b".match(/(\p{L})\1/)[0]
  assert_equal "00", "漢00漢".match(/(\P{L})\1/)[0]
  assert_equal "Ω", "aΩ!".match(/(?=\p{Lu})\p{L}/)[0]

  # Invalid UTF-8 subject raises ArgumentError against UTF-8 regexp, while
  # byte-indexed (.b) subjects treat bytes >= 0x80 as raw bytes (RE_CLASS_BYTE)
  invalid = "a\xB5\xC0\xFFb"
  assert_raise(ArgumentError) { invalid.scan(/\p{L}/) }
  assert_equal ["a", "b"], invalid.b.scan(/\p{L}/)
  assert_equal ["\xB5".b, "\xC0".b, "\xFF".b], invalid.b.scan(/\P{L}/)

  # Class with >8 codepoint ranges plus RE_CLASS_BYTE raw byte ranges
  # (0xB5 byte vs U+00B5 micro sign)
  re_raw = Regexp.new("[\u00A1\u00A5\u00B0\u00B5\u00C0\u00D0\u00E0\u00F0\u0100\u0200\xB5\xF0]")
  assert_equal 0, "\u00B5" =~ re_raw
  assert_equal 0, "\xB5".b =~ re_raw
  assert_nil "\xA1".b =~ re_raw
  assert_equal 0, "\u00A1" =~ re_raw
  assert_equal 0, "\xF0".b =~ re_raw
  assert_nil "\xF1".b =~ re_raw
  # Backtracker path on the same class with RE_CLASS_BYTE and valid/raw inputs
  re_raw_bt = Regexp.new("([\u00A1\u00A5\u00B0\u00B5\u00C0\u00D0\u00E0\u00F0\u0100\u0200\xB5\xF0])\\1")
  assert_equal "\xB5\xB5".b, "\xB5\xB5".b.match(re_raw_bt)[0]
  assert_equal "\u00B5\u00B5", "\u00B5\u00B5".match(re_raw_bt)[0]
  assert_nil "\xA1\xA1".b.match(re_raw_bt)
  assert_equal 1, ("\u00B5".b + "\xB5".b).match(re_raw_bt).begin(0)
end

assert("Regexp - deduplicates repeated Unicode properties") do
  skip unless __ENCODING__ == "UTF-8"
  re_prop = /\A\p{L}\p{L}\P{L}\p{L}[\p{L}][a\p{L}][\P{L}]\z/
  assert_equal 0, re_prop =~ "αβ1γδa!"
  assert_nil re_prop =~ "αβγδa!"
  assert_nil re_prop =~ "αβ1γδaΩ"
end

assert("Regexp - packed property runs cover alternating Lu/Ll, scripts, and high planes") do
  skip unless __ENCODING__ == "UTF-8"
  # Even-start alternating Lu/Ll run (U+0100..U+012F: Ā ā Ă ă Ą ą)
  alt_even = "\u0100\u0101\u0102\u0103\u0104\u0105"
  assert_equal ["\u0100", "\u0102", "\u0104"], alt_even.scan(/\p{Lu}/)
  assert_equal ["\u0101", "\u0103", "\u0105"], alt_even.scan(/\p{Ll}/)
  assert_equal alt_even, alt_even[/\p{LC}+/]
  assert_equal alt_even, alt_even[/\p{L}+/]
  assert_equal [], alt_even.scan(/\p{Lt}/)

  # Odd-start alternating Lu/Ll run (U+0139..U+0148: Ĺ ĺ Ļ ļ Ľ ľ) and Ll-start (U+017F.. or U+1D79..)
  alt_odd = "\u0139\u013A\u013B\u013C\u013D\u013E"
  assert_equal ["\u0139", "\u013B", "\u013D"], alt_odd.scan(/\p{Lu}/)
  assert_equal ["\u013A", "\u013C", "\u013E"], alt_odd.scan(/\p{Ll}/)
  assert_equal alt_odd, alt_odd[/\p{Cased_Letter}+/]

  # High-plane runs requiring multi-byte ULEB128 lengths (Han Ext B/G, Tags, Variation Selectors)
  assert_true(/\p{Han}/.match?("\u{20000}"))
  assert_true(/\p{Hani}/.match?("\u{30000}"))
  assert_true(/\p{Inherited}/.match?("\u{E0100}"))
  assert_true(/\p{Zinh}/.match?("\u{E01EF}"))
  assert_true(/\p{Unknown}/.match?("\u{10FFFF}"))
  assert_true(/\p{Cn}/.match?("\u{10FFFF}"))

  # Non-4-char unknown property names and 4-char unknown script alias
  assert_raise(RegexpError) { Regexp.new("\\p{NotAProp}") }
  assert_raise(RegexpError) { Regexp.new("\\p{Xxxx}") }
  assert_raise(RegexpError) { Regexp.new("\\p{}") }
end
