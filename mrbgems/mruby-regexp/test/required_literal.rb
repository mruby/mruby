# A run of literal bytes every match holds -- in every branch, wherever it
# stands in each -- lets a search answer "no match" by not finding the run
# at all. Where the run is there, the search is the one it always was.

assert('Regexp required literal: a backreference pattern') do
  need_backtracking_stack
  scope = /(?:(?<name1>.*)::)#<Class:\k<name1>>|#<Class:(?<name2>.*)>(?:::)?/
  assert_equal "Alpha::Beta::Foo::Bar", "Alpha::Beta::Foo::Bar".sub(scope, '\k<name1>\k<name2>.')
  assert_equal "Alpha::Beta::Foo.", "Alpha::Beta::Foo::#<Class:Alpha::Beta::Foo>".sub(scope, '\k<name1>\k<name2>.')
  assert_equal "Foo.bar", "#<Class:Foo>::bar".sub(scope, '\k<name1>\k<name2>.')
  assert_equal nil, "Alpha::Beta::Foo" =~ scope
  assert_equal nil, $~
  # the search that used to stop at the step limit answers no match
  assert_equal false, !!(("a" * 40 + "!") =~ /(a*)*b\1/)
end

assert('Regexp required literal: at a different distance in each branch') do
  assert_equal 5, "a1b2 xx:=" =~ /\d+:=|x+:=/
  assert_equal nil, "a1b2 xx=" =~ /\d+:=|x+:=/
  assert_equal ["b-"], "ab-cd".scan(/\w-|-\w/)
  assert_equal [], "abcd".scan(/\w-|-\w/)
  assert_equal ["key", "value", nil, nil], "key = value".match(/(\w+) = (\w+)|(\w+)=(\w+)/).captures
end

assert('Regexp required literal: a branch without the run') do
  assert_equal 1, "xyz" =~ /a.*=|y/
  assert_equal 1, "x=z" =~ /a=|=z/
  assert_equal 0, "abe" =~ /ab(?:c)?e/
  assert_equal 0, "ad" =~ /a(?:bc)*d/
end

assert('Regexp required literal: a run only a lookaround reads') do
  need_backtracking_stack
  assert_equal 0, "ad" =~ /a(?=d)d/
  assert_equal 2, "xay" =~ /(?<=a)y/
  assert_equal 0, "y" =~ /(?<!a)y/
  assert_equal 0, "ab" =~ /a(?!bc)b/
  assert_equal 0, "xab" =~ /(x)?(?(1)ab|ab)/
  assert_equal 0, "cd" =~ /(x)?(?(1)ab|cd)/
end

assert('Regexp required literal: the run stands at or after the start') do
  assert_equal 4, "ab=c=d".index(/=\w/, 3)
  assert_equal nil, "ab=c".index(/=\w/, 3)
  assert_equal false, "a=b".match?(/=b/, 2)
  assert_equal 4, "x=y x=z".rindex(/\w=/)
  assert_equal 0, "x=y x=z".rindex(/\w=/, 3)
  assert_equal nil, "x=y".rindex(/=y/, 0)
  assert_equal "aaa:b", "aaa:b".match(/a+:b/)[0]
  assert_equal "aa_b", "aaa:b".gsub(/a:|:b/, "_")
end

assert('Regexp required literal: characters wider than a byte') do
  skip unless __ENCODING__ == "UTF-8"
  assert_equal 1, "日本:語" =~ /.:語|語:./
  assert_equal nil, "日本語" =~ /.:語|語:./
  assert_equal ["é::"], "é::é".scan(/é::|::é/)
end

assert('Regexp required literal: repeated searches over one subject') do
  s = "a=1, b=2, c=3"
  assert_equal [["a", "1"], ["b", "2"], ["c", "3"]], s.scan(/(\w)=(\d)/)
  assert_equal "11, 22, 33", s.gsub(/\w=(\d)/) { $1 * 2 }
  assert_equal ["a=1", "b=2", "c=3"], s.split(/,\s*|;/)
  assert_equal [], "no pairs here".scan(/(\w)=(\d)/)
  assert_equal "no pairs here", "no pairs here".gsub(/\w=\d/, "")
end

assert('Regexp prefilter: single-ASCII character class folding') do
  # Single ASCII class folds to RE_CHAR
  assert_equal 3, "abc.foo" =~ /[.]foo/
  assert_nil "abcXfoo" =~ /[.]foo/
  assert_equal 3, "abc.123" =~ /[.]123/i
  assert_equal 1, "xab" =~ /[a&&a]b/
  assert_nil "xbb" =~ /[a&&a]b/

  # Case-folded letter has >1 bit and stays a class
  assert_equal 0, "A" =~ /[a]/i
  assert_equal 0, "a" =~ /[a]/i
  assert_nil "b" =~ /[a]/i

  # Negated single-ASCII class stays RE_NCLASS
  assert_equal 0, "b" =~ /[^a]/
  assert_nil "a" =~ /[^a]/

  # Empty class stays RE_CLASS and matches nothing
  assert_nil "a" =~ /[a&&b]/
  assert_nil "b" =~ /[a&&b]/
  assert_nil "" =~ /[a&&b]/
end

assert('Regexp prefilter: lookarounds and atomic groups') do
  need_backtracking_stack
  pad = "x" * 200

  # Positive / negative lookbehind before literal prefix
  assert_equal 203, (pad + "foobar") =~ /(?<=foo)bar/
  assert_nil (pad + "bazbar") =~ /(?<=foo)bar/
  assert_equal 203, (pad + "bazbar") =~ /(?<!foo)bar/
  assert_nil (pad + "foobar") =~ /(?<!foo)bar/

  # Positive / negative lookahead before literal prefix
  assert_equal 200, (pad + "good") =~ /(?!bad)good/
  assert_nil (pad + "good") =~ /(?!good)good/
  assert_equal 200, (pad + "good") =~ /(?=g)good/
  assert_nil (pad + "good") =~ /(?=b)good/

  # Quantified lookaround stops prefix extraction at RE_SPLIT, uses first-byte set
  # (capture inside lookahead prevents compile_quantifiers() from eliding `?`)
  assert_equal 200, (pad + "foo") =~ /(?=a)?foo/
  assert_nil (pad + "bar") =~ /(?=a)?foo/
  assert_equal 200, (pad + "foo") =~ /(?=(a))?foo/
  assert_nil (pad + "bar") =~ /(?=(a))?foo/

  # Atomic group before literal and alternation
  assert_equal 200, (pad + "https://a") =~ /(?>http)s?:/
  assert_equal 200, (pad + "http://a") =~ /(?>http)s?:/
  assert_nil (pad + "ftp://a") =~ /(?>http)s?:/
  assert_equal 200, (pad + "ac") =~ /(?>a|b)c/
  assert_equal 200, (pad + "bc") =~ /(?>a|b)c/
  assert_nil (pad + "cc") =~ /(?>a|b)c/
  assert_equal 200, (pad + "bar") =~ /(?>foo)?bar/

  # Lookaround before line/text anchor
  assert_equal 0, "bar" =~ /(?!x)^bar/
  assert_equal 4, "zzz\nbar" =~ /(?!x)^bar/
  assert_nil "zzzbar" =~ /(?!x)^bar/
  assert_nil "xbar" =~ /(?!x)^bar/
  assert_equal 4, "zzz\nbar" =~ /(?=a)?^bar/
  assert_nil "zzzbar" =~ /(?=a)?^bar/
  assert_equal 4, "zzz\nbar" =~ /(?=(a))?^bar/
  assert_nil "zzzbar" =~ /(?=(a))?^bar/
end

assert('Regexp required literal: live refresh, bounded offset, rindex, and \\K') do
  # Bounded offset with multiple false hits before the real match
  s = ("x" * 200) + "TARGET" + ("y" * 200) + "1234TARGET"
  assert_equal 406, (s =~ /\d{4}TARGET/)
  assert_equal "1234TARGET", $~[0]
  assert_nil (("x" * 200) + "TARGET" + ("y" * 200) =~ /\d{4}TARGET/)

  # Unbounded required literal: stops after passing the last required occurrence
  s2 = "TARGET" + ("foo " * 50)
  assert_nil (s2 =~ /foo.*TARGET/)
  assert_equal 6, ((s2 + "TARGET") =~ /foo.*TARGET/)

  # Alternation where required literal stands at different offsets inside longer runs
  re_alt = /aTARGET|bbbbTARGET/
  assert_equal 5, ("xxxxxbbbbTARGET" =~ re_alt)
  assert_equal 5, ("xxxxxaTARGET" =~ re_alt)
  assert_nil ("xxxxxTARGET" =~ re_alt)

  # Third branch exposes "TARGET" as a standalone run so compute_required() picks
  # it and dag_max_reach() accounts for its nonzero offset (1 and 4) in the
  # longer runs above.
  re_req_alt = /aTARGET|bbbbTARGET|TARGET/
  assert_equal 5, ("xxxxxbbbbTARGET" =~ re_req_alt)
  assert_equal 5, ("xxxxxaTARGET" =~ re_req_alt)
  assert_equal 5, ("xxxxxTARGET" =~ re_req_alt)
  assert_nil ("xxxxx" =~ re_req_alt)

  # \K with bounded and unbounded required literal
  assert_equal "TARGET", "xxxx12TARGET".match(/\d{2}\KTARGET/)[0]
  assert_equal 6, ("xxxx12TARGET".match(/\d{2}\KTARGET/).begin(0))
  assert_equal "TARGET", "xxxxaaaTARGET".match(/a+\KTARGET/)[0]

  # rindex (start_limit < len): required literal just past start_limit vs too far
  assert_equal 8, "xxxxxxxx12TARGET".rindex(/\d{2}TARGET/, 9)
  assert_equal 8, "xxxxxxxx12TARGET".rindex(/\d{2}TARGET/, 8)
  assert_nil "xxxxxxxx12TARGET".rindex(/\d{2}TARGET/, 7)
  assert_equal 2, "xx12TARGETxx34TARGET".rindex(/\d{2}TARGET/, 6)

  # BOL + bounded required literal
  s_bol_req = ("0123456789TARGET\n" * 10) + "abTARGET\n"
  assert_equal 170, (s_bol_req =~ /^.{0,3}TARGET/)
  assert_equal "abTARGET", $~[0]

  # End-anchor + bounded required literal (multiline $ before required literal)
  assert_equal 4, ("abc\nfoo\nTARGET" =~ /^foo$\nTARGET/)
end

assert('Regexp required literal: bounded offset across multibyte UTF-8') do
  skip unless __ENCODING__ == "UTF-8"
  # 4-byte emoji before required literal: req_pos - max_off may land inside a char
  s = "x\u{1F600}\u{1F600}TARGET"
  assert_equal 1, (s =~ /..TARGET/)
  assert_equal "\u{1F600}\u{1F600}TARGET", $~[0]
  s2 = "あいうTARGET"
  assert_equal 1, (s2 =~ /[ぁ-ん]{2}TARGET/)
  assert_equal "いうTARGET", $~[0]
end

assert('Regexp required literal: backtracking engine live prefilter and lookbehind') do
  need_backtracking_stack
  re_lb = /(?<=OK)TARGET/
  s = ("xxTARGET " * 30) + "OKTARGET"
  assert_equal s.bytesize - 6, (s =~ re_lb)
  assert_equal "TARGET", $~[0]

  re_bt = /(\d{2})\1TARGET/
  s2 = ("1234TARGET " * 20) + "7777TARGET"
  assert_equal "7777TARGET", s2[re_bt]
  assert_nil ("1234TARGET " * 20)[re_bt]
end
