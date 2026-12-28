##
# Symbol(Ext) Test

if Symbol.respond_to?(:all_symbols)
  assert('Symbol.all_symbols') do
    foo = [:__symbol_test_1, :__symbol_test_2, :__symbol_test_3].sort
    symbols = Symbol.all_symbols.select{|sym|sym.to_s.include? '__symbol_test'}.sort
    assert_equal foo, symbols
  end
end

%w[size length].each do |n|
  assert("Symbol##{n}") do
    assert_equal 5, :hello.__send__(n)
    assert_equal 4, :"aA\0b".__send__(n)
    if __ENCODING__ == "UTF-8"
      assert_equal 8, :"こんにちは世界!".__send__(n)
      assert_equal 4, :"aあ\0b".__send__(n)
    else
      assert_equal 22, :"こんにちは世界!".__send__(n)
      assert_equal 6, :"aあ\0b".__send__(n)
    end
  end
end

assert("Symbol#capitalize") do
  assert_equal :Hello, :hello.capitalize
  assert_equal :Hello, :HELLO.capitalize
  assert_equal :Hello, :Hello.capitalize
end

assert("Symbol#downcase") do
  assert_equal :hello, :hEllO.downcase
  assert_equal :hello, :hello.downcase
end

assert("Symbol#upcase") do
  assert_equal :HELLO, :hEllO.upcase
  assert_equal :HELLO, :HELLO.upcase
end

assert("Symbol#capitalize, #downcase, #upcase - :ascii") do
  assert_equal :"Äb", :"ÄB".downcase(:ascii)
  assert_equal :"äB", :"äb".upcase(:ascii)
  assert_equal :"AÖb", :"aÖB".capitalize(:ascii)
  [:downcase, :upcase, :capitalize].each do |m|
    assert_raise(ArgumentError) { :a.__send__(m, :bogus) }
    assert_raise(ArgumentError) { :a.__send__(m, :ascii, :ascii) }
  end
end

assert("Symbol#casecmp") do
  assert_equal 0, :HELLO.casecmp(:hEllO)
  assert_equal 1, :HELLO.casecmp(:hEllN)
  assert_equal(-1, :HELLO.casecmp(:hEllP))
  assert_nil :HELLO.casecmp("hEllO")
  # the characters between "Z" and "a" come before the letters, as in String
  assert_equal(-1, :foo_bar.casecmp(:foobar))
  assert_equal(-1, :_.casecmp(:A))
  assert_equal 1, :a.casecmp(:_)
end

assert("Symbol#casecmp?") do
  assert_true :HELLO.casecmp?(:hEllO)
  assert_false :HELLO.casecmp?(:hEllN)
  assert_nil :HELLO.casecmp?("hEllO")
end

assert("Symbol#casecmp, #casecmp? - Unicode") do
  skip unless "ä".upcase == "Ä"
  assert_equal 1, :"ä".casecmp(:"Ä")
  assert_true :"ä".casecmp?(:"Ä")
end

assert("Symbol#succ") do
  assert_equal :b, :a.succ
  assert_equal :ba, :az.succ
  assert_equal :b0, :a9.succ
  assert_equal :Ab, :Aa.next
  assert_equal :"", :"".succ
end

assert("Range of symbols") do
  assert_equal [:a, :b, :c], (:a..:c).to_a
  assert_equal [:a, :b], (:a...:c).to_a
  assert_equal [:a8, :a9, :b0], (:a8..:b0).to_a
  assert_equal [], (:y..:ab).to_a
  # :"".succ is :"", which must not loop
  assert_equal [:""], (:"".. :a).to_a
  a = []
  (:a..).each { |s| a << s; break if a.size == 3 }
  assert_equal [:a, :b, :c], a
end

assert("Symbol#empty?") do
  assert_false :'a'.empty?
end

assert('Symbol#intern') do
  assert_equal :test, :test.intern
end

assert('Symbol#slice') do
  assert_equal 'a', :abc.slice(0)
  assert_equal 'ab', :abc.slice(0, 2)
  assert_nil :abc.slice(4, 4)
  assert_equal 'bc', :abc.slice(1..)
  assert_equal 'b', :abc.slice("b")
  assert_nil :abc.slice("z")

  # the answer is a String of its own, not the name the symbol holds on to
  s = :abc.slice(0, 3)
  assert_equal 'abc', s
  assert_false s.frozen?

  # whatever slices the name is what checks the arguments
  assert_raise(TypeError) { :abc.slice(:b) }
  assert_raise(ArgumentError) { :abc.slice }
end

assert('Symbol#[]') do
  assert_equal 'a', :abc[0]
  assert_equal 'ab', :abc[0, 2]
  assert_nil :abc[4, 4]
  assert_equal 'bc', :abc[1..]
  assert_equal 'b', :abc["b"]
end

assert('Symbol#slice - the name comes from the symbol, not from #to_s') do
  # CRuby's sym_aref() reads the name with rb_sym2str(), so a redefined
  # Symbol#to_s moves `to_s` and leaves these two where they were.
  class Symbol
    alias __slice_test_to_s to_s
    def to_s
      "redefined"
    end
  end
  begin
    assert_equal 'redefined', :abc.to_s
    assert_equal 'a', :abc.slice(0)
    assert_equal 'abc', :abc[0, 3]
  ensure
    class Symbol
      alias to_s __slice_test_to_s
    end
  end
end

assert('Symbol#capitalize, #downcase, #upcase, #casecmp - the name comes from the symbol, not from #to_s') do
  # CRuby's read the name with rb_sym2str(). A redefined #to_s must not
  # change the result, and one that returns a frozen String (Ruby 4.1's
  # Symbol#to_s returns the interned name) must not raise FrozenError.
  class Symbol
    alias __case_test_to_s to_s
    def to_s
      "Redefined".freeze
    end
  end
  begin
    assert_equal :Hello, :hEllO.capitalize
    assert_equal :hello, :hEllO.downcase
    assert_equal :HELLO, :hEllO.upcase
    assert_equal 0, :HELLO.casecmp(:hEllO)
    assert_equal(-1, :HELLO.casecmp(:hEllP))
  ensure
    class Symbol
      alias to_s __case_test_to_s
    end
  end
end

assert('Symbol#start_with?') do
  assert_true :hello.start_with?("hell")
  assert_true :hello.start_with?("heaven", "hell")
  assert_false :hello.start_with?("heaven")
  assert_false :hello.start_with?
  assert_raise(TypeError) { :hello.start_with?(1) }
end

assert('Symbol#end_with?') do
  assert_true :hello.end_with?("ello")
  assert_true :hello.end_with?("heaven", "ello")
  assert_false :hello.end_with?("heaven")
  assert_false :hello.end_with?
  assert_raise(TypeError) { :hello.end_with?(:lo) }
end

assert('Symbol#id2name') do
  assert_equal 'abc', :abc.id2name
  assert_equal 'with space', :'with space'.id2name
  assert_false :abc.id2name.frozen?
end
