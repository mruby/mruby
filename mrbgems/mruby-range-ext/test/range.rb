##
# Range(Ext) Test

assert('Range#cover?') do
  assert_true ("a".."z").cover?("c")
  assert_false ("a".."z").cover?("5")
  assert_true ("a".."z").cover?("cc")
  assert_false ("a".."z").cover?(nil)
  assert_true ("a"..).cover?("c")
  assert_false ("a"..).cover?("5")
  assert_true ("a"..).cover?("cc")
  assert_true (.."z").cover?("a")
  assert_false (..."z").cover?("z")
  assert_true (.."z").cover?("z")
  assert_true (nil..nil).cover?(nil)

  assert_false ("a".."c").cover?("b".."d")
  assert_true ("a"..).cover?("b"..)
  assert_false ("a"..).cover?(1..)
  assert_false ("d"..).cover?(.."b")
  assert_false (.."c").cover?("b".."d")
  assert_false (.."c").cover?(.."d")
  assert_false (.."c").cover?(..2)
  assert_false (.."c").cover?("d"..)
end

assert('Range#cover? with a Range is containment, not overlap') do
  assert_true (1..10).cover?(3..5)
  assert_true (1..10).cover?(1...11)
  assert_true (1...10).cover?(1...10)
  assert_false (1...10).cover?(1..10)
  assert_false (1..10).cover?(3..)
  assert_false (1..10).cover?(..3)
  assert_false (1..10).cover?(5..3)
  assert_false (1..10).cover?(5...5)
  assert_true (1..).cover?(3..5)
  assert_false (1..).cover?(0..5)
  assert_true (..10).cover?(..5)
end

assert('Range#cover? with a Range that shares a missing end') do
  assert_false (1...).cover?(1..)
  assert_true (1...).cover?(1...)
  assert_true (1..).cover?(1...)
  assert_true (1...).cover?(2..3)
  assert_false (nil...nil).cover?(nil..nil)
  assert_true (nil..nil).cover?(..3)
end

assert('Range#cover? with a Range that excludes an end past the receiver') do
  assert_true (1..4).cover?(1...5)
  assert_false (1..4).cover?(1...6)
  assert_false (1...4).cover?(1...5)
  assert_true (..4).cover?(...5)

  skip unless "".respond_to?(:succ)
  assert_true ("a".."d").cover?("b"..."e")
  assert_true (.."d").cover?("b"..."e")
  assert_false ("a".."d").cover?("b"..."f")
  assert_false ("a"..."d").cover?("b"..."e")
  # answered at "za", not after 26**8 Strings
  assert_false ("a".."z").cover?("a"..."zzzzzzzz")
end

assert('Range#cover? with a Range that has no last value to name') do
  c = Class.new do
    include Comparable
    attr_reader :v
    def initialize(v, error); @v = v; @error = error; end
    def <=>(other); @v <=> other.v; end
    def succ; raise @error; end
  end
  one, four, five = [1, 4, 5].map { |i| c.new(i, TypeError) }
  assert_false (one..four).cover?(one...five)

  one, four, five = [1, 4, 5].map { |i| c.new(i, ArgumentError) }
  assert_raise(ArgumentError) { (one..four).cover?(one...five) }
end

assert('Range#cover? with a Range of bigints') do
  begin
    n = 1 << 70
  rescue RangeError
    skip "no bigint"
  end
  assert_true (1..n).cover?(1...(n + 1))
  assert_false (1..n).cover?(1...(n + 2))
  assert_false (1..4).cover?(1...n)
  [-(1 << 63), -(1 << 31)].each do |min|
    assert_true ((min - 2)..(min - 1)).cover?((min - 2)...min)
  end
end

assert('Range#cover? with a NaN') do
  # `cover?` reads the same comparison `===` does, and an endless range answers
  # a covered range by testing that comparison for the pair it cannot compare,
  # which a NaN now is.
  skip unless Object.const_defined?(:Float)
  nan = Float::NAN

  assert_false (1..2).cover?(nan)
  assert_false (1..).cover?(nan)
  assert_false (..2).cover?(nan)
  assert_false (1..).cover?(nan..)
end

assert('Range#first') do
  assert_equal 10, (10..20).first
  assert_equal [10, 11, 12], (10..20).first(3)
  assert_equal 10, (10..).first
  assert_equal [10, 11, 12], (10..).first(3)
  assert_raise(RangeError) { (..1).first }

  skip unless Object.const_defined?(:Float)
  assert_equal [0, 1, 2], (0..Float::INFINITY).first(3)
end

assert('Range#last') do
  assert_equal 20, (10..20).last
  assert_equal 20, (10...20).last
  assert_raise(RangeError) { (10..).last }
  assert_raise(RangeError) { (10...).last }
  assert_equal [18, 19, 20], (10..20).last(3)
  assert_equal [17, 18, 19], (10...20).last(3)
  # too long to be walked from the begin
  huge = 0x3fffffff
  assert_equal [huge - 1, huge], (-huge..huge).last(2)
  assert_equal [huge - 2, huge - 1], (-huge...huge).last(2)

  skip unless Object.const_defined?(:Float)
  assert_equal [18, 19, 20], (10..20).last(3.0)
  assert_equal [2, 3], (1..3.9).last(2)
  assert_equal [1, 2, 3], (1...3.5).last(5)
end

assert('Range#size') do
  assert_equal 42, (1..42).size
  assert_equal 41, (1...42).size
  assert_nil ('a'..'z').size
  assert_nil ('a'..).size

  assert_nil (1..).size unless Object.const_defined?(:Float)

  skip unless Object.const_defined?(:Float)
  assert_equal 6, (1...6.3).size
  assert_equal 5, (1...6.0).size
  assert_equal Float::INFINITY, (0..Float::INFINITY).size

  assert_equal Float::INFINITY, (1..).size
  assert_equal Float::INFINITY, (1...).size
end

assert('Range#size of an Integer range wider than the inline Integers') do
  # 2**30 is past what a 32-bit word carries inline and 2**62 past a 64-bit
  # one, so one span or the other is outside it wherever this runs. A build
  # too narrow for a value raises at the shift or the product, and that span
  # is left out; the shift count is a variable because a constant one out of
  # range fails the build rather than raising.
  assert_equal 0, (5..1).size
  assert_equal 0, (1...1).size
  [30, 62].each do |k|
    begin
      big = 1 << k
      wide = big * 2 + 1
    rescue RangeError
      next
    end
    assert_equal big + 1, (0..big).size
    assert_equal big, (0...big).size
    assert_equal wide, (-big..big).size
  end

  skip unless Object.const_defined?(:Float)
  begin
    k = 64
    big = 1 << k
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_equal big, (0...big.to_f).size
end

assert('Range#size of an endless range from a big Integer') do
  skip unless Object.const_defined?(:Float)
  shift = 70
  big = begin
    1 << shift
  rescue RangeError
    skip "no Integer here is wider than mrb_int"
  end
  assert_equal Float::INFINITY, (big..).size
  assert_equal Float::INFINITY, (big...).size
end

assert('Range#max') do
  # returns the maximum value in the range when called with no arguments
  assert_equal 10, (1..10).max
  assert_equal 9, (1...10).max
  assert_equal 536870911, (0...2**29).max

  # returns nil when the endpoint is less than the start point
  assert_equal nil, (100..10).max

  # returns nil when the endpoint equals the start point and the range is exclusive
  assert_equal nil, (5...5).max

  # returns the endpoint when the endpoint equals the start point and the range is inclusive
  assert_equal 5, (5..5).max

  # raises RangeError when called on an endless range
  assert_raise(RangeError) { (10..).max }
  assert_raise(RangeError) { (10...).max }

  skip unless Object.const_defined?(:Float)

  # returns the maximum value in the Float range when called with no arguments
  assert_equal 908.1111, (303.20..908.1111).max

  # raises TypeError when called on an exclusive range and a non Integer value
  assert_raise(TypeError) { (303.20...908.1111).max }

  # returns nil when the endpoint is less than the start point in a Float range
  assert_equal nil, (3003.20..908.1111).max
end

assert('Range#max and #min take the ends of the range') do
  assert_equal 3, (..3).max
  assert_equal 2, (...3).max
  assert_equal "c", (.."c").max
  assert_equal "bb", ("a".."bb").max
  assert_equal "b", ("a"..."c").max
  assert_equal nil, ("c".."a").max
  assert_raise(RangeError) { (..."c").max }
  assert_raise(RangeError) { (nil..nil).max }
  assert_raise(RangeError) { (..3).max { |a, b| a <=> b } }

  assert_equal "a", ("a"..).min
  assert_equal nil, ("a"..."a").min
  assert_raise(RangeError) { (..3).min }
  assert_raise(RangeError) { (nil..nil).min }
end

assert('Range#max and #min take the ends of the range with floats') do
  skip unless Object.const_defined?(:Float)
  assert_equal 1.5, (..1.5).max
  assert_equal nil, (3...1.5).max
  assert_raise(TypeError) { (1.0...3).max }
  assert_raise(TypeError) { (...1.5).max }
end

assert('Range#max and #min of ends that cannot be compared any more') do
  c = Class.new do
    attr_accessor :answer
    def <=>(_other) = @answer
  end
  a = c.new
  a.answer = -1
  range = a..c.new
  a.answer = nil
  assert_raise(ArgumentError) { range.max }
  assert_raise(ArgumentError) { range.min }
end

assert('Range#max and #min with a number') do
  assert_equal [5, 4], (1..5).max(2)
  assert_equal [4, 3], (1...5).max(2)
  assert_equal [2, 1], (1..2).max(5)
  assert_equal [], (1..5).max(0)
  assert_equal [], (5..1).max(2)
  assert_equal [3, 2], (..3).max(2)
  assert_equal [], (5...5).max(2)
  assert_equal [5], (5..5).max(2)
  assert_equal ["bb", "ba"], ("a".."bb").max(2)
  assert_equal ["d", "c"], ("a"..."e").max(2)
  assert_equal [1, 2], (1..5).max(2) { |a, b| b <=> a }

  assert_equal [1, 2], (1..5).min(2)
  assert_equal [1, 2], (1..2).min(5)
  assert_equal [], (5..1).min(2)
  assert_equal [1, 2], (1..).min(2)
  assert_equal ["a", "b"], ("a".."e").min(2)
  assert_equal [5, 4], (1..5).min(2) { |a, b| b <=> a }

  assert_raise(ArgumentError) { (1..5).max(-1) }
  assert_raise(ArgumentError) { (1..5).min(-1) }
  assert_raise(TypeError) { (1..5).max("a") }
  assert_raise(RangeError) { (1..).max(2) }
  assert_raise(RangeError) { (..3).max(2) { |a, b| a <=> b } }
  assert_raise(RangeError) { (..3).min(2) }
  assert_raise(RangeError) { (1..).min(2) { |a, b| a <=> b } }
end

assert('Range#max with a number and the least Integer') do
  # the least mrb_int of 32 and of 64 bits; a step below it overflows in a
  # build without mruby-bigint, as the second does where mrb_int has 32
  los = [-0x7fffffff - 1]
  begin
    los << los[0] * 0x10000 * 0x10000
  rescue RangeError
  end
  los.each do |lo|
    assert_equal [lo], (lo..lo).max(2)
    assert_equal [], (lo...lo).max(2)
    assert_equal [lo + 1, lo], (lo..lo + 1).max(3)
  end
end

assert('Range#max and #min with a number and floats') do
  skip unless Object.const_defined?(:Float)
  assert_equal [3, 2], (1..3.5).max(2)
  assert_equal [1, 2], (1..3.5).min(2)
  assert_raise(TypeError) { (1.0..3.0).max(2) }
  assert_raise(TypeError) { (1.0..3.0).min(2) }
end

assert('Range#minmax') do
  assert_equal [1, 3], (1..3).minmax
  assert_equal [1, 2], (1...3).minmax
  assert_equal [nil, nil], (3..1).minmax
  assert_equal ["a", "c"], ("a".."c").minmax
  assert_equal [3, 1], (1..3).minmax { |a, b| b <=> a }
  assert_raise(RangeError) { (1..).minmax { |a, b| b <=> a } }
  # does not walk the range, which would not end
  assert_raise(RangeError) { (1..).minmax }
  assert_raise(RangeError) { (..3).minmax }
end

assert('Range#minmax with floats') do
  skip unless Object.const_defined?(:Float)
  assert_equal [1, 3.5], (1..3.5).minmax
  assert_equal [1.5, 3], (1.5..3).minmax
  assert_raise(TypeError) { (1...3.5).minmax }
end

assert('Range#max given a block') do
  # passes each pair of values in the range to the block
  acc = []
  (1..10).max do |a, b|
    acc << a
    acc << b
    a
  end
  (1..10).each do |value|
    assert_true acc.include?(value)
  end

  # passes each pair of elements to the block in reversed order
  acc = []
  (1..5).max do |a, b|
    acc << [a, b]
    a
  end
  assert_equal [[2, 1], [3, 2], [4, 3], [5, 4]], acc

  # returns the element the block determines to be the maximum
  assert_equal 1, ((1..3).max { |_a, _b| -3 })

  # returns nil when the endpoint is less than the start point
  assert_equal nil, ((100..10).max { |x, y| x <=> y })
  assert_equal nil, ((5...5).max { |x, y| x <=> y })
end

assert('Range#min') do
  # returns the minimum value in the range when called with no arguments
  assert_equal 1, (1..10).min
  assert_equal 1, (1...10).min
  assert_equal 1, (1..).min

  # returns nil when the start point is greater than the endpoint
  assert_equal nil, (100..10).min

  # returns nil when the endpoint equals the start point and the range is exclusive
  assert_equal nil, (5...5).min

  # returns the endpoint when the endpoint equals the start point and the range is inclusive
  assert_equal 5, (5..5).min

  skip unless Object.const_defined?(:Float)

  # returns the minimum value in the Float range when called with no arguments
  assert_equal 303.20, (303.20..908.1111).min
  assert_equal 1, (1.0..).min

  # returns nil when the start point is greater than the endpoint in a Float range
  assert_equal nil, (3003.20..908.1111).min
end

assert('Range#min given a block') do
  # raise when called with a block in endless range
  assert_raise(RangeError) { (1..).min{} }

  # passes each pair of values in the range to the block
  acc = []
  (1..10).min do |a, b|
    acc << a
    acc << b
    a
  end
  (1..10).each do |value|
    assert_true acc.include?(value)
  end

  # passes each pair of elements to the block in reversed order
  acc = []
  (1..5).min do |a, b|
    acc << [a, b]
    a
  end
  assert_equal [[2, 1], [3, 1], [4, 1], [5, 1]], acc

  # returns the element the block determines to be the minimum
  assert_equal 3, ((1..3).min { |_a, _b| -3 })

  # returns nil when the start point is greater than the endpoint
  assert_equal nil, ((100..10).min { |x, y| x <=> y })
  assert_equal nil, ((5...5).min { |x, y| x <=> y })
end

assert('Range#overlap?') do
  assert_false((0..2).overlap?(-2..-1))
  assert_false((0..2).overlap?(-2...0))
  assert_true((0..2).overlap?(-1..0))
  assert_true((0..2).overlap?(1..2))
  assert_true((0..2).overlap?(2..3))
  assert_false((0..2).overlap?(3...4))
  assert_false((0...2).overlap?(2..3))

  assert_true((..0).overlap?(-1..0))
  assert_true((...0).overlap?(-1..0))
  assert_true((..0).overlap?(0..1))
  assert_true((..0).overlap?(..1))
  assert_false((..0).overlap?(1..2))
  assert_false((...0).overlap?(0..1))

  assert_false((0..).overlap?(-2..-1))
  assert_false((0..).overlap?(...0))
  assert_true((0..).overlap?(..0))
  assert_true((0..).overlap?(0..1))
  assert_true((0..).overlap?(1..2))
  assert_true((0..).overlap?(-1..0))
  assert_true((0..).overlap?(1..))

  assert_true((0..).overlap?(-1..0))
  assert_true((0..).overlap?(..0))
  assert_true((0..).overlap?(0..1))
  assert_true((0..).overlap?(1..2))
  assert_true((0..).overlap?(1..))

  assert_raise(TypeError) { (0..).overlap?(1) }
  assert_raise(TypeError) { (0..).overlap?(nil) }
end

assert('Range#step') do
  assert_equal [1, 4, 7, 10], (1..10).step(3).to_a
  assert_equal [1, 4, 7], (1...10).step(3).to_a
  assert_equal [1, 2, 3], (1..3).step.to_a
  assert_equal [10, 7, 4, 1], (10..1).step(-3).to_a
  assert_equal [10, 7, 4], (10...1).step(-3).to_a
  assert_equal [], (1..2).step(-1).to_a
  assert_equal [], (2..1).step(1).to_a
  assert_equal [1, 3, 5], (1..).step(2).first(3)
  assert_equal [1, 4, 7, 10], ((1..10) % 3).to_a

  r = (1..5)
  a = []
  assert_same r, r.step(2) { |i| a << i }
  assert_equal [1, 3, 5], a

  assert_raise(ArgumentError) { (1..2).step(0) }
  assert_raise(TypeError) { (1..2).step("x") }
  assert_raise(ArgumentError) { (..2).step(1) { } }
end

assert('Range#step without a block has a size') do
  assert_equal 4, (1..10).step(3).size
  assert_equal 3, (1...10).step(3).size
  assert_equal 4, (1...11).step(3).size
  assert_equal 4, ((1..10) % 3).size
  assert_equal 4, (10..1).step(-3).size
  assert_equal 3, (10...1).step(-3).size
  assert_equal 0, (1..10).step(-3).size
  assert_equal 0, (1...1).step(3).size
  assert_equal 2, (-2147483647..1).step(2147483647).size
  assert_equal 3, (-5..5).step(4).size
  assert_equal 2, (-4...4).step(4).size
  assert_equal 2, (4...-4).step(-4).size
  # only walking these tells
  assert_nil ("a".."e").step(2).size
  assert_nil ("a".."aaa").step("a").size
end

assert('Range#step without a block has a size with Floats') do
  skip unless Object.const_defined?(:Float)
  assert_equal 3, (1.0..2.0).step(0.5).size
  assert_equal 2, (1.0...2.0).step(0.5).size
  assert_equal 19, (1..10).step(0.5).size
  assert_equal Float::INFINITY, (1..).step(2).size
  assert_equal Float::INFINITY, (1.0..).step(-2).size
  assert_equal 1, (1..10).step(Float::INFINITY).size
  assert_raise(FloatDomainError) { (1..10).step(Float::NAN).size }
end

assert('Range#step of strings and symbols') do
  assert_equal ["a", "c", "e"], ("a".."e").step(2).to_a
  assert_equal ["a", "c"], ("a"..."e").step(2).to_a
  assert_equal ["aa", "ac", "ae"], ("aa".."ae").step(2).to_a
  assert_equal ["a", "c", "e"], ("a"..).step(2).first(3)
  assert_equal [:a, :c, :e], (:a..:e).step(2).to_a
  assert_raise(ArgumentError) { ("a".."e").step(0) { } }
  assert_raise(ArgumentError) { ("a".."e").step(-1) { } }
end

assert('Range#step by addition') do
  # an object that is neither a Numeric nor a String steps by its own +
  c = Class.new do
    include Comparable
    attr_reader :v
    def initialize(v)
      @v = v
    end
    def +(n)
      self.class.new(@v + n)
    end
    def <=>(o)
      @v <=> o.v
    end
  end
  assert_equal [0, 5, 10], (c.new(0)..c.new(10)).step(5).map(&:v)
  assert_equal [0, 5], (c.new(0)...c.new(10)).step(5).map(&:v)
  assert_equal [10, 5, 0], (c.new(10)..c.new(0)).step(-5).map(&:v)
  assert_raise(ArgumentError) { (c.new(0)..c.new(10)).step(0) { } }

  # a String step on a range of strings adds by String#+
  assert_equal ["a", "aa", "aaa"], ("a".."aaa").step("a").to_a
  assert_equal ["a", "aa"], ("a"..."aaa").step("a").to_a
end

assert('Range#step of floats') do
  skip unless Object.const_defined?(:Float)
  # the elements are begin + i * step, and the end itself, as in CRuby
  assert_equal [1.0, 1.5], (1.0...2.0).step(0.5).to_a
  assert_equal [1.0, 2.0, 3.0], (1..3.5).step(1).to_a
  a = (0.0..1.0).step(0.1).to_a
  assert_equal 11, a.size
  assert_equal 0.30000000000000004, a[3]
  assert_equal 1.0, a.last
  assert_equal 10, (0.0...1.0).step(0.1).to_a.size
  assert_equal [2.0, 1.5, 1.0], (2.0..1.0).step(-0.5).to_a
  assert_equal [2.0, 1.5], (2.0...1.0).step(-0.5).to_a
  assert_equal [1.0, 1.5, 2.0], (1.0..).step(0.5).first(3)
  assert_equal [1.0], (1..2).step(Float::INFINITY).to_a
  # an infinite end makes the elements floats, as in CRuby
  assert_equal [1.0, 3.0, 5.0], (1..Float::INFINITY).step(2).first(3)
  assert_raise(ArgumentError) { (1.0..2.0).step(0.0) }
end

assert('Range#bsearch of Integers') do
  r = 0..100
  assert_equal [0, 42, 100, nil], [-5, 42, 100, 101].map {|n| r.bsearch {|x| x >= n } }
  assert_equal [nil, 0, 42, 100, nil], [-5, 0, 42, 100, 101].map {|n| r.bsearch {|x| n <=> x } }
  assert_equal [99, nil], [99, 100].map {|n| (0...100).bsearch {|x| x >= n } }
  assert_equal [-10, -3, 0, 7], [-20, -3, 0, 7].map {|n| (-10..10).bsearch {|x| x >= n } }
  assert_equal [3, nil], [3, 4].map {|n| (3..3).bsearch {|x| x >= n } }
  assert_nil((3...3).bsearch { true })
  assert_nil((5..1).bsearch { true })
  assert_nil r.bsearch { nil }

  # each value is found
  (-3..20).each do |i|
    assert_equal i, (-3..20).bsearch {|x| x >= i }
    assert_equal i, (-3..20).bsearch {|x| i <=> x }
  end

  # an open end
  assert_equal [5, 6, 7, 1000], [0, 6, 7, 1000].map {|n| (5..).bsearch {|x| x >= n } }
  assert_equal 1000, (5..).bsearch {|x| 1000 <=> x }
  assert_nil((5..).bsearch {|x| 1 <=> x })
  assert_equal [5, 4, -1000, nil], [5, 4, -1000, 6].map {|n| (..5).bsearch {|x| x >= n } }
  assert_equal(-1000, (..5).bsearch {|x| -1000 <=> x })
  assert_equal 4, (...5).bsearch {|x| x >= 4 }
  assert_nil((...5).bsearch {|x| x >= 5 })

  # both ends of what mrb_int holds
  max = 0x7fffffff
  begin
    2.times do
      min = -max - 1
      assert_equal [min, -1, 0, 12345, max], [min, -1, 0, 12345, max].map {|n| (min..max).bsearch {|x| x >= n } }
      max = (max * 0x10000 + 0xffff) * 0x10000 + 0xffff
    end
  rescue RangeError
    # 32-bit mrb_int
  end

  # it does not take many calls
  n = 0
  (0..1_000_000).bsearch {|x| n += 1; x >= 777_777 }
  assert_true n <= 21

  assert_raise(TypeError) { r.bsearch { "a" } }
  assert_raise(TypeError) { ("a".."z").bsearch { true } }
  assert_raise(TypeError) { (nil..nil).bsearch { true } }
  assert_kind_of Enumerator, r.bsearch
  assert_nil r.bsearch.size
end

assert('Range#bsearch of Bignums') do
  begin
    big = 1 << 100
  rescue RangeError
    skip "needs mruby-bigint"
  end
  assert_equal big / 3, (0..big).bsearch {|x| x >= big / 3 }
  assert_equal(-big, (-big..big).bsearch {|x| x >= -big })
  assert_equal big, (0..).bsearch {|x| big <=> x }
  assert_equal(-big, (..0).bsearch {|x| x >= -big })
end

assert('Range#bsearch of Floats') do
  skip unless Object.const_defined?(:Float)
  inf = Float::INFINITY
  r = 0.0..100.0
  assert_equal [0.0, 0.1, 42.0, 100.0, nil], [-1, 0.1, 42, 100, 101].map {|n| r.bsearch {|x| x >= n } }
  assert_equal 42.0, r.bsearch {|x| 42 <=> x }
  assert_float 1.4142135623730951, r.bsearch {|x| x * x >= 2 }
  assert_nil((0.0...100.0).bsearch {|x| x >= 100 })
  assert_equal 1.5, (0..100.0).bsearch {|x| x >= 1.5 }
  assert_equal 1.5, (0.0..100).bsearch {|x| x >= 1.5 }
  assert_equal [-2.5, 0.0, 2.5], [-2.5, 0, 2.5].map {|n| (-10.0..10.0).bsearch {|x| x >= n } }
  assert_equal [-inf, -1.5, 1e30, inf], [-inf, -1.5, 1e30, inf].map {|n| (-inf..inf).bsearch {|x| x >= n } }
  assert_equal 1e30, (0.0..).bsearch {|x| x >= 1e30 }
  assert_equal(-1e30, (..0.0).bsearch {|x| x >= -1e30 })
  assert_nil((0.0...inf).bsearch {|x| x >= inf })

  # -0.0 is not among the values
  assert_equal inf, 1 / (-1.0..1.0).bsearch {|x| x >= 0 }
  assert_equal inf, 1 / (-0.0..1.0).bsearch { true }
end

assert('size of an endless Range#step needs no #to_f') do
  skip unless Object.const_defined?(:Float)
  n = Class.new(Numeric) { def <=>(_) 0 end }.new
  assert_equal Float::INFINITY, (n..).step(1).size
end
