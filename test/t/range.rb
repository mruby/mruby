##
# Range ISO Test

assert('Range', '15.2.14') do
  assert_equal Class, Range.class
end

assert('Range#==', '15.2.14.4.1') do
  assert_true (1..10) == (1..10)
  assert_false (1..10) == (1..100)
  assert_false (1..10) == (1..)
  assert_false (1..10) == (..10)

  assert_true (1..) == (1..nil)
  assert_true (1..) == (1..)
  assert_false (1..) == (1...)

  assert_true (..1) == (nil..1)
  assert_true (..1) == (..1)
  assert_false (..1) == (...1)

  skip unless Object.const_defined?(:Float)
  assert_true (1..10) == Range.new(1.0, 10.0)

end

assert('Range#===', '15.2.14.4.2') do
  a = (1..10)
  b = (1..)
  c = (..10)

  assert_true a === 5
  assert_false a === 20
  assert_true b === 20
  assert_false b === 0
  assert_false c === 20
  assert_true c === 0

  # open at both ends, a range has every value
  [1, 'a', nil, Object.new].each do |v|
    assert_true (nil..nil) === v
    assert_true (nil...nil) === v
  end
end

assert('Range#=== asks the value about the end') do
  # begin <= value, then value <= end, so the end need not know the value
  value = Class.new do
    include Comparable
    attr_reader :n
    def initialize(n) = @n = n
    def <=>(other) = other.is_a?(self.class) ? n <=> other.n : -1
  end
  last = Object.new
  def last.<=>(other) = nil

  assert_true (value.new(1)..last) === value.new(2)
  assert_true (value.new(1)...last) === value.new(2)
  assert_false (value.new(1)..last) === value.new(0)
  assert_true (value.new(1)..value.new(3)) === value.new(3)
  assert_false (value.new(1)...value.new(3)) === value.new(3)
  assert_false (value.new(1)..value.new(3)) === value.new(4)
  assert_true (nil..value.new(3)) === value.new(3)
  assert_false (nil...value.new(3)) === value.new(3)
end

assert('Range#=== with an end that answers more than 1') do
  # only the sign of what <=> answers counts
  limit = Class.new(Numeric) do
    def <=>(other) = 3 - other
    def coerce(other) = [other, 3]
  end

  assert_equal [true, true, true, false], [1, 2, 3, 5].map {|n| (nil..limit.new) === n }
  assert_equal [true, true, false, false], [1, 2, 3, 5].map {|n| (nil...limit.new) === n }
  assert_equal [-1, -1, 0, 1], [1, 2, 3, 9].map {|n| n <=> limit.new }

  # the greatest mrb_int of 32 and of 64 bits, too wide to be kept in the
  # value itself; the second overflows where mrb_int has 32 bits and there is
  # no mruby-bigint
  wide = [0x7fffffff]
  begin
    wide << (wide[0] * 0x10000 + 0xffff) * 0x10000 + 0xffff
  rescue RangeError
  end
  wide.each do |n|
    far = Class.new(Numeric) { define_method(:<=>) {|other| n } }
    assert_true (nil..far.new) === 1
  end
end

assert('Range#=== with a NaN') do
  # A NaN stands in no order with either end, so it falls in no range at all.
  # `Range` tests the comparison for the answers that hold and takes anything
  # else for a miss, so this follows from what the comparison itself reports.
  skip unless Object.const_defined?(:Float)
  nan = Float::NAN

  assert_false((1..2) === nan)
  assert_false((1..) === nan)
  assert_false((..2) === nan)
  assert_false((1.0..2.0) === nan)
end

assert('Range#begin', '15.2.14.4.3') do
  assert_equal 1, (1..10).begin
  assert_equal 1, (1..).begin
  assert_nil (..1).begin
end

assert('Range#each of values without succ') do
  assert_raise_with_message(TypeError, "can't iterate from Object") do
    o = Object.new
    def o.<=>(other) = 0
    (o..o).each {}
  end
  assert_raise_with_message(TypeError, "can't iterate from NilClass") { (nil..2).each {} }
end

assert('Range#each', '15.2.14.4.4') do
  a = (1..3)
  b = 0
  a.each {|i| b += i}
  assert_equal 6, b
  c = []
  (1..).each { |i| c << i; break if c.size == 10 }
  assert_equal [1, 2, 3, 4, 5, 6, 7, 8 ,9, 10], c
end

assert('Range#each up to the greatest Integer') do
  # the greatest mrb_int of 32 and of 64 bits; a step past it overflows in a
  # build without mruby-bigint, as the second does where mrb_int has 32
  his = [0x7fffffff]
  begin
    his << (his[0] * 0x10000 + 0xffff) * 0x10000 + 0xffff
  rescue RangeError
  end
  his.each do |hi|
    a = []
    (hi - 1..hi).each { |i| a << i }
    assert_equal [hi - 1, hi], a
    a = []
    (hi..hi).each { |i| a << i }
    (hi...hi).each { |i| a << i }
    (hi..hi - 1).each { |i| a << i }
    assert_equal [hi], a
    assert_equal 0, (0..hi).each { |i| break i }
  end
end

assert('Range#end', '15.2.14.4.5') do
  assert_equal 10, (1..10).end
  assert_nil (1..).end
  assert_equal 10, (..10).end
end

assert('Range#exclude_end?', '15.2.14.4.6') do
  assert_true (1...10).exclude_end?
  assert_false (1..10).exclude_end?
  assert_true (1...).exclude_end?
  assert_false (1..).exclude_end?
  assert_true (...1).exclude_end?
  assert_false (..1).exclude_end?
end

assert('Range#first', '15.2.14.4.7') do
  assert_equal 1, (1..10).first
  assert_equal 1, (1..).first
end

assert('Range#include?', '15.2.14.4.8') do
  assert_true (1..10).include?(10)
  assert_false (1..10).include?(11)
  assert_true (1..).include?(10)
  assert_false (1..).include?(0)
  assert_true (..10).include?(10)
  assert_true (..10).include?(0)

  assert_true (1...10).include?(9)
  assert_false (1...10).include?(10)
  assert_true (1...).include?(10)
  assert_false (1...).include?(0)
  assert_false (...10).include?(10)
  assert_true (...10).include?(0)

  assert_true (nil..nil).include?(1)
  assert_true (nil...nil).member?(1)
end

assert('Range#initialize', '15.2.14.4.9') do
  a = Range.new(1, 10, true)
  b = Range.new(1, 10, false)

  assert_equal (1...10), a
  assert_true a.exclude_end?
  assert_equal (1..10), b
  assert_false b.exclude_end?

  assert_raise(NameError) { (0..1).__send__(:initialize, 1, 3) }

  c = Range.new(1, nil, true)
  d = Range.new(1, nil, false)

  assert_equal (1...nil), c
  assert_true c.exclude_end?
  assert_equal (1..nil), d
  assert_false d.exclude_end?
end

assert('Range with a NaN for an end') do
  # A NaN stands in no order with anything, so a range bounded by one holds
  # nothing and covers nothing. The pair is refused the way a pair that cannot
  # be compared at all is, rather than built and left to answer nothing.
  #
  # One end alone is no pair, and an end left out is nil rather than a number,
  # so an endless or beginless range bounded by a NaN is still a range. CRuby
  # draws the line in the same place.
  skip unless Object.const_defined?(:Float)
  nan = Float::NAN

  assert_raise(ArgumentError) { (nan..2) }
  assert_raise(ArgumentError) { (1..nan) }
  assert_raise(ArgumentError) { (nan..nan) }
  assert_raise(ArgumentError) { (nan...2) }
  assert_raise(ArgumentError) { (1.0..nan) }
  assert_raise(ArgumentError) { Range.new(nan, 2) }

  assert_predicate((nan..).begin, :nan?)
  assert_nil((nan..).end)
  assert_predicate((..nan).end, :nan?)
  assert_nil((..nan).begin)
  assert_equal(1.0, (1.0..2.0).begin)      # an ordinary pair is untouched
end

assert('Range#last', '15.2.14.4.10') do
  assert_equal 10, (1..10).last
  assert_nil (1..).last
end

assert('Range#include? of single characters') do
  assert_true ('a'..'z').include?('b')
  assert_true ('a'..'z').member?('z')
  assert_false ('a'...'z').include?('z')
  assert_false ('a'..'z').include?('bb')
  assert_false ('a'..'z').member?('')
  assert_false ('a'..'z').include?(1)
  assert_true ('a'..'z') === 'bb'
end

assert('Range#member?', '15.2.14.4.11') do
  a = (1..10)
  b = (1..)

  assert_true a.member?(5)
  assert_false a.member?(20)
  assert_true b.member?(20)
  assert_false b.member?(0)
end

assert('Range#to_s', '15.2.14.4.12') do
  assert_equal "0..1", (0..1).to_s
  assert_equal "0...1", (0...1).to_s
  assert_equal "a..b", ("a".."b").to_s
  assert_equal "a...b", ("a"..."b").to_s
  assert_equal "0..", (0..).to_s
  assert_equal "0...", (0...).to_s
  assert_equal "a..", ("a"..).to_s
  assert_equal "a...", ("a"...).to_s
end

assert('Range#inspect', '15.2.14.4.13') do
  assert_equal "0..1", (0..1).inspect
  assert_equal "0...1", (0...1).inspect
  assert_equal "\"a\"..\"b\"", ("a".."b").inspect
  assert_equal "\"a\"...\"b\"", ("a"..."b").inspect
  assert_equal "0..", (0..).inspect
  assert_equal "0...", (0...).inspect
  assert_equal "\"a\"..", ("a"..).inspect
  assert_equal "\"a\"...", ("a"...).inspect
  assert_equal "..1", (..1).inspect
  assert_equal "...1", (...1).inspect
  assert_equal "nil..nil", (nil..nil).inspect
  assert_equal "nil...nil", (nil...nil).inspect
end

assert('Range#eql?', '15.2.14.4.14') do
  assert_true (1..10).eql? (1..10)
  assert_false (1..10).eql? (1..100)
  assert_false (1..10).eql? "1..10"
  assert_true (1..).eql? (1..)
  assert_false (1..).eql? (2..)
  assert_false (1..).eql? "1.."
  skip unless Object.const_defined?(:Float)
  assert_false (1..10).eql? (Range.new(1.0, 10.0))
  assert_false (1..).eql? (Range.new(1.0, nil))
end

assert('Range#initialize_copy', '15.2.14.4.15') do
  assert_raise(NameError) { (0..1).__send__(:initialize_copy, 1..3) }
end

assert('Range#hash', '15.3.1.3.15') do
  assert_kind_of(Integer, (1..10).hash)
  assert_equal (1..10).hash, (1..10).hash
  assert_not_equal (1..10).hash, (1...10).hash
  assert_equal (1..).hash, (1..).hash
  assert_not_equal (1..).hash, (1...).hash
end

assert('Range#dup') do
  r = (1..3).dup
  assert_equal 1, r.begin
  assert_equal 3, r.end
  assert_false r.exclude_end?

  r = ("a"..."z").dup
  assert_equal "a", r.begin
  assert_equal "z", r.end
  assert_true r.exclude_end?

  r = (1..).dup
  assert_equal 1, r.begin
  assert_nil r.end
  assert_false r.exclude_end?
end

assert('Range#to_a') do
  assert_equal([1, 2, 3, 4, 5], (1..5).to_a)
  assert_equal([1, 2, 3, 4], (1...5).to_a)
  assert_raise(RangeError) { (1..).to_a }
end

assert('Range#to_a with a big Integer') do
  shift = 70
  big = begin
    1 << shift
  rescue RangeError
    skip "no Integer here is wider than mrb_int"
  end
  assert_equal([big], (big..big).to_a)
  assert_equal([], (big...big).to_a)
end

assert('Range#to_a from a big Integer to a Float') do
  skip unless Object.const_defined?(:Float)
  shift = 70
  big = begin
    1 << shift
  rescue RangeError
    skip "no Integer here is wider than mrb_int"
  end
  assert_equal([big], (big..big.to_f).to_a)
  assert_equal([], (big..-Float::INFINITY).to_a)
  assert_raise(RangeError) { (big..Float::INFINITY).to_a }
end

assert('Range#to_a with a Float end') do
  skip unless Object.const_defined?(:Float)

  assert_equal([1, 2, 3], (1..3.9).to_a)
  assert_equal([1, 2], (1..2.5).to_a)
  assert_equal([1, 2, 3], (1..3.0).to_a)
  assert_equal([1, 2], (1...3.0).to_a)
  assert_equal([1, 2, 3], (1...3.5).to_a)
  assert_equal([1], (1...1.5).to_a)
  assert_equal([], (1...1.0).to_a)
  assert_equal([], (3..2.5).to_a)
  assert_equal([-3, -2, -1], (-3..-0.5).to_a)
  assert_equal([-3, -2], (-3...-1.5).to_a)
  assert_equal([1, 2], (1..2.5).entries)
  assert_equal(100001, (0..100000.0).to_a.size)
  assert_equal([], (1..-Float::INFINITY).to_a)
  assert_raise(RangeError) { (1..Float::INFINITY).to_a }
  assert_raise(RangeError) { (1..1e19).to_a }
end

assert('Range#to_a with a Float end wider than the significand') do
  skip unless Object.const_defined?(:Float)
  f = 2.0
  f *= 2 while f + 1.0 != f
  f *= 2    # f - 1 rounds back to f here
  begin
    n = f.to_i
    [][n]    # nil for an mrb_int index, RangeError for a big integer
  rescue RangeError
    skip 'no mrb_int here is wider than the significand of an mrb_float'
  end

  assert_equal([], (n...f).to_a)
  assert_equal([n - 1], (n - 1...f).to_a)
end

assert('Range#to_a with a Float end past the largest mrb_int') do
  skip unless Object.const_defined?(:Float)
  half = 1 << 30
  begin
    k = 62
    [][1 << k]    # nil for an mrb_int index, RangeError for a big integer
    half = 1 << k
  rescue RangeError
  end
  max = half - 1 + half
  top = half * 2.0    # max + 1, exact as a Float

  assert_equal([max], (max...top).to_a)
  assert_equal([max - 1, max], (max - 1...top).to_a)
  assert_raise(RangeError) { (0..top).to_a }
end

assert('Range#to_a keeps the Integer objects it makes across minor GCs') do
  # Past the fixnums an Integer is an object of its own, and so is a big
  # integer.  Range#to_a stored each one into the array it had allocated
  # with no write barrier: a minor GC run by one of them left the array old,
  # and the next minor GC freed the elements made after it while the array
  # still held them.  Every element also stayed on the arena until the call
  # returned, which a fixed arena cannot hold past about a hundred of them.
  half = 1 << 30
  begin
    k = 62
    [][1 << k]    # nil for an mrb_int index, RangeError for a big integer
    half = 1 << k
  rescue RangeError
  end
  max = half - 1 + half
  bases = [max - 299]
  begin
    bases << max + 1
  rescue RangeError
  end
  origin = [GC.generational_mode, GC.interval_ratio]
  burn = ->(n) { i = 0; while i < n; s = "ab"; i += 1; end }
  begin
    GC.generational_mode = true
    GC.interval_ratio = 100
    GC.disable
    ballast = Array.new(8192) { |i| s = "b" * 30; s if i % 8 == 0 }
    GC.enable
    bases.each do |base|
      assert_equal Array.new(300) { |i| base + i }, (base..base + 299).to_a
      GC.start
      debt = GC.stat[:debt]
      (base..base + 15).to_a
      n = GC.stat[:debt] - debt
      # a minor GC on each allocation the call makes
      1.upto(n) do |at|
        GC.start
        burn.(-GC.stat[:debt] - at)
        a = (base..base + 15).to_a
        burn.(2048)  # twice the credit GC.interval_ratio = 100 leaves
        assert_equal Array.new(16) { |i| base + i }, a
      end
    end
    assert_equal 8192, ballast.size
  ensure
    GC.enable
    GC.generational_mode, GC.interval_ratio = origin
  end
end

assert('symbol GC keeps the symbols a Range holds') do
  stress
  # A Range is a container like an Array, and its ends are the only holder of
  # these two names; re-interning answers the same symbol only if the sweep
  # left them alone.
  r = "range_symbol_gc_beg".to_sym.."range_symbol_gc_end".to_sym
  GC.start
  i = 0
  while i < 6000
    "range-symbol-gc-filler-#{i}".to_sym
    i += 1
  end
  GC.start
  assert_true r.begin.equal?("range_symbol_gc_beg".to_sym)
  assert_true r.end.equal?("range_symbol_gc_end".to_sym)
end
