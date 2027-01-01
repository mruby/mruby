##
# Random Test

assert("Random.new") do
  r1 = Random.new(123)
  r2 = Random.new(123)
  r3 = Random.new(124)
  assert_equal(r1.rand, r2.rand)
  assert_not_equal(r1.rand, r3.rand)
end

assert("Random.new without a seed") do
  r1 = Random.new
  r2 = Random.new
  assert_not_equal(Array.new(4) { r1.rand(1 << 30) }, Array.new(4) { r2.rand(1 << 30) })
end

assert("Random.new with a seed of more than 32 bits") do
  shift = 32
  high = begin
    1 << shift
  rescue RangeError
    skip "no Integer here is wider than 32 bits"
  end
  assert_not_equal Random.new(1).rand(1 << 30), Random.new(1 + high).rand(1 << 30)
  assert_equal Random.new(1 + high).rand(1 << 30), Random.new(1 + high).rand(1 << 30)
end

assert("Random.new with a big Integer seed keeps its sign") do
  shift = 100
  big = begin
    1 << shift
  rescue RangeError
    skip "requires mruby-bigint"
  end
  assert_not_equal Random.new(big).rand(1 << 30), Random.new(-big).rand(1 << 30)
  assert_equal Random.new(-big).rand(1 << 30), Random.new(-big).rand(1 << 30)
end

assert("Random.new with a Float seed") do
  skip unless Object.const_defined?(:Float)
  assert_equal Random.new(1).rand(1 << 30), Random.new(1.5).rand(1 << 30)
end

assert("Random.new and Kernel#rand with a Float that is not finite") do
  skip unless Object.const_defined?(:Float)
  assert_raise(FloatDomainError) { Random.new(Float::NAN) }
  assert_raise(FloatDomainError) { Random.new(Float::INFINITY) }
  assert_raise(FloatDomainError) { rand(Float::NAN) }
  assert_raise(FloatDomainError) { rand(Float::INFINITY) }
end

assert("Random#initialize refuses a frozen receiver") do
  r = Random.new(1).freeze
  assert_raise(FrozenError) { r.__send__(:initialize, 2) }
  assert_raise(FrozenError) { r.__send__(:initialize) }
end

assert("Kernel#srand") do
  # Kernel#rand with no argument yields a Float in [0, 1); without float
  # support it falls back to an integer in [0, 100), where distinct seeds can
  # collide on their first draw.
  skip unless Object.const_defined?(:Float)
  srand(234)
  r1 = rand
  srand(234)
  r2 = rand
  srand(235)
  r3 = rand
  assert_equal(r1, r2)
  assert_not_equal(r1, r3)
end

assert("Random.srand") do
  Random.srand(345)
  r1 = rand
  srand(345)
  r2 = Random.rand
  Random.srand(346)
  r3 = rand
  assert_equal(r1, r2)
  assert_not_equal(r1, r3)
end

assert("Random#bytes") do
  r = Random.new(10)
  num = 11
  a = r.bytes(num)
  assert_kind_of String, a
  assert_equal num, a.bytesize
  b = r.bytes(num)
  assert_kind_of String, b
  assert_equal num, b.bytesize
  assert_not_equal a, b
  b = r.bytes(num / 2)
  assert_equal num / 2, b.bytesize
end

assert("Random#bytes gives bytes, not characters") do
  # 200 bytes of this seed have UTF-8 characters of several bytes in them
  [Random.new(10).bytes(200), Random.bytes(200)].each do |s|
    assert_equal 200, s.size
    assert_equal 12, s[0, 12].bytesize
    assert_equal "ASCII-8BIT", s.encoding.to_s if s.respond_to?(:encoding)
  end
end

assert("return class of Kernel#rand") do
  assert_kind_of(Integer, rand(3))
  assert_kind_of(Integer, rand(1.5))
  skip unless Object.const_defined?(:Float)
  assert_kind_of(Float, rand)
  assert_kind_of(Float, rand(0.5))
end

assert("Kernel#rand and Random#rand with nil") do
  srand(5)
  expected = [rand, rand(10)]
  srand(5)
  assert_equal expected, [rand(nil), rand(10)]
  assert_raise(ArgumentError) { Random.rand(nil) }
  assert_raise(ArgumentError) { Random.new(5).rand(nil) }
end

assert("Array#shuffle") do
  orig = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
  ary = orig.dup
  shuffled = ary.shuffle
  assert_equal(orig, ary)
  assert_not_equal(ary, shuffled)
  assert_equal(orig, shuffled.sort)
end

assert('Array#shuffle!') do
  assert_raise(FrozenError) { [].freeze.shuffle! }
  assert_raise(FrozenError) { [1].freeze.shuffle! }

  orig = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
  ary = orig.dup
  assert_same(ary, ary.shuffle!)
  assert_not_equal(orig, ary)
  assert_equal(orig, ary.sort)
end

assert("Array#shuffle(random)") do
  assert_raise(TypeError) do
    # this will cause an exception due to the wrong argument
    [1, 2].shuffle(random: "Not a Random instance")
  end

  # verify that the same seed causes the same results
  ary = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
  shuffled1 = ary.shuffle(random: Random.new(345))
  shuffled2 = ary.shuffle(random: Random.new(345))
  shuffled3 = ary.shuffle(random: Random.new(346))
  assert_equal(shuffled1, shuffled2)
  assert_not_equal(shuffled1, shuffled3)
end

assert('Array#shuffle!(random)') do
  assert_raise(TypeError) do
    # this will cause an exception due to the wrong argument
    [1, 2].shuffle!(random: "Not a Random instance")
  end

  # verify that the same seed causes the same results
  ary1 = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
  ary1.shuffle!(random: Random.new(345))
  ary2 = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
  ary2.shuffle!(random: Random.new(345))
  ary3 = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
  ary3.shuffle!(random: Random.new(346))
  assert_equal(ary1, ary2)
  assert_not_equal(ary1, ary3)
end

assert('Array#sample') do
  100.times do
    assert_include([0, 1, 2], [2, 1, 0].sample)
    [2, 1, 0].sample(2).each { |sample| assert_include([0, 1, 2], sample) }
    h = {}
    (1..10).to_a.sample(7).each do |sample|
      assert_not_include(h, sample)
      h[sample] = true
    end
  end

  # few, many and all of the elements
  ary = (0...100).to_a
  [3, 9, 10, 50, 99, 100, 200].each do |n|
    picks = {}
    ary.sample(n).each { |x| picks[x] = true if ary.include?(x) }
    assert_equal([n, 100].min, picks.size)
  end
  assert_equal((0...100).to_a, ary)
  assert_not_equal(ary, ary.sample(100))

  # each pick can be any element
  picks = {}
  500.times { picks[[1, 2, 3].sample(2)] = true }
  assert_equal([[1, 2], [1, 3], [2, 1], [2, 3], [3, 1], [3, 2]], picks.keys.sort)

  assert_nil([].sample)
  assert_equal([], [].sample(1))
  assert_equal([], [2, 1].sample(0))
  assert_raise(TypeError) { [2, 1].sample(true) }
  assert_raise(ArgumentError) { [2, 1].sample(-1) }
end

assert('Array#sample(random)') do
  assert_raise(TypeError) do
    # this will cause an exception due to the wrong argument
    [1, 2].sample(2, random: "Not a Random instance")
  end

  # verify that the same seed causes the same results
  ary = (1..10).to_a
  srand(15)
  samples1 = ary.sample(4)
  samples2 = ary.sample(4, random: Random.new(15))
  samples3 = ary.sample(4, random: Random.new(16))
  assert_equal(samples1, samples2)
  assert_not_equal(samples1, samples3)
end

assert("Kernel#rand()") do
  # The no-argument and Float-range forms only exist with float support.
  skip unless Object.const_defined?(:Float)
  100.times {
    assert_include(0.0..1.0, rand)
    assert_include(0...100, rand(0...100))
    assert_include(0...100, rand(100))
  }

  assert_equal(rand(0...0), nil)
  assert_equal(rand(0.0...0), nil)
  assert_equal(rand(0...0.0), nil)
  assert_equal(rand(0.0...0.0), nil)
  assert_equal(rand(1..0), nil)
end

assert("Random#rand with big Integer ranges") do
  shift = 100
  big = begin
    1 << shift
  rescue RangeError
    skip
  end
  r = Random.new(1)
  10.times do
    value = r.rand(1..big)
    assert_kind_of Integer, value
    assert_true 1 <= value && value <= big
  end
  assert_equal big, r.rand(big..big)
  assert_raise(ArgumentError) { r.rand(big...big) }
  assert_nil rand(big...big)
end

assert("Random#rand draws evenly from a range of big Integers") do
  shift = 62
  unit, max = begin
    [1 << shift, (1 << shift) * 3]
  rescue RangeError
    skip "requires mruby-bigint"
  end
  # a third is expected; half came out when the draw was only reduced
  r = Random.new(1)
  n = 3000
  count = 0
  n.times { count += 1 if r.rand(0...max) < unit }
  assert_true (900..1100).include?(count), count.to_s
end

# Errno::EDOM needs mruby-errno; without it the error has the number only
def assert_rand_domain_error(msg, &block)
  e = begin
    block.call
    nil
  rescue StandardError => e
    e
  end
  name = Object.const_defined?(:Errno) ? "Errno::EDOM" : "RuntimeError"
  assert_equal name, e.class.to_s, msg
end

assert("rand with a range that has no beginning or no end") do
  r = Random.new(1)
  [(1..), (1...), (nil..1), (nil..nil), (nil.."a"), ("a"..)].each do |range|
    assert_rand_domain_error(range.inspect) { rand(range) }
    assert_rand_domain_error(range.inspect) { Random.rand(range) }
    assert_rand_domain_error(range.inspect) { r.rand(range) }
  end
end

assert("Random#rand with a Float limit that is not finite") do
  skip unless Object.const_defined?(:Float)
  r = Random.new(1)
  [Float::INFINITY, -Float::INFINITY, Float::NAN].each do |max|
    assert_rand_domain_error(max.inspect) { Random.rand(max) }
    assert_rand_domain_error(max.inspect) { r.rand(max) }
  end
end

assert("Random#rand with a range wider than a Float holds") do
  skip unless Object.const_defined?(:Float)
  max = 1.0
  max *= 2 while (max * 2).finite?
  r = Random.new(1)
  ary = Array.new(50) { r.rand(-max..max) }
  assert_true ary.all? { |f| -max <= f && f <= max }
  assert_true ary.any? { |f| f < 0 }
  assert_true ary.any? { |f| f > 0 }
end

assert("Random#rand with a Float range does not answer its excluded end") do
  skip unless Object.const_defined?(:Float)
  # no Float lies between 1.0 and e, so half of the draws round up to e
  d = 1.0
  d /= 2 while 1.0 + d / 2 != 1.0
  e = 1.0 + d
  r = Random.new(1)
  assert_true Array.new(50) { r.rand(1.0...e) }.all? { |f| f == 1.0 }
  ary = Array.new(50) { r.rand(1.0..e) }
  assert_true ary.include?(1.0)
  assert_true ary.include?(e)
end

assert("Random#rand with a range from a big Integer to a Float") do
  skip unless Object.const_defined?(:Float)
  shift = 70
  big = begin
    1 << shift
  rescue RangeError
    skip
  end
  r = Random.new(1)
  f = r.rand(big..big * 2.0)
  assert_kind_of Float, f
  assert_true big.to_f <= f && f <= big * 2.0
  f = r.rand(0.5..big)
  assert_kind_of Float, f
  assert_true 0.5 <= f && f <= big.to_f
end

assert("Random#rand with an infinite range") do
  skip unless Object.const_defined?(:Float)
  r = Random.new(1)
  [-Float::INFINITY..Float::INFINITY, 0.0..Float::INFINITY].each do |range|
    # Errno::EDOM needs mruby-errno
    refused = begin
      r.rand(range)
      false
    rescue StandardError
      true
    end
    assert_true refused, range.inspect
  end
  message = begin
    r.rand(0.0..Float::INFINITY)
  rescue StandardError => e
    e.message
  end
  assert_not_include message, " - "     # the message of Errno::EDOM, once
end

assert("Kernel#rand integer range overflow") do
  # Width-independent guard behaviour for reversed/empty/single ranges.
  assert_equal(5, rand(5..5))   # single-element inclusive range
  assert_nil(rand(5...5))       # empty exclusive range
  assert_nil(rand(10..3))       # reversed inclusive range
  assert_nil(rand(10...3))      # reversed exclusive range
  100.times { assert_include(3..7, rand(3..7)) }

  # Wide fixnum ranges whose span exceeds the mrb_int range only exist on
  # 64-bit mrb_int builds. Such bounds used to overflow `end - begin` in C
  # (UndefinedBehaviorSanitizer signed-integer-overflow), found via a
  # minimized mruby_fuzzer testcase. On 32-bit mrb_int (or when bigint
  # promotes the bounds) these take a different path, so probe for the bounds
  # themselves and skip where they are out of reach. The probe asks what the
  # bounds are rather than what `rand` returns for them: the regression answers
  # `nil` for the wide range too, so a `rand` guard would read that as "path
  # absent" and skip the assertions written to catch it.
  # The shift width comes from a variable because `1 << 62` written out is
  # constant folded, and the fold fails while this file is compiled on
  # MRB_INT32 without bigint, dropping every test in it.
  shift = 62
  hi = nil
  wide = begin
    hi = (1 << shift) + (1 << (shift - 1))  # RangeError where mrb_int is 32 bits and bigint is absent
    [][hi]                                  # nil for an mrb_int index, RangeError for a big integer
    true
  rescue RangeError
    false
  end
  if wide
    lo = -hi
    # reversed wide range -> nil; old code overflowed `end - begin`.
    assert_nil(rand(hi..lo))
    assert_nil(rand(hi...lo))
    # valid wide range -> in-range Integer; old code overflowed and wrongly
    # returned nil instead of a uniform value.
    100.times do
      v = rand(lo..hi)
      assert_kind_of(Integer, v)
      assert_true(lo <= v && v <= hi)
    end
  end
end

assert("Kernel#rand with a Float limit that stands for no Integer") do
  # The limit is truncated toward zero, so a Float no `mrb_int` holds spells no
  # limit at all and is out of range rather than whatever the C cast makes of
  # it: the cast turned `rand(Float::INFINITY)` into a draw from an arbitrary
  # limit, one per CPU.
  skip unless Object.const_defined?(:Float)
  assert_raise(RangeError) { rand(Float::INFINITY) }
  assert_raise(RangeError) { rand(-Float::INFINITY) }
  assert_raise(RangeError) { rand(Float::NAN) }

  # a limit a Float does stand for is still truncated toward zero
  srand(234)
  10.times do
    v = rand(5.9)
    assert_kind_of(Integer, v)
    assert_true(0 <= v && v < 5)
  end
end

assert("Random#rand with a Float limit") do
  skip unless Object.const_defined?(:Float)
  [Random, Random.new(1)].each do |r|
    # a limit whose integer part is 0 or 1 is not truncated to it
    [0.25, 1.0, 1.5, 1.0e30].each do |max|
      a = Array.new(50) { r.rand(max) }
      assert_true a.all? { |v| Float === v && 0.0 <= v && v < max }
      assert_true a.any? { |v| max / 2 < v }
    end
    # zero is no limit
    [0.0, -0.0].each { |max| assert_true (0.0...1.0).include?(r.rand(max)) }
  end
end

assert("Random#rand with a negative limit") do
  # Random.rand and Random#rand reject a negative limit, as CRuby does;
  # Kernel#rand draws from its absolute value instead.
  assert_raise(ArgumentError) { Random.new(1).rand(-5) }
  assert_raise(ArgumentError) { Random.rand(-5) }
  assert_raise(ArgumentError) { Random.new(1).rand(-1) }
  if Object.const_defined?(:Float)
    assert_raise(ArgumentError) { Random.rand(-5.5) }
    assert_raise(ArgumentError) { Random.new(1).rand(-0.5) }
  end

  srand(234)
  100.times do
    v = rand(-5)
    assert_kind_of(Integer, v)
    assert_true(0 <= v && v < 5)
  end
end

assert("Random#rand with a limit of zero or an empty range") do
  # Kernel#rand takes zero as no limit, and answers nil for an empty range
  [Random, Random.new(1)].each do |r|
    [0, 5...5, 5..4, 5...4].each do |max|
      assert_raise(ArgumentError) { r.rand(max) }
    end
    assert_equal 5, r.rand(5..5)
  end
  assert_nil rand(5...5)
  assert_nil rand(5..4)
end

assert("Random#rand with an empty Float range") do
  skip unless Object.const_defined?(:Float)
  [Random, Random.new(1)].each do |r|
    [1.5...1.5, 1.5..0.5, 1.5...0.5, 2..1.5].each do |range|
      assert_raise(ArgumentError) { r.rand(range) }
    end
    # an inclusive range of one value is not empty
    assert_equal 1.5, r.rand(1.5..1.5)
  end
  assert_nil rand(1.5...1.5)
  assert_equal 1.5, rand(1.5..1.5)
end

assert("Random#rand with a negative big integer limit") do
  k = 100
  big = begin
    1 << k  # a variable shift, so the file still compiles without bigint
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_raise(ArgumentError) { Random.new(1).rand(-big) }
  assert_raise(ArgumentError) { Random.rand(-big) }
  10.times do
    v = rand(-big)
    assert_true(0 <= v && v < big)
  end
end

assert("Random#rand with a limit above 2**32") do
  k = 40
  big = begin
    1 << k  # raises RangeError where Integer is 32-bit and there is no bigint
  rescue RangeError
    skip "requires 64-bit Integer or bigint"
  end
  r = Random.new(42)
  draws = Array.new(200) { r.rand(big) }
  # a 32-bit draw could never exceed 2**32 - 1
  assert_true(draws.any? { |v| v > 0xffffffff })
  assert_true(draws.all? { |v| 0 <= v && v < big })
  assert_true(Array.new(200) { rand(-big) }.any? { |v| v > 0xffffffff })
end
