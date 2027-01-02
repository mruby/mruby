##
# Numeric(Ext) Test

assert('Integer#div') do
  assert_equal 52, 365.div(7)
end

assert('Float#div') do
  skip unless Object.const_defined?(:Float)
  assert_float 52, 365.2425.div(7)
  assert_equal(-3, 7.5.div(-2.5))
  assert_equal(-3, 6.5.div(-3))
  assert_equal(-1, -0.5.div(1))
  assert_equal 5, 2.5.div(0.5)
  assert_raise(ZeroDivisionError) { 1.5.div(0) }
  assert_raise(ZeroDivisionError) { 1.5.div(0.0) }
  assert_raise(FloatDomainError) { 1.5.div(Float::NAN) }
end

assert('Integer#div with a Float') do
  skip unless Object.const_defined?(:Float)
  assert_equal 2, 7.div(2.5)
  assert_equal(-3, 7.div(-2.5))
  assert_equal 14, 7.div(0.5)
  assert_equal 10, 1.div(0.1)
  assert_equal 0, 7.div(Float::INFINITY)
  assert_raise(ZeroDivisionError) { 7.div(0.0) }
  begin
    assert_equal 4722366482869645213696, (2**70).div(0.25)
  rescue RangeError
    skip
  end
end

assert('Float#remainder') do
  skip unless Object.const_defined?(:Float)
  assert_equal 1.5, 5.5.remainder(2.0)
  assert_equal(-1.5, -5.5.remainder(2.0))
  assert_equal 1.5, 5.5.remainder(-2.0)
  # 2**65 / 3.0 is not exact, so truncating the quotient lost the remainder
  assert_equal 2.0, (2.0**65).remainder(3.0)
  assert_equal(-2.0, (-2.0**65).remainder(3.0))
  assert_equal 4.0, (2.0**65).remainder(-7.0)
end

assert('Float#next_float and Float#prev_float') do
  skip unless Object.const_defined?(:Float)
  inf = Float::INFINITY
  max = Float::MAX
  eps = Float::EPSILON

  assert_equal 1.0 + eps, 1.0.next_float
  assert_equal 1.0 - eps / 2, 1.0.prev_float
  assert_equal(-1.0 + eps / 2, -1.0.next_float)
  assert_equal(-1.0 - eps, -1.0.prev_float)

  # the smallest Float above 0.0, from either zero
  tiny = 0.0.next_float
  assert_true tiny > 0.0
  assert_equal 0.0, tiny / 2
  assert_equal tiny, -0.0.next_float
  assert_equal(-tiny, 0.0.prev_float)
  assert_equal inf, 1 / tiny.prev_float
  assert_equal(-inf, 1 / (-tiny).next_float)

  assert_equal inf, max.next_float
  assert_equal inf, inf.next_float
  assert_equal max, inf.prev_float
  assert_equal(-max, (-inf).next_float)
  assert_equal(-inf, (-max).prev_float)
  assert_equal(-inf, (-inf).prev_float)
  assert_true Float::NAN.next_float.nan?
  assert_true Float::NAN.prev_float.nan?
end

assert('Integer#pred') do
  assert_equal 4, 5.pred
  assert_equal(-1, 0.pred)
  assert_equal(-2, -1.pred)
end

assert('Integer#zero?') do
  assert_equal true, 0.zero?
  assert_equal false, 1.zero?
end

assert('Integer#nonzero?') do
  assert_equal nil, 0.nonzero?
  assert_equal 1000, 1000.nonzero?
end

assert('Integer#pow') do
  assert_equal(8, 2.pow(3))
  assert_equal(-8, (-2).pow(3))
  assert_equal(361, 9.pow(1024,1000))
end

assert('Integer#pow(e, m) takes the sign of m') do
  assert_equal(2, (-7).pow(3, 5))
  assert_equal(4, (-7).pow(2, 5))
  assert_equal(-3, (-7).pow(3, -5))
  assert_equal(-2, 7.pow(3, -5))
  assert_equal(0, (-5).pow(3, 5))

  # the smallest mrb_int, whose magnitude does not fit in one
  min = -(1 << (1.size * 8 - 2)) * 2
  begin
    1 << (1.size * 8)   # probe: a value past mrb_int needs mruby-bigint
  rescue RangeError
    assert_raise(RangeError) { 2.pow(1, min) }
  else
    assert_equal(min + 2, 2.pow(1, min))
    assert_equal(min + 243, 3.pow(5, min))
    assert_equal(-27, (-3).pow(3, min))
    assert_equal(min + 5, (min * -4 + 5).pow(1, min))
  end
end

assert('Integer#gcd') do
  assert_equal(1, 2.gcd(3))
  assert_equal(5, 10.gcd(15))
  assert_equal(6, 24.gcd(18))
  assert_equal(7, 7.gcd(0))
  assert_equal(7, 0.gcd(7))
  assert_equal(0, 0.gcd(0))
  assert_equal(5, (-10).gcd(15))
  assert_equal(5, 10.gcd(-15))
  assert_equal(5, (-10).gcd(-15))

  # gcd(MRB_INT_MIN, MRB_INT_MIN) is |MRB_INT_MIN|, one past the type; master
  # raised RangeError instead of returning the bigint.
  begin
    min = -(1 << (1.size * 8 - 1))
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_equal(1 << (1.size * 8 - 1), min.gcd(min))
  assert_equal(1 << (1.size * 8 - 1), min.gcd(0))
end

assert('Integer#lcm') do
  assert_equal(6, 2.lcm(3))
  assert_equal(30, 10.lcm(15))
  assert_equal(72, 24.lcm(18))
  assert_equal(0, 7.lcm(0))
  assert_equal(0, 0.lcm(7))
  assert_equal(0, 0.lcm(0))
  assert_equal(30, (-10).lcm(15))
  assert_equal(30, 10.lcm(-15))
  assert_equal(30, (-10).lcm(-15))

  # A product past the mrb_int range is the lcm as a bigint, not an error;
  # master raised RangeError from the fixnum path. m is half the width, so
  # m+1 and m-1 are fixnums whose product m*m-1 overflows whatever the build's
  # integer width; they are coprime, so that product is their lcm.
  begin
    1 << (1.size * 8)   # probe: a value past mrb_int needs mruby-bigint
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  m = 1 << (1.size * 4)
  assert_equal(m * m - 1, (m + 1).lcm(m - 1))
  min = -(1 << (1.size * 8 - 1))
  assert_equal(1 << (1.size * 8 - 1), min.lcm(1))
end

assert('Integer#gcdlcm') do
  assert_equal([6, 36], 12.gcdlcm(18))
  assert_equal([2, 12], -4.gcdlcm(6))
  assert_equal([5, 0], 0.gcdlcm(5))
  assert_raise(TypeError) { 3.gcdlcm(nil) }
end

assert('Integer#ceildiv') do
  assert_equal(0, 0.ceildiv(3))
  assert_equal(1, 1.ceildiv(3))
  assert_equal(1, 3.ceildiv(3))
  assert_equal(2, 4.ceildiv(3))

  assert_equal(-1, 4.ceildiv(-3))
  assert_equal(-1, -4.ceildiv(3))
  assert_equal(2, -4.ceildiv(-3))

  if Object.const_defined?(:Float)
    assert_equal(3, 3.ceildiv(1.2))
  end
  if Object.const_defined?(:Rational)
    assert_equal(3, 3.ceildiv(6/5r))
  end

#  assert_equal(10, (10**100-11).ceildiv(10**99-1))
#  assert_equal(11, (10**100-9).ceildiv(10**99-1))
  assert_equal(8, 2.pow(3))
  assert_equal(-8, (-2).pow(3))
#  assert_equal(361, 9.pow(1024,1000))
end

assert('Integer#even?') do
  assert_true(0.even?)
  assert_true(2.even?)
  assert_true(-2.even?)
  assert_false(1.even?)
  assert_false(-1.even?)

  # assert_true((10**100).even?)
  # assert_true((-10**100).even?)
  # assert_false((10**100+1).even?)
  # assert_false((-10**100-1).even?)
end

assert('Integer#odd?') do
  assert_false(0.odd?)
  assert_false(2.odd?)
  assert_false(-2.odd?)
  assert_true(1.odd?)
  assert_true(-1.odd?)

  # assert_false((10**100).odd?)
  # assert_false((-10**100).odd?)
  # assert_true((10**100+1).odd?)
  # assert_true((-10**100-1).odd?)
end

assert('Integer#digits') do
  assert_equal([5, 4, 3, 2, 1], 12345.digits)
  assert_equal([4, 6, 6, 0, 5], 12345.digits(7))
  assert_equal([45, 23, 1],     12345.digits(100))
  assert_equal([0], 0.digits)
  assert_raise(ArgumentError) { (-1).digits }
  assert_raise(ArgumentError) { 1.digits(1) }
  assert_raise(ArgumentError) { 1.digits(-10) }
  assert_raise(TypeError) { 1.digits("10") }
end

assert('Integer#digits with Bigint') do
  begin
    big = 1 << 100
  rescue RangeError
    skip 'requires mruby-bigint'
  end

  assert_raise(ArgumentError) { (-big).digits }
  assert_raise(ArgumentError) { big.digits(1) }
  assert_raise(ArgumentError) { big.digits(-2) }
  assert_raise(TypeError) { big.digits("10") }

  # a base that is a big integer itself
  assert_equal [10], 10.digits(big)
  assert_equal [0], 0.digits(big)
  assert_equal [0, 1], big.digits(big)
  assert_equal [big - 1], (big - 1).digits(big)
  assert_equal [7, big - 1, 0, 3], (3 * big**3 + (big - 1) * big + 7).digits(big)
  assert_raise(ArgumentError) { 10.digits(-big) }
  assert_raise(ArgumentError) { -10.digits(big) }
  assert_raise(ArgumentError) { (-big).digits(big) }

  # Power-of-2 bases (2, 4, 8, 16, 256, 65536, and 2**32 when in mrb_int range)
  reconstruct = lambda do |ds, base|
    acc = 0
    i = ds.length - 1
    while i >= 0
      acc = acc * base + ds[i]
      i -= 1
    end
    acc
  end

  samples = [
    1 << 100,
    (1 << 100) - 1,
    10**30,
    10**30 + 1234567890123456789,
    (1 << 300) + (1 << 150) + 42,
  ]
  bases = [2, 3, 7, 8, 10, 16, 36, 100, 256, 1000, 65535, 65536, 65537, 100000]
  if 1.size >= 8
    bases.concat([0xffffffff, 1 << 32, (1 << 32) + 7, 1 << 40, (1 << 40) + 13])
  end

  samples.each do |n|
    bases.each do |b|
      ds = n.digits(b)
      assert_true(ds.length > 0 && ds[-1] > 0)
      assert_true(ds.all? { |d| d >= 0 && d < b })
      assert_equal(n, reconstruct.call(ds, b))
    end
  end

  # Verify exact digits against to_s
  str_digits = lambda do |str, b|
    out = []
    i = str.size - 1
    while i >= 0
      out << str[i].to_i(b)
      i -= 1
    end
    out
  end
  n = (1 << 200) + 98765432109876543210
  assert_equal(str_digits.call(n.to_s(10), 10), n.digits(10))
  assert_equal(str_digits.call(n.to_s(2), 2), n.digits(2))
  assert_equal(str_digits.call(n.to_s(16), 16), n.digits(16))
end

assert('Integer#[] with a length or a range') do
  n = 0b11010010
  assert_equal 0b101, n[4, 3]
  assert_equal 0b101, n[4..6]
  assert_equal 0b01, n[4...6]
  assert_equal 0b1101, n[4, 100]
  assert_equal 0b1101, n[4..]
  assert_equal [0, 0, 1], [n[4, 0], n[4...4], n[4..4]]
  assert_equal 0, n[100, 4]

  # a negative length, or an end before the beginning, is no limit
  assert_equal 0b1101, n[4, -1]
  assert_equal 0b1101, n[4..2]

  # there are only zeros below position 0
  assert_equal 0b1000, n[-2, 4]
  assert_equal 0b1000, n[-2..1]
  assert_equal 0, n[..0]
  assert_equal 0, n[...1]
  assert_equal 0, n[..-1]
  assert_raise(ArgumentError) { n[..1] }

  m = -6   # ...11111010
  assert_equal 0b101, m[1, 3]
  assert_equal 0b101, m[1..3]
  assert_equal(-3, m[1..])
  assert_equal 0b11, m[100, 2]
  bits = 1.size * 8
  assert_equal 1 << (bits - 3), (-1 << (bits - 3))[0, bits - 2]

  # lengths and positions at both ends of mrb_int
  half = 1 << (bits - 2)
  max = half - 1 + half
  min = -max - 1
  assert_equal [1, 1, 2], [1[0..max], 1[0, max], 1[-1..max]]
  assert_equal [0, 0, 0], [0[-1...max], 0[min, 1], 0[min..min]]
  assert_equal [0, 0, 0, 0], [1[min, 1], 1[min, max], 1[min..min], 1[min...0]]
  assert_equal 2, max[-1, 2]
  assert_raise(ArgumentError) { m[..100] }
  assert_raise(ArgumentError) { m[..max] }
  assert_raise(ArgumentError) { m[nil..nil] }

  assert_raise(TypeError) { 1[0, nil] }
  assert_raise(TypeError) { 1["0", 1] }
  assert_raise(TypeError) { 1["a".."b"] }

  begin
    1 << bits   # probe: a value past mrb_int needs mruby-bigint
  rescue RangeError
    assert_raise(RangeError) { m[1, 100] }
  else
    assert_equal((1 << 100) - 3, m[1, 100])
    big = 0b101 << 100
    assert_equal 0b101, big[100, 3]
    assert_equal 0b01, big[100..101]
    assert_equal big, big[0, 200]
    assert_equal 0b1011, (-big)[100, 4]
    assert_equal 0, n[1 << 100, 2]
    assert_equal 0b1101, n[4, 1 << 100]
    assert_equal [0, 0], [n[-(1 << 100), 2], n[-(1 << 100)..-(1 << 99)]]
    assert_equal [0, 0], [n[-(1 << 100), 1 << 99], n[-(1 << 100)...0]]
    assert_raise(ArgumentError) { (1 - (1 << 100))[...1] }
    assert_equal 0b1101, n[4..(1 << 100)]
    assert_equal 0, big[..99]
    assert_equal 0, (-1 << 100)[...100]
    assert_equal 0, (-1 << 200_000)[...200_000]
    assert_raise(ArgumentError) { big[..100] }
    assert_raise(ArgumentError) { (-1 << 100)[..100] }
    assert_raise(ArgumentError) { m[..(1 << 100)] }
  end
end

assert('Integer.sqrt of what is not an Integer') do
  assert_raise(TypeError) { Integer.sqrt(nil) }
  assert_raise(TypeError) { Integer.sqrt("4") }
end

assert('Integer.sqrt of a Float') do
  skip unless Object.const_defined?(:Float)
  assert_equal 2, Integer.sqrt(4.9)
  assert_equal 0, Integer.sqrt(-0.5)
  assert_raise(ArgumentError) { Integer.sqrt(-1.0) }
  assert_raise(FloatDomainError) { Integer.sqrt(Float::NAN) }
end

assert('Integer#pow(e, m) with a negative e') do
  assert_raise(RangeError) { 10.pow(-3, 7) }
  assert_raise(RangeError) { 10.pow(-3, -7) }
end

assert('Integer.sqrt') do
  assert_equal(4, Integer.sqrt(16))
  assert_equal(10, Integer.sqrt(100))
  assert_equal(85, Integer.sqrt(7244))

  # MRB_INT_MAX, built from two halves so no step passes it. The first
  # Babylonian guess (n + 1) / 2 overflowed there and the answer came back
  # negative.
  half = 1 << (1.size * 8 - 2)
  max = half - 1 + half
  r = Integer.sqrt(max)
  assert_true(r > 0 && r <= max / r && r + 1 > max / (r + 1))
end

assert('Integer#bit_length') do
  # zero
  assert_equal 0, 0.bit_length

  # positives
  assert_equal 1, 1.bit_length
  assert_equal 2, 2.bit_length
  assert_equal 2, 3.bit_length
  assert_equal 3, 4.bit_length
  assert_equal 3, 5.bit_length

  # negatives (use ~n semantics)
  assert_equal 0, (-1).bit_length
  assert_equal 1, (-2).bit_length
  assert_equal 2, (-3).bit_length
  assert_equal 2, (-4).bit_length
  assert_equal 3, (-5).bit_length

  # bigint cases when mruby-bigint is enabled
  begin
    1 << (1.size * 8)   # probe: a value past mrb_int needs mruby-bigint
  rescue RangeError
    # mruby-bigint is not enabled
  else
    [62, 63, 64, 128, 1000].each do |k|
      p = 1 << k
      assert_equal k, (p - 1).bit_length
      assert_equal k + 1, p.bit_length
      assert_equal k + 1, (p + 1).bit_length
      assert_equal k, (-(p - 1)).bit_length
      assert_equal k, (-p).bit_length
      assert_equal k + 1, (-(p + 1)).bit_length
    end
  end
end

assert('Integer#[] with a Float that is not finite') do
  skip unless Object.const_defined?(:Float)
  assert_raise(FloatDomainError) { 1[Float::NAN] }
  assert_raise(FloatDomainError) { 1[Float::INFINITY] }
  assert_raise(FloatDomainError) { 1[Float::INFINITY, 1] }
  assert_raise(FloatDomainError) { 1[1, -Float::INFINITY] }
end

assert('Integer#[]') do
  n = 0b1010
  assert_equal [0, 1, 0, 1, 0], [n[0], n[1], n[2], n[3], n[4]]
  assert_equal 0, n[100]
  assert_equal 0, n[-1]
  assert_equal 0, 0[0]

  # a negative integer is a two's complement of unlimited width
  m = -6   # ...11111010
  assert_equal [0, 1, 0, 1, 1], [m[0], m[1], m[2], m[3], m[4]]
  assert_equal 1, m[100]
  assert_equal 0, m[-1]
  assert_equal 1, (-1)[0]

  # the highest bits of mrb_int
  bits = 1.size * 8
  assert_equal 1, (1 << (bits - 2))[bits - 2]
  assert_equal 0, (1 << (bits - 2))[bits - 1]
  assert_equal 0, (-1 << (bits - 2))[bits - 3]
  assert_equal 1, (-1 << (bits - 2))[bits - 2]
  assert_equal 1, (-1 << (bits - 2))[bits - 1]
  assert_equal 1, (-1 << (bits - 2))[bits]

  assert_raise(TypeError) { 1["0"] }
  assert_raise(TypeError) { 1[nil] }
  assert_raise(ArgumentError) { 1[] }
  assert_raise(ArgumentError) { 1[0, 1, 2] }

  if Object.const_defined?(:Float)
    assert_equal 1, 5[0.9]
    assert_equal 0, 5[1.9]
  end

  # bigint cases when mruby-bigint is enabled
  begin
    1 << bits   # probe: a value past mrb_int needs mruby-bigint
  rescue RangeError
    # mruby-bigint is not enabled
  else
    [62, 63, 64, 128, 1000].each do |k|
      p = 1 << k
      assert_equal 1, p[k]
      assert_equal 0, p[k - 1]
      assert_equal 0, p[k + 1]
      assert_equal 0, p[0]
      assert_equal 0, p[-1]
      assert_equal 1, (p - 1)[k - 1]
      assert_equal 0, (p - 1)[k]
      assert_equal 1, (p + 1)[0]
      # -p is ...1110000: zeros below k, ones from k up
      assert_equal 0, (-p)[k - 1]
      assert_equal 1, (-p)[k]
      assert_equal 1, (-p)[k + 1]
      assert_equal 1, (-p - 1)[k - 1]
      assert_equal 0, (-p - 1)[k]
      assert_equal 1, (-p - 1)[k + 1]
    end
    # a position past mrb_int
    big = 1 << 100
    assert_equal 0, 5[big]
    assert_equal 1, (-5)[big]
    assert_equal 0, 5[-big]
    assert_equal 0, (-5)[-big]
    assert_equal 0, big[big]
    assert_equal 1, (-big)[big]
    assert_equal 0, (-big)[-big]
  end
end

assert 'Integer#allbits?, Integer#anybits? and Integer#nobits?' do
  [
    # mask, all, any, no bits of 0b0110
    [0b0110, true, true, false],
    [0b0010, true, true, false],
    [0b0011, false, true, false],
    [0b1001, false, false, true],
    [0, true, false, true],
    [-1, false, true, false],
  ].each do |mask, all, any, no|
    assert_equal all, 6.allbits?(mask), mask.to_s
    assert_equal any, 6.anybits?(mask), mask.to_s
    assert_equal no, 6.nobits?(mask), mask.to_s
  end
  assert_true((-1).allbits?(5))

  %i[allbits? anybits? nobits?].each do |m|
    assert_raise(TypeError) { 6.__send__(m, nil) }
    assert_raise(TypeError) { 6.__send__(m, "2") }
  end
end

assert 'Integer#allbits?, Integer#anybits? and Integer#nobits? with a big Integer' do
  shift = 100
  big = begin
    1 << shift
  rescue RangeError
    nil
  end
  skip unless big
  assert_true (big + 6).allbits?(big + 2)
  assert_false big.allbits?(big + 2)
  assert_true (big + 6).allbits?(6)
  assert_false 6.allbits?(big + 6)
  assert_true (-1).allbits?(big)
  assert_true 6.anybits?(big + 2)
  assert_false big.anybits?(6)
  assert_true big.nobits?(6)
  assert_false 6.nobits?(big + 2)
end

assert 'Integer#allbits?, Integer#anybits? and Integer#nobits? with a Float' do
  skip unless Object.const_defined?(:Float)
  assert_true 6.allbits?(2.0)
  assert_true 6.allbits?(2.9)
  assert_true 6.anybits?(3.0)
  assert_true 6.nobits?(1.5)
  %i[allbits? anybits? nobits?].each do |m|
    assert_raise(FloatDomainError) { 6.__send__(m, Float::INFINITY) }
    assert_raise(FloatDomainError) { 6.__send__(m, Float::NAN) }
  end
end
