assert 'Bigint basic' do
  n = 1<<65
  assert_equal 36893488147419103232, n
end

assert 'Bigint ==' do
  n = 1<<64

  # A Bigint receiver used to be read as a plain `mrb_int`, so `==` compared
  # the low bits of the magnitude instead of the number itself.
  assert_false n == 0
  assert_false n + 5 == 5
  assert_false n - 1 == -1
  assert_false(-(n + 5) == 5)
  assert_false (1<<160) + 5 == 5
  assert_false (1<<192) + 5 == 5
  assert_false n.zero?
  assert_false [n].include?(0)

  assert_true n == 1<<64
  assert_false n == 1<<65
  assert_false n == -n
  assert_false 5 == n + 5

  assert_false n == 'x'
  assert_false n == nil

  if Object.const_defined?(:Float)
    assert_true (1<<70) == (2.0**70)
    assert_false (1<<70) == (2.0**71)

    # A Float argument used to be compared by rounding the big integer to a
    # Float, so every neighbour within half an ULP answered equal.
    assert_false (1<<70) + 1 == (2.0**70)
    assert_false (1<<70) - 1 == (2.0**70)
    assert_false(-((1<<70) + 1) == (-2.0**70))
    assert_true(-(1<<70) == (-2.0**70))

    # Infinity and NaN reach the same comparison and have no integer part.
    assert_false (1<<70) == (1.0/0.0)
    assert_false (1<<70) == (-1.0/0.0)
    assert_false (1<<70) == (0.0/0.0)

    # A Float whose integer part an `mrb_int` holds, zero included, is carried
    # over as one rather than built into a big integer.
    assert_false (1<<70) == 0.0
    assert_false (1<<70) == -0.0
    assert_false (1<<70) == 0.5
    assert_false (1<<70) == 1.5
    assert_false(-(1<<70) == -0.5)

    # ...and every one of them written the other way round. `Float#==` had no
    # arm for a big integer, so it fell through to false and the two
    # directions disagreed about an equal pair.
    assert_true (2.0**70) == (1<<70)
    assert_false (2.0**71) == (1<<70)
    assert_true(-2.0**70 == -(1<<70))
    assert_false (2.0**70) == (1<<70) + 1
    assert_false (2.0**70) == (1<<70) - 1
    assert_false(-2.0**70 == -((1<<70) + 1))
    assert_false (1.0/0.0) == (1<<70)
    assert_false (0.0/0.0) == (1<<70)
    assert_false 0.5 == (1<<70)
  end
end

assert 'Bigint eql?' do
  n = 1<<70

  assert_true n.eql?(1<<70)
  assert_false n.eql?(1<<71)
  assert_false n.eql?(0)
  assert_false n.eql?(-n)

  assert_false n.eql?('x')
  assert_false n.eql?(nil)

  # `eql?` compares class as well as value, so an equal Float is not eql? to a
  # big integer even though `==` holds between the two.
  if Object.const_defined?(:Float)
    assert_false n.eql?(2.0**70)
    assert_true n == (2.0**70)
    assert_false (2.0**70).eql?(n)
    assert_true (2.0**70) == n
  end
end

assert 'Bigint <=>' do
  n = 1<<70

  assert_equal 0, n <=> (1<<70)
  assert_equal(-1, n <=> (1<<71))
  assert_equal 1, n <=> 0
  assert_equal(-1, 0 <=> n)

  assert_nil n <=> 'x'
  assert_nil n <=> nil

  # `cmpnum()` used to round the big integer to a Float before comparing it
  # against one, which collapsed a whole neighbourhood onto the same answer.
  if Object.const_defined?(:Float)
    assert_equal 0, n <=> (2.0**70)
    assert_equal 1, n + 1 <=> (2.0**70)
    assert_equal(-1, n - 1 <=> (2.0**70))
    assert_equal 0, (2.0**70) <=> n
    assert_equal(-1, (2.0**70) <=> n + 1)
    assert_equal 1, (2.0**70) <=> n - 1

    assert_true n + 1 > (2.0**70)
    assert_true (2.0**70) < n + 1
    assert_true n - 1 < (2.0**70)
    assert_true (2.0**70) > n - 1

    assert_equal(-1, n <=> (1.0/0.0))
    assert_equal 1, n <=> (-1.0/0.0)
    assert_nil n <=> (0.0/0.0)
    assert_nil (0.0/0.0) <=> n

    # A Float with no integer part of its own is compared the same way.
    assert_equal 1, n <=> 0.0
    assert_equal 1, n <=> 0.5
    assert_equal 1, n <=> -0.5
    assert_equal(-1, -n <=> 0.5)
    assert_equal(-1, 0.5 <=> n)
    assert_equal 1, 0.5 <=> -n
  end
end

assert 'Bigint plus or minus -2**31' do
  # -2**31 fits a limb as a magnitude but not as a negated 32-bit mrb_int
  big = 2**40
  assert_equal 1097364144128, big + -2147483648
  assert_equal 1101659111424, big - -2147483648
  assert_equal(-1097364144128, -big - -2147483648)
end

assert 'Bigint normalizes the smallest Integer' do
  # An Integer's negative range is one wider than its positive one: where
  # mrb_int is 64 bits the smallest Integer is -(2**63), and it cannot stay a
  # big integer, since the same value built out of fixnums alone has to be
  # indistinguishable from it. The exponent that is not this build's is asked
  # too, where both spellings already share one representation, two fixnums on
  # a 64 bit build and two big integers on a 32 bit one, and the rows hold for
  # that reason.
  [31, 63].each do |e|
    from_bigint = -(2 ** e)
    from_fixnum = -(2 ** e - 1) - 1

    assert_equal from_fixnum, from_bigint
    assert_true from_bigint.eql?(from_fixnum)
    assert_true from_fixnum.eql?(from_bigint)
    assert_equal from_fixnum.hash, from_bigint.hash
  end
end

assert 'Bigint +' do
  n = 1<<65
  assert_equal 36893488147419103232, n + 0
  assert_equal 36893488147419104229, n + 997
  assert_equal 36893488147419102235, n + -997
  assert_equal(-36893488147419102235, -n + 997)
  assert_equal(-36893488147419104229, -n + -997)
  assert_equal 73786976294838206464, n + n
  assert_equal 0, n + -n
  assert_equal 0, -n + n
  assert_equal(-73786976294838206464, -n + -n)
  assert_equal 36893488147419104229, 997 + n
  assert_equal 36893488147419102235, -997 + n
end

assert 'Bigint -' do
  n = 1<<65
  assert_equal 36893488147419103232, n - 0
  assert_equal 36893488147419102235, n - 997
  assert_equal 36893488147419104229, n - -997
  assert_equal(-36893488147419104229, -n - 997)
  assert_equal(-36893488147419102235, -n - -997)
  assert_equal 0, n - n
  assert_equal(-36893488147419104229, -997 - n)
  assert_equal(-36893488147419102235, 997 - n)
  assert_equal(-36893488147419104229, -997 - n)
end

assert 'Bigint -/+ keeps the sign when a small operand grows the magnitude' do
  # A magnitude that is all ones up to a limb boundary carries into a new limb
  # when 1 is added. Doing that to a negative value used to flip the sign, so
  # -(2**64 - 1) - 1 answered +2**64 instead of -2**64.
  n = (1 << 64) - 1
  assert_equal(-18446744073709551616, -n - 1)
  assert_equal(-18446744073709551616, -n + -1)
  assert_equal(-18446744073709551620, -n - 5)
  assert_equal 18446744073709551616, n + 1
  m = (1 << 128) - 1
  assert_equal(-340282366920938463463374607431768211456, -m - 1)
  assert_equal 340282366920938463463374607431768211456, m + 1
  assert_equal(-n, (-n - 7) + 7)
  assert_equal n, (n + 7) - 7
end

assert 'Bigint * where Toom-3 evaluates a negative value at -1' do
  # Toom-3 splits an operand into thirds x2, x1, x0 and multiplies at -1 by
  # x0 - x1 + x2, negated when x1 outweighs the other two. The negation lost
  # its carry where limbs are 16 bits wide (MRB_NO_MPZ64BIT), so products
  # like this one came out wrong. N is a multiple of 96, so that with limbs
  # of either width a third falls at N/3 and the operands are past the Toom-3
  # threshold; the middle third of `a` is all ones, which makes the value at
  # -1 negative. `a` is a sum of powers of two, so the product needs no
  # multiplication to check.
  n = 3840
  a = (1 << (n - 1)) + (1 << (2 * n / 3)) - (1 << (n / 3))
  b = ((7 ** 1400) & ((1 << n) - 1)) | (1 << (n - 1))
  times_a = ->(v) { (v << (n - 1)) + (v << (2 * n / 3)) - (v << (n / 3)) }
  assert_equal times_a.(b), a * b
  assert_equal times_a.(b), b * a
  assert_equal times_a.(a), a * a
  assert_equal(-times_a.(b), -a * b)
end

assert 'Bigint *' do
  n = 1<<65
  assert_equal 0, n * 0
  assert_equal 36782807682976845922304, n * 997
  assert_equal(-36782807682976845922304, n * -997)
  assert_equal 36782807682976845922304, 997 * n
  assert_equal(-36782807682976845922304, -997 * n)
  assert_equal 1361129467683753853853498429727072845824, n * n
  assert_equal(-1361129467683753853853498429727072845824, -n * n)
  assert_equal(-1361129467683753853853498429727072845824, n * -n)
  assert_equal 1361129467683753853853498429727072845824, -n * -n

  # Test multiplication commutativity for large numbers with different limb counts
  # This test specifically targets the bug where operands with different
  # limb counts would produce different results based on order
  a = (2**512) - 1      # 16 limbs
  b = 26815615859885194199148049996411692254958731641184786755447122887443528060147093953603748596333806855380063716372972101707507765623893139892867298012168194  # 17 limbs
  assert_equal(a * b, b * a)
end

assert 'Bigint /' do
  n = 1<<65
  assert_equal 37004501652376231, n / 997
  assert_equal(-37004501652376232, n / -997)
  assert_equal(-37004501652376232, -n / 997)
  assert_equal 0, 997 / n
  assert_equal 2, 73786976294838206464 / n
  assert_equal 1, n / n
  assert_equal(-1, -n / n)
  assert_equal(-1, n / -n)
  assert_equal 1, -n / -n
end

assert 'Bigint mod' do
  n = 1<<65
  assert_equal 925, n % 997
  assert_equal(-72, n % -997)
  assert_equal 72, -n % 997
  assert_equal(-925, -n % -997)
  assert_equal 0, n % n
  assert_equal 997, 997 % n
  assert_equal 36893488147419102235, -997 % n
  assert_equal(-36893488147419102235, 997 % -n)
  assert_equal(-997, -997 % -n)
  assert_equal 18446744073709551616, (n / 2) % n
end

assert 'Integer#div by a Bigint' do
  n = 1<<65
  assert_equal 0, 7.div(n)
  assert_equal(-1, (-7).div(n))
  assert_equal(-1, 7.div(-n))
  assert_equal 0, 0.div(n)
end

assert 'Bigint mod with a Float' do
  skip unless Object.const_defined?(:Float)
  n = 1<<65
  assert_equal 2.0, n % 3.0
  assert_equal(-1.0, n % -3.0)
  assert_equal 1.0, -n % 3.0
  assert_equal(-2.0, -n % -3.0)
  assert_equal Float::INFINITY, -n % Float::INFINITY
  assert_raise(ZeroDivisionError) { n % 0.0 }
end

assert 'Integer#remainder by a Bigint' do
  n = 1<<65
  assert_equal 7, 7.remainder(n)
  assert_equal(-7, (-7).remainder(n))
  assert_equal 7, 7.remainder(-n)
  assert_equal 0, 0.remainder(n)
  assert_equal 9007199254740993, 9007199254740993.remainder(n)
  assert_kind_of Integer, 7.remainder(n)
end

assert 'Bigint divmod' do
  n = 1<<65
  assert_equal [37004501652376231, 925], n.divmod(997)
  assert_equal [-37004501652376232, -72], n.divmod(-997)
  assert_equal [-37004501652376232, 72], (-n).divmod(997)
  assert_equal [37004501652376231, -925], (-n).divmod(-997)
  assert_equal [1, 0], n.divmod(n)
  assert_equal [0, 997], 997.divmod(n)
  assert_equal [-1, 36893488147419102235], (-997).divmod(n)
  assert_equal [-1, -36893488147419102235], 997.divmod(-n)
  assert_equal [0, -997], (-997).divmod(-n)
  # the smallest fixnum of either width over -1, promoted as by `/`
  assert_equal [1<<63, 0], (-(1<<63)).divmod(-1)
  assert_equal [1<<31, 0], (-(1<<31)).divmod(-1)
  assert_equal [0, 18446744073709551616], (n / 2).divmod(n)
end

assert 'Integer#to_f of a Bigint rounds to nearest' do
  skip unless Object.const_defined?(:Float)
  # The digits were added into a Float one at a time, so a partial sum could
  # round before the digits below it were added: with a 53-bit mantissa,
  # 2**96 + 2**43 + 1 came out as 2**96 instead of 2**96 + 2**44.
  mant = 1
  mant += 1 until 2.0**mant + 1 == 2.0**mant
  base = 2**96
  ulp = 2**(97 - mant)
  half = ulp / 2
  assert_equal base + ulp, (base + half + 1).to_f.to_i
  assert_equal(-(base + ulp), (-(base + half + 1)).to_f.to_i)
  assert_equal base, (base + half - 1).to_f.to_i
  # a tie goes to the even mantissa
  assert_equal base, (base + half).to_f.to_i
  assert_equal base + 2 * ulp, (base + ulp + half).to_f.to_i
  assert_equal Float::INFINITY, (2**2000 + 1).to_f
  assert_equal(-Float::INFINITY, (-(2**2000)).to_f)
  assert_equal Float::INFINITY, (2**3000).to_f

  # Boundary at Float::MAX_EXP: 2**MAX_EXP - 2**(MAX_EXP - MANT_DIG - 1)
  # is an exact halfway tie above Float::MAX (odd mantissa) and rounds to Inf,
  # while 1 less rounds to Float::MAX.
  max_exp = Float::MAX_EXP
  half_top = 2**(max_exp - Float::MANT_DIG - 1)
  boundary = 2**max_exp - half_top
  assert_equal Float::INFINITY, boundary.to_f
  assert_equal(-Float::INFINITY, (-boundary).to_f)
  assert_equal Float::MAX, (boundary - 1).to_f
  assert_equal(-Float::MAX, (-(boundary - 1)).to_f)
  assert_equal Float::INFINITY, (2**max_exp).to_f
  assert_equal(-Float::INFINITY, (-(2**max_exp)).to_f)

  # Sticky bit below mantissa window: both in low bits of start limb (rem > 0)
  # and in lower limbs, plus the shift % 32 == 0 boundary (rem == 0).
  wide = 2**(Float::MANT_DIG + 63) # bits = MANT_DIG + 64, shift = 62, rem = 30
  wide_ulp = 2**64
  wide_half = 2**63
  assert_equal wide, (wide + wide_half).to_f.to_i
  assert_equal wide + wide_ulp, (wide + wide_half + 1).to_f.to_i
  assert_equal wide + wide_ulp, (wide + wide_half + 2**31).to_f.to_i
  assert_equal wide + wide_ulp, (wide + wide_half + 2**61).to_f.to_i
  # shift % 32 == 0 boundary (bits = MANT_DIG + 2 + 64 -> shift = 64, rem = 0)
  w32 = 2**(Float::MANT_DIG + 1 + 64)
  w32_ulp = 2**66
  w32_half = 2**65
  assert_equal w32, (w32 + w32_half).to_f.to_i
  assert_equal w32 + w32_ulp, (w32 + w32_half + 1).to_f.to_i
end

assert 'Integer#fdiv with a Bigint too big for a Float' do
  skip unless Object.const_defined?(:Float)
  # Both operands were converted to Float first, so a Bigint past the largest
  # Float became Infinity: Infinity / Infinity is NaN, and a finite Integer
  # divided by Infinity is 0.0.
  big = 2**1100
  assert_equal 1024.0, big.fdiv(2**1090)
  assert_equal(-1024.0, (-big).fdiv(2**1090))
  assert_equal(-1024.0, big.fdiv(-(2**1090)))
  assert_equal 1.5, (3 * big).fdiv(2 * big)
  assert_equal 1024.0 + 2.0**-42, (big + 2**1048).fdiv(2**1090)
  assert_equal 10.0, (10**400).fdiv(10**399)
  assert_equal 10.0 / 3, (10**400).fdiv(3 * 10**399)
  assert_equal 2.0**990, (2**1030).fdiv(2**40)
  assert_equal 2.0**990, (2**1030).fdiv(2.0**40)
  assert_equal 5 * 2.0**-1030, 5.fdiv(2**1030)
  assert_equal(-5 * 2.0**-1030, 5.fdiv(-(2**1030)))
  assert_equal(-Float::INFINITY, 1 / 0.fdiv(-big))
  assert_equal Float::INFINITY, 1 / big.fdiv(Float::INFINITY)
  assert_equal(-Float::INFINITY, 1 / big.fdiv(-Float::INFINITY))
  assert_true big.fdiv(Float::NAN).nan?
  assert_raise(ZeroDivisionError) { big.fdiv(0) }
  # 1 + 1 / (2**m - 2) is just above the halfway point between 1.0 and the
  # next Float, so a remainder must not be rounded as a tie.
  m = Float::MANT_DIG
  assert_equal 1.0 + Float::EPSILON, ((2**m - 1) * 2**12).fdiv((2**m - 2) * 2**12)
  assert_equal 1.0 + Float::EPSILON, ((2**m - 1) * 2**2000).fdiv((2**m - 2) * 2**2000)
end

assert 'Float#divmod with a quotient past fixnum' do
  skip unless Object.const_defined?(:Float)
  q, r = (2.0**65).divmod(3.0)
  assert_kind_of Integer, q
  assert_equal (2.0**65 / 3.0).floor, q
  assert_equal 2.0, r
  q, r = (2**65).divmod(3.0)
  assert_kind_of Integer, q
  assert_equal 2.0, r
  assert_raise(FloatDomainError) { Float::INFINITY.divmod(2.0) }
end

assert 'Bigint &' do
  n = 1<<65
  assert_equal 0, n & 0
  assert_equal 0, 0 & n
  assert_equal 0, n & 1
  assert_equal 1, (n + 3) & 1
  assert_equal 2, (n + 3) & 2
  assert_equal 3, (n + 3) & 3
  assert_equal n, n & n
  assert_equal 36893488147419103232, n & -1
  assert_equal 36893488147419103232, -1 & n

  # A negative value meets the mask as its two's complement: the small-mask
  # fast path read the magnitude's low limb instead, and the conversion back
  # from a two's complement lost its carry where the result is exactly
  # -(2**(limb bits * limbs)), answering 0.
  assert_equal 16, -(2**128 + 1) & 16
  assert_equal 23, -(2**64 + 9) & 31
  assert_equal 0, -(2**64) & 255
  assert_equal(-(2**128), -(2**127 - 2) & -(2**128 - 1))
end

assert 'Bigint |' do
  n = 1<<65
  assert_equal 36893488147419103232, n | 0
  assert_equal 36893488147419103232, 0 | n
  assert_equal 36893488147419103233, n | 1
  assert_equal 36893488147419103233, 1 | n
  assert_equal 36893488147419103235, n | 3
  assert_equal 36893488147419103232, n | n
  assert_equal(-1, n | -1)
end

assert 'Bigint ^' do
  n = 1<<65
  assert_equal 36893488147419103232, n ^ 0
  assert_equal 36893488147419103233, n ^ 1
  assert_equal 36893488147419103235, 3 ^ n
  assert_equal 0, n ^ n
  assert_equal(-36893488147419103233, n ^ -1)
  assert_equal(-36893488147419103231, -n ^ 1)

  # The carry lost in the conversion back from a two's complement, as in the
  # Bigint & block above.
  assert_equal(-(2**128), (2**128 - 5) ^ -5)
end

assert 'Bigint ~' do
  n = 1<<64
  assert_equal(-18446744073709551617, ~n)
  assert_equal(-18446744073709551616, ~(n - 1))
  assert_equal(-1267650600228229401496703205377, ~(1<<100))
  assert_equal 18446744073709551615, ~(-n)
  assert_equal 18446744073709551616, ~(-n - 1)
  assert_equal n, ~~n
end

assert 'Bigint >> rounds a negative number toward minus infinity' do
  n = 1<<64
  assert_equal(-9223372036854775808, -n >> 1)
  assert_equal(-9223372036854775809, (-n - 1) >> 1)
  assert_equal(-1, -n >> 64)
  assert_equal(-2, (-n - 1) >> 64)
  assert_equal(-2, (-n + 1) >> 63)
  assert_equal(-1, -n >> 65)
  assert_equal(-1, -n >> 100)
  assert_equal(-295147905179352825857, (-(1<<70) - 3) >> 2)
  assert_equal(-295147905179352825857, (-(1<<70) - 3) << -2)
  assert_equal 295147905179352825856, ((1<<70) + 3) >> 2
end

assert 'A shift by a Bigint count moves every bit out' do
  n = 1<<65
  assert_equal 0, 5 >> n
  assert_equal(-1, -5 >> n)
  assert_equal 0, n >> n
  assert_equal(-1, -n >> n)
  assert_equal 0, 5 << -n
  assert_equal(-1, -5 << -n)
  assert_equal 0, 0 << n
  assert_raise(RangeError) { 5 << n }
  # a Bignum count that an mrb_int can hold is not wider than one
  assert_equal 4, 8 << BigintTest.unnormalized(-1)
  assert_equal 4, 8 >> BigintTest.unnormalized(1)
  assert_equal 16, 8 << BigintTest.unnormalized(1)
  assert_equal 0, BigintTest.unnormalized(0) << n
  assert_equal 0, BigintTest.unnormalized(0) >> -n
end

assert 'Bigint size counts the bytes of the magnitude' do
  skip unless 1.respond_to?(:size)
  w = 1.size  # a fixnum's, which a Bignum never answers less than
  assert_equal 9, (2**64).size
  assert_equal 9, (-(2**64)).size
  assert_equal [w, 8].max, (2**64 - 1).size
  assert_equal 13, (2**100).size
  assert_equal 10, (256**10 - 1).size
  assert_equal 20, (256**20 - 1).size
  assert_equal w, BigintTest.unnormalized(7).size
  assert_equal w, BigintTest.unnormalized(0).size
end

assert 'Bigint to_s' do
  n = 1197857166996989179607278372168909873645893814254642585755536286462800958278984531968
  assert_equal n, "11978_571669_96989179607278372168909873645893814254642585755536286462800958278984531968".to_i
  assert_equal(-n, "-11978_571669_96989179607278372168909873645893814254642585755536286462800958278984531968".to_i)
  n = 0x1197857166996989179607278372168909873645893814254642585755536286462800958278984531968
  assert_equal n, "1197857166996989179607278372168909873645893814254642585755536286462800958278984531968".to_i(16)
  n = 10 ** 20
  assert_equal "100000000000000000000", n.to_s
end

assert 'Bigint pow' do
  n = 18446744073709551616
  assert_equal n, 2 ** 64
  assert_equal n, 1 << 64
  assert_equal 2, n >> 63

  n = 1<<65
  assert_equal n, n ** 1
  assert_equal 1, n ** 0

  # `**` compares by value and passes either way; the result must also be
  # demoted to a fixnum Integer, or `eql?` and `hash` disagree with it.
  one = n ** 0
  assert_true one.eql?(1)
  assert_true 1.eql?(one)
  assert_equal 1.hash, one.hash
  h = {}
  200.times { |i| h[i] = i }
  assert_equal 1, h[one]
  assert_equal 1361129467683753853853498429727072845824, n ** 2
  # assert_equal 193128586, n.pow(n, 1234567890)
  # assert_equal(-1041439304, n.pow(n, -1234567890))
end

assert 'Bigint Integer#pow(e, m) - Montgomery path' do
  # Regression: mpz_powm_montgomery() failed to pre-reduce base mod n,
  # producing wrong results when base >= n. Also trim() must restore
  # the canonical sn=0 when sz becomes 0, otherwise an inconsistent
  # zero bignum (sn!=0, sz=0) propagates through the squaring loop.
  m = (2**40) + 1
  assert_equal 1, (2**160).pow(2, m)
  assert_equal 1, (2**320).pow(2, m)
  assert_equal 8, ((2**160) + 1).pow(3, m)
  m2 = (2**100) + 3
  assert_equal (3**500) % m2, (3**500).pow(1, m2)
  assert_equal ((5**300) ** 7) % m2, (5**300).pow(7, m2)
end

assert 'Bigint Integer#remainder large operand' do
  # Regression: mpz_mod's Barrett path didn't enforce its precondition
  # x < 2^(2*bits(m)), so it silently truncated high limbs when x was
  # much larger than m^2, producing the wrong remainder. Integer#%
  # took the udiv path and worked, but Integer#remainder went through
  # mpz_mod and was broken.
  m = (2**100) + 3
  assert_equal (3**500) % m, (3**500).remainder(m)
  assert_equal (5**500) % ((2**150) + 1), (5**500).remainder((2**150) + 1)
  assert_equal (2**400) % ((2**130) + 1), (2**400).remainder((2**130) + 1)
  # The precondition is in bits: a modulus whose top limb holds few bits
  # let x pass a limb-count bound while still being past 2^(2*bits(m)).
  m = (10**30) + 7
  x = 7**90
  assert_equal x % m, x.remainder(m)
  assert_equal(-(x % m), (-x).remainder(m))
  assert_equal x % m, x.pow(1, m)
  assert_equal (x % m).pow(5, m), x.pow(5, m)
end

assert 'Bigint Barrett reduction with a modulus near a power of two' do
  # Barrett leaves x - q3*m below 3m and recovers it modulo a power of
  # two; 2^(bits(m)+1) is too small for that once m passes 2/3 of
  # 2^bits(m).  m is even so that pow takes Barrett, not Montgomery.
  m = 2692385342303581121715657560162688559353896
  e = 2636694112147897610634825765964664103373605
  r = 323246457632324592119281372143493075137137
  assert_equal r, (e * e) % m
  assert_equal r, (e * e).remainder(m)
  assert_equal r, e.pow(2, m)
end

assert 'Bigint Integer#remainder takes the sign of the receiver' do
  n = 1<<70
  assert_equal 1, n.remainder(3)
  assert_equal 1, n.remainder(-3)
  assert_equal(-1, (-n).remainder(3))
  assert_equal(-1, (-n).remainder(-3))
  assert_equal 1, (n + 1).remainder(-(1<<65))
end

assert 'Bigint Integer#pow(e, m) with a negative base or one past m**2' do
  n = 1<<70
  assert_equal 6, (-n).pow(3, 7)
  assert_equal(-1, (-n).pow(3, -7))
  assert_equal 1180591620717411303181, (-3).pow(5, n)
  m = (2**300) + 2
  assert_equal 729, ((2**600) + 5).pow(3, m)
  assert_equal ((-(2**300) - 12345) ** 3) % m, (-(2**300) - 12345).pow(3, m)
  assert_equal ((-(2**300) - 12345) ** 3) % (2**300), (-(2**300) - 12345).pow(3, 2**300)
end

assert 'Bigint Integer#remainder with a non-numeric argument' do
  # The bigint arm of int_remainder() has its own copy of the fallthrough
  # the fixnum arm reaches: re-dispatch through Float where Float exists,
  # TypeError where it does not. Either way the argument is refused.
  assert_raise(TypeError) { (2**100).remainder("1") }
  assert_raise(TypeError) { (2**100).remainder(nil) }
end

assert 'Bigint abs' do
  n = 1<<65
  assert_equal 36893488147419103232, n.abs
  assert_equal 36893488147419103232, (-n).abs
end

assert 'Bigint gcd of one limb each' do
  # A value between 2**31 and 2**32 is a Bigint of a single limb where mrb_int
  # is 32 bits wide, and two of them are the only way into the single-limb
  # path of the gcd. The binary algorithm there took the larger from the
  # smaller, and a limb being unsigned it borrowed past zero and never
  # arrived: 3486784401.gcd(1324968986) did not return, and neither did
  # Rational(1, 3486784401). Where mrb_int is wider these are plain integers
  # and the rows below only say what a gcd is.
  begin
    edge = 3486784401
  rescue RangeError
    skip 'no integer this wide'
  end
  assert_equal 1, edge.gcd(1324968986)
  assert_equal 3, edge.gcd(3000000000)
  assert_equal 1, 4294967295.gcd(4294967294)
  assert_equal 1, 2147483649.gcd(2147483648)
  assert_equal 500000000, 3000000000.gcd(2500000000)
  assert_equal 1000000000, 4000000000.gcd(3000000000)
  assert_equal edge, edge.gcd(edge)
end

assert 'Bigint gcd' do
  # zero cases
  assert_equal 0, 0.gcd(0)
  n = 1 << 200
  assert_equal n, n.gcd(0)
  assert_equal n, 0.gcd(n)

  # power-of-2 fast path
  assert_equal 1 << 100, (1 << 200).gcd(1 << 100)
  assert_equal 1 << 100, (1 << 100).gcd(1 << 200)
  assert_equal 1 << 40, (10 ** 50).gcd(1 << 40)

  # negative operands: result is the positive GCD
  a = 1 << 200
  b = 3 << 200
  assert_equal a, a.gcd(b)
  assert_equal a, (-a).gcd(b)
  assert_equal a, a.gcd(-b)
  assert_equal a, (-a).gcd(-b)

  # balanced multi-limb with known common factor
  fib1000 = (1..1000).inject([0, 1]) { |(x, y), _| [y, x + y] }[0]
  common = fib1000
  k, m = 1_000_003, 1_000_033          # small coprime primes
  assert_equal common, (common * k).gcd(common * m)
  assert_equal common, (common * m).gcd(common * k)

  # unbalanced: small coprime vs large
  big = common * k
  assert_equal 1, big.gcd(m)
  assert_equal 1, m.gcd(big)

  # Fibonacci neighbors are always coprime
  f100 = (1..100).inject([0, 1]) { |(x, y), _| [y, x + y] }[0]
  f101 = (1..101).inject([0, 1]) { |(x, y), _| [y, x + y] }[0]
  assert_equal 1, f100.gcd(f101)

  # Euclidean fallback path: operand sizes differ by several limbs
  assert_equal 7, (7 * (1 << 4000)).gcd(7 * 13)
  assert_equal 1, (1 << 4000).gcd(3)

  # Equal operands across 64-bit and multi-limb boundaries
  [2**63 - 1, 2**64 - 1, 2**64, 2**64 + 1, (1 << 200) + 12345, (1 << 1000) - 1].each do |v|
    assert_equal v, v.gcd(v)
    assert_equal v, (-v).gcd(v)
    assert_equal v, v.gcd(-v)
  end

  # 64-bit fast path (exact boundary values)
  assert_equal 1, (2**64 - 1).gcd(2**64 - 2)
  assert_equal 2**32 + 1, (2**64 - 1).gcd((2**32 + 1) * 7)
  assert_equal 3, (3 * (2**61 + 1)).gcd(3 * (2**61 + 3))

  # Large Fibonacci neighbors (worst-case all-1 quotients for Lehmer)
  fa, fb = 0, 1
  2000.times { fa, fb = fb, fa + fb }
  assert_equal 1, fb.gcd(fa)
  assert_equal 1, fa.gcd(fb)
  # Fibonacci identity: gcd(F(m), F(n)) == F(gcd(m, n))
  f120 = (1..120).inject([0, 1]) { |(x, y), _| [y, x + y] }[0]
  f200 = (1..200).inject([0, 1]) { |(x, y), _| [y, x + y] }[0]
  f40  = (1..40).inject([0, 1])  { |(x, y), _| [y, x + y] }[0]
  assert_equal f40, f120.gcd(f200)

  # Adversarial Lehmer pairs: identical top prefixes and oversized quotients
  base = (1 << 512) + (1 << 448) + 0x123456789abcdef
  assert_equal 1, (base + 1).gcd(base + 2)
  assert_equal 2, (base + 1).gcd(base + 3)
  assert_equal 17, (17 * (base + 1)).gcd(17 * (base + 2))
  # Quotient near 2^16 and 2^32 boundaries (exercises both 16-bit and 32-bit limbs)
  x = (1 << 200) + 123456789
  [65535, 65536, 65537, 2**32 - 1, 2**32, 2**32 + 1, 2**40 + 3].each do |q|
    y = x * q + 1
    assert_equal 1, y.gcd(x)
    assert_equal 1, x.gcd(y)
    assert_equal 29, (29 * y).gcd(29 * x)
  end

  # High trailing zeros with non-power-of-2 odd parts
  assert_equal 1 << 300, (3 * (1 << 400)).gcd(5 * (1 << 300))
  assert_equal 7 << 300, (21 * (1 << 400)).gcd(35 * (1 << 300))

  # Deterministic pseudo-random multi-limb pairs
  s = 0x123456789abcdef
  next_big = lambda do |limbs|
    v = 0
    limbs.times do
      s = (s * 6364136223846793005 + 1442695040888963407) & ((1 << 64) - 1)
      v = (v << 64) | s
    end
    v
  end
  [2, 3, 5, 10, 25].each do |w|
    a = next_big.call(w)
    b = next_big.call(w)
    g = a.gcd(b)
    assert_equal 0, a % g
    assert_equal 0, b % g
    assert_equal 1, (a / g).gcd(b / g)
    c = next_big.call(w / 2 + 1)
    assert_equal g * c, (a * c).gcd(b * c)
  end
end

assert 'Bigint lcm' do
  assert_equal 0, 0.lcm(1 << 200)
  assert_equal 0, (1 << 200).lcm(0)

  # Coprime path (gcd == 1 skips division)
  a = (1 << 200) + 1
  b = (1 << 200) + 3
  assert_equal 1, a.gcd(b)
  assert_equal a * b, a.lcm(b)
  assert_equal a * b, (-a).lcm(b)
  assert_equal a * b, a.lcm(-b)
  assert_equal a * b, (-a).lcm(-b)

  # Non-coprime path
  c = (1 << 150) + 7
  assert_equal a * b * c, (a * c).lcm(b * c)
  assert_equal a * b * c, (-(a * c)).lcm(b * c)

  # Even single-limb intermediate divisor > INT32_MAX (MRB_INT32 unsigned remainder)
  n = (1 << 100) + 5
  assert_equal 3, (n + 4000000002).gcd(n)
  assert_equal((n + 4000000002) * n / 3, (n + 4000000002).lcm(n))
end

assert 'Bigint large integer literal' do
  # A literal too large for mrc_int exercises the bignum path of the code
  # generator (issue #6905). Compare against the runtime-computed value.
  assert_equal 10**40, 10000000000000000000000000000000000000000
  assert_equal(-(10**40), -10000000000000000000000000000000000000000)
  assert_equal 2**128, 340282366920938463463374607431768211456
end

assert 'OP_LOADL does not retain a boxed Integer in the GC arena' do
  stress
  # `OP_LOADL` boxes the pool entry afresh on every execution rather than
  # handing back a stored object: the pool holds an integer as a raw i32 or i64
  # and a big integer as its digits, and none of the three is an `mrb_value`.
  # Boxing allocates for a value outside the fixnum range, and the opcode has
  # no cfunc epilogue behind it to shrink the arena, so a loop over such a
  # literal retains one object per iteration unless the opcode restores.
  #
  # This belongs with the arena assertions in test/t/gc.rb and lives here
  # because both literals are wider than 32 bits: without mruby-bigint they are
  # out of mrb_int range on an MRB_INT32 build, and an unrepresentable literal
  # is a compile-time error rather than something a test can rescue.  With the
  # gem they reach IREP_TT_INT64 where mrb_int is 64 bits wide and
  # IREP_TT_BIGINT where it is not, which are the two branches that allocate.
  #
  # `GC.stat` is a cfunc and so reports the count before its own epilogue
  # restores.  The loop body avoids sends because a single one would empty the
  # arena and hide the retention.
  GC.start
  base = GC.stat[:live]
  i = 0
  while i < 20000
    z = 2147483648           # outside the fixnum range under NaN boxing
    z = 4611686018427387904  # outside it under 64-bit word boxing
    i += 1
  end
  assert_operator GC.stat[:live] - base, :<, 5000
  assert_equal 4611686018427387904, z
end

assert('Integer - a Float too big for an mrb_int keeps every digit') do
  skip unless Object.const_defined?(:Float)
  # The conversion took the highest base-2**DIG_SIZE digit and read zero for
  # every digit below it, because the fraction left behind was never scaled
  # back up: 1e20 answered 92233720368547758080, which is 5 * 2**64.
  if 1e39.infinite? then
    # MRB_USE_FLOAT32 in effect: every one of these literals rounds to a Float
    # of its own, and the widest entry has to stay under the 3.4e38 a Float
    # tops out at, 1e100 being Infinity there.
    assert_equal 100000002004087734272, 1e20.to_i
    assert_equal(-100000002004087734272, -1e20.to_i)
    assert_equal 9999999980506447872, 1e19.to_i
    assert_equal 150000003006131601408, 1.5e20.to_i
    assert_equal 1000000015047466219876688855040, 1e30.to_i
    assert_equal 29999999838992083349143552, 3.0e25.to_i
    widest = 1e38
  else
    assert_equal 100000000000000000000, 1e20.to_i
    assert_equal(-100000000000000000000, -1e20.to_i)
    assert_equal 10000000000000000000, 1e19.to_i
    assert_equal 150000000000000000000, 1.5e20.to_i
    assert_equal 1000000000000000019884624838656, 1e30.to_i
    assert_equal 30000000000000000570425344, 3.0e25.to_i
    widest = 1e100
  end
  # A power of two answered correctly all along, its lower digits being zero.
  assert_equal 18446744073709551616, (2.0**64).to_i
  assert_equal 1180591620717411303424, (2.0**70).to_i
  # Every one of them names the Float it came from.
  [1e19, 1e20, 1.5e20, 1e30, 3.0e25, widest, 2.0**70].each do |f|
    assert_equal f, f.to_i.to_f
  end
end

assert('Bigint an mrb_int operand keeps every bit') do
  # An mrb_int was written into a fixed pair of limbs, which holds the whole
  # value only while a limb is half an mrb_int wide.  Under MRB_NO_MPZ64BIT a
  # limb is 16 bits, so every bit from 32 up was dropped on the way in.  This
  # is the entry every fixnum overflow takes.
  max = (1 << 62) - 1 + (1 << 62)  # MRB_INT_MAX where an mrb_int is 64 bits
  assert_equal 9223372036854775808, max + 1
  assert_equal 9223372036854775808, (1 << 62) * 2
  assert_equal(-9223372036854775809, -max - 2)
  assert_equal(-13835058055282163712, -(1 << 62) * 3)

  # ...and the same conversion on the mrb_int operand of a big integer.  Every
  # expected value is named outright, because writing one as an expression over
  # (1 << 32) would take the same broken path and agree with the wrong answer.
  assert_equal 18446744078004518913, (1 << 64) + ((1 << 32) + 1)
  assert_equal 18446744069414584319, (1 << 64) - ((1 << 32) + 1)
  assert_equal 79228162514264337593543950336, (1 << 64) * (1 << 32)
end

assert('Bigint Integer#ceil keeps a value that is already a multiple') do
  # A big integer that is already a multiple of 10**n is its own ceiling.
  big = 10 ** 25
  assert_equal big, big.ceil(-1)
  assert_equal big, big.ceil(-2)
  assert_equal big, big.ceil(-25)
  assert_equal(-big, (-big).ceil(-1))
  assert_equal(-big, (-big).ceil(-25))

  assert_equal 10000000000000000000000010, (big + 5).ceil(-1)
  assert_equal 10000000000000000000000010, (big + 4).ceil(-1)
  assert_equal(-big, (-big - 5).ceil(-1))
  assert_equal(-big, (-big - 4).ceil(-1))
end

assert('Integer#ceil, #floor and #round to more digits than the integer has') do
  # The unit is larger than the receiver, but the next multiple away from zero
  # is still 10**n, not 0.
  max = 2**63 - 1
  [1, max, 2**64, 2**70].each do |n|
    [25, 30, 40].each do |d|
      assert_equal 10**d, n.ceil(-d)
      assert_equal 0, (-n).ceil(-d)
      assert_equal 0, n.floor(-d)
      assert_equal(-(10**d), (-n).floor(-d))
    end
    assert_equal 0, n.round(-40)
    assert_equal 0, (-n).round(-40)
    assert_equal 0, n.truncate(-40)
  end
  assert_equal 10**19, 1.ceil(-19)
  assert_equal(-(10**19), (-1).floor(-19))
  assert_equal 0, 0.ceil(-40)
  assert_equal 0, 0.floor(-40)

  # 10**19 does not fit in a 64-bit integer, half of it does.
  half = 5 * 10**18
  assert_equal 10**19, half.round(-19)
  assert_equal 0, (half - 1).round(-19)
  assert_equal(-(10**19), (-half).round(-19))
  assert_equal 0, (1 - half).round(-19)
  assert_equal 10**19, max.round(-19)
end

assert('Float#ceil and #floor to more digits than the float has') do
  skip unless Object.const_defined?(:Float)
  assert_equal 10**25, 1.0.ceil(-25)
  assert_equal(-(10**25), -1.0.floor(-25))
  assert_equal 10**400, 1.5.ceil(-400)
end

assert('Bigint Integer#floor keeps a value that is already a multiple') do
  big = 10 ** 25
  assert_equal(-big, (-big).floor(-1))
  assert_equal(-big, (-big).floor(-25))
  assert_equal(-10000000000000000000000010, (-big - 5).floor(-1))
end

assert('Bigint Integer#round breaks a tie away from zero') do
  big = 10 ** 25
  assert_equal big, big.round(-1)
  assert_equal 10000000000000000000000010, (big + 5).round(-1)
  assert_equal big, (big + 4).round(-1)
  assert_equal big, (big - 5).round(-1)
  assert_equal(-10000000000000000000000010, (-big - 5).round(-1))
  assert_equal(-big, (-big - 4).round(-1))
end

assert('Bigint Float#round, #floor and #ceil with a negative ndigits') do
  skip unless Object.const_defined?(:Float)
  skip if 1e39.infinite? # MRB_USE_FLOAT32
  # Float#round answered a Float where the result did not fit in an mrb_int,
  # and 0 for any ndigits below -17. Rounding the Float itself also left
  # digits below the requested place: 1e25.floor(-3) kept ...905969664.
  assert_equal 100000000000000000000, 1e20.round
  assert_equal 100000000000000000000, 1e20.round(-2)
  assert_equal 100000000000000000000, 1e20.round(-19)
  assert_equal 20000000000000000000, 1.5e19.round(-19)
  assert_equal 5000000000000000000, 4.9e18.round(-18)
  assert_equal 123456789012345700000, 123456789012345678901.0.round(-5)
  assert_equal 10 ** 300, 1e300.round(-300)
  assert_equal(-10 ** 300, -1e300.round(-300))
  assert_equal 10000000000000000905969000, 1e25.floor(-3)
  assert_equal 10000000000000000906000000, 1e25.ceil(-6)
  assert_equal(-10000000000000000906000000, -1e25.floor(-6))
  assert_equal 10 ** 300, 1e300.floor(-299)
  assert_equal 11 * 10 ** 299, 1e300.ceil(-299)
  assert_equal 10 ** 300, 1e300.truncate(-299)
end

assert('Bigint int64 conversion covers the whole signed 64-bit range') do
  int64_min = -9223372036854775808
  int64_max = 9223372036854775807

  assert_equal 0, BigintTest.int64_roundtrip(0)
  assert_equal(-1, BigintTest.int64_roundtrip(-1))
  assert_equal int64_max, BigintTest.int64_roundtrip(int64_max)
  assert_equal int64_min + 1, BigintTest.int64_roundtrip(int64_min + 1)
  assert_equal int64_min, BigintTest.int64_roundtrip(int64_min)
end

assert('Bigint int64 conversion refuses what int64_t cannot hold') do
  assert_raise(RangeError) { BigintTest.int64_roundtrip(9223372036854775808) }
  assert_raise(RangeError) { BigintTest.int64_roundtrip(-9223372036854775809) }
  assert_raise(RangeError) { BigintTest.int64_roundtrip(10 ** 25) }
  assert_raise(RangeError) { BigintTest.int64_roundtrip(-(10 ** 25)) }
end

assert('Bigint uint64 conversion covers the whole unsigned 64-bit range') do
  uint64_max = 18446744073709551615

  assert_equal 0, BigintTest.uint64_roundtrip(0)
  assert_equal 1, BigintTest.uint64_roundtrip(1)
  assert_equal uint64_max - 1, BigintTest.uint64_roundtrip(uint64_max - 1)
  assert_equal uint64_max, BigintTest.uint64_roundtrip(uint64_max)

  # The bit int64_t spends on the sign, which the signed side refuses.
  assert_equal 9223372036854775808, BigintTest.uint64_roundtrip(9223372036854775808)
end

assert('Bigint uint64 conversion refuses what uint64_t cannot hold') do
  assert_raise(RangeError) { BigintTest.uint64_roundtrip(18446744073709551616) }
  assert_raise(RangeError) { BigintTest.uint64_roundtrip(10 ** 25) }

  # Negative at either width: one that fits mrb_int and one that does not.
  assert_raise(RangeError) { BigintTest.uint64_roundtrip(-1) }
  assert_raise(RangeError) { BigintTest.uint64_roundtrip(-(10 ** 25)) }
end

assert('mrb_integer_to_bytes and mrb_integer_from_bytes') do
  # Zero needs no bytes, and its sign is neither of the other two.
  assert_equal [0, []], BigintTest.to_bytes(0)

  # A Fixnum, most significant byte first, with the sign kept out of them.
  assert_equal [1, [1]], BigintTest.to_bytes(1)
  assert_equal [-1, [1]], BigintTest.to_bytes(-1)
  assert_equal [1, [1, 0]], BigintTest.to_bytes(256)
  assert_equal [1, [1, 2, 3]], BigintTest.to_bytes(0x010203)

  # A value wider than one limb, and one whose leading limb is a single byte,
  # which is where a length counted in whole limbs would answer too many.
  assert_equal [1, [1, 0, 0, 0, 0, 0, 0, 0, 0]], BigintTest.to_bytes(1 << 64)
  assert_equal [1, [2, 0, 0, 0, 0]], BigintTest.to_bytes(2 << 32)

  # Read back what was written, at every width and both signs.
  [0, 1, -1, 255, 256, 65535, 65536,
   (1 << 31), (1 << 32), (1 << 63), (1 << 64), (1 << 100) + 12345,
   -(1 << 64), -((1 << 100) + 12345)].each do |n|
    sign, bytes = BigintTest.to_bytes(n)
    assert_equal n, BigintTest.from_bytes(sign, bytes)
  end

  # Leading zero bytes say nothing and drop out.  Enough of them to fill whole
  # limbs is the case that matters: a Bignum carrying a zero limb on its front
  # is not the shape the rest of the gem reads, so the value has to come back
  # as the Fixnum 1 rather than as a Bignum that merely equals it.
  assert_equal 1, BigintTest.from_bytes(1, [0, 0, 1])
  assert_equal 1, BigintTest.from_bytes(1, [0] * 16 + [1])
  assert_equal "1", BigintTest.from_bytes(1, [0] * 16 + [1]).to_s
  assert_equal 2, BigintTest.from_bytes(1, [0] * 16 + [1]) + 1
  assert_equal 1.hash, BigintTest.from_bytes(1, [0] * 16 + [1]).hash

  # The same for a value too wide to become a Fixnum, where nothing downstream
  # normalizes it away: a Bignum's hash reads its whole limb array, so one
  # carrying zero limbs on the front hashes as a different number.
  wide = (1 << 96) - 1
  assert_equal wide, BigintTest.from_bytes(1, [0] * 16 + [255] * 12)
  assert_equal wide.hash, BigintTest.from_bytes(1, [0] * 16 + [255] * 12).hash
  assert_equal 0, BigintTest.from_bytes(1, [0, 0, 0])
  assert_equal 0, BigintTest.from_bytes(1, [])

  # A sign of 0 is zero whatever the bytes hold.
  assert_equal 0, BigintTest.from_bytes(0, [1, 2, 3])

  # The answer is a Fixnum where the value fits one.
  assert_true BigintTest.from_bytes(1, [1]).is_a?(Integer)
  assert_equal 1, BigintTest.from_bytes(1, [1])

  # A buffer smaller than the value needs is not written to, and the length
  # is still what to allocate.
  assert_equal 3, BigintTest.to_bytes_short(0x010203)
  assert_equal 9, BigintTest.to_bytes_short(1 << 64)

  assert_raise(TypeError) { BigintTest.to_bytes("1") }
  assert_raise(TypeError) { BigintTest.to_bytes(nil) }
end

assert('Bigint#remainder and #pow(e, m) with a negative operand and a mid-sized modulus') do
  # A modulus of 4 to 16 limbs against a dividend up to twice as wide takes
  # Barrett reduction, which was handed the signed operands: a negative x
  # came back unreduced, and a positive x over a negative m never returned.
  # The answers are checked against the quotient division gives, which does
  # not take that path.
  xs = [2**600+5, -(2**600+5), 2**400+12345, -(2**400+12345)]
  ms = [2**300+2, -(2**300+2), 7**100, -(7**100)]
  xs.each do |x|
    ms.each do |m|
      q = x.abs / m.abs
      q = -q if (x < 0) != (m < 0)
      assert_equal x - q * m, x.remainder(m), "#{x < 0 ? '-' : '+'}x.remainder(#{m < 0 ? '-' : '+'}m)"
      assert_equal x - (x / m) * m, x.pow(1, m), "#{x < 0 ? '-' : '+'}x.pow(1, #{m < 0 ? '-' : '+'}m)"
    end
  end
end

assert('Bigint result that fits a fixnum leaves no Bigint for ObjectSpace') do
  skip unless Object.const_defined?(:ObjectSpace)
  big = (1 << 100) + 1
  seen = []
  # each_object collects garbage first, which would take the Bigint away;
  # what earlier operations left is collected here instead
  GC.start
  off = GC.disable
  begin
    v = big.pow(1, -2)
    ObjectSpace.each_object(Integer) { |o| seen << o if o == v }
  ensure
    GC.enable unless off
  end
  assert_equal [], seen
end

assert('Integer#bit_length of a Bignum holding a small value') do
  [0, 1, -1, -2, 255, -256, 1 << 20, -(1 << 20)].each do |i|
    assert_equal i.bit_length, BigintTest.unnormalized(i).bit_length, i.to_s
  end
end

assert('Integer#+ and #- with a Bignum holding a small value') do
  vals = [0, 1, -1, 2, -2, 5, -5, 1 << 40, -(1 << 40), 1 << 100, -(1 << 100)]
  [0, 1, -1, 3, -3].each do |i|
    u = BigintTest.unnormalized(i)
    vals.each do |j|
      assert_equal i + j, u + j, "#{i} + #{j}"
      assert_equal j + i, j + u, "#{j} + #{i}"
      assert_equal i - j, u - j, "#{i} - #{j}"
      assert_equal j - i, j - u, "#{j} - #{i}"
    end
  end
end

assert('Integer#[] with a Bignum holding a small value') do
  u = ->(i) { BigintTest.unnormalized(i) }

  # as the position
  assert_equal 1, 1[u.(0)]
  assert_equal 0, 1[u.(1)]
  assert_equal 0, (-2)[u.(0)]
  assert_equal 1, (-2)[u.(1)]
  assert_equal 0, 1[u.(-1)]
  assert_equal 0, (-1)[u.(-1)]
  assert_equal 1, (1 << 1000)[u.(1000)]
  assert_equal 0, (1 << 1000)[u.(999)]

  # as the receiver
  [0, 1, -1, -2, 5, 255, -256, 1 << 20, -(1 << 20)].each do |i|
    [0, 1, 2, 7, 8, 20, 21, 100].each do |n|
      assert_equal i[n], u.(i)[n], "#{i}[#{n}]"
      assert_equal i[n], u.(i)[u.(n)], "#{i}[#{n}] with both"
    end
  end
end

assert('Integer#[] with a length or a range, and a Bignum holding a small value') do
  u = ->(i) { BigintTest.unnormalized(i) }

  [0, 1, -1, 210, -210, 1 << 100, -(1 << 100)].each do |i|
    [-2, 0, 1, 4, 98].each do |pos|
      [-1, 0, 1, 3, 10].each do |len|
        assert_equal i[pos, len], i[pos, u.(len)], "#{i}[#{pos}, #{len}]"
        assert_equal i[pos, len], i[u.(pos), len], "#{i}[#{pos}, #{len}]"
        assert_equal i[pos..len], i[u.(pos)..u.(len)], "#{i}[#{pos}..#{len}]"
        assert_equal i[pos...len], i[pos...u.(len)], "#{i}[#{pos}...#{len}]"
      end
    end
  end
  [0, 1, -1, 210, -210].each do |i|
    assert_equal i[1, 5], u.(i)[1, 5], i.to_s
    assert_equal i[-1..5], u.(i)[-1..5], i.to_s
  end
  min = -1 << (1.size * 8 - 1)
  assert_equal [0, 0], [1[u.(min), 1], 1[u.(min)..u.(min)]]
  assert_equal 0, u.(0)[nil..nil]
  assert_equal 0, u.(210)[..u.(0)]
  assert_raise(ArgumentError) { u.(210)[..u.(1)] }
end

assert('Integer#[] of a Bignum agrees with a shift') do
  # zero limbs below the lowest set bit make a negative value borrow
  # through them, for limbs of 16 and of 32 bits
  vals = [
    1 << 64, (1 << 64) + 1, (1 << 64) - 1,
    1 << 128, (1 << 128) + (1 << 64), (1 << 128) - (1 << 64),
    3 << 95, (1 << 200) + (1 << 32), (1 << 200) + (1 << 16),
    0x123456789abcdef0 << 96 | 0xfedcba98,
  ]
  vals.each do |v|
    [v, v + 1, -v, -v - 1, -v + 1].each do |x|
      bad = (0..260).reject {|n| x[n] == (x >> n) & 1 }
      assert_equal [], bad, x.to_s
    end
  end
  x = -(1 << 200)
  assert_equal 0, x[-1]
  assert_equal 1, x[100_000]
  assert_equal 0, (-x)[100_000]

  # positions around the ends of a 32-bit and a 64-bit mrb_int, and past
  # 64 bits
  [(1 << 31) - 1, 1 << 31, (1 << 32) - 1, 1 << 32,
   (1 << 63) - 1, 1 << 63, (1 << 64) - 1, 1 << 64, 1 << 100].each do |n|
    assert_equal 0, 5[n], "5[#{n}]"
    assert_equal 1, (-5)[n], "-5[#{n}]"
    assert_equal 0, (-x)[n], "2**200[#{n}]"
    assert_equal 1, x[n], "-(2**200)[#{n}]"
    assert_equal 0, x[-n], "-(2**200)[-#{n}]"
  end
end

assert('64-bit conversion of a Bignum holding zero') do
  zero = BigintTest.unnormalized(0)
  assert_equal 0, BigintTest.int64_roundtrip(zero)
  assert_equal 0, BigintTest.uint64_roundtrip(zero)
  zero = BigintTest.unnormalized(5) - BigintTest.unnormalized(5)
  assert_equal 0, BigintTest.uint64_roundtrip(zero)
end

assert('Integer#truncate of a Bigint') do
  big = 10 ** 30
  assert_equal big, (big + 5).truncate(-1)
  assert_equal(-big, (-big - 5).truncate(-1))
  # a multiple of the unit is itself, whatever its sign
  assert_equal big, big.truncate(-1)
  assert_equal(-big, (-big).truncate(-1))
  assert_equal(-big, (-big).truncate(-30))
  # a result that fits a fixnum is one
  assert_true (big + 5).truncate(-31).equal?(0)
  assert_true (-big - 5).truncate(-31).equal?(0)
  assert_true (big + 123).truncate(-3).equal?(big) == false
  assert_equal 123000, ((1 << 64) + 123456 - (1 << 64)).truncate(-3)
end

assert('Bigint#pow with zero exponent and unit modulus') do
  big = 1 << 100
  [big, -big, BigintTest.unnormalized(0)].each do |x|
    [0, BigintTest.unnormalized(0)].each do |e|
      [1, -1, BigintTest.unnormalized(1), BigintTest.unnormalized(-1)].each do |m|
        assert_equal 0, x.pow(e, m)
      end
    end
  end
  assert_equal 1, big.pow(0, 5)
  assert_equal(-4, big.pow(0, -5))
  assert_raise(RangeError) { big.pow(-1, 1) }
  assert_raise(RangeError) { big.pow(-1, -1) }
end

assert('Bigint shift with MRB_INT_MIN') do
  big = 1 << 100
  assert_equal 0, BigintTest.lshift_min(big)
  assert_equal(-1, BigintTest.lshift_min(-big))
  assert_equal 0, BigintTest.lshift_min(BigintTest.unnormalized(0))
  assert_equal 0, BigintTest.rshift_min(BigintTest.unnormalized(0))
  assert_raise(RangeError) { BigintTest.rshift_min(big) }
  assert_raise(RangeError) { BigintTest.rshift_min(-big) }
end

assert('Bigint left shift of zero base with large width') do
  assert_equal 0, BigintTest.unnormalized(0) << (1 << 30)
  assert_raise(RangeError) { (1 << 100) << (1 << 30) }
end

assert('Bigint pool temp zero-initialization, comparison, and heap GC free') do
  # Exercise stack pool reuse across division, modulo, pow, and gcd
  a = (1 << 300) - 1
  b = (1 << 150) + 123456789
  c = (1 << 400) + (1 << 200) + 7
  10.times do |i|
    x = a * (i + 3) + c
    y = b + i * 97
    q, r = x.divmod(y)
    assert_equal x, q * y + r
    assert_equal r, x % y
    assert_equal q, x / y
    assert_equal 0, (x * y) % y
    assert_equal 1, x.pow(0, y)
    assert_equal((x * x) % y, x.pow(2, y))
    g = x.gcd(y)
    assert_equal 0, x % g
    assert_equal 0, y % g
  end

  # Compare bigints across embedded and heap sizes and signs
  s1 = (1 << 100) + 1
  s2 = (1 << 100) + 2
  h1 = (1 << 500) + 1
  h2 = (1 << 500) + 2
  assert_equal(-1, s1 <=> s2)
  assert_equal 0, s1 <=> (s2 - 1)
  assert_equal 1, s2 <=> s1
  assert_equal(-1, -s2 <=> -s1)
  assert_equal 1, s1 <=> -s1
  assert_equal(-1, -h2 <=> h1)
  assert_equal(-1, h1 <=> h2)
  assert_equal 0, h1 <=> (h2 - 1)
  assert_equal 1, h2 <=> h1

  # Allocate and collect heap-backed bigints via GC
  200.times { |i| (1 << 600) + i }
  GC.start
  assert_equal((1 << 600) + 42, (1 << 600) + 42)
end

assert('Bigint schoolbook and unbalanced multiplication edge cases') do
  # Maximum limb carry stress (all bits set) with non-all-ones perturbation so
  # multiplication takes mpz_mul_basic / mpz_mul_basic_limbs rather than all-ones fast path
  max4 = ((1 << 128) - 1) ^ (1 << 64)
  max10 = ((1 << 320) - 1) ^ (1 << 160)
  max35 = ((1 << 1120) - 1) ^ (1 << 500)

  # Zero low limbs and zero interior limbs in shorter and longer operands
  zlow2 = (3 << 32) | (7 << 64)
  zmid4 = 5 | (9 << 96) | (11 << 160)
  zlow_long = (13 << 32) | (17 << 256) | (19 << 512)
  single = 0xdeadbeef

  operands = [
    single, max4, max10, max35, zlow2, zmid4, zlow_long,
    (1 << 96) + 123456789,
    (1 << 640) + (1 << 320) * 987654321 + 3
  ]

  operands.each do |a|
    operands.each do |b|
      p1 = a * b
      p2 = b * a
      assert_equal p1, p2
      assert_equal a, p1 / b
      assert_equal 0, p1 % b
      assert_equal(-p1, (-a) * b)
      assert_equal(-p1, a * (-b))
      assert_equal p1, (-a) * (-b)
    end
  end

  # Karatsuba & Toom-3 base-case (mpz_mul_basic_limbs) with zero low/mid limbs
  k1 = ((1 << 1300) - 1) ^ (1 << 650)
  k2 = (5 << 64) | (7 << 640) | (11 << 1280)
  kp = k1 * k2
  assert_equal kp, k2 * k1
  assert_equal k1, kp / k2
  assert_equal 0, kp % k2
end

assert('Bigint udiv, mod, remainder, and Barrett edge cases') do
  # Knuth D add-back & qhat == B-1 stress cases (ns == 0 and ns > 0)
  y_addback = (0x80000000 << 64) | (0xffffffff << 32) | 0xffffffff
  x_addback = (0x80000000 << 96) | (0xfffffffe << 64) | 0x00000001
  y_norm0 = (0x80000000 << 96) | ((1 << 96) - 1)
  x_norm0 = (y_norm0 << 64) - 1
  y_shift = (1 << 128) | ((1 << 96) - 1)
  x_shift = (y_shift << 96) - 1
  y_barrett = (1 << 256) + 123456788 # even, 9 limbs (exercises Barrett in pow)
  x_barrett = (1 << 500) + 987654321

  pairs = [
    [x_addback, y_addback],
    [x_norm0, y_norm0],
    [x_shift, y_shift],
    [y_addback * 0xffffffff, y_addback],
    [y_addback * 0xffffffff - 1, y_addback],
    [y_addback * 0xffffffff + 1, y_addback],
    [x_barrett, y_barrett],
    [(1 << 200) + 12345, 1 << 31],
    [(1 << 200) + 12345, 0xffffffff],
    [(1 << 200) + 12345, 16],
    [(1 << 200) + 12345, 1],
    [(1 << 10000) + 7, (1 << 3000) + 13], # exceeds stack pool
  ]

  pairs.each do |a, b|
    [[a, b], [-a, b], [a, -b], [-a, -b]].each do |x, y|
      q, r = x.divmod(y)
      assert_equal x, q * y + r
      assert_equal q, x / y
      assert_equal r, x % y
      assert_true(y > 0 ? (0 <= r && r < y) : (y < r && r <= 0))
      rem = x.remainder(y)
      tq = (x.abs / y.abs) * ((x < 0) == (y < 0) ? 1 : -1)
      assert_equal x - tq * y, rem
    end
  end

  # Verify simplified mpz_barrett_reduce via even-modulus modular exponentiation
  [y_barrett, (1 << 160) + 2, (1 << 320) - 2].each do |m|
    base = (1 << 120) + 37
    assert_equal((base * base) % m, base.pow(2, m))
    assert_equal((base * base * base) % m, base.pow(3, m))
    r7 = 1
    7.times { r7 = (r7 * base) % m }
    assert_equal r7, base.pow(7, m)
  end
end

assert('Bigint shift edge cases: large shifts, carry-out, negative right shifts, and in-place paths') do
  bases = [
    1,
    -1,
    (1 << 64) - 1,
    -((1 << 64) - 1),
    (1 << 96) + 0x80000001deadbeef,
    -((1 << 96) + 0x80000001deadbeef),
  ]
  shifts = [0, 1, 15, 16, 17, 31, 32, 33, 63, 64, 65, 127, 128, 129, 1000, 1024, 1025, 10001]
  bases.each do |x|
    shifts.each do |s|
      sh = x << s
      assert_equal x, sh >> s, "roundtrip x=#{x} s=#{s}"
      assert_equal sh, x >> (-s), "rshift(-s) x=#{x} s=#{s}"
      assert_equal x >> s, x << (-s), "lshift(-s) x=#{x} s=#{s}"
    end
  end

  # Negative right shift floor-rounding: losing any 1-bit rounds toward -inf
  neg = -((1 << 100) + 5)
  assert_equal(-((1 << 99) + 3), neg >> 1)
  assert_equal(-((1 << 68) + 1), neg >> 32)
  assert_equal(-((1 << 67) + 1), neg >> 33)
  assert_equal(-1, neg >> 200)
  neg_exact = -(1 << 100)
  assert_equal(-(1 << 68), neg_exact >> 32)
  assert_equal(-(1 << 67), neg_exact >> 33)
  assert_equal(-1, neg_exact >> 100)
  assert_equal(-1, neg_exact >> 101)

  # Exercise internal z == x and Barrett/D&C mpz_div_2exp / mpz_mod_2exp / mpz_mul_2exp paths
  a = (1 << 400) * 17 * 19
  b = (1 << 350) * 19 * 23
  assert_equal((1 << 350) * 19, a.gcd(b))
  even_mod = (1 << 200) + 2
  assert_equal(((1 << 300) + 7) % even_mod, ((1 << 300) + 7).pow(1, even_mod))
  assert_equal((((1 << 180) + 3) ** 5) % even_mod, ((1 << 180) + 3).pow(5, even_mod))
  # D&C decimal conversion (> 700 digits) exercises mpz_div_2exp and mpz_mod_2exp
  big10 = 10 ** 800 + 123456789
  assert_equal("1" + "0" * 791 + "123456789", big10.to_s)
end

assert('Bigint#bit_length and #fdiv on power-of-two boundaries') do
  if 0.respond_to?(:bit_length)
    [0, 1, -1, -2, -4].each do |i|
      assert_equal i.bit_length, BigintTest.unnormalized(i).bit_length, "unnormalized(#{i}).bit_length"
    end
    [15, 16, 31, 32, 62, 63, 64, 128, 1000].each do |k|
      p = 1 << k
      assert_equal k, (p - 1).bit_length, "(2^#{k}-1).bit_length"
      assert_equal k + 1, p.bit_length, "(2^#{k}).bit_length"
      assert_equal k + 1, (p + 1).bit_length, "(2^#{k}+1).bit_length"
      assert_equal k, (-(p - 1)).bit_length, "(-(2^#{k}-1)).bit_length"
      assert_equal k, (-p).bit_length, "(-(2^#{k})).bit_length"
      assert_equal k + 1, (-(p + 1)).bit_length, "(-(2^#{k}+1)).bit_length"
      # Non-zero low limb with power-of-two top limb
      assert_equal k + 1, (-(p + (1 << (k - 1)))).bit_length
    end
  end

  # Verify fdiv on positive and negative exact powers of 2 (exercises src/numeric.c int_bit_length)
  if Object.const_defined?(:Float)
    assert_equal(-1.0, (-(1 << 100)).fdiv(1 << 100))
    assert_equal(-1.0, (1 << 100).fdiv(-(1 << 100)))
    assert_equal(1.0, (-(1 << 100)).fdiv(-(1 << 100)))
    assert_equal(-2.0, (-(1 << 200)).fdiv(1 << 199))
    assert_equal(-0.5, (-(1 << 199)).fdiv(1 << 200))
    assert_equal(-1.0, (-(1 << 1000)).fdiv(1 << 1000))
    assert_equal(-0.25, (-(1 << 1000)).fdiv(1 << 1002))
  end
end

assert('Bigint modular exponentiation early-break and Montgomery workspace edge cases') do
  # Odd moduli across 2-limb, 8-limb (schoolbook), 40-limb (Karatsuba), 105-limb (Toom-3)
  # plus even moduli (Barrett path in mpz_powm)
  odd_small = (1 << 64) + 15
  odd_med = (1 << 256) + 297
  odd_kara = (1 << 1280) + 65537
  odd_toom = (1 << 3360) + 123456789
  even_med = (1 << 256) + 298

  [odd_small, odd_med, odd_kara, odd_toom, even_med].each do |m|
    b = (1 << 100) + 1234567
    # Small exponents that exercise early break on top limb
    assert_equal 1, b.pow(0, m)
    assert_equal b % m, b.pow(1, m)
    assert_equal((b * b) % m, b.pow(2, m))
    assert_equal((b * b * b) % m, b.pow(3, m))
    # RSA public exponent 65537 = 2^16 + 1: b^65537 == (b^(2^16) * b) % m
    sq16 = b % m
    16.times { sq16 = (sq16 * sq16) % m }
    assert_equal((sq16 * b) % m, b.pow(65537, m))
    # base >= mod and negative base
    big_b = m * 3 + b
    assert_equal b.pow(65537, m), big_b.pow(65537, m)
    assert_equal(((-b) % m).pow(65537, m), (-b).pow(65537, m))
    # base == 0 mod m
    assert_equal 0, (m * 5).pow(65537, m)
    assert_equal 1, (m * 5).pow(0, m)
  end

  # Multi-limb exponents with zero low limb (i < exp_len - 1 && e == 0 must NOT break!)
  [odd_med, odd_kara, even_med].each do |m|
    b = (1 << 120) + 99
    e_pow32 = 1 << 32
    sq32 = b % m
    32.times { sq32 = (sq32 * sq32) % m }
    assert_equal sq32, b.pow(e_pow32, m)

    e1 = (1 << 64) + 17
    e2 = (1 << 65) + 65537
    assert_equal((b.pow(e1, m) * b.pow(e2, m)) % m, b.pow(e1 + e2, m))
  end

  # Negative modulus with Montgomery path
  assert_equal odd_med % -odd_small, odd_med.pow(1, -odd_small)
  r_pos = ((1 << 100) + 7).pow(65537, odd_med)
  assert_equal r_pos - odd_med, ((1 << 100) + 7).pow(65537, -odd_med)
end

assert('Bigint string parsing and formatting across power-of-2 and arbitrary bases') do
  # Round-trip all bases 2..36 across limb boundaries and signs
  values = [
    (1 << 64) + 1,
    (1 << 96) - 1,
    (1 << 127) + 12345678901234567890,
    (1 << 300) + (1 << 150) + 0xdeadbeef,
    (1 << 2000) + (3 ** 500) + 7,
    -((1 << 300) + 987654321),
    -((1 << 2000) + 12345),
  ]

  values.each do |v|
    (2..36).each do |base|
      s = v.to_s(base)
      assert_equal v, s.to_i(base), "roundtrip base #{base}"
      assert_equal v, s.upcase.to_i(base), "upcase roundtrip base #{base}"
      # Leading zeros and underscores
      prefixed = v < 0 ? "-0000_0000_" + s[1..-1] : "0000_0000_" + s
      assert_equal v, prefixed.to_i(base), "leading zeros base #{base}"
    end
  end

  # Base 8 and 32 limb-boundary bit-packing edge cases (non-divisor of 16 and 32)
  [2, 4, 8, 16, 32].each do |base|
    [1, 15, 16, 17, 30, 31, 32, 33, 63, 64, 65, 95, 96, 97, 512, 1024].each do |bits|
      x = (1 << bits) - 1
      y = (1 << bits)
      z = (1 << bits) + 1
      [x, y, z, -x, -y, -z].each do |n|
        assert_equal n, n.to_s(base).to_i(base), "pow2 base=#{base} bits=#{bits}"
      end
    end
    assert_equal 0, ("0" * 100).to_i(base)
    assert_equal 0, ("-0_0_0_0" * 20).to_i(base)
  end

  # Large hex / bin / base-36 strings exceeding stack pool (> 16384 bits)
  huge_hex = "a5" * 2500
  huge_v = huge_hex.to_i(16)
  assert_equal huge_hex, huge_v.to_s(16)
  assert_equal huge_v, huge_v.to_s(2).to_i(2)
  assert_equal huge_v, huge_v.to_s(8).to_i(8)
  assert_equal huge_v, huge_v.to_s(32).to_i(32)
  assert_equal huge_v, huge_v.to_s(36).to_i(36)
  assert_equal huge_v, huge_v.to_s(10).to_i(10)

  # Underscores inside large power-of-2 and non-pow2 strings
  assert_equal((1 << 128) - 1, ("ffff_ffff_" * 3 + "ffff_ffff").to_i(16))
  assert_equal 36**20 - 1, ("zzzz_zzzz_zzzz_zzzz_zzzz").to_i(36)

  # Invalid characters stop parsing in String#to_i
  assert_equal((1 << 100) - 1, (((1 << 100) - 1).to_s(16) + "g123").to_i(16))
  assert_equal((1 << 100) - 1, (((1 << 100) - 1).to_s(8) + "89").to_i(8))
  assert_equal((1 << 100) - 1, (((1 << 100) - 1).to_s(2) + "2").to_i(2))
  assert_equal((1 << 100) - 1, (((1 << 100) - 1).to_s(36) + "!@#").to_i(36))
  assert_equal 0, ("0" * 80 + "z").to_i(16)
  assert_equal 0, ("0" * 80 + "8").to_i(8)
  assert_equal 0, ("0" * 80 + "2").to_i(2)
  assert_equal 0, ("0" * 80 + "!").to_i(36)
  assert_equal 0, "zzzz".to_i(16)
  assert_equal 0, "8888".to_i(8)
  assert_equal 0, "2222".to_i(2)
  assert_equal 0, "!!!!".to_i(36)
end

assert('Integer.sqrt edge cases for Bigint (isqrt64 fast path and Newton-Raphson)') do
  skip unless Integer.respond_to?(:sqrt)

  # Small / unnormalized Bignum inputs (<= 64 bits)
  [0, 1, 2, 3, 4, 8, 9, 15, 16, 17, 100, (1 << 30) - 1].each do |n|
    r = Integer.sqrt(BigintTest.unnormalized(n))
    assert_true r * r <= n && (r + 1) * (r + 1) > n, "unnormalized n=#{n}"
  end

  # Exact 64-bit boundary: 2^64 - 1 (r == 0xffffffff) and 2^64 (xbits == 65)
  assert_equal((1 << 32) - 1, Integer.sqrt((1 << 64) - 1))
  assert_equal(1 << 32, Integer.sqrt(1 << 64))
  assert_equal(1 << 32, Integer.sqrt((1 << 64) + 1))

  # (2^k)^2 - 1, (2^k)^2, (2^k)^2 + 1 across k = 32, 33, 64, 128, 512
  [32, 33, 63, 64, 65, 128, 256, 512].each do |k|
    root = 1 << k
    sq = root * root
    assert_equal root - 1, Integer.sqrt(sq - 1), "(2^#{k})^2 - 1"
    assert_equal root, Integer.sqrt(sq), "(2^#{k})^2"
    assert_equal root, Integer.sqrt(sq + 1), "(2^#{k})^2 + 1"

    # Also test (2^k - 1)^2 +- 1 and top == UINT64_MAX (r == 0xffffffff, r + 1 == 2^32)
    root_m1 = root - 1
    sq_m1 = root_m1 * root_m1
    assert_equal root_m1 - 1, Integer.sqrt(sq_m1 - 1), "(2^#{k}-1)^2 - 1"
    assert_equal root_m1, Integer.sqrt(sq_m1), "(2^#{k}-1)^2"
    assert_equal root_m1, Integer.sqrt(sq_m1 + 1), "(2^#{k}-1)^2 + 1"
  end

  # All-ones inputs of even and odd bit lengths (exercises top == UINT64_MAX and 2^63-1)
  [64, 65, 66, 67, 127, 128, 129, 255, 256, 257, 1023, 1024, 1025].each do |bits|
    n = (1 << bits) - 1
    r = Integer.sqrt(n)
    assert_true r * r <= n && (r + 1) * (r + 1) > n, "all-ones bits=#{bits}"
  end

  assert_raise(ArgumentError) { Integer.sqrt(-(1 << 100)) }
end
assert('Bigint squaring (schoolbook, Karatsuba, Toom-3) and asymmetric multiplication') do
  # Verify squaring against x * (x + 1) - x across limb boundaries (32-bit limbs)
  # covering schoolbook (<32), Karatsuba (32..99), and Toom-3 (>=100).
  [1, 2, 15, 31, 32, 33, 47, 48, 63, 64, 65, 99, 100, 101, 140].each do |limbs|
    bits = limbs * 32
    # Dense pseudo-random-like pattern with varying low/high halves
    x = ((1 << bits) - 1) / 3 + (1 << (bits - 1)) + limbs * 0x123456789
    expected = x * (x + 1) - x
    assert_equal expected, x * x, "x*x limbs=#{limbs}"
    assert_equal expected, x ** 2, "x**2 limbs=#{limbs}"
    assert_equal expected, (-x) * (-x), "(-x)*(-x) limbs=#{limbs}"
    assert_equal(-expected, x * (-x), "x*(-x) limbs=#{limbs}")

    # Equal halves: x0 == x1 (exercises diff == 0 in Karatsuba squaring)
    half_bits = (limbs / 2) * 32
    if half_bits > 0
      h = ((1 << half_bits) - 1) / 5 + 1
      eq_x = (h << half_bits) + h
      assert_equal eq_x * (eq_x + 1) - eq_x, eq_x ** 2, "eq_halves limbs=#{limbs}"
    end

    # All-ones (2^bits - 1) and powers of 2 (2^bits)
    ones = (1 << bits) - 1
    assert_equal((1 << (2 * bits)) - (1 << (bits + 1)) + 1, ones ** 2)
    assert_equal((1 << (2 * bits)) - (1 << (bits + 1)) + 1, ones * ones)
    pow2 = 1 << bits
    assert_equal(1 << (2 * bits), pow2 ** 2)
    assert_equal(1 << (2 * bits), pow2 * pow2)
    # Near all-ones (max carry without hitting all-ones fast path)
    near_ones = ones - 2
    assert_equal near_ones * (near_ones + 1) - near_ones, near_ones ** 2
  end

  # Asymmetric balance multiplication (min_sz >= 100 limbs, max_sz >= 2 * min_sz)
  # including leftover chunk, zero middle chunk, and negative signs.
  b = ((1 << 3300) - 1) / 7 + (1 << 3299)
  a_dense = ((1 << 11000) - 1) / 3 + (1 << 10999)
  a_gap = (1 << 10500) + 123456789012345678901234567890 + ((1 << 3400) - 1) / 5
  [a_dense, a_gap].each do |a|
    # Check distributive law: a * b + a * 1 == a * (b + 1) and (a * b) / b == a
    prod = a * b
    assert_equal a, prod / b
    assert_equal 0, prod % b
    assert_equal prod + a, a * (b + 1)
    assert_equal(-prod, (-a) * b)
    assert_equal(-prod, a * (-b))
    assert_equal prod, (-a) * (-b)
  end
end

assert('Bigint#** fast paths, trailing zeros, and sign handling') do
  z0 = BigintTest.unnormalized(0)
  z1 = BigintTest.unnormalized(1)
  zm1 = BigintTest.unnormalized(-1)

  # 0**0, 0**n, 1**n, (-1)**n through Bigint path
  assert_equal 1, z0 ** 0
  assert_equal 0, z0 ** 1
  assert_equal 0, z0 ** 2
  assert_equal 0, z0 ** 100
  assert_equal 1, z1 ** 0
  assert_equal 1, z1 ** 1
  assert_equal 1, z1 ** 1000
  assert_equal 1, zm1 ** 0
  assert_equal(-1, zm1 ** 1)
  assert_equal 1, zm1 ** 2
  assert_equal(-1, zm1 ** 3)
  assert_equal 1, zm1 ** 1000
  assert_equal(-1, zm1 ** 1001)

  # +/- power-of-2 bases (zero multiplications path)
  assert_equal 1 << 100000, 2 ** 100000
  assert_equal 1 << 100000, (-2) ** 100000
  assert_equal(-(1 << 100001), (-2) ** 100001)
  assert_equal 1 << (32 * 50), (1 << 32) ** 50
  assert_equal(-(1 << (32 * 51)), (-(1 << 32)) ** 51)
  assert_equal 1 << (65 * 40), (1 << 65) ** 40
  assert_equal(-(1 << (65 * 41)), (-(1 << 65)) ** 41)

  # +/- even non-power-of-2 bases (trailing zero factoring + odd-part pow)
  assert_equal 10 ** 5000, (5 ** 5000) << 5000
  assert_equal 10 ** 5000, (-10) ** 5000
  assert_equal(-(10 ** 5001), (-10) ** 5001)
  assert_equal((3 ** 300) << (300 * 32), (3 << 32) ** 300)
  assert_equal(-((3 ** 301) << (301 * 32)), (-(3 << 32)) ** 301)
  assert_equal(((1 << 100) + 3) ** 25 << (25 * 40), (((1 << 100) + 3) << 40) ** 25)

  # Single-limb odd bases (single-limb mul + mpz_swap path, including > 16-bit and > 31-bit)
  p3 = 3 ** 5000
  assert_equal p3, (3 ** 2500) * (3 ** 2500)
  assert_equal(-p3 * 3, (-3) ** 5001)
  b31 = (1 << 31) + 12345
  assert_equal b31 * b31 * b31 * b31 * b31, b31 ** 5
  assert_equal(-(b31 * b31 * b31 * b31 * b31), (-b31) ** 5)
  b16 = (1 << 15) + 77
  assert_equal b16 * b16 * b16 * b16 * b16 * b16 * b16, b16 ** 7

  # e == 1 with multi-limb positive and negative bases
  big = (1 << 200) + 98765
  assert_equal big, big ** 1
  assert_equal(-big, (-big) ** 1)
end

assert('Bigint base-10 D&C parsing and to_s round-trips') do
  # Exact threshold boundaries and large round-trips (1k, 10k, 50k digits)
  [256, 260, 576, 585, 1000, 10000, 50000].each do |len|
    s = ("1234567890" * ((len + 9) / 10))[0, len]
    n = s.to_i
    assert_equal s, n.to_s
    neg = "-#{s}"
    assert_equal neg, neg.to_i.to_s
    assert_equal(-n, neg.to_i)
  end

  # Exact power-of-10 identities (zero low chunks and all-9s)
  assert_equal 10 ** 1000, ("1" + "0" * 1000).to_i
  assert_equal 10 ** 5000, ("1" + "0" * 5000).to_i
  assert_equal 10 ** 5000 - 1, ("9" * 5000).to_i
  assert_equal(-(10 ** 5000), ("-1" + "0" * 5000).to_i)
  assert_equal 10 ** 5000 + 1, ("1" + "0" * 4999 + "1").to_i
  assert_equal "1" + "0" * 5000, (10 ** 5000).to_s
  assert_equal "9" * 5000, (10 ** 5000 - 1).to_s

  # Leading zeros (all zeros, and many leading zeros before small or large number)
  assert_equal 0, ("0" * 5000).to_i
  assert_equal 0, ("-" + "0" * 5000).to_i
  assert_equal 12345, ("0" * 2000 + "12345").to_i
  assert_equal(-12345, ("-" + "0" * 2000 + "12345").to_i)
  big_s = "987654321" * 200
  assert_equal big_s, ("0" * 2000 + big_s).to_i.to_s

  # Underscores across chunk boundaries
  u_str = ("123_456_789_" * 150) + "123"
  plain_str = ("123456789" * 150) + "123"
  assert_equal plain_str, u_str.to_i.to_s
  assert_equal "-#{plain_str}", "-#{u_str}".to_i.to_s
end

assert('Bigint Karatsuba in-place and balanced multiplication edge cases') do
  s = 0x517cc1b727220a95
  make_num = lambda do |limbs|
    v = 0
    limbs.times do
      s = (s * 6364136223846793005 + 1442695040888963407) & ((1 << 64) - 1)
      v = (v << 32) | (s >> 32)
    end
    v | (1 << (limbs * 32 - 1)) | 1
  end

  # Balanced Karatsuba & Toom-3 across 32..600 limbs
  [32, 33, 47, 48, 63, 64, 65, 99, 100, 150, 300, 600].each do |w|
    a = make_num.call(w)
    b = make_num.call(w)
    p = a * b
    assert_equal b, p / a
    assert_equal 0, p % a
    assert_equal(-p, (-a) * b)
    assert_equal(-p, a * (-b))
    assert_equal p, (-a) * (-b)
  end

  # Slightly asymmetric (1 < max/min < 2) and strongly asymmetric (max >= 2*min -> mpz_mul_balance)
  [[32, 48], [33, 65], [40, 80], [40, 200], [50, 400], [64, 99], [64, 300], [99, 500], [120, 600]].each do |w1, w2|
    a = make_num.call(w1)
    b = make_num.call(w2)
    p1 = a * b
    p2 = b * a
    assert_equal p1, p2
    assert_equal b, p1 / a
    assert_equal 0, p1 % a
    assert_equal(-p1, (-a) * b)
    assert_equal(-p1, a * (-b))
    assert_equal p1, (-a) * (-b)
  end

  # Zero lower halves and sparse upper/lower halves (exercises z0 == 0 and trimmed sum_x/sum_y)
  [32, 48, 64, 96, 128].each do |w|
    half_bits = (w / 2) * 32
    hi_a = make_num.call(w / 2)
    hi_b = make_num.call(w / 2)
    # Zero lower half in one or both operands
    a_z0 = (hi_a << half_bits) + 3
    b_z0 = (hi_b << half_bits) + 5
    expected = ((hi_a * hi_b) << (2 * half_bits)) + ((hi_a * 5 + hi_b * 3) << half_bits) + 15
    assert_equal expected, a_z0 * b_z0
    # Zero middle/upper limbs inside lower half (sum_x trims smaller than half)
    a_hi = ((1 << (half_bits + 7)) + 1)
    b_hi = ((1 << (half_bits + 11)) + 3)
    assert_equal((1 << (2 * half_bits + 18)) + (3 << (half_bits + 7)) + (1 << (half_bits + 11)) + 3, a_hi * b_hi)
    # Leading-zero lower half with pure top limb
    x_top = (3 << (w * 32 - 32)) + 1
    y_top = (5 << (w * 32 - 32)) + 7
    assert_equal((15 << (2 * w * 32 - 64)) + (26 << (w * 32 - 32)) + 7, x_top * y_top)
  end
end

assert('Bigint add/sub carry, borrow, cancellation, and multi-limb boundaries') do
  # Carry propagation across 16-bit and 32-bit limb boundaries
  [64, 96, 128, 256, 512].each do |bits|
    all_ones = (1 << bits) - 1
    assert_equal(1 << bits, all_ones + 1)
    assert_equal(-(1 << bits), -all_ones - 1)
    assert_equal(all_ones, (1 << bits) - 1)
    assert_equal(-all_ones, -(1 << bits) + 1)
    # Exact cancellation
    assert_equal 0, all_ones - all_ones
    assert_equal 0, all_ones + (-all_ones)
    assert_equal 0, (-all_ones) + all_ones
    # Single-limb + multi-limb both operand orders and signs
    assert_equal((1 << bits) + 6, (all_ones) + 7)
    assert_equal((1 << bits) + 6, 7 + (all_ones))
    assert_equal(all_ones - 7, all_ones + (-7))
    assert_equal(all_ones - 7, (-7) + all_ones)
    assert_equal(-(all_ones - 7), (-all_ones) + 7)
    assert_equal(-(all_ones - 7), 7 + (-all_ones))
    # Multi-limb carry stopping early vs propagating all the way
    hi = (1 << bits) + (1 << (bits / 2))
    lo = (1 << (bits / 2)) - 1
    assert_equal((1 << bits) + (1 << (bits / 2 + 1)) - 1, hi + lo)
    assert_equal((1 << bits) + 1, hi - lo)
    assert_equal(-((1 << bits) + 1), lo - hi)
  end

  # Exercise in-place mpz_add/mpz_sub in divmod, gcd, sqrt, mul, powm
  a = (1 << 400) - 1
  b = (1 << 200) + 1
  assert_equal(a * a, ((1 << 800) - (1 << 401) + 1))
  q, r = (a * b + 12345).divmod(b)
  assert_equal a, q
  assert_equal 12345, r
  q2, r2 = (-a * b - 12345).divmod(b)
  assert_equal(-a - 1, q2)
  assert_equal b - 12345, r2
  assert_equal b, a.gcd(b)
  assert_equal 1, a.gcd(b + 2)
  assert_equal a, Integer.sqrt(a * a + a)
  assert_equal a, (1 << 400).pow(3, a) + a - 1
end

assert('Bigint right shift full-shift-out and negative low-bit rounding') do
  # Full shift-out for positive, negative, and huge shift counts (both >> and << -)
  [64, 96, 128, 256, 1024].each do |bits|
    p = (1 << bits) + 12345
    n = -p
    [bits + 1, bits + 32, bits + 64, 1 << 20].each do |s|
      assert_equal 0, p >> s
      assert_equal 0, p << -s
      assert_equal(-1, n >> s)
      assert_equal(-1, n << -s)
    end
  end

  # Negative power-of-2 vs negative power-of-2 minus 1 around limb boundaries
  [16, 31, 32, 33, 63, 64, 65, 95, 96, 97, 128].each do |e|
    neg_pow = -(1 << 200)
    assert_equal(-(1 << (200 - e)), neg_pow >> e)
    assert_equal(-(1 << (200 - e)) - 1, (neg_pow - 1) >> e)
    assert_equal(-(1 << (200 - e)) - 1, (neg_pow - (1 << (e - 1))) >> e)
    assert_equal(-(1 << (200 - e)) - 1, (neg_pow - (1 << e)) >> e)
  end
  assert_equal(-1, (-(1 << 200)) >> 200)
  assert_equal(-2, (-(1 << 200) - 1) >> 200)
  assert_equal(-1, (-(1 << 200)) >> 201)
  assert_equal(0, (1 << 200) >> 201)
  assert_equal(1, (1 << 200) >> 200)
end

assert('Bigint & and ^ with an Integer wider than a limb') do
  # the single-limb fast path must not take an operand that only looks
  # small once cut to a double limb (16-bit limbs keep a 32-bit one)
  big = (1 << 100) + 0x123456789abcdef
  assert_equal 1099511627883, big & ((1 << 40) + 123)
  assert_equal 1267650600228311385926408064404, big ^ ((1 << 40) + 123)
  assert_equal 1267650600228311387025919692287, big | ((1 << 40) + 123)
  assert_equal 5, big & ((1 << 20) + 5)
  assert_equal 1267650600228311387025920740842, big ^ ((1 << 20) + 5)
end

assert('Bigint stack-backed Fixnum operands and MRB_INT_MIN') do
  # Exercise Fixnum overflow into Bignum (mrb_bint_add_ii / sub_ii / mul_ii)
  # across both 32-bit and 64-bit mrb_int widths.
  [30, 31, 62, 63].each do |bits|
    min_v = -(1 << bits)
    max_v = (1 << bits) - 1
    assert_equal(-(1 << (bits + 1)), min_v + min_v)
    assert_equal 0, min_v - min_v
    assert_equal(-1, min_v + max_v)
    assert_equal(-(1 << (bits + 1)) + 1, min_v - max_v)
    assert_equal((1 << (bits + 1)) - 1, max_v - min_v)
    assert_equal((1 << (bits + 1)) - 2, max_v + max_v)
    assert_equal(1 << bits, min_v * -1)
    assert_equal(1 << bits, 0 - min_v)
    assert_equal min_v, min_v * 1
    assert_equal 0, min_v * 0
    assert_equal(1 << (2 * bits), min_v * min_v)
    assert_equal(-((1 << (2 * bits)) - (1 << bits)), min_v * max_v)
    assert_equal((1 << 100).pow(3, min_v), ((1 << 100) ** 3) % min_v)
    begin
      assert_equal(min_v, BigintTest.unnormalized(min_v))
    rescue RangeError
      # min_v exceeds mrb_int on narrower builds (e.g. MRB_INT32)
    end
  end

  # Mixed Bignum / Fixnum operations (including values > 2^31 and negative)
  big = (1 << 100) + 0x123456789abcdef
  nbig = -big
  fixnums = [0, 1, -1, 7, -7, (1 << 30) - 1, -(1 << 30), (1 << 40) + 123, -((1 << 40) + 123)]
  fixnums.each do |f|
    if f.abs < (1 << 30)
      bf = BigintTest.unnormalized(f)
      assert_equal big + bf, big + f
      assert_equal big - bf, big - f
      assert_equal big * bf, big * f
      assert_equal nbig + bf, nbig + f
      assert_equal nbig - bf, nbig - f
      assert_equal nbig * bf, nbig * f
      assert_equal big & bf, big & f
      assert_equal big | bf, big | f
      assert_equal big ^ bf, big ^ f
      assert_equal nbig & bf, nbig & f
      assert_equal nbig | bf, nbig | f
      assert_equal nbig ^ bf, nbig ^ f
    end
    # Cross-check algebraic identities for all Fixnums (including > 32-bit)
    [big, nbig].each do |b|
      assert_equal b, (b + f) - f
      assert_equal b, (b - f) + f
      assert_equal b, (b ^ f) ^ f
      assert_equal(b | f, (b & f) | (b ^ f))
      assert_equal(b + f, (b & f) + (b | f))
      assert_equal(f == 0 ? 0 : b, f == 0 ? b * f : (b * f) / f)
    end
    if f != 0
      q, r = big.divmod(f)
      assert_equal big / f, q
      assert_equal big % f, r
      assert_equal big, q * f + r
      rem = big.remainder(f)
      assert_equal big, (big.abs / f.abs) * (f < 0 ? -1 : 1) * f + rem

      nq, nr = nbig.divmod(f)
      assert_equal nbig / f, nq
      assert_equal nbig % f, nr
      assert_equal nbig, nq * f + nr
      nrem = nbig.remainder(f)
      assert_equal nbig, -(nbig.abs / f.abs) * (f < 0 ? -1 : 1) * f + nrem
      assert_equal((big ** 3) % f, big.pow(3, f))
    end
  end

  # Unnormalized zero bigint with Fixnum bitwise operations
  uz = BigintTest.unnormalized(0)
  assert_equal 0, uz & 0xff
  assert_equal 0, uz & -12345
  assert_equal 12345, uz | 12345
  assert_equal(-12345, uz | -12345)
  assert_equal 12345, uz ^ 12345
  assert_equal(-12345, uz ^ -12345)

  # Non-Integer operands must still raise TypeError
  ["1", nil, []].each do |bad|
    assert_raise(TypeError) { big + bad }
    assert_raise(TypeError) { big - bad }
    assert_raise(TypeError) { big * bad }
    assert_raise(TypeError) { big / bad }
    assert_raise(TypeError) { big % bad }
    assert_raise(TypeError) { big.remainder(bad) }
    assert_raise(TypeError) { big.divmod(bad) }
    assert_raise(TypeError) { big & bad }
    assert_raise(TypeError) { big | bad }
    assert_raise(TypeError) { big ^ bad }
  end
end

assert('Bigint#digits edge cases') do
  skip unless 0.respond_to?(:digits)
  assert_equal [0], BigintTest.unnormalized(0).digits
  assert_equal [0], BigintTest.unnormalized(0).digits(2)
  assert_equal [5, 4, 3, 2, 1], BigintTest.unnormalized(12345).digits
  assert_equal [1, 0, 0, 1, 1, 1, 0, 0, 0, 0, 0, 0, 1, 1], BigintTest.unnormalized(12345).digits(2)
  assert_equal [0, 0, 0, 0, 0, 0, 0, 0, 0, 1], BigintTest.unnormalized(10**9).digits(10)
  assert_raise(ArgumentError) { BigintTest.unnormalized(-1).digits }
  assert_equal [5, 4, 3, 2, 1], 12345.digits(BigintTest.unnormalized(10))
  assert_raise(ArgumentError) { 12345.digits(BigintTest.unnormalized(1)) }
  # Large multi-limb number exceeding pool size (300+ limbs)
  huge = (1 << 9000) + 123456789
  [2, 10, 16].each do |b|
    s = huge.to_s(b)
    expected = []
    i = s.size - 1
    while i >= 0
      expected << s[i].to_i(b)
      i -= 1
    end
    assert_equal expected, huge.digits(b)
  end
  # Regression: initial capacity estimate must not falsely exceed MRB_ARY_LENGTH_MAX
  # when actual digit count fits (2**132000 has 83,283 base-3 digits <= 131,072).
  assert_equal 83283, (1 << 132000).digits(3).size
end

assert('Bigint Toom-3 mul/sqr, Barrett powm, remainder, and bitwise dedup') do
  # Toom-3 multiplication and squaring (> 3200 bits) including negative vm1 cases
  # where middle third x1 > x0 + x2
  t1 = ((1 << 3500) - 1) ^ (1 << 100)
  t2 = ((1 << 3600) - 1) - ((1 << 1200) - 1) # large middle third
  t3 = (1 << 3400) + ((1 << 2300) - (1 << 1150)) + 7
  [t1, t2, t3].each do |x|
    sq = x * x
    assert_equal x, sq / x
    assert_equal 0, sq % x
    assert_equal sq, (-x) * (-x)
  end
  p12 = t1 * t2
  assert_equal p12, t2 * t1
  assert_equal t1, p12 / t2
  assert_equal 0, p12 % t2
  p23 = t2 * t3
  assert_equal p23, t3 * t2
  assert_equal t3, p23 / t2
  assert_equal 0, p23 % t2

  # powm with Fixnum and Bigint exponents, even (Barrett) & odd (Montgomery) moduli,
  # including 2048-bit even modulus and negative exponent error
  m_even_2048 = (1 << 2047) + 12345678901234567890 * 2
  base_big = (1 << 1000) + 987654321
  assert_equal((base_big * base_big) % m_even_2048, base_big.pow(2, m_even_2048))
  assert_equal((base_big ** 3) % m_even_2048, base_big.pow(3, m_even_2048))
  assert_equal((base_big ** 5) % m_even_2048, base_big.pow(BigintTest.unnormalized(5), m_even_2048))
  assert_equal 1, base_big.pow(0, m_even_2048)
  assert_equal 0, (m_even_2048 * 3).pow(7, m_even_2048)
  assert_equal 1, (m_even_2048 * 3).pow(0, m_even_2048)
  assert_raise(RangeError) { base_big.pow(-1, m_even_2048) }
  assert_raise(RangeError) { base_big.pow(-(1 << 80), m_even_2048) }
  assert_raise(RangeError) { (m_even_2048 * 3).pow(-1, m_even_2048) }
  assert_raise(RangeError) { base_big.pow(-1, 0) }
  assert_raise(ZeroDivisionError) { base_big.pow(1, 0) }

  # Single-limb power-of-2 and non-power-of-2 remainder & mod (positive and negative)
  big = (1 << 400) + 0x123456789abcdef
  [1, 2, 16, 256, 65536, 1 << 30, 3, 10, 0x7fffffff].each do |d|
    assert_equal big - (big / d) * d, big % d
    assert_equal big.remainder(d), -((-big).remainder(d))
    assert_equal big.remainder(d), big.remainder(-d)
    assert_equal((-big).remainder(d), (-big).remainder(-d))
    assert_equal big % d, (big & (d - 1)) if (d & (d - 1)) == 0
  end

  # Bitwise ops: positive, mixed sign, both negative, and all-carry -(2**k)
  a = (1 << 200) + 0xdeadbeef12345678
  b = (1 << 120) + 0xcafebabe87654321
  [a, -a, -(1 << 128), (1 << 128) - 1].each do |x|
    [b, -b, -(1 << 128), (1 << 128) - 1].each do |y|
      assert_equal x + y, (x & y) + (x | y)
      assert_equal(x | y, (x & y) | (x ^ y))
      assert_equal x, (x ^ y) ^ y
      assert_equal(~(x & y), (~x) | (~y))
      assert_equal(~(x | y), (~x) & (~y))
    end
  end

  # Integer#size (mrb_bint_abs_bytes) boundary checks
  assert_equal 8, ((1 << 64) - 1).size
  assert_equal 9, (1 << 64).size
  assert_equal 9, (-(1 << 64)).size
  assert_equal 16, ((1 << 128) - 1).size
  assert_equal 17, (1 << 128).size
end

assert('Bigint#to_s divide-and-conquer shift-before-div and zero subtrees') do
  # Exact powers of 10 exercise zero-subtree short-circuit across depths
  [700, 701, 1000, 1500, 2048, 5000].each do |k|
    p10 = 10**k
    assert_equal("1" + "0" * k, p10.to_s)
    assert_equal("-1" + "0" * k, (-p10).to_s)
    assert_equal("1" + "0" * (k - 1) + "1", (p10 + 1).to_s)
    assert_equal("9" * k, (p10 - 1).to_s)
  end

  # Sparse middle digits (zeros in inner subtrees, non-zero high and low)
  sparse = 10**5000 + 123456789 * 10**2500 + 987654321
  expected = "1" + "0" * (2500 - 9) + "123456789" + "0" * (2500 - 9) + "987654321"
  assert_equal expected, sparse.to_s
  assert_equal "-" + expected, (-sparse).to_s
  assert_equal sparse, sparse.to_s.to_i

  # Leading-zero high subtree (x < 2^split_digits) and roundtrip for dense numbers
  [1 << 2400, (1 << 2400) - 1, (1 << 5000) + 12345, 3**2000, 7**1500, 13**2000].each do |n|
    s = n.to_s
    assert_equal n, s.to_i
    assert_equal "-" + s, (-n).to_s
    assert_equal(-n, (-n).to_s.to_i)
  end

  # Unnormalized zero and small values via BigintTest
  assert_equal "0", BigintTest.unnormalized(0).to_s
  assert_equal "42", BigintTest.unnormalized(42).to_s

  # Non-decimal bases (exercises base_limit[34] boundary up to base 36)
  big = (1 << 256) + 123456789
  [3, 5, 7, 11, 15, 17, 23, 35, 36].each do |b|
    assert_equal big, big.to_s(b).to_i(b)
  end

  # ASCII coderange preserved on Bigint#to_s
  s = (10**1000).to_s
  assert_equal 1001, s.size
  assert_equal 1001, s.bytesize
  assert_equal "1", s[0]
  assert_equal "0", s[-1]
end

assert('Integer.sqrt precision-doubling boundaries (64..32768 bits)') do
  skip unless Integer.respond_to?(:sqrt)

  check_isqrt = lambda do |n|
    r = Integer.sqrt(n)
    assert_true(r * r <= n && n < (r + 1) * (r + 1))
    r
  end

  # Exact boundaries around 64-bit fast-path and c = 2^k - 1, 2^k, 2^k + 1
  # for k = 5..14 (xbits from 63 up to 32770).
  [31, 32, 33, 62, 63, 64, 65, 127, 128, 129, 255, 256, 257,
   511, 512, 513, 1023, 1024, 1025, 2047, 2048, 2049,
   4095, 4096, 4097, 8191, 8192, 8193, 16383, 16384].each do |c|
    # n = 2^c (odd xbits = 2c + 1)
    n_lo = 1 << c
    sq_lo = n_lo * n_lo
    assert_equal n_lo - 1, Integer.sqrt(sq_lo - 1)
    assert_equal n_lo,     Integer.sqrt(sq_lo)
    assert_equal n_lo,     Integer.sqrt(sq_lo + 1)

    # n = 2^(c+1) - 1 (even xbits = 2c + 2, maximal value for this c)
    n_hi = (1 << (c + 1)) - 1
    sq_hi = n_hi * n_hi
    assert_equal n_hi - 1, Integer.sqrt(sq_hi - 1)
    assert_equal n_hi,     Integer.sqrt(sq_hi)
    assert_equal n_hi,     Integer.sqrt(sq_hi + 1)

    # Non-power-of-two root mid-range for this c
    n_mid = (3 << (c - 1)) + (c * 123457)
    sq_mid = n_mid * n_mid
    assert_equal n_mid - 1, Integer.sqrt(sq_mid - 1)
    assert_equal n_mid,     Integer.sqrt(sq_mid)
    assert_equal n_mid,     Integer.sqrt(sq_mid + 1)
  end

  # Dense non-square inputs across limb widths (both 16-bit and 32-bit limbs)
  [65, 66, 95, 96, 126, 127, 128, 129, 192, 255, 256, 513, 1024, 4096].each do |bits|
    x = ((1 << bits) - 1) ^ (0x5a5a5a5a << (bits / 3))
    check_isqrt.call(x)
    check_isqrt.call((1 << (bits - 1)) + (bits * 97))
  end
end

assert('Bigint <=> Float and Float#to_i exact boundaries') do
  skip unless Object.const_defined?(:Float)

  nan = 0.0 / 0.0
  inf = 1.0 / 0.0
  ninf = -inf

  big = 1 << 100
  # NaN and +/-Infinity
  assert_nil(big <=> nan)
  assert_nil((-big) <=> nan)
  assert_false(big == nan)
  assert_false(big < nan)
  assert_false(big > nan)
  assert_equal(-1, big <=> inf)
  assert_equal(1, big <=> ninf)
  assert_equal(-1, (-big) <=> inf)
  assert_equal(1, (-big) <=> ninf)

  # 0.0, -0.0, and fractional values < 1.0
  assert_equal(1, big <=> 0.0)
  assert_equal(1, big <=> -0.0)
  assert_equal(-1, (-big) <=> 0.0)
  assert_equal(-1, (-big) <=> -0.0)
  assert_equal(1, big <=> 0.5)
  assert_equal(1, big <=> -0.5)
  assert_equal(-1, (-big) <=> 0.5)
  assert_equal(-1, (-big) <=> -0.5)

  # Unnormalized zero and small bigints vs fractional and special floats
  uz = BigintTest.unnormalized(0)
  assert_equal(0, uz <=> 0.0)
  assert_equal(0, uz <=> -0.0)
  assert_true(uz == 0.0)
  assert_true(uz == -0.0)
  assert_equal(-1, uz <=> 0.5)
  assert_equal(1, uz <=> -0.5)
  assert_equal(-1, uz <=> inf)
  assert_equal(1, uz <=> ninf)
  assert_nil(uz <=> nan)

  u1 = BigintTest.unnormalized(1)
  assert_equal(1, u1 <=> 0.5)
  assert_equal(0, u1 <=> 1.0)
  assert_equal(-1, u1 <=> 1.5)
  assert_equal(1, u1 <=> -1.5)
  assert_equal(1, u1 <=> -0.0)

  un1 = BigintTest.unnormalized(-1)
  assert_equal(-1, un1 <=> -0.5)
  assert_equal(0, un1 <=> -1.0)
  assert_equal(1, un1 <=> -1.5)
  assert_equal(-1, un1 <=> 0.5)

  # Fractional comparison when abits <= MRB_FLT_MANT_DIG (fits 32-bit mrb_int and float32)
  u20 = BigintTest.unnormalized(1 << 20)
  assert_equal(0, u20 <=> (1 << 20).to_f)
  assert_equal(-1, u20 <=> ((1 << 20).to_f + 0.5))
  assert_equal(1, u20 <=> ((1 << 20).to_f - 0.5))
  un20 = BigintTest.unnormalized(-(1 << 20))
  assert_equal(0, un20 <=> (-(1 << 20)).to_f)
  assert_equal(1, un20 <=> (-(1 << 20).to_f - 0.5))
  assert_equal(-1, un20 <=> (-(1 << 20).to_f + 0.5))

  # Powers of 2 +/- 1 across float32/double/int32/int64/limb boundaries
  exps = [24, 31, 32, 53, 63, 64, 65, 100, 127]
  exps += [200, 500, 1023] if Float::MAX_EXP >= 1024
  exps.each do |k|
    p2 = 1 << k
    f = p2.to_f
    next unless f.finite?

    assert_equal(0, p2 <=> f)
    assert_true(p2 == f)
    assert_equal(1, (p2 + 1) <=> f)
    assert_true((p2 + 1) > f)
    assert_equal(-1, (p2 - 1) <=> f)
    assert_true((p2 - 1) < f)

    assert_equal(0, (-p2) <=> (-f))
    assert_true((-p2) == (-f))
    assert_equal(-1, (-p2 - 1) <=> (-f))
    assert_true((-p2 - 1) < (-f))
    assert_equal(1, (-p2 + 1) <=> (-f))
    assert_true((-p2 + 1) > (-f))

    # Float#to_i roundtrip on exact powers of 2
    assert_equal(p2, f.to_i)
    assert_equal(-p2, (-f).to_i)
  end

  # Float#to_i and Bigint <=> Float for 1e20, 1e25, 1e300, -1e300, Float::MAX, -2^31 - 0.5
  assert_equal(10**20, 1e20.to_i) if Float::MANT_DIG >= 53
  assert_equal(0, 1e20.to_i <=> 1e20)
  assert_equal(1, (1e20.to_i + 1) <=> 1e20)
  assert_equal(-1, (1e20.to_i - 1) <=> 1e20)
  assert_equal(0, (-1e20).to_i <=> (-1e20))
  assert_equal(0, 1e25.to_i <=> 1e25)
  assert_equal(1, (1e25.to_i + 1) <=> 1e25)
  assert_equal(-1, (1e25.to_i - 1) <=> 1e25)
  assert_equal(-2147483648, (-2147483648.5).to_i) if Float::MANT_DIG >= 53
  assert_equal(2147483648, (2147483648.5).to_i) if Float::MANT_DIG >= 53
  assert_equal(0, 0.5.to_i)
  assert_equal(0, (-0.5).to_i)

  if Float::MAX_EXP >= 1024
    i300 = 1e300.to_i
    assert_equal(0, i300 <=> 1e300)
    assert_equal(1, (i300 + 1) <=> 1e300)
    assert_equal(-1, (i300 - 1) <=> 1e300)
    assert_equal(-i300, (-1e300).to_i)
    assert_equal(0, (-i300) <=> (-1e300))
    assert_equal(-1, (-i300 - 1) <=> (-1e300))
    assert_equal(1, (-i300 + 1) <=> (-1e300))
    assert_equal(1, (1 << 1024) <=> Float::MAX)
    assert_equal(-1, (-(1 << 1024)) <=> (-Float::MAX))
    assert_equal(0, Float::MAX.to_i <=> Float::MAX)
    assert_equal(0, (-Float::MAX).to_i <=> (-Float::MAX))
  end
end

assert('Bigint pool-backed embedded temporaries and normalize-before-allocate') do
  # Embedded-sized (<= 192 bits) to heap (> 192 bits) boundary transitions
  e1 = (1 << 192) - 1
  e2 = e1 + 1
  assert_equal(1 << 192, e2)
  assert_equal e1, e2 - 1
  assert_equal 0, e2 - (1 << 192)
  assert_equal 1, e2 - e1
  assert_equal(-1, e1 - e2)

  # Embedded-sized ops across add, sub, mul, shift, divmod, gcd, lcm, pow, powm, to_i
  a = (1 << 120) + 123456789
  b = (1 << 120) + 123456700
  assert_equal 89, a - b
  assert_equal(-89, b - a)
  assert_equal 0, a - a
  assert_equal [1, 89], a.divmod(b)
  assert_equal [-2, b - 89], (-a).divmod(b)
  assert_equal [-2, -(b - 89)], a.divmod(-b)
  assert_equal [1, -89], (-a).divmod(-b)
  assert_equal 1, a.gcd(b)
  assert_equal a * b, a.lcm(b)
  assert_equal 1, (a * 6).gcd(a * 6 + 1)
  assert_equal a, (a * 6).gcd(a * 7)
  assert_equal(a * 42, (a * 6).lcm(a * 7))

  # Modular exponentiation with embedded & negative moduli (pool_keep across powm + neg_mod sub)
  m_odd = (1 << 130) + 7
  m_even = (1 << 130) + 8
  assert_equal((a * a) % m_odd, a.pow(2, m_odd))
  assert_equal((a * a) % (-m_odd), a.pow(2, -m_odd))
  assert_equal((a * a) % m_even, a.pow(2, m_even))
  assert_equal((a * a) % (-m_even), a.pow(2, -m_even))
  assert_equal((a ** 5) % (-m_odd), a.pow(5, -m_odd))
  assert_equal((a ** 5) % (-m_even), a.pow(5, -m_even))

  # Normalize-before-allocate: results fitting Fixnum normalize cleanly
  assert_equal 1, (1 << 100) >> 100
  assert_equal(-1, -(1 << 100) >> 100)
  assert_equal 0, (1 << 100) >> 101
  assert_equal 0, ((1 << 100) + 5) - ((1 << 100) + 5)
  assert_equal 1, ((1 << 100) + 5) % 10
  assert_equal 1, ((1 << 100) + 1) & 1
  assert_equal(-1, (~(-(1 << 100))) - ((1 << 100) - 1) - 1)
  assert_equal 0, "-0".to_i(10)
  assert_equal 0, "-0".to_i(16)
  assert_equal 0, "-0".to_i(36)

  # String parsing across embedded and pool-exhausting sizes
  s_emb = "1234567890123456789012345678901234567890"
  assert_equal s_emb, s_emb.to_i.to_s
  assert_equal "-#{s_emb}", "-#{s_emb}".to_i.to_s
  s_big = "9" * 6000
  assert_equal s_big, s_big.to_i.to_s

  # divmod GC safety with mixed Fixnum / embedded / heap outputs
  big_num = (1 << 400) + 12345
  big_den = (1 << 250) + 7
  50.times do |i|
    q, r = (big_num + i).divmod(big_den)
    assert_equal big_num + i, q * big_den + r
    q2, r2 = (big_num + i).divmod(big_num + i - 3)
    assert_equal [1, 3], [q2, r2]
  end
end

assert('Bigint bint_operand Fixnum LHS, single-limb gcd, lcm swap, and coprime Rational') do
  big = (1 << 120) + 123456789
  huge = (1 << 2000) + 123456789

  # Fixnum LHS with Bigint RHS (no caller-side RBigint promotion)
  [0, 1, -1, 42, -42, 0xff, -0xff, (1 << 30) - 1, -(1 << 30)].each do |f|
    assert_equal(-(big - f), f - big)
    assert_equal big + f, f - (-big)
    assert_equal big & f, f & big
    assert_equal big | f, f | big
    assert_equal big ^ f, f ^ big
    assert_equal((-big) & f, f & (-big))
    assert_equal((-big) | f, f | (-big))
    assert_equal((-big) ^ f, f ^ (-big))

    q, r = f.divmod(big)
    assert_equal f / big, q
    assert_equal f % big, r
    assert_equal f, q * big + r
    assert_equal f.div(big), q
    assert_equal f, f.remainder(big)

    q2, r2 = f.divmod(-big)
    assert_equal f / (-big), q2
    assert_equal f % (-big), r2
    assert_equal f, q2 * (-big) + r2
    assert_equal f, f.remainder(-big)
  end

  # Fixnum shift / pow / powm overflowing or targeting Bigint
  assert_equal(1 << 100, 2 ** 100)
  assert_equal(-(1 << 100), -(1 << 100))
  assert_equal(-(1 << 100), (-1) << 100)
  assert_equal(1 << 100, 1 >> (-100))
  assert_equal(-(1 << 100), (-1) >> (-100))
  p127 = (1 << 127) - 1
  assert_equal((2 ** 17) % p127, 2.pow(17, p127))
  assert_equal(((-3) ** 5) % p127, (-3).pow(5, p127))
  assert_equal(((-3) ** 5) % (-p127), (-3).pow(5, -p127))
  assert_equal 0, 0.pow(10, p127)
  assert_equal 1, 0.pow(0, p127)
  assert_raise(RangeError) { 2.pow(-1, p127) }
  assert_raise(ZeroDivisionError) { 2.pow(1 << 80, 0) }

  # Single-limb GCD fast path (both orders, negative, unnormalized zero)
  [1, 2, 12, 97, 123456, 0x7fffffff].each do |s|
    m = huge * s
    assert_equal s, m.gcd(s)
    assert_equal s, s.gcd(m)
    assert_equal s, (-m).gcd(s)
    assert_equal s, m.gcd(-s)
    assert_equal s, (-s).gcd(-m)
    assert_equal((huge + 1).gcd(s), s.gcd(huge + 1))
  end
  assert_equal huge, huge.gcd(0)
  assert_equal huge, 0.gcd(huge)
  assert_equal huge, huge.gcd(BigintTest.unnormalized(0))
  assert_equal huge, BigintTest.unnormalized(0).gcd(huge)
  assert_equal 12, BigintTest.unnormalized(12).gcd(BigintTest.unnormalized(0))
  assert_equal 0, BigintTest.unnormalized(0).gcd(BigintTest.unnormalized(0))

  # MRB_INT_MIN / MRB_FIXNUM_MIN boundaries for gcd and lcm
  [-(1 << 30), -(1 << 31), -(1 << 62), -(1 << 63)].each do |int_min|
    assert_equal(-int_min, int_min.gcd(int_min))
    assert_equal(-int_min, int_min.gcd(0))
    assert_equal(-int_min, 0.gcd(int_min))
    assert_equal((-int_min) * 3, int_min.lcm(3))
  end

  # LCM with small & large operands in both orders (smaller-operand division)
  [1, 6, 12, 100, 123456].each do |s|
    l1 = huge.lcm(s)
    l2 = s.lcm(huge)
    assert_equal l1, l2
    assert_equal 0, l1 % huge
    assert_equal 0, l1 % s
    assert_equal huge * s, l1 * huge.gcd(s)
  end
  assert_equal 0, huge.lcm(0)
  assert_equal 0, 0.lcm(huge)

  # Rational reduction: coprime fast path (gcd == 1) and reducible path (gcd > 1)
  if Object.const_defined?(:Rational)
    r_coprime = Rational(big, big + 1)
    assert_equal big, r_coprime.numerator
    assert_equal big + 1, r_coprime.denominator

    r_reducible = Rational(big * 6, big * 9)
    assert_equal 2, r_reducible.numerator
    assert_equal 3, r_reducible.denominator

    r_big_red = Rational(big * 2, (big + 1) * 2)
    assert_equal big, r_big_red.numerator
    assert_equal big + 1, r_big_red.denominator
  end
end

assert('Bigint power-of-2 and all-ones squaring across limb boundaries (#8018)') do
  # Cover Karatsuba+ sizes across both 16-bit and 32-bit limb boundaries
  [511, 512, 513, 527, 528, 529, 543, 544, 545, 1023, 1024, 1025, 1055, 1056, 2048].each do |n|
    p2 = 1 << n
    assert_equal(1 << (2 * n), p2 * p2, "p2*p2 n=#{n}")
    assert_equal(1 << (2 * n), (-p2) * (-p2), "(-p2)*(-p2) n=#{n}")

    ones = p2 - 1
    expected_ones_sq = (1 << (2 * n)) - (1 << (n + 1)) + 1
    assert_equal expected_ones_sq, ones * ones, "ones*ones n=#{n}"
    assert_equal expected_ones_sq, (-ones) * (-ones), "(-ones)*(-ones) n=#{n}"

    if Integer.respond_to?(:sqrt)
      assert_equal p2, Integer.sqrt(1 << (2 * n)), "isqrt 2^(2n) n=#{n}"
      assert_equal ones, Integer.sqrt((1 << (2 * n)) - 1), "isqrt 2^(2n)-1 n=#{n}"
      assert_equal ones, Integer.sqrt(expected_ones_sq), "isqrt (2^n-1)^2 n=#{n}"
    end
  end

  # Left shift with unnormalized small operand uses exact bit length
  assert_equal(1 << 200, BigintTest.unnormalized(1) << 200)
end

assert('Bigint sparse multiplication respects bit limit') do
  # Use >= 101 limbs (32-bit) / >= 201 limbs (16-bit) so u >= TOOM3_THRESHOLD
  # and stays positive so mpz_sparse_p selects mpz_mul_sparse for every case.
  u = (1 << 3200) + (1 << 1024) + 1
  expected = (1 << 3201) + (1 << 3200) + (1 << 1025) + (1 << 1024) + 3
  assert_equal expected, u * 3
  assert_equal expected, 3 * u
  assert_equal(-expected, u * -3)
  assert_equal(-expected, (-3) * u)
  assert_equal 0, u * 0
  assert_equal 0, 0 * u

  # Also exercise multi-limb dense operand (both positive and negative)
  d = (1 << 128) + 7
  expected_big = (d << 3200) + (d << 1024) + d
  assert_equal expected_big, u * d
  assert_equal(-expected_big, u * -d)
end

assert('Bigint#dup and #clone') do
  n = 2**200
  assert_true n.frozen?
  assert_same n, n.dup
  assert_same n, n.clone
  assert_same n, n.clone(freeze: true)
  assert_raise(ArgumentError) { n.clone(freeze: false) }
end

assert('Integer#<< and Integer#>> with a Float count above mrb_int') do
  skip unless Object.const_defined?(:Float)
  assert_equal 0, 1 >> 1e30
  assert_equal(-1, -1 >> 1e30)
  assert_equal 0, 1 << -1e30
  assert_equal 0, 0 << 1e30
end
