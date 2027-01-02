def assert_rational(exp, real)
  assert "assert_rational" do
    assert_kind_of Rational, real
    # a numerator and a denominator are Integers, so they are compared as
    # such; assert_float asks them for to_f, which a build without Float
    # cannot answer
    assert_equal exp.numerator,   real.numerator
    assert_equal exp.denominator, real.denominator
  end
end

def assert_equal_rational(exp, o1, o2)
  assert "assert_equal_rational" do
    if exp
      assert_operator(o1, :==, o2)
      assert_not_operator(o1, :!=, o2)
    else
      assert_not_operator(o1, :==, o2)
      assert_operator(o1, :!=, o2)
    end
  end
end

def assert_cmp(exp, o1, o2)
  if exp == (o1 <=> o2)
    pass
  else
    flunk "", "    Expected #{o1.inspect} <=> #{o2.inspect} to be #{exp}."
  end
end

def assert_complex(real, imag)
  if Object.const_defined?(:Complex)
    assert "assert_complex" do
      c = yield
      assert_float(real, c.real)
      assert_float(imag, c.imaginary)
    end
  end
end

# A build without Float reads a float literal as Integer 0 and has no Float
# class, so every row that names one has to be asked for only where there is
# one; without this the whole file was left out of such a build instead.
RATIONAL_FLOAT = Object.const_defined?(:Float)

assert 'Rational' do
  r = 5r
  assert_equal(Rational, r.class)
  assert_equal([5, 1], [r.numerator, r.denominator])
end

assert 'Kernel#Rational' do
  r = Rational(4,10)
  assert_equal(2, r.numerator)
  assert_equal(5, r.denominator)

  r = Rational(3)
  assert_equal(3, r.numerator)
  assert_equal(1, r.denominator)

  assert_raise(ArgumentError) { Rational() }
  assert_raise(ArgumentError) { Rational(1,2,3) }
end

assert 'Kernel#Rational with a Float operand and a zero denominator' do
  skip 'no Float in this build' unless RATIONAL_FLOAT
  assert_raise(ZeroDivisionError) { Rational(1, 0) }
  assert_raise(ZeroDivisionError) { Rational(3.6, 0) }
  assert_raise(ZeroDivisionError) { Rational(3, 0.0) }
  assert_raise(ZeroDivisionError) { Rational(3, -0.0) }
end

assert 'Kernel#Rational with a Float operand is exact' do
  skip 'no Float in this build' unless RATIONAL_FLOAT
  begin
    (2.0**-64).to_r
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  # every Float below is exact in float32 too
  assert_rational Rational(1, 3), Rational(1, 3.0)
  assert_rational Rational(-1, 5), Rational(0.5, -2.5)
  assert_rational Rational(1, 200), Rational(0.5, 100)
  assert_rational Rational(-22, 7), Rational(Rational(22, 7), -1.0)
  assert_rational Rational(7, 44), Rational(0.5, Rational(22, 7))
  # a Bigint beside a Float
  big = 10**30
  assert_rational Rational(big * 2), Rational(big, 0.5)
  assert_rational Rational(1, big * 2), Rational(0.5, big)
  assert_raise(ZeroDivisionError) { Rational(big, 0.0) }
  # a quotient outside the range of Float
  assert_rational Rational(1, 1 << 2000), Rational(Rational(1, 1 << 1990), 1024.0)
  assert_raise(FloatDomainError) { Rational(1, Float::INFINITY) }
  assert_raise(FloatDomainError) { Rational(Float::NAN, 2) }
end

assert 'Kernel#Rational with an operand of a Numeric subclass' do
  skip 'no Float in this build' unless RATIONAL_FLOAT
  half = Class.new(Numeric) { def to_f; 0.5; end }.new
  assert_rational Rational(1, 2), Rational(half)
  assert_rational Rational(1, 4), Rational(half, 2)
  assert_rational Rational(1, 4), Rational(half, 2.0)
  assert_rational Rational(2), Rational(1, half)
  assert_rational Rational(4), Rational(2.0, half)
  assert_rational Rational(1), Rational(half, half)
  # beside a Rational or a String too
  assert_rational Rational(1), Rational(half, Rational(1, 2))
  assert_rational Rational(1), Rational(Rational(1, 2), half)
  assert_rational Rational(1, 4), Rational(half, "2")
  assert_rational Rational(3), Rational("1.5", half)
  assert_raise(ZeroDivisionError) { Rational(half, 0.0) }
  # no #to_f to go by, and no Numeric
  assert_raise(TypeError) { Rational(Class.new(Numeric).new, 2.0) }
  assert_raise(TypeError) { Rational(:half, 2.0) }
  assert_raise(TypeError) { Rational(nil, 2.0) }
end

assert 'Rational#to_f' do
  skip 'no Float in this build' unless RATIONAL_FLOAT
  assert_float(2.0, Rational(2).to_f)
  assert_float(2.25, Rational(9, 4).to_f)
  assert_float(-0.75, Rational(-3, 4).to_f)
  assert_float(6.666666666666667, Rational(20, 3).to_f)
end

assert 'Rational#to_f with bigint numerator and denominator' do
  skip 'no Float in this build' unless RATIONAL_FLOAT
  begin
    big = 10 ** 400
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_equal(1.0, Rational(big + 1, big + 3).to_f)
end

assert 'Float#to_r and Rational(Float) for a float below 2**-10' do
  skip 'no Float in this build' unless RATIONAL_FLOAT
  # The denominator of 2**-64 is wider than any mrb_int, so a build without
  # mruby-bigint raises RangeError.  Every float below is exact in float32 too.
  begin
    (2.0**-64).to_r
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_equal Rational(1, 1 << 11), (2.0**-11).to_r
  assert_equal Rational(1, 1 << 12), Rational(2.0**-12)
  assert_equal Rational(-1, 1 << 13), (-2.0**-13).to_r
  assert_equal Rational(3, 1 << 20), (3 * 2.0**-20).to_r
  assert_equal Rational(1, 1 << 62), (2.0**-62).to_r
  assert_equal Rational(1, 1 << 64), (2.0**-64).to_r
  assert_operator 0, :<, 0.0005.to_r
  assert_operator 0, :<, 0.0001.to_r
  assert_operator 0, :>, -0.00001.to_r
end

assert 'Float#to_r and Rational(Float) for a float past the range of float32' do
  skip 'no Float in this build' unless RATIONAL_FLOAT
  big = 2.0**200
  skip 'Float is float32' if big == big * 2
  begin
    big.to_r
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_equal Rational(1 << 200), big.to_r
  assert_equal Rational(-3 << 200), Rational(-3 * big)
  assert_equal Rational(1, 1 << 200), (2.0**-200).to_r
  assert_equal Rational(5, 1 << 200), Rational(5 * 2.0**-200)
end

assert 'Rational#to_i' do
  assert_equal(0, Rational(2, 3).to_i)
  assert_equal(3, Rational(3).to_i)
  if RATIONAL_FLOAT
    # The exact fraction of the double 300.6 is 2644105562475725/8796093022208,
    # whose numerator is wider than a 32-bit mrb_int; a build that narrow with
    # no mruby-bigint cannot name the Rational at all, so there is nothing for
    # the truncation to be asked about rather than a truncation it gets wrong.
    r = begin
      Rational(300.6)
    rescue RangeError
      nil
    end
    assert_equal(300, r.to_i) if r
  end
  assert_equal(1, Rational(98, 71).to_i)
  assert_equal(-15, Rational(-30, 2).to_i)
end

assert 'Rational#to_i truncates a negative bigint rational toward zero' do
  begin
    big = 10 ** 30
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_equal(-142857142857142857142857142857, Rational(-big, 7).to_i)
  # quotients that are not big themselves
  assert_equal(0, Rational(-1, big).to_i)
  assert_equal(-34, Rational(-7 * big, 2 * (big / 10) + 1).to_i)
  assert_equal(-10, Rational(-big, big / 10).to_i)
end

assert 'Rational#to_f with a redefined Integer#fdiv' do
  skip unless RATIONAL_FLOAT
  r = begin
    Rational(10 ** 30, 7)
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  begin
    Integer.class_eval do
      alias_method :__fdiv_orig, :fdiv
      def fdiv(_other) = "not a number"
    end
    assert_raise(TypeError) { r.to_f }
  ensure
    Integer.class_eval do
      alias_method :fdiv, :__fdiv_orig
      undef_method :__fdiv_orig
    end
  end
end

assert 'Rational#*' do
  assert_rational(Rational(4, 9),    Rational(2, 3)  * Rational(2, 3))
  assert_raise(TypeError) { Rational(2, 1) * "ab" }
  assert_rational(Rational(900, 1),  Rational(900)   * Rational(1))
  assert_rational(Rational(1, 1),    Rational(-2, 9) * Rational(-9, 2))
  assert_rational(Rational(9, 2),    Rational(9, 8)  * 4)
  if RATIONAL_FLOAT
    assert_float(   21.77777777777778, Rational(20, 9) * 9.8)
    assert_float(   21.77777777777778, 9.8 * Rational(20, 9))
    assert_complex(5.2, 2.6) {Rational(13,5)*(2.0+1i)}
    assert_complex(5.2, 2.6) {(2.0+1i)*Rational(13,5)}
  end
end

assert 'Rational#+' do
  assert_rational(Rational(4, 3),     Rational(2, 3)  + Rational(2, 3))
  assert_rational(Rational(901, 1),   Rational(900)   + Rational(1))
  assert_rational(Rational(-85, 18),  Rational(-2, 9) + Rational(-9, 2))
  assert_rational(Rational(41, 8),    Rational(9, 8)  + 4)
  assert_rational(Rational(41, 8),    4 + Rational(9, 8))
  if RATIONAL_FLOAT
    assert_float(   12.022222222222222, Rational(20, 9) + 9.8)
    assert_float(   12.022222222222222, 9.8 + Rational(20, 9))
    assert_complex(24.0, 0) {Rational(24,2)+(12.0+0i)}
    assert_complex(24.0, 0) {(12.0+0i)+Rational(24,2)}
  end
end

assert 'Rational#-' do
  assert_rational(Rational(0, 1),     Rational(2, 3)  - Rational(2, 3))
  assert_rational(Rational(899, 1),   Rational(900)   - Rational(1))
  assert_rational(Rational(77, 18),   Rational(-2, 9) - Rational(-9, 2))
  assert_rational(Rational(23, 8),    4 - Rational(9, 8))
  if RATIONAL_FLOAT
    assert_float(   -7.577777777777778, Rational(20, 9) - 9.8)
    assert_float(    7.577777777777778, 9.8 - Rational(20, 9))
    assert_complex(2.0, 0) {Rational(24,2)-(10.0+0i)}
    assert_complex(2.0, 0) {(14.0+0i)-Rational(24,2)}
  end
end

assert 'Rational#-@ of the least mrb_int numerator' do
  # the shift count is a variable because a constant shift wider than mrb_int
  # is folded at compile time
  k = 70
  begin
    probe = 1 << k
    probe + probe
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  [31, 63].each do |shift|
    h = 1 << shift
    assert_equal Rational(h, 3), -Rational(-h, 3)
    assert_equal Rational(-h, 3), -Rational(h, 3)
  end
end

assert 'Rational#/' do
  assert_rational(Rational(1, 1),      Rational(2, 3)  / Rational(2, 3))
  assert_rational(Rational(900, 1),    Rational(900)   / Rational(1))
  assert_rational(Rational(4, 81),     Rational(-2, 9) / Rational(-9, 2))
  assert_rational(Rational(9, 32),     Rational(9, 8)  / 4)
  assert_rational(Rational(32, 9),     4 / Rational(9, 8))
  if RATIONAL_FLOAT
    assert_float(   0.22675736961451246, Rational(20, 9) / 9.8)
    assert_float(   4.41,                9.8 / Rational(20, 9))
    assert_complex(1.92, 1.44) {Rational(24,2)/(4.0-3i)}
    assert_complex(0.25, 0.25) {(3.0+3i)/Rational(24,2)}
  end
end

assert 'Rational#==, Rational#!=' do
  assert_equal_rational(true, Rational(1,1), Rational(1))
  assert_equal_rational(true, Rational(-1,1), -1r)
  if RATIONAL_FLOAT
    assert_equal_rational(true, Rational(13,4), 3.25)
    assert_equal_rational(true, Rational(13,3.25), Rational(4,1))
  end
  assert_equal_rational(true, Rational(-3,-4), Rational(3,4))
  assert_equal_rational(true, Rational(-4,5), Rational(4,-5))
  assert_equal_rational(true, Rational(4,2), 2)
  assert_equal_rational(true, Rational(-4,2), -2)
  assert_equal_rational(true, Rational(4,-2), -2)
  if RATIONAL_FLOAT
    assert_equal_rational(true, Rational(4,2), 2.0)
    assert_equal_rational(true, Rational(-4,2), -2.0)
    assert_equal_rational(true, Rational(4,-2), -2.0)
  end
  assert_equal_rational(true, Rational(8,6), Rational(4,3))
  assert_equal_rational(false, Rational(13,4), 3)
  if RATIONAL_FLOAT
    assert_equal_rational(false, Rational(13,4), 3.3)
  end
  assert_equal_rational(false, Rational(2,1), 1r)
  assert_equal_rational(false, Rational(1), nil)
  assert_equal_rational(false, Rational(1), '')
end

assert 'Rational#== between bigint-backed rationals' do
  # A bigint-backed Rational is compared by cross-multiplication, which is
  # exact.  The rows below are the ones a comparison through Float gets wrong:
  # at this magnitude a double has no bit left for the difference of 1, so
  # both quotients round to the same value.  The shift count is a variable
  # because a constant shift wider than mrb_int is folded at compile time,
  # which fails the build instead of raising.
  k = 70
  begin
    big = 1 << k
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_equal_rational(false, Rational(big + 1, 3), Rational(big, 3))
  assert_equal_rational(false, Rational(3, big + 1), Rational(3, big))
  assert_equal_rational(true,  Rational(big, 3), Rational(big * 2, 6))
  assert_equal_rational(false, Rational(big, 3), Rational(big, 5))
  assert_equal_rational(false, Rational(-big, 3), Rational(big, 3))
  assert_equal_rational(true,  Rational(-big, 3), Rational(big, -3))
  # One side bigint-backed, the other not: the reduced form of big/big is 1/1
  # but it keeps the bigint representation, so this crosses the two layouts.
  assert_equal_rational(true,  Rational(big, big), Rational(1, 1))
  assert_equal_rational(false, Rational(big, 3), Rational(1, 2))
  assert_equal_rational(true,  Rational(big, 1), big)
  assert_equal_rational(false, Rational(big, 1), big + 1)
  # The same crossing with the bigint-backed side on the right, which reaches
  # the comparison the other way around.
  assert_equal_rational(true,  Rational(1, 1), Rational(big, big))
  assert_equal_rational(true,  Rational(1, 2), Rational(big, big * 2))
  assert_equal_rational(false, Rational(1, 2), Rational(big, 3))
end

assert 'Rational#== when the cross product overflows mrb_int but neither side is bigint-backed' do
  # rational_eq()'s fallback cross-multiplies num1*den2 against num2*den1
  # once the exact product overflows mrb_int; 1 << 30 overflows once
  # multiplied by 3 or 5 on MRB_INT32, and 1 << 62 does the same on
  # MRB_INT64 (same width-portable technique as test/t/gc.rb), so whichever
  # width this build has, one of the two shifts below reaches the fallback
  # while h itself stays under mrb_int and is not promoted to a Bigint.
  [30, 62].each do |k|
    h = begin
      1 << k
    rescue RangeError
      next
    end
    begin
      # Asked here rather than around the rows below, because a RangeError
      # raised inside assert_equal_rational is caught by the assertion it
      # wraps and recorded as a failure instead of reaching this rescue.
      # Neither a Float nor mruby-bigint to answer through: the fallback
      # correctly raises instead of guessing.
      Rational(h, 3) == Rational(h, 5)
    rescue RangeError
      next
    end
    assert_equal_rational(false, Rational(h, 3), Rational(h, 5))
    assert_equal_rational(false, Rational(h, 5), Rational(h, 3))
  end
end

assert 'Rational#== is exact across the overflow, not rounded through Float' do
  # Rational(h, 3) and Rational(h + 1, 3) differ by 1/3 in the numerator,
  # which is inside a double's rounding error once h is large enough that
  # h*3 overflows mrb_int; only exact (bigint) arithmetic tells them apart.
  # The shift count is a variable because a constant shift wider than
  # mrb_int is folded at compile time, which fails the build instead of
  # raising.
  k = 70
  begin
    probe = 1 << k
    probe + probe
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  [30, 62].each do |shift|
    h = 1 << shift
    assert_equal_rational(false, Rational(h, 3), Rational(h + 1, 3))
  end
end

assert 'Rational#hash agrees with #==' do
  # A bigint-backed Rational whose reduced halves both fit an mrb_int must
  # hash the same as the equal value built straight from fixnums; otherwise
  # equal Rationals disagree on #hash, which breaks Hash lookup and
  # Array#uniq for them.
  k = 70
  begin
    big = 1 << k
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  one = Rational(1, 1)
  assert_equal(one.hash, Rational(big, big).hash)
  assert_equal(Rational(3, 4).hash, Rational(3 * big, 4 * big).hash)
  assert_equal(one.hash, (Rational(big, 1) - Rational(big - 1, 1)).hash)

  # Rational(big, 3) shares no common factor, so it stays bigint-backed
  # after reduction, unlike the halves above, which all reduce down to the
  # mrb_int layout; this is what actually reaches rational_hash()'s
  # RAT_BIGINT_P branch.
  bigint = Rational(big, 3)
  assert_equal(bigint.hash, Rational(big * 5, 15).hash)

  # Halves combine order-sensitively, on the bigint path as well as the
  # mrb_int path, since CRuby's Rational#hash does too.
  assert_not_equal(Rational(2, 3).hash, Rational(3, 2).hash)
  assert_not_equal(bigint.hash, Rational(3, big).hash)

  small = { one => :one }
  assert_equal(:one, small[Rational(big, big)])

  large = {}
  32.times { |i| large[i] = i }
  large[one] = :one
  assert_equal(:one, large[Rational(big, big)])
  large[bigint] = :bigint
  assert_equal(:bigint, large[Rational(big * 5, 15)])

  if [].respond_to?(:uniq)
    assert_equal(41, (1..40).to_a.push(one, Rational(big, big)).uniq.size)
  end
end

assert 'Rational#eql?' do
  assert_true  Rational(2,1).eql?(Rational(2,1))
  assert_true  Rational(1,2).eql?(Rational(2,4))
  assert_false Rational(2,1).eql?(2)
  if RATIONAL_FLOAT
    assert_false Rational(1,2).eql?(0.5)
  end
  assert_false 2.eql?(Rational(2,1))
  assert_false Rational(2,1).eql?(nil)
end

assert 'Integer#==(Rational), Integer#!=(Rational)' do
  assert_equal_rational(true, 2, Rational(4,2))
  assert_equal_rational(true, -2, Rational(-4,2))
  assert_equal_rational(true, -2, Rational(4,-2))
  assert_equal_rational(false, 3, Rational(13,4))
end

assert 'Float#==(Rational), Float#!=(Rational)' do
  skip 'no Float in this build' unless RATIONAL_FLOAT
  assert_equal_rational(true, 2.0, Rational(4,2))
  assert_equal_rational(true, -2.0, Rational(-4,2))
  assert_equal_rational(true, -2.0, Rational(4,-2))
  assert_equal_rational(false, 3.3, Rational(13,4))
end

assert 'Rational#<=>' do
  assert_cmp(-1, Rational(-1), Rational(0))
  assert_cmp(0, Rational(0), Rational(0))
  assert_cmp(1, Rational(1), Rational(0))
  assert_cmp(-1, Rational(-1), 0)
  assert_cmp(0, Rational(0), 0)
  assert_cmp(1, Rational(1), 0)
  if RATIONAL_FLOAT
    assert_cmp(-1, Rational(-1), 0.0)
    assert_cmp(0, Rational(0), 0.0)
    assert_cmp(1, Rational(1), 0.0)
  end
  assert_cmp(-1, Rational(1,2), Rational(2,3))
  assert_cmp(0, Rational(2,3), Rational(2,3))
  assert_cmp(1, Rational(2,3), Rational(1,2))
  assert_cmp(1, Rational(2,3), Rational(1,2))
  assert_cmp(1, Rational(0), Rational(-1))
  assert_cmp(-1, Rational(0), Rational(1))
  assert_cmp(1, Rational(2,3), Rational(1,2))
  assert_cmp(0, Rational(2,3), Rational(2,3))
  assert_cmp(-1, Rational(1,2), Rational(2,3))
  assert_cmp(-1, Rational(1,2), Rational(2,3))
  assert_cmp(nil, 3r, "3")
end

assert 'Rational#<=> is exact' do
  # The comparison cross-multiplies rather than going through Float, so a
  # difference no double can hold is still seen, and there is an answer at all
  # in a build carrying no Float, where every one of these used to be nil.
  #
  # 2**53 and 2**53 + 1 are the first pair a double cannot tell apart, so a
  # build whose integers stop short of that width has no such pair to ask
  # about; the wider blocks below guard themselves the same way.
  begin
    m = 1 << 53
  rescue RangeError
    skip 'no integer this wide'
  end
  assert_cmp(1,  Rational(m + 1, 1), Rational(m, 1))
  assert_cmp(-1, Rational(m, 1), Rational(m + 1, 1))
  assert_cmp(1,  Rational(m + 1, 3), Rational(m, 3))
  assert_cmp(-1, Rational(3, m + 1), Rational(3, m))
  assert_cmp(0,  Rational(m, 3), Rational(m * 2, 6))
  assert_cmp(0,  Rational(m, 1), m)
  assert_cmp(-1, Rational(m, 1), m + 1)

  # Wide enough that cross-multiplying leaves mrb_int behind, which is where
  # the walk that forms no product answers, or bigint where the build has it.
  begin
    w = 3 * (10 ** 18)
  rescue RangeError
    skip 'no integer this wide'
  end
  assert_cmp(-1, Rational(w, 7), Rational(w + 1, 7))
  assert_cmp(1,  Rational(w + 1, 7), Rational(w, 7))
  assert_cmp(0,  Rational(w, 7), Rational(w, 7))
  assert_cmp(-1, Rational(-w, 7), Rational(w, 7))
  assert_cmp(1,  Rational(-w, 7), Rational(-w - 1, 7))
  assert_cmp(1,  Rational(7, w), Rational(7, w + 1))

  # A bigint-backed rational reads its numerator and denominator out of the
  # other half of a union, so the crossing is asked both ways round: with the
  # bigint side on the left, and with it on the right, where reading it as if
  # it were the narrow layout gives two pointers for two integers.
  begin
    big = 1 << 70
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_cmp(1,  Rational(big + 1, 3), Rational(big, 3))
  assert_cmp(-1, Rational(big, 3), Rational(big + 1, 3))
  assert_cmp(0,  Rational(big, 3), Rational(big * 2, 6))
  assert_cmp(-1, Rational(-big, 3), Rational(big, 3))
  assert_cmp(-1, Rational(1, 2), Rational(big, 3))
  assert_cmp(1,  Rational(big, 3), Rational(1, 2))
  assert_cmp(-1, Rational(1, 2), Rational(big, 1))
  assert_cmp(0,  Rational(big, 1), big)
  assert_cmp(-1, Rational(big, 1), big + 1)
  assert_cmp(1,  Rational(big + 1, 1), big)
  assert_cmp(-1, Rational(3, 1), big)
  assert_cmp(1,  Rational(big, big), Rational(1, 2))
  # Rows where reading the wide layout as the narrow one answers the other
  # way round rather than merely inaccurately: the two pointers it would read
  # sit near each other, so their ratio is close to 1 and every comparison
  # against a value far from 1 comes out backwards.
  assert_cmp(-1, Rational(1000000000, 1), Rational(big, 3))
  assert_cmp(1,  Rational(big, 3), Rational(1000000000, 1))
  assert_cmp(1,  Rational(1, 2), Rational(3, big))
  assert_cmp(-1, Rational(3, big), Rational(1, 2))
  assert_cmp(1,  Rational(big, 3), 5)
  assert_cmp(-1, Rational(3, big), 5)

  # Rows chosen so that the walk that forms no product runs several rounds
  # and one of them divides out exactly, and so that a division truncating
  # towards zero rather than downwards would answer the other way. They are
  # reduced already, and their cross products leave a 64-bit mrb_int; a build
  # whose integers are narrower reaches the same answers through bigint.
  assert_cmp(-1, Rational(-3592724480034102866, 15), Rational(-718544896006820573, 3))
  assert_cmp(-1, Rational(-3257273943195690439, 30), Rational(-542878990532615073, 5))
  assert_cmp(-1, Rational(-3572821367931467021, 15), Rational(-714564273586293404, 3))
  assert_cmp(1,  Rational(380562786494054481, 4), Rational(3044502291952435847, 32))
  assert_cmp(1,  Rational(3028249174067900084, 35), Rational(432607024866842869, 5))
end

assert 'Integer#<=>(Rational)' do
  assert_cmp(-1, -2, Rational(-9,5))
  assert_cmp(0, 5, 5r)
  assert_cmp(1, 3, Rational(8,3))
end

assert 'Rational#== is exact' do
  # the products of numerators and denominators do not fit an Integer
  n = 2 ** 29 - 1
  a = Rational(n, n + 1)
  b = Rational(n - 1, n)
  assert_false a == b
  assert_true a != b
  assert_false a.eql?(b)
  assert_nil [a].index(b)
  assert_true a == Rational(-n * 2, -n * 2 - 2)
  n = begin
    10 ** 17
  rescue RangeError
    skip
  end
  # as Floats they are equal
  a, b = Rational(n - 3, n), Rational(n + 3, n)
  assert_false a == b
  assert_nil [a].index(b)
  assert_true a == Rational(3 - n, -n)
end

assert 'Integer compared with a Rational is exact' do
  n = begin
    10 ** 17
  rescue RangeError
    skip
  end
  # as Floats all of them are 1.0
  below, above = Rational(n - 3, n), Rational(n + 3, n)
  assert_equal [1, -1, 0], [1 <=> below, 1 <=> above, 1 <=> Rational(n, n)]
  assert_equal [true, false], [1 < above, 1 < below]
  assert_equal [false, true], [1 >= above, 1 >= below]
  assert_equal [below, 1, above], [above, 1, below].sort
  assert_false (1..2).include?(below)
  # the end of its loop is such a comparison (#8403)
  assert_equal Rational(1, 3), Rational(1, 3).rationalize(Rational(1, n))
end

assert 'Bigint compared with a Rational is exact' do
  n = begin
    2 ** 70
  rescue RangeError
    skip
  end
  half = Rational(n * 2 + 1, 2)
  assert_equal [-1, 1, 0], [n <=> half, n + 1 <=> half, n <=> Rational(n)]
end

assert 'Float#<=>(Rational)' do
  skip 'no Float in this build' unless RATIONAL_FLOAT
  assert_cmp(-1, -2.1, Rational(-9,5))
  assert_cmp(0, 5.0, 5r)
  assert_cmp(1, 2.7, Rational(8,3))
end

assert 'Rational#<' do
  assert_operator(Rational(1,2), :<, Rational(2,3))
  assert_not_operator(Rational(2,3), :<, Rational(2,3))
  assert_operator(Rational(2,3), :<, 1)
  assert_not_operator(2r, :<, 2)
  assert_not_operator(Rational(2,3), :<, -3)
  if RATIONAL_FLOAT
    assert_operator(Rational(-4,3), :<, -0.3)
    assert_not_operator(Rational(13,4), :<, 3.25)
    assert_not_operator(Rational(2,3), :<, 0.6)
  end
  assert_raise(ArgumentError) { 1r < "2" }
end

assert 'Integer#<(Rational)' do
  assert_not_operator(1, :<, Rational(2,3))
  assert_not_operator(2, :<, 2r)
  assert_operator(-3, :<, Rational(2,3))
end

assert 'Float#<(Rational)' do
  skip 'no Float in this build' unless RATIONAL_FLOAT
  assert_not_operator(-0.3, :<, Rational(-4,3))
  assert_not_operator(3.25, :<, Rational(13,4))
  assert_operator(0.6, :<, Rational(2,3))
end

assert 'Rational#<=' do
  assert_operator(Rational(1,2), :<=, Rational(2,3))
  assert_operator(Rational(2,3), :<=, Rational(2,3))
  assert_operator(Rational(2,3), :<=, 1)
  assert_operator(2r, :<=, 2)
  assert_not_operator(Rational(2,3), :<=, -3)
  if RATIONAL_FLOAT
    assert_operator(Rational(-4,3), :<=, -0.3)
    assert_operator(Rational(13,4), :<=, 3.25)
    assert_not_operator(Rational(2,3), :<=, 0.6)
  end
  assert_raise(ArgumentError) { 1r <= "2" }
end

assert 'Integer#<=(Rational)' do
  assert_not_operator(1, :<=, Rational(2,3))
  assert_operator(2, :<=, 2r)
  assert_operator(-3, :<=, Rational(2,3))
end

assert 'Float#<=(Rational)' do
  skip 'no Float in this build' unless RATIONAL_FLOAT
  assert_not_operator(-0.3, :<=, Rational(-4,3))
  assert_operator(3.25, :<=, Rational(13,4))
  assert_operator(0.6, :<=, Rational(2,3))
end

assert 'Rational#>' do
  assert_not_operator(Rational(1,2), :>, Rational(2,3))
  assert_not_operator(Rational(2,3), :>, Rational(2,3))
  assert_not_operator(Rational(2,3), :>, 1)
  assert_not_operator(2r, :>, 2)
  assert_operator(Rational(2,3), :>, -3)
  if RATIONAL_FLOAT
    assert_not_operator(Rational(-4,3), :>, -0.3)
    assert_not_operator(Rational(13,4), :>, 3.25)
    assert_operator(Rational(2,3), :>, 0.6)
  end
  assert_raise(ArgumentError) { 1r > "2" }
end

assert 'Integer#>(Rational)' do
  assert_operator(1, :>, Rational(2,3))
  assert_not_operator(2, :>, 2r)
  assert_not_operator(-3, :>, Rational(2,3))
end

assert 'Float#>(Rational)' do
  skip 'no Float in this build' unless RATIONAL_FLOAT
  assert_operator(-0.3, :>, Rational(-4,3))
  assert_not_operator(3.25, :>, Rational(13,4))
  assert_not_operator(0.6, :>, Rational(2,3))
end

assert 'Rational#>=' do
  assert_not_operator(Rational(1,2), :>=, Rational(2,3))
  assert_operator(Rational(2,3), :>=, Rational(2,3))
  assert_not_operator(Rational(2,3), :>=, 1)
  assert_operator(2r, :>=, 2)
  assert_operator(Rational(2,3), :>=, -3)
  if RATIONAL_FLOAT
    assert_not_operator(Rational(-4,3), :>=, -0.3)
    assert_operator(Rational(13,4), :>=, 3.25)
    assert_operator(Rational(2,3), :>=, 0.6)
  end
  assert_raise(ArgumentError) { 1r >= "2" }
end

assert 'Integer#>=(Rational)' do
  assert_operator(1, :>=, Rational(2,3))
  assert_operator(2, :>=, 2r)
  assert_not_operator(-3, :>=, Rational(2,3))
end

assert 'Float#>=(Rational)' do
  skip 'no Float in this build' unless RATIONAL_FLOAT
  assert_operator(-0.3, :>=, Rational(-4,3))
  assert_operator(3.25, :>=, Rational(13,4))
  assert_not_operator(0.6, :>=, Rational(2,3))
end

assert 'Range#size with a Rational' do
  assert_equal 3, (1..Rational(7, 2)).size
  assert_equal 3, (1...Rational(7, 2)).size
  assert_equal 3, (1...Rational(4, 1)).size
  assert_equal 0, (1..Rational(-1, 2)).size
  assert_raise(TypeError) { (Rational(1, 3)..Rational(4, 3)).size }
end

assert 'Rational#negative?' do
  assert_predicate(Rational(-2,3), :negative?)
  assert_predicate(Rational(2,-3), :negative?)
  assert_not_predicate(Rational(2,3), :negative?)
  assert_not_predicate(Rational(0), :negative?)
end

assert 'Rational#frozen?' do
  assert_predicate(1r, :frozen?)
  assert_predicate(Rational(2,3), :frozen?)
  assert_predicate(4/5r, :frozen?)
end

assert 'Rational with a bigint part and a Float' do
  skip 'no Float in this build' unless RATIONAL_FLOAT
  begin
    big = 1 << 70
  rescue RangeError
    skip 'requires mruby-bigint'
  end

  # The numerator and the denominator of these are pointers, which must not be
  # read as if they were the integers of the narrow layout.
  wide = Rational(big, 3)
  assert_float(wide.to_f + 0.5, wide + 0.5)
  assert_float(wide.to_f - 0.5, wide - 0.5)
  assert_float(wide.to_f * 0.5, wide * 0.5)
  assert_float(wide.to_f / 0.5, wide / 0.5)
  assert_float(wide.to_f / 0.5, wide.quo(0.5))

  small = Rational(1, big)
  assert_equal(1.0, small + 1.0)
  assert_equal(-1.0, small - 1.0)
  assert_equal(1.0, small * big.to_f)
  assert_equal(1.0, small / small.to_f)
end

assert 'Rational#**' do
  assert_rational(1r, (14/2r)**0)
  assert_rational(14/2r, (14/2r)**1)
  assert_rational(49r, (14/2r)**2)
  assert_rational(27r, (6/2r)**3)
  if RATIONAL_FLOAT
    assert_float(2.0, (4r)**(1/2r))
  end
  assert_rational(4r, (4r)**(2/2r))
  assert_rational(16r, (4r)**(4/2r))
  if RATIONAL_FLOAT
    assert_float(1.0, (4r)**(0.0))
    assert_float(2.0, (4r)**(0.5))
    assert_float(4.0, (4r)**(1.0))
    assert_float(16.0, (4r)**(2.0))
    assert_float(3.5**1.5, (7/2r)**(1.5))
  end
end

assert 'Rational#** is exact for a whole exponent' do
  # The numerator and the denominator are raised on their own rather than the
  # quotient being handed to pow(), so the answer says what it is and there is
  # an answer at all without a Float. Through Float, Rational(3,7) ** 3 came
  # back as 88627689459915/1125899906842624.
  assert_rational(Rational(1, 1), Rational(3, 7) ** 0)
  assert_rational(Rational(3, 7), Rational(3, 7) ** 1)
  assert_rational(Rational(9, 49), Rational(3, 7) ** 2)
  assert_rational(Rational(27, 343), Rational(3, 7) ** 3)
  assert_rational(Rational(1024, 59049), Rational(2, 3) ** 10)
  # 3 ** 20 is 3486784401, which is wider than a 32-bit mrb_int, so both the
  # power and the expected value it is compared against are out of reach of a
  # build that narrow without mruby-bigint.
  pow20 = begin
    Rational(2, 3) ** 20
  rescue RangeError
    nil
  end
  assert_rational(Rational(1048576, 3486784401), pow20) if pow20

  # a negative exponent turns the fraction over
  assert_rational(Rational(7, 3), Rational(3, 7) ** -1)
  assert_rational(Rational(49, 9), Rational(3, 7) ** -2)
  assert_rational(Rational(27, 8), Rational(2, 3) ** -3)

  # the sign of the numerator follows the exponent
  assert_rational(Rational(-8, 27), Rational(-2, 3) ** 3)
  assert_rational(Rational(4, 9), Rational(-2, 3) ** 2)

  assert_rational(Rational(0, 1), Rational(0, 5) ** 3)
  assert_rational(Rational(1, 1), Rational(0, 5) ** 0)
  assert_raise(ZeroDivisionError) { Rational(0, 5) ** -1 }

  # a Rational exponent whose denominator is 1 is a whole number too
  assert_rational(Rational(4, 1), Rational(4, 1) ** Rational(2, 2))
  assert_rational(Rational(16, 1), Rational(4, 1) ** Rational(4, 2))
  assert_rational(Rational(9, 49), Rational(3, 7) ** Rational(2, 1))

  # wider than an mrb_int, which is where bigint takes over
  begin
    wide = Rational(2, 3) ** 40
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_rational(Rational(1099511627776, 12157665459056928801), wide)
  assert_rational(Rational(12157665459056928801, 1099511627776), Rational(2, 3) ** -40)
end

assert 'Integer#**(Rational)' do
  # a whole exponent is exact, and gives a Rational as Rational#** does
  assert_rational(16r, 4 ** 2r)
  assert_rational(1/16r, 4 ** -2r)
  assert_rational(1r, 4 ** 0r)
  assert_rational(-27r, (-3) ** 3r)
  assert_raise(ZeroDivisionError) { 0 ** -1r }

  if RATIONAL_FLOAT
    assert_float(2.0, 4 ** (1/2r))
    assert_float(0.5, 4 ** (-1/2r))
    assert_float(8.0, 4 ** (3/2r))
    assert_float(0.0, 0 ** (1/2r))
  end

  begin
    big = 1 << 70
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_rational(Rational(1 << 140, 1), big ** 2r)
  assert_float((1 << 35).to_f, big ** (1/2r)) if RATIONAL_FLOAT
end

assert 'Integer#quo' do
  a = 6.quo(5)
  assert_equal 6/5r, a
end

assert 'Integer#quo with a Bigint operand' do
  k = 65
  begin
    big = 1 << k
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_equal Rational(big / 2, 1), big.quo(2)
  assert_equal Rational(big, 3), big.quo(3)
  assert_equal Rational(7, big), 7.quo(big)
  assert_equal Rational(2, 1), big.quo(big / 2)
  assert_kind_of Rational, 7.quo(big)
  assert_kind_of Rational, big.quo(big / 2)
  assert_equal Rational(big * 3, 1), big.quo(Rational(1, 3))
  assert_raise(ZeroDivisionError) { big.quo(0) }
end

assert 'Integer#+, #- and #* of a Bigint and a Rational stay exact' do
  k = 65
  begin
    big = 1 << k
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_equal Rational(big * 2 + 1, 2), big + Rational(1, 2)
  assert_equal Rational(big * 2 - 1, 2), big - Rational(1, 2)
  assert_equal Rational(big / 2, 1), big * Rational(1, 2)
  assert_equal Rational(big * -2 + 1, 2), -big + Rational(1, 2)
  assert_kind_of Rational, big * Rational(1, 2)
  # the Rational may hold a Bigint too
  assert_equal Rational(big * 5, 3), big + Rational(big * 2, 3)
  assert_equal Rational(big, 3), big - Rational(big * 2, 3)
  assert_equal Rational(1, 1), big * Rational(1, big)
end

assert 'Kernel#Rational with a Rational operand stays exact' do
  assert_equal Rational(1, 3), Rational(Rational(1, 3), 1)
  assert_equal Rational(3, 2), Rational(Rational(1, 2), Rational(1, 3))
  assert_equal Rational(3, 1), Rational(1, Rational(1, 3))
  assert_equal Rational(1, 6), Rational(Rational(1, 3), 2)
end

assert 'Kernel#Rational with a Rational and a Bigint operand stays exact' do
  # The Bigint arm reaches a non-Bigint operand through mrb_as_int(), which
  # truncates a Rational, so the Rational has to be asked about first. The
  # shift count is a variable because a constant shift wider than mrb_int is
  # folded at compile time, which fails the build instead of raising.
  k = 70
  begin
    big = 1 << k
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_equal Rational(1, big * 2), Rational(Rational(1, 2), big)
  assert_equal Rational(big * 2, 1), Rational(big, Rational(1, 2))
  assert_equal Rational(1, big * 3), Rational(Rational(1, 3), big)
end

assert 'Rational keeps a bigint half it boxes after itself across minor GCs' do
  # A bigint-backed Rational whose other half fits an mrb_int, the 3 of
  # Rational(big, 3) or the 1 of Rational(1, big), boxes that half for
  # itself.  Boxed after the Rational was allocated, it was the call's last
  # allocation: a minor GC run by it left the Rational old, nothing
  # barriered the young half stored into it, and the next minor GC freed
  # the half while the Rational still held it, so the slot read back as
  # whatever was allocated there next.
  k = 70
  begin
    big = 1 << k
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  origin = [GC.generational_mode, GC.interval_ratio]
  burn = ->(n) { i = 0; while i < n; s = "ab"; i += 1; end }
  begin
    GC.generational_mode = true
    GC.interval_ratio = 100
    GC.disable
    ballast = Array.new(8192) { |i| s = "b" * 30; s if i % 8 == 0 }
    GC.enable
    [[big, 3], [1, big]].each do |num, den|
      GC.start
      debt = GC.stat[:debt]
      Rational(num, den)
      n = GC.stat[:debt] - debt
      # a minor GC on each allocation around the last one the call makes
      (n - 4).upto(n + 4) do |at|
        GC.start
        burn.(-GC.stat[:debt] - at)
        r = Rational(num, den)
        burn.(2048)  # twice the credit GC.interval_ratio = 100 leaves
        assert_equal num, r.numerator
        assert_equal den, r.denominator
      end
    end
    assert_equal 8192, ballast.size
  ensure
    GC.enable
    GC.generational_mode, GC.interval_ratio = origin
  end
end

assert 'Rational#floor, #ceil, #truncate and #round' do
  rs = [Rational(7, 2), Rational(-7, 2), Rational(5, 2), Rational(-5, 2),
        Rational(1, 3), Rational(-1, 3), Rational(3)]
  assert_equal [3, -4, 2, -3, 0, -1, 3], rs.map(&:floor)
  assert_equal [4, -3, 3, -2, 1, 0, 3], rs.map(&:ceil)
  assert_equal [3, -3, 2, -2, 0, 0, 3], rs.map(&:truncate)
  assert_equal [4, -4, 3, -3, 0, 0, 3], rs.map(&:round)
  assert_kind_of Integer, Rational(7, 2).floor
end

assert 'Rational#round with half:' do
  assert_equal 2, Rational(5, 2).round(half: :even)
  assert_equal 4, Rational(7, 2).round(half: :even)
  assert_equal(-2, Rational(-5, 2).round(half: :even))
  assert_equal 2, Rational(5, 2).round(half: :down)
  assert_equal(-2, Rational(-5, 2).round(half: :down))
  assert_equal 3, Rational(5, 2).round(half: nil)
  assert_equal 2, Rational(5, 2).round(half: "even")
  assert_raise(ArgumentError) { Rational(1, 3).round(half: :foo) }
end

assert 'Rational rounding to ndigits' do
  r = Rational(12345, 100)
  assert_rational Rational(617, 5), r.floor(1)
  assert_rational Rational(247, 2), r.ceil(1)
  assert_rational Rational(617, 5), r.truncate(1)
  assert_rational Rational(247, 2), r.round(1)
  assert_rational Rational(-247, 2), (-r).floor(1)
  assert_rational Rational(-247, 2), (-r).round(1)
  assert_rational Rational(2469, 20), r.round(5)
  assert_rational Rational(1, 5), Rational(25, 100).round(1, half: :even)
  assert_rational Rational(2, 5), Rational(35, 100).round(1, half: :even)
  assert_equal 120, r.round(-1)
  assert_equal 120, r.floor(-1)
  assert_equal 130, r.ceil(-1)
  assert_equal(-120, (-r).truncate(-1))
  assert_equal 20, Rational(15).round(-1, half: :even)
  assert_equal 20, Rational(25).round(-1, half: :down)
  assert_kind_of Integer, r.round(0)
  assert_raise(TypeError) { r.floor(nil) }
end

assert 'Rational arithmetic when a product overflows mrb_int but neither side is bigint-backed' do
  # 1 << 30 fits an mrb_int of either width and 1 << 62 one of 64 bits, and
  # a few times either is past it. The shift count is a variable because a
  # constant shift wider than mrb_int is folded at compile time.
  k = 70
  begin
    probe = 1 << k
    probe + probe
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  [30, 62].each do |shift|
    h = 1 << shift
    assert_equal Rational(h * 8, 15), Rational(h, 3) + Rational(h, 5)
    assert_equal Rational(h * 2, 15), Rational(h, 3) - Rational(h, 5)
    assert_equal Rational(h * h, 15), Rational(h, 3) * Rational(h, 5)
    assert_equal Rational(h * 5, 21), Rational(h, 3) / Rational(7, 5)

    # an Integer on the right
    assert_equal Rational(h * 4, 3), Rational(h, 3) + h
    assert_equal Rational(h * -2, 3), Rational(h, 3) - h
    assert_equal Rational(h * 7, 3), Rational(h, 3) * 7
    assert_equal Rational(7, h * 9), Rational(7, h) / 9

    # a result back inside mrb_int
    assert_equal Rational(h, 3), Rational(h, 3) + Rational(h, 5) - Rational(h, 5)
    assert_equal Rational(2, h), Rational(1, h) + Rational(1, h)
    assert_equal Rational(2, h).hash, (Rational(1, h) + Rational(1, h)).hash

    assert_raise(ZeroDivisionError) { Rational(1, h) / Rational(0, 5) }
    assert_raise(ZeroDivisionError) { Rational(h, 3) / Rational(0, 5) }
  end
end

assert('Rational#dup and #clone') do
  n = 3r
  assert_same n, n.dup
  assert_same n, n.clone
  assert_same n, n.clone(freeze: true)
  assert_raise(ArgumentError) { n.clone(freeze: false) }
end

assert('Rational#div, #%, #divmod and #remainder') do
  # x, y, x.div(y), x % y, x.remainder(y)
  [
    [Rational(7, 2),  Rational(2, 3),  5,  Rational(1, 6),  Rational(1, 6)],
    [Rational(7, 2),  Rational(-2, 3), -6, Rational(-1, 2), Rational(1, 6)],
    [Rational(-7, 2), Rational(2, 3),  -6, Rational(1, 2),  Rational(-1, 6)],
    [Rational(-7, 2), Rational(-2, 3), 5,  Rational(-1, 6), Rational(-1, 6)],
    [Rational(7, 2),  2,               1,  Rational(3, 2),  Rational(3, 2)],
    [Rational(-7, 2), 2,               -2, Rational(1, 2),  Rational(-3, 2)],
    [Rational(4, 3),  Rational(2, 3),  2,  Rational(0),     Rational(0)],
    [Rational(4, 3),  Rational(-2, 3), -2, Rational(0),     Rational(0)],
  ].each do |x, y, div, mod, rem|
    assert_equal div, x.div(y)
    assert_rational mod, x % y
    assert_rational mod, x.modulo(y)
    q, r = x.divmod(y)
    assert_equal div, q
    assert_rational mod, r
    assert_rational rem, x.remainder(y)
  end

  [0, Rational(0)].each do |zero|
    assert_raise(ZeroDivisionError) { Rational(7, 2).div(zero) }
    assert_raise(ZeroDivisionError) { Rational(7, 2) % zero }
    assert_raise(ZeroDivisionError) { Rational(7, 2).divmod(zero) }
    assert_raise(ZeroDivisionError) { Rational(7, 2).remainder(zero) }
  end
  assert_raise(TypeError) { Rational(7, 2) % nil }
  assert_raise(TypeError) { Rational(7, 2).divmod("a") }
end

assert('Rational#div, #%, #divmod and #remainder with a Float') do
  skip unless Object.const_defined?(:Float)
  x = Rational(7, 2)
  assert_equal 4, x.div(0.75)
  assert_equal 0.5, x % 0.75
  assert_equal [4, 0.5], x.divmod(0.75)
  assert_equal(-0.5, (-x).remainder(0.75))
  inf = 1.0 / 0.0
  assert_rational(-x, (-x).remainder(inf))
  assert_rational x, x.remainder(-inf)
  assert_raise(ZeroDivisionError) { x.div(0.0) }
  assert_raise(ZeroDivisionError) { x % 0.0 }
end

assert('Integer#div, #%, #divmod and #remainder with a Rational') do
  # x, y, x.div(y), x % y, x.remainder(y)
  [
    [7,  Rational(2, 3),  10,  Rational(1, 3),  Rational(1, 3)],
    [7,  Rational(-2, 3), -11, Rational(-1, 3), Rational(1, 3)],
    [-7, Rational(2, 3),  -11, Rational(1, 3),  Rational(-1, 3)],
    [-7, Rational(-2, 3), 10,  Rational(-1, 3), Rational(-1, 3)],
  ].each do |x, y, div, mod, rem|
    assert_equal div, x.div(y)
    assert_rational mod, x % y
    q, r = x.divmod(y)
    assert_equal div, q
    assert_rational mod, r
    assert_rational rem, x.remainder(y)
  end
  assert_raise(ZeroDivisionError) { 7.div(Rational(0)) }
  assert_raise(ZeroDivisionError) { 7 % Rational(0) }
end

assert('Bigint#div, #%, #divmod and #remainder with a Rational') do
  # a variable, as a constant shift wider than mrb_int is folded
  k = 70
  begin
    x = 1 << k
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  y = Rational(2, 3)
  assert_equal x * 3 / 2, x.div(y)
  assert_rational Rational(0), x % y
  assert_equal(-(x * 3 / 2), x.div(-y))
  assert_rational Rational(1, 3), (x + 1) % y
  assert_rational Rational(1, 3), (x + 1).remainder(y)
  assert_rational Rational(-1, 3), (-x - 1).remainder(y)
end

assert 'Kernel#Rational with a String' do
  assert_equal Rational(3, 2), Rational("1.5")
  assert_equal Rational(1, 3), Rational("1/3")
  assert_equal Rational(-125), Rational("-1.25e2")
  assert_equal Rational(1, 100), Rational("+1e-2")
  assert_equal Rational(2001, 2), Rational("1_000.5")
  assert_equal Rational(-1, 2), Rational("-.5")
  assert_equal Rational(3), Rational("3.")
  assert_equal Rational(3, 2), Rational("3./2")
  assert_equal Rational(3, 5), Rational("1.5/2.5")
  assert_equal Rational(3, 40), Rational("1.5/2e1")
  assert_equal Rational(10), Rational("1e2/1e1")
  assert_equal Rational(1, 23), Rational("1/2_3")
  assert_equal Rational(2), Rational(" 2\n")
  assert_equal Rational(0), Rational("0.0/3")
  assert_equal Rational(3), Rational("00012/0004")
  # zeros at the end of a fraction take no room in the Integers
  assert_equal Rational(1, 2), Rational("0.5000000000000000000000000")
  assert_equal Rational(100), Rational("1.0000000000000000_0000000000e2")
  assert_equal Rational(0), Rational("0.0000000000000000000000000/3")
  # either argument may be one
  assert_equal Rational(3, 4), Rational("1.5", "2")
  assert_equal Rational(3, 4), Rational("1.5", 2)
  assert_equal Rational(6), Rational(3, "1/2")

  ["", " ", "abc", "1x", "0x1A", "1__0", "1_", "_1", ".", "-", "- 1", "--1",
   "1 /2", "1/ 2", "1/-2", "1/", "1/x", "1/2x", "1/2/3", "1/2_", "1.5e",
   "1e+", "1e1.5", "1e_2", "1_e2", "1._5", "1.5_", "1.e2", "1.2.3", "1.x",
   "1\0", "\0" + "1", "1e99999999999", "1e-99999999999"].each do |s|
    assert_raise(ArgumentError, s) { Rational(s) }
  end
  assert_raise(ZeroDivisionError) { Rational("1/0") }
  assert_raise(ZeroDivisionError) { Rational("1", "0") }
end

assert 'Kernel#Rational with a String of a big number' do
  begin
    r = Rational("123456789012345678901234567890/3")
  rescue RangeError
    skip "requires mruby-bigint"
  end
  assert_equal "41152263004115226300411522630/1", r.to_s
  assert_equal "1/1" + "0" * 40, Rational("1e-40").to_s
end

assert 'Kernel#Rational with exception: false' do
  assert_equal Rational(1, 2), Rational("1/2", exception: false)
  assert_equal Rational(1, 2), Rational(2, 4, exception: false)
  assert_equal Rational(1, 6), Rational("1/2", "3", exception: false)
  assert_equal Rational(1, 2), Rational(1, 2, exception: true)

  ["x", "", "1/2x", "1/0", nil, :a, [], {a: 1}, Object.new].each do |v|
    assert_nil Rational(v, exception: false)
    assert_nil Rational(v, 2, exception: false)
    assert_nil Rational(2, v, exception: false)
  end
  assert_nil $!

  # both arguments have a value, but not their quotient
  assert_raise(ZeroDivisionError) { Rational(1, 0, exception: false) }
  assert_raise(ZeroDivisionError) { Rational("1", "0", exception: false) }

  assert_raise(ArgumentError) { Rational("x", exception: true) }
  assert_raise_with_message(ArgumentError, "unknown keyword: :foo") { Rational(1, foo: 1) }
  assert_raise(ArgumentError) { Rational(exception: false) }
end

assert 'Kernel#Rational with exception: false and a Float' do
  skip unless Object.const_defined?(:Float)
  assert_equal Rational(3, 2), Rational(1.5, exception: false)
  assert_raise(FloatDomainError) { Rational(0.0 / 0.0, exception: false) }

  # a jump out of the conversion is not an error
  c = Class.new(Numeric) do
    def initialize(&b); @b = b; end
    def to_f; @b.call; end
  end
  jump = ->(a, b) { Rational(a || c.new { return :left }, b || c.new { return :left }, exception: false); :stayed }
  assert_equal :left, jump.call(nil, 1)
  assert_equal :left, jump.call(1, nil)
  assert_nil Rational(c.new { raise "x" }, exception: false)
end

assert 'String#to_r' do
  assert_equal Rational(3, 2), "1.5".to_r
  assert_equal Rational(-1, 3), " -1/3".to_r
  assert_equal Rational(1, 100), "1e-2".to_r
  # what follows the number is ignored
  assert_equal Rational(1), "1x".to_r
  assert_equal Rational(1), "1__0".to_r
  assert_equal Rational(3, 2), "1.5e".to_r
  assert_equal Rational(1), "1/ 2".to_r
  assert_equal Rational(1), "1/-2".to_r
  assert_equal Rational(1, 2), "1/2/3".to_r
  assert_equal Rational(1), "1.e2".to_r
  assert_equal Rational(3, 2), "3./2".to_r
  assert_equal Rational(1), "1\0".to_r
  # and without one it is 0
  ["", "abc", ".", "-", "- 1", "_1"].each { |s| assert_equal Rational(0), s.to_r, s }
  assert_raise(ZeroDivisionError) { "1/0".to_r }
  assert_raise(ArgumentError) { "1e99999999999".to_r }
end

assert 'Rational#rationalize' do
  r = Rational(311, 100)
  assert_equal r, r.rationalize
  assert_equal r, r.rationalize(0)
  assert_equal Rational(28, 9), r.rationalize(Rational(1, 100))
  assert_equal Rational(28, 9), r.rationalize(Rational(-1, 100))
  assert_equal Rational(-28, 9), (-r).rationalize(Rational(1, 100))
  assert_equal Rational(3), r.rationalize(1)
  assert_raise(NoMethodError) { r.rationalize(nil) }
end

assert 'Integer#numerator, #denominator and #rationalize' do
  assert_equal [-3, 1], [-3.numerator, -3.denominator]
  assert_equal Rational(-3), -3.rationalize
  assert_kind_of Rational, 3.rationalize(Rational(1, 100))
end

assert 'NilClass#rationalize' do
  assert_equal Rational(0), nil.rationalize
  assert_equal Rational(0), nil.rationalize(Rational(1, 100))
end

assert 'Float#numerator and #denominator' do
  skip unless Object.const_defined?(:Float)
  assert_equal [-3, 4], [-0.75.numerator, -0.75.denominator]
  assert_equal [0, 1], [0.0.numerator, 0.0.denominator]
  assert_equal [Float::INFINITY, 1], [Float::INFINITY.numerator, Float::INFINITY.denominator]
  assert_true Float::NAN.numerator.nan?
  assert_equal 1, Float::NAN.denominator
end

assert 'Float#rationalize' do
  skip unless Object.const_defined?(:Float)
  assert_equal Rational(0), 0.0.rationalize
  assert_equal Rational(3), 3.0.rationalize
  assert_equal Rational(1, 2), 0.5.rationalize
  assert_equal Rational(3, 10), 0.3.rationalize
  assert_equal Rational(-157, 50), -3.14.rationalize
  assert_equal Rational(1, 3), (1.0 / 3).rationalize
  assert_equal Rational(22, 7), 3.14.rationalize(Rational(1, 100))
  assert_equal Rational(-22, 7), -3.14.rationalize(-0.01)
  assert_equal 0.75.to_r, 0.75.rationalize(0)
  assert_raise(FloatDomainError) { Float::NAN.rationalize }
  assert_raise(FloatDomainError) { Float::INFINITY.rationalize }
  assert_raise(NoMethodError) { 0.3.rationalize(nil) }
end

assert 'Rational#step' do
  h = Rational(1, 2)
  steps = ->(recv, *args, **kw) do
    a = []
    recv.step(*args, **kw) { |i| a << i; break if a.size == 10 }
    a
  end
  assert_equal [h, Rational(3, 2), Rational(5, 2)], steps.call(h, 3)
  assert_equal [h, Rational(1), Rational(3, 2), Rational(2)], steps.call(h, 2, h)
  assert_equal [h, Rational(0), Rational(-1, 2)], steps.call(h, by: -h, to: -h)
  assert_true steps.call(h, 2, h).all? { |i| Rational === i }
  assert_equal [], steps.call(h, 0)
  assert_same h, h.step(3) { }
  assert_raise(ArgumentError) { h.step(3, 0) { break } }
end

assert 'Rational#step with a Float or without a limit' do
  skip unless Object.const_defined?(:Float)
  h = Rational(1, 2)
  steps = ->(*args) do
    a = []
    h.step(*args) { |i| a << i; break if a.size == 10 }
    assert_true a.all? { |i| Float === i }
    a
  end
  assert_equal [0.5, 1.5], steps.call(2.0)
  assert_equal [0.5, 0.75, 1.0], steps.call(1, 0.25)
  assert_equal [0.5, 1.5, 2.5], steps.call.first(3)
  assert_equal [0.5, 0.0, -0.5], steps.call(nil, -h).first(3)
end
