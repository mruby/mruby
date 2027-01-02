def assert_complex(real, exp)
  assert "assert_complex" do
    assert_float real.real,      exp.real
    assert_float real.imaginary, exp.imaginary
  end
end

assert 'Complex' do
  c = 123i
  assert_equal Complex, c.class
  assert_equal [c.real, c.imaginary], [0, 123]
  c = 123 + -1.23i
  assert_equal Complex, c.class
  assert_equal [c.real, c.imaginary], [123, -1.23]
end

assert 'Complex::polar' do
  assert_complex Complex.polar(3, 0),           (3  +  0i)
  assert_complex Complex.polar(3, Math::PI/2),  (0  +  3i)
  assert_complex Complex.polar(3, Math::PI),    (-3 +  0i)
  assert_complex Complex.polar(3, -Math::PI/2), (0  + -3i)
end

assert 'Complex::rectangular' do
  assert_complex Complex.rectangular(1, 2), (1 + 2i)
end

assert 'Complex#*' do
  assert_complex Complex(2, 3)  * Complex(2, 3),  (-5    + 12i)
  assert_complex Complex(900)   * Complex(1),     (900   + 0i)
  assert_complex Complex(-2, 9) * Complex(-9, 2), (0     - 85i)
  assert_complex Complex(9, 8)  * 4,              (36    + 32i)
  assert_complex Complex(20, 9) * 9.8,            (196.0 + 88.2i)
  assert_complex 4 * Complex(9, 8),               (36    + 32i)
  assert_complex 9.8 * Complex(20, 9),            (196.0 + 88.2i)
end

assert 'Complex#+' do
  assert_complex Complex(2, 3)  + Complex(2, 3) , (4    + 6i)
  assert_complex Complex(900)   + Complex(1)    , (901  + 0i)
  assert_complex Complex(-2, 9) + Complex(-9, 2), (-11  + 11i)
  assert_complex Complex(9, 8)  + 4             , (13   + 8i)
  assert_complex Complex(20, 9) + 9.8           , (29.8 + 9i)
  assert_complex 4 + Complex(9, 8)              , (13   + 8i)
  assert_complex 9.8 + Complex(20, 9)           , (29.8 + 9i)
end

assert 'Complex#-' do
  assert_complex Complex(2, 3)  - Complex(2, 3) , (0    + 0i)
  assert_complex Complex(900)   - Complex(1)    , (899  + 0i)
  assert_complex Complex(-2, 9) - Complex(-9, 2), (7    + 7i)
  assert_complex Complex(9, 8)  - 4             , (5    + 8i)
  assert_complex Complex(20, 9) - 9.8           , (10.2 + 9i)
  assert_complex 4 - Complex(9, 8)              , (-5   - 8i)
  assert_complex 10.5 - Complex(20, 9)          , (-9.5 - 9i)
end

assert 'Complex#-@' do
  assert_complex((-1 - 2i), -Complex(1, 2))
end

assert 'Complex#/' do
  assert_complex Complex(2, 3)  / Complex(2, 3) , (1                  + 0i)
  assert_complex Complex(900)   / Complex(1)    , (900                + 0i)
  assert_complex Complex(-2, 9) / Complex(-9, 2), ((36.0 / 85)        - (77i / 85))
  assert_complex Complex(9, 8)  / 4             , ((9.0 / 4)          + 2i)
  assert_complex Complex(20, 9) / 9.8           , (2.0408163265306123 + 0.9183673469387754i)
  assert_complex 4 / Complex(9, 8)              , (0.2482758620689655 - 0.2206896551724138i)
  assert_complex 9.8 / Complex(20, 9)           , (0.4074844074844075 - 0.1833679833679834i)
  if 1e39.infinite? then
    # MRB_USE_FLOAT32 in effect
    ten = 1e21
    one = 1e20
  else
    ten = 1e201
    one = 1e200
  end
  assert_complex Complex(ten, ten) / Complex(one, one), Complex(10.0, 0.0)
  assert_raise(ZeroDivisionError) { Complex(1,1) / 0 }
  assert_raise(ZeroDivisionError) { Complex(1,1) / Complex(0,0) }
end

assert 'Complex#/ by a Float zero' do
  inf = Float::INFINITY
  parts = ->(c) { [c.real, c.imaginary] }
  nan = ->(c) { c.real.nan? && c.imaginary.nan? }
  assert_equal [inf, -inf], parts.call(Complex(1, -2) / 0.0)
  assert_equal [-inf, inf], parts.call(Complex(1.0, -2.0) / -0.0)
  assert_true nan.call(Complex(0, 0) / 0.0)

  # with exact parts a divisor is only a Float zero where it has a Float
  skip unless Complex(1, 0).real.class == Integer
  assert_equal [inf, inf], parts.call(Complex(1.0, 2.0) / 0)
  assert_equal [inf, inf], parts.call(Complex(1, 2).fdiv(0))
  assert_true nan.call(Complex(1, 2) / Complex(0.0, 0))
  assert_true nan.call(1 / Complex(0.0, 0.0))
  assert_raise(ZeroDivisionError) { Complex(1.0, 2) / 0 }
  assert_raise(ZeroDivisionError) { Complex(1.0, 2.0) / Complex(0, 0) }

  # a negative power divides, too
  assert_equal [inf, 0.0], parts.call(Complex(0.0, 0.0) ** -1)
  assert_equal [-inf, 0.0], parts.call(Complex(-0.0, 0.0) ** -1)
  assert_equal [inf, 0.0], parts.call(Complex(-0.0, 0.0) ** -2)
  tiny = 1.0
  tiny /= 2 while tiny * tiny > 0
  assert_equal [inf, 0.0], parts.call(Complex(tiny, 0.0) ** -2)
  assert_equal [-inf, 0.0], parts.call(Complex(-tiny, 0.0) ** -3)
  # an odd exponent that a Float rounds to an even one
  n = -((1 << 24) + 1)
  assert_equal [-1.0, 0.0], parts.call(Complex(-1.0, 0.0) ** n)
  assert_equal [1.0, 0.0], parts.call(Complex(-1.0, 0.0) ** (n - 1))
  assert_raise(ZeroDivisionError) { Complex(0, 0) ** -1 }
end

assert 'Complex#==' do
  assert_true  Complex(2, 3)  == Complex(2, 3)
  assert_true  Complex(5)     == 5
  assert_true  Complex(0)     == 0.0
  assert_true  5 == Complex(5)
  assert_true  0.0 == Complex(0)
end

assert 'Complex#eql?' do
  assert_true  Complex(1, 2).eql?(Complex(1, 2))
  assert_false Complex(1, 0).eql?(1)
  assert_false Complex(0, 0).eql?(0.0)
  assert_false 1.eql?(Complex(1, 0))
  assert_false Complex(1, 0).eql?(nil)
end

assert 'Complex#abs' do
  assert_float Complex(-1).abs,        1
  assert_float Complex(3.0, -4.0).abs, 5.0
  if 1e39.infinite? then
    # MRB_USE_FLOAT32 in effect
    exp = 125
  else
    exp = 1021
  end
  assert_true Complex(3.0*2.0**exp, 4.0*2.0**exp).abs.finite?
  assert_float Complex(3.0*2.0**exp, 4.0*2.0**exp).abs, 5.0*2.0**exp
end

assert 'Complex#abs2' do
  assert_float Complex(-1).abs2,        1
  assert_float Complex(3.0, -4.0).abs2, 25.0
end

assert 'Complex#arg' do
  assert_float Complex.polar(3, Math::PI/2).arg, 1.5707963267948966
end

assert 'Complex#conjugate' do
  assert_complex Complex(1, 2).conjugate, (1 - 2i)
end

assert 'Complex#fdiv' do
  assert_complex Complex(11, 22).fdiv(3), (3.6666666666666665 + 7.333333333333333i)
end

assert 'Complex#imaginary' do
  assert_float Complex(7).imaginary    , 0
  assert_float Complex(9, -4).imaginary, -4
end

assert 'Complex#polar' do
  assert_equal Complex(1, 2).polar, [2.23606797749979, 1.1071487177940904]
end

assert 'Complex#real' do
  assert_float Complex(7).real,     7
  assert_float Complex(9, -4).real, 9
end

assert 'Complex#real?' do
  assert_false Complex(1).real?
end

assert 'Complex::rectangular' do
  assert_equal Complex(1, 2).rectangular, [1, 2]
end

assert 'Complex::to_c' do
  assert_equal Complex(1, 2).to_c, Complex(1, 2)
end

assert 'Complex::to_f' do
  assert_float Complex(1, 0).to_f, 1.0
  assert_raise(RangeError) do
    Complex(1, 2).to_f
  end
end

assert 'Complex::to_i' do
  assert_equal Complex(1, 0).to_i, 1
  assert_raise(RangeError) do
    Complex(1, 2).to_i
  end
end

assert 'Complex#to_s' do
  assert_equal "1.0+2.0i", Complex(1.0, 2.0).to_s
  assert_equal "1.0-2.0i", Complex(1.0, -2.0).to_s
  assert_equal "1.0+0.0i", Complex(1.0, 0.0).to_s
  assert_equal "1.0-0.0i", Complex(1.0, -0.0).to_s
  assert_equal "-0.0-0.0i", Complex(-0.0, -0.0).to_s
  assert_equal "(1.0-0.0i)", Complex(1.0, -0.0).inspect
  assert_equal "1.0+Infinity*i", Complex(1.0, 1.0 / 0).to_s
  assert_equal "1.0-Infinity*i", Complex(1.0, -1.0 / 0).to_s
  assert_equal "0.0+NaN*i", Complex(0.0, 0.0 / 0).to_s
end

assert 'Complex#frozen?' do
  assert_predicate(1i, :frozen?)
  assert_predicate(Complex(2,3), :frozen?)
  assert_predicate(4+5i, :frozen?)
end

assert 'Complex#**' do
  assert_complex Complex(2, 3) ** 2, Complex(-5, 12)
  assert_complex Complex(2, 3) ** 0, Complex(1, 0)
  assert_complex Complex(2, 3) ** 1, Complex(2, 3)
  assert_complex Complex(2, 3) ** Complex(1, 0), Complex(2, 3)
  assert_complex Complex(0, 1) ** 2, Complex(-1, 0)
  assert_complex Complex(0, 1) ** Complex(0, 1), Complex(Math::E ** (-Math::PI / 2), 0)
end

# An MRB_COMPLEX_FLOAT_ONLY build coerces every part through Float; the
# tests below ask about exact parts, so each skips itself there. The probe
# sits outside the assert helpers, as does the bigint one further down, so
# no rescue inside a helper can swallow what it asks.
complex_exact = Complex(1, 0).real.class == Integer

assert 'Complex#<=> compares exact real parts' do
  skip "float-only build" unless complex_exact
  begin
    big = 2 ** 1000
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_equal(-1, Complex(big, 0) <=> Complex(big + 1, 0))
  assert_nil Complex(1, 1) <=> Complex(2, 1)
end

assert 'Complex parts keep their class' do
  skip "float-only build" unless complex_exact
  assert_equal Integer, Complex(1, 2).real.class
  assert_equal Integer, Complex(1, 2).imaginary.class
  assert_equal [1, 2], Complex(1, 2).rectangular
  assert_equal Float, Complex(1.5, 2).real.class
  assert_equal Integer, Complex(1.5, 2).imaginary.class
  assert_equal [1.5, 2.5], Complex(1.5, 2.5).rectangular
  assert_equal [0, 0], nil.to_c.rectangular
  assert_equal Integer, nil.to_c.real.class
  assert_equal Integer, 1.to_c.real.class
  assert_equal Integer, (-42.i).imaginary.class
end

assert 'Complex#to_s with exact parts' do
  skip "float-only build" unless complex_exact
  assert_equal "2+0i", Complex(2).to_s
  assert_equal "-8+6i", Complex(-8, 6).to_s
  assert_equal "1-2i", Complex(1, -2).to_s
  assert_equal "0-42i", (-42.i).to_s
  assert_equal "(2+0i)", Complex(2).inspect
  assert_equal "(1-2i)", Complex(1, -2).inspect
  assert_equal "2.0+2i", (Complex(1, 2) + 1.0).to_s
end

assert 'exact arithmetic keeps exact parts' do
  skip "float-only build" unless complex_exact
  c = Complex(1, 2) * Complex(3, 4)
  assert_equal [-5, 10], c.rectangular
  assert_equal Integer, c.real.class
  c = Complex(1, 2) + Complex(3, 4)
  assert_equal [4, 6], c.rectangular
  assert_equal Integer, c.real.class
  c = 2 - Complex(1, 2)
  assert_equal [1, -2], c.rectangular
  assert_equal Integer, c.real.class
  c = 3 * Complex(1, 2)
  assert_equal [3, 6], c.rectangular
  assert_equal Integer, c.real.class
end

assert 'a real scalar touches only the part it lands on' do
  skip "float-only build" unless complex_exact
  c = Complex(1, 2) + 1.0
  assert_equal Float, c.real.class
  assert_equal Integer, c.imaginary.class
  assert_equal [2.0, 2], c.rectangular
  c = Complex(1, 2) - 1.0
  assert_equal Integer, c.imaginary.class
  c = Complex(1, 2) * 2.0
  assert_equal Float, c.imaginary.class
end

assert 'Complex#** with an integer exponent is exact' do
  skip "float-only build" unless complex_exact
  c = Complex(1, 2) ** 2
  assert_equal [-3, 4], c.rectangular
  assert_equal Integer, c.real.class
  c = Complex(1, 2) ** 0
  assert_equal [1, 0], c.rectangular
  assert_equal Integer, c.real.class
end

assert 'Complex#** with an integer exponent multiplies float parts exactly' do
  c = Complex(1.0, 2.0) ** 2
  assert_equal [-3.0, 4.0], c.rectangular
  assert_equal Float, c.real.class
end

assert 'Complex#== converts across part classes' do
  assert_true Complex(1, 2) == Complex(1.0, 2.0)
  assert_true Complex(2, 0) == 2
  assert_true Complex(2, 0) == 2.0
  assert_false Complex(2, 1) == 2
  assert_false Complex(1, 2) == Complex(2, 1)
end

assert 'Complex#eql? and #hash key by part class' do
  skip "float-only build" unless complex_exact
  assert_true Complex(1, 2).eql?(Complex(1, 2))
  assert_false Complex(1, 2).eql?(Complex(1.0, 2.0))
  assert_false Complex(1, 2).eql?(1)
  assert_equal Complex(1, 2).hash, Complex(1, 2).hash
  assert_equal Complex(1.0, 2.0).hash, Complex(1.0, 2.0).hash
  assert_not_equal Complex(1, 2).hash, Complex(1.0, 2.0).hash
end

assert 'the two float zeros are one hash key' do
  assert_equal Complex(1.0, 0.0).hash, Complex(1.0, -0.0).hash
  assert_true Complex(1.0, 0.0).eql?(Complex(1.0, -0.0))
end

assert 'Complex#to_i and #to_f with exact parts' do
  assert_equal 3, Complex(3, 0).to_i
  assert_equal Integer, Complex(3, 0).to_i.class
  assert_float 3.0, Complex(3, 0).to_f
  assert_raise(RangeError) { Complex(3, 4).to_i }
  assert_raise(RangeError) { Complex(3, 4).to_f }
end

assert 'Complex#to_i of an infinite or NaN real part' do
  assert_raise(FloatDomainError) { Complex(Float::NAN, 0).to_i }
  assert_raise(FloatDomainError) { Complex(Float::INFINITY, 0).to_i }
  assert_raise(FloatDomainError) { Complex(-Float::INFINITY, 0).to_i }
end

assert 'Complex#abs2 with exact parts' do
  skip "float-only build" unless complex_exact
  assert_equal 1, Complex(-1).abs2
  assert_equal Integer, Complex(-1).abs2.class
  assert_float 25.0, Complex(3.0, -4.0).abs2
end

complex_test_bigint = begin
  10 ** 20
rescue RangeError
  nil
end

assert 'Complex holds a Bigint part' do
  skip "float-only build" unless complex_exact
  skip "no bigint in this build" unless complex_test_bigint
  big = complex_test_bigint
  c = Complex(big, 0)
  assert_equal big, c.real
  assert_equal big * 2, (c * 2).real
  assert_equal big + 1, (c + 1).real
  assert_true c == big
  assert_equal big, c.to_i
end

assert 'Integer#quo with a Complex' do
  assert_equal Complex(0.5, -0.5), 1.quo(Complex(1.0, 1.0))
  assert_equal Complex(0.5, 0), 1.quo(Complex(2, 0))
  assert_kind_of Complex, 1.quo(Complex(2, 0))
  assert_raise(ZeroDivisionError) { 1.quo(Complex(0, 0)) }
  skip "no bigint in this build" unless complex_test_bigint
  assert_equal complex_test_bigint / Complex(1.0, 1.0), complex_test_bigint.quo(Complex(1.0, 1.0))
end

assert 'Integer#** and Float#** with a Complex' do
  z = Complex(2, 0) ** Complex(1, 2)
  assert_complex 2 ** Complex(1, 2), z
  assert_complex 2.0 ** Complex(1, 2), z
  assert_complex 2 ** Complex(1, 2), Complex(2 * Math.cos(2 * Math.log(2)), 2 * Math.sin(2 * Math.log(2)))
  assert_complex 2 ** Complex(3, 0), Complex(8, 0)
  assert_complex 2.5 ** Complex(2, 0), Complex(6.25, 0)
  assert_kind_of Complex, 2 ** Complex(3, 0)
  assert_kind_of Complex, 2.5 ** Complex(2, 0)
  skip "no bigint in this build" unless complex_test_bigint
  big = complex_test_bigint
  assert_kind_of Complex, big ** Complex(0, 1)
  assert_equal big * big, (big ** Complex(2, 0)).real if complex_exact
end

assert 'Complex#** with a Complex whose imaginary part is zero' do
  assert_equal Complex(1, 0), Complex(0, 0) ** Complex(0, 0)
  assert_equal Complex(1, 0), Complex(0.0, 0.0) ** Complex(0.0, 0.0)
  skip "float-only build" unless complex_exact
  c = Complex(1, 2) ** Complex(2, 0)
  assert_equal [-3, 4], c.rectangular
  assert_equal Integer, c.real.class
end

assert 'Complex#** of zero with a Complex' do
  assert_equal Complex(0, 0), Complex(0, 0) ** Complex(1, 2)
  assert_equal Complex(0, 0), 0 ** Complex(1, 2)
  assert_equal Complex(0, 0), 0.0 ** Complex(0.5, 1)
  assert_true (Complex(0, 0) ** Complex(1, Float::NAN)).real.nan?
  assert_true (Complex(0, 0) ** Complex(1, Float::INFINITY)).real.nan?
end

assert 'Complex#** on the real axis past the range of Float' do
  inf = Float::INFINITY
  big = 2.0
  big *= big while big * big < inf
  assert_equal [inf, 0.0], (Complex(big, 0.0) ** 2).rectangular
  assert_equal [-inf, 0.0], (Complex(-big, 0.0) ** 3).rectangular
  assert_equal [inf, 0.0], (big ** Complex(2, 0)).rectangular if complex_exact
end

assert 'Complex#** off the real axis past the range of Float' do
  inf = Float::INFINITY
  big = 2.0
  big *= big while big * big < inf
  # the imaginary axis
  assert_equal [-inf, 0.0], (Complex(0.0, big) ** 2).rectangular
  assert_equal [0.0, -inf], (Complex(0.0, big) ** 3).rectangular
  assert_equal [0.0, 0.0], (Complex(0.0, big) ** -4).rectangular
  assert_equal [-inf, 0.0], (Complex(0.0, 1 / big / big) ** -2).rectangular
  # the diagonals
  assert_equal [0.0, inf], (Complex(big, big) ** 2).rectangular
  assert_equal [-inf, -inf], (Complex(big, -big) ** 3).rectangular
  assert_equal [-inf, 0.0], (Complex(-big, big) ** 4).rectangular
  assert_equal [0.0, 0.0], (Complex(-big, -big) ** -3).rectangular
  # a diagonal where only f**-4 is out of range, and not f**-3
  f = big ** 0.58
  [f, 1 / f].each do |x|
    c = Complex(x, x) ** -3
    assert_float(-1.0, c.real * 4 * x * x * x)
    assert_float(-1.0, c.imaginary * 4 * x * x * x)
  end
  # anywhere else
  assert_equal [0.0, 0.0], (Complex(big, 3.0) ** -4).rectangular
  assert_equal [-inf, -2.0], (Complex(-1 / big, big) ** 2).rectangular
end

assert 'Complex#** of Float parts on the axes and the diagonals' do
  [Complex(0.0, 2.0), Complex(0.0, -2.0), Complex(2.0, 2.0),
   Complex(-2.0, 2.0), Complex(-2.0, -2.0), Complex(2.0, -2.0)].each do |c|
    z = Complex(1.0, 0.0)
    1.upto(9) do |n|
      z *= c
      assert_equal z, c ** n
      assert_equal Complex(1.0, 0.0), z * c ** -n
    end
  end
end

assert 'Integer#+, #- and #* of a Bigint and a Complex' do
  skip "no bigint in this build" unless complex_test_bigint
  big = complex_test_bigint
  assert_equal Complex(big + 1, 2), big + Complex(1, 2)
  assert_equal Complex(big - 1, -2), big - Complex(1, 2)
  assert_equal Complex(big, big * 2), big * Complex(1, 2)
  assert_equal Complex(1, 2) + big, big + Complex(1, 2)
end

assert('Complex#/ by a divisor with a NaN real part and a zero imaginary part') do
  # the divisor is not zero, so this is NaN, not ZeroDivisionError; the
  # quotient used to come from a C division by zero
  z = Complex(1, 1) / Complex(Float::NAN, 0)
  assert_true z.real.nan?
  assert_true z.imaginary.nan?
end

assert 'Complex#** with exact parts stops where Integer#** does' do
  skip "no bigint in this build" unless complex_test_bigint
  # the parts double in length at every squaring; unbounded, this never ends
  assert_raise(RangeError) { Complex(1, 2) ** 1_000_000_000 }
  assert_raise(RangeError) { Complex(1, 2) ** -1_000_000_000 }
  # a result that stays small is not refused for its exponent
  assert_equal Complex(1, 0), Complex(0, 1) ** 1_000_000_000
  assert_equal Complex(0, 1), Complex(0, 1) ** 1_000_000_001
  # float parts do not grow
  assert_kind_of Complex, Complex(1.0, 2) ** 1_000_000_000
end

assert('Complex#dup and #clone') do
  n = Complex(1, 2)
  assert_same n, n.dup
  assert_same n, n.clone
  assert_same n, n.clone(freeze: true)
  assert_raise(ArgumentError) { n.clone(freeze: false) }
end

assert 'Complex has no #step' do
  assert_raise(NoMethodError) { Complex(1, 0).step(3) { break } }
end

assert 'String#to_c' do
  {
    "1+2i" => Complex(1, 2), "-1-2i" => Complex(-1, -2), "3" => Complex(3, 0),
    "3i" => Complex(0, 3), "-i" => Complex(0, -1), "1+i" => Complex(1, 1),
    "1-J" => Complex(1, -1), "2.5+1e2i" => Complex(2.5, 100.0),
    "1_0+2_0i" => Complex(10, 20), ".5" => Complex(0.5, 0),
    " 1+2i x" => Complex(1, 2), "1 +2i" => Complex(1, 0), "1+2" => Complex(1, 0),
    "1__0" => Complex(1, 0), "1.i" => Complex(1, 0), "1e" => Complex(1, 0),
    "" => Complex(0, 0), "x" => Complex(0, 0), "+" => Complex(0, 0), "@1" => Complex(0, 0),
    "2@0" => Complex(2, 0.0), "1@" => Complex(1, 0),
  }.each do |s, c|
    assert_equal c, s.to_c, s
  end
  assert_equal Complex.polar(2, 1.5), "2@1.5".to_c
  assert_equal Complex.polar(2, -1), "2@-1".to_c
  # exact with mruby-rational
  assert_equal Complex(0.5, 0.75), "1/2+3/4i".to_c
end

assert 'Kernel#Complex with a String' do
  assert_equal Complex(1, 2), Complex("1+2i")
  assert_equal Complex(1, 2), Complex(" 1+2i\n")
  assert_equal Complex(1, 2), Complex("1", "2")
  assert_equal Complex(1, 3), Complex("1+2i", 1)
  assert_equal Complex(-1, 1), Complex(1, "1+2i")
  ["", "x", "1+2", "1+2ix", "1 +2i", "1__0", "1_", "1.", "1e", "1@", "1+2i\0"].each do |s|
    assert_raise(ArgumentError, s) { Complex(s) }
  end
  assert_raise_with_message(ArgumentError, 'invalid value for convert(): "x"') { Complex("x") }
end

assert 'Kernel#Complex with a Complex' do
  z = Complex(1, 2)
  assert_equal z, Complex(z)
  assert_equal Complex(1, 5), Complex(z, 3)
  assert_equal Complex(-1, 3), Complex(z, z)
  assert_equal Complex(1, 1), Complex(3, z)
  # an imaginary part of 0.0 is left out beside another argument
  assert_equal Complex(1, 2), Complex(Complex(1, 0.0), 2)
  assert_equal Complex(1, 3), Complex(1, Complex(3, 0.0))

  # an infinite part leaves the other one alone
  inf = Float::INFINITY
  c = Complex(z, inf)
  assert_equal [1, inf], [c.real, c.imaginary]
  c = Complex(1, Complex(2, inf))
  assert_equal [-inf, 2], [c.real, c.imaginary]
end

assert 'Kernel#Complex with exception: false' do
  assert_equal Complex(1, 2), Complex("1+2i", exception: false)
  assert_equal Complex(1, 2), Complex(1, 2, exception: false)
  ["x", "", "1+2", nil, :a, [], {a: 1}, Object.new].each do |v|
    assert_nil Complex(v, exception: false)
    assert_nil Complex(v, 1, exception: false)
    assert_nil Complex(1, v, exception: false)
  end
  assert_raise(ArgumentError) { Complex("x", exception: true) }
  assert_raise_with_message(ArgumentError, "unknown keyword: :foo") { Complex(1, foo: 1) }

  # a jump out of the conversion is not an error
  c = Class.new(Numeric) do
    def initialize(&b); @b = b; end
    def to_f; @b.call; end
  end
  jump = -> { Complex(c.new { return :left }, exception: false); :stayed }
  assert_equal :left, jump.call
end

assert 'Complex#== of Float parts and a Bigint' do
  skip "no bigint in this build" unless complex_test_bigint
  big = complex_test_bigint
  assert_false Complex(1.0, 2.0) == big
  assert_false big == Complex(1.0, 2.0)
  assert_false big == Complex(big.to_f, 1.0)
  assert_true Complex(big.to_f, 0.0) == big + 1
  assert_true Complex(big.to_f, 0.0) == big.to_f.to_i
  assert_true big.to_f.to_i == Complex(big.to_f, 0.0)
end
