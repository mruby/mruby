# The exact-division path of mruby-complex answers in Rationals, so its
# tests need both gems in the state. This gem test-depends on mruby-complex
# wherever the build has a Float, which is the state these run in; the
# complex gem cannot declare the mirror dependency without closing a cycle.
# An MRB_COMPLEX_FLOAT_ONLY build has no exact parts to ask about, which is
# what the second question detects.

if Object.const_defined?(:Complex) && Complex(1, 0).real.class == Integer
  assert 'Complex#/ is exact without a Float part' do
    c = Complex(1, 2) / 2
    assert_equal Rational(1, 2), c.real
    assert_equal Rational, c.real.class
    assert_equal 1, c.imaginary
    assert_equal Integer, c.imaginary.class

    c = Complex(9, 8) / 4
    assert_equal Rational(9, 4), c.real
    assert_equal 2, c.imaginary

    c = Complex(1, 2) / Complex(3, 4)
    assert_equal Rational(11, 25), c.real
    assert_equal Rational(2, 25), c.imaginary

    c = 1 / Complex(1, 2)
    assert_equal Rational(1, 5), c.real
    assert_equal Rational(-2, 5), c.imaginary

    assert_raise(ZeroDivisionError) { Complex(1, 2) / 0 }
    assert_raise(ZeroDivisionError) { Complex(1, 2) / Complex(0, 0) }
  end

  assert 'Complex#/ with a Float anywhere divides that part as a float' do
    c = Complex(2.0, 2) / 2
    assert_float 1.0, c.real
    assert_equal Float, c.real.class
    assert_equal 1, c.imaginary
    assert_equal Integer, c.imaginary.class

    c = Complex(1, 2) / 2.0
    assert_equal Float, c.real.class
    assert_float 0.5, c.real
  end

  assert 'String#to_c and Kernel#Complex with a fraction are exact' do
    c = "1/3-2.5/4i".to_c
    assert_equal Rational(1, 3), c.real
    assert_equal Rational(-5, 8), c.imaginary
    assert_equal Rational(1, 3), Complex("1/3").real
    # an exact 0, of any class
    assert_equal Integer, Complex("0/3i").imaginary.class
    assert_raise(ZeroDivisionError) { Complex("1/0") }
    assert_raise(ZeroDivisionError) { Complex("1/0", exception: false) }
  end

  assert 'Rational#** with a Complex' do
    c = Rational(3, 2) ** Complex(2, 0)
    assert_kind_of Complex, c
    assert_equal Rational(9, 4), c.real
    assert_equal Rational, c.real.class
    c = Rational(1, 2) ** Complex(1, 1)
    d = Complex(0.5, 0) ** Complex(1, 1)
    assert_float d.real, c.real
    assert_float d.imaginary, c.imaginary
  end

  assert 'Rational#** with a Complex stops where Rational#** does' do
    # past the limit of Integer#**, and past Integer itself without bigint
    assert_raise(RangeError) { Rational(2, 1) ** Complex(2_000_000, 0) }
    assert_raise(RangeError) { Rational(2, 1) ** Complex(-2_000_000, 0) }
    assert_equal Complex(Rational(4, 9), 0), Rational(3, 2) ** Complex(-2, 0)
  end

  assert 'Complex#** with a negative exponent is exact' do
    c = Complex(1, 2) ** -2
    assert_equal Rational(-3, 25), c.real
    assert_equal Rational(-4, 25), c.imaginary

    # a part too small for a Float is no zero
    shift = 2000
    big = begin; 1 << shift; rescue RangeError; nil; end
    skip unless big
    assert_equal big, (Complex(Rational(1, big), 0) ** -1).real
  end

  assert 'Complex holds a Rational part' do
    c = Complex(Rational(1, 3), 0)
    assert_equal Rational(1, 3), c.real
    assert_equal "1/3+0i", c.to_s
    assert_equal "((1/3)+0i)", c.inspect
    assert_equal "(0+(1/2)*i)", Complex(0, Rational(1, 2)).inspect
    assert_equal "(0-(1/2)*i)", Complex(0, Rational(-1, 2)).inspect
    assert_equal "0-1/2i", Complex(0, Rational(-1, 2)).to_s
  end

  assert 'Complex#to_r keeps a Rational real part' do
    assert_equal Rational(1, 3), Complex(Rational(1, 3), 0).to_r
    assert_equal Rational(1, 1), Complex(1, 0).to_r
  end

  assert 'Complex#to_i truncates a Rational real part' do
    assert_equal 3, Complex(Rational(7, 2), 0).to_i
    assert_equal(-3, Complex(Rational(-7, 2), 0).to_i)
  end

  assert 'a Rational scalar touches only the part it lands on' do
    c = Rational(1, 2) + Complex(1, 2)
    assert_equal Rational(3, 2), c.real
    assert_equal 2, c.imaginary
    assert_equal Integer, c.imaginary.class

    c = Complex(Rational(1, 2), 3) * 2
    assert_equal Rational(1, 1), c.real
    assert_equal 6, c.imaginary
    assert_equal Integer, c.imaginary.class
  end

  assert 'Complex#== reaches a Rational part' do
    assert_true Complex(Rational(1, 2), 0) == Rational(1, 2)
    assert_true Complex(Rational(4, 2), 0) == 2
    assert_true Complex(Rational(1, 2), 0) == 0.5
    assert_false Complex(Rational(1, 2), 1) == Rational(1, 2)
  end
end

if Object.const_defined?(:Complex)
  assert 'Complex#/ by a Rational zero' do
    assert_raise(ZeroDivisionError) { Complex(1, 2) / Rational(0, 1) }
  end
end

if Object.const_defined?(:Complex)
  assert 'Complex#** by a whole Rational' do
    c = Complex(1, 2) ** Rational(2, 1)
    assert_equal "(-3+4i)", c.inspect
    assert_equal "(1+0i)", (Complex(1, 2) ** Rational(0, 1)).inspect
    assert_equal "(1+2i)", (Complex(1, 2) ** Rational(1, 1)).inspect
    assert_raise(ZeroDivisionError) { Complex(0, 0) ** Rational(-2, 1) }
  end if Complex(1, 2).real.is_a?(Integer)

  assert 'Complex#** of Rational parts' do
    c = Complex(Rational(1, 2), Rational(1, 3))
    assert_equal Complex(Rational(5, 36), Rational(1, 3)), c ** 2
    assert_equal Complex(Rational(-1, 24), Rational(23, 108)), c ** 3
    assert_equal Complex(Rational(18, 13), Rational(-12, 13)), c ** -1
    assert_equal Complex(Rational(-3, 4), 1), Complex(Rational(1, 2), 1) ** 2
  end if Complex(1, 2).real.is_a?(Integer)

  assert 'Complex#** of Rational parts too large for an Integer' do
    begin
      a = Rational(10 ** 25, 3)
    rescue RangeError
      skip "no Bigint"
    end
    skip "no Bigint" unless a.numerator.is_a?(Integer)
    c = Complex(a, Rational(-2, 3))
    assert_equal c * c * c, c ** 3
    assert_equal Complex(1, 0), c ** -2 * c * c
    c = Complex(Rational(1, 2), 1)
    assert_equal c ** 50 * c ** 50, c ** 100
    assert_raise(RangeError) { c ** 2_000_000 }
    assert_raise(RangeError) { c ** -2_000_000 }
  end if Complex(1, 2).real.is_a?(Integer)
end
