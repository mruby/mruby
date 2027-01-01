class Rational < Numeric
  #
  # call-seq:
  #   rat.inspect -> string
  #
  # Returns the value as a string for inspection.
  #
  #   Rational(2).inspect      #=> "(2/1)"
  #   Rational(-8, 6).inspect  #=> "(-4/3)"
  #   Rational(1, 2).inspect   #=> "(1/2)"
  #
  def inspect
    "(#{to_s})"
  end

  #
  # call-seq:
  #   rat.to_s -> string
  #
  # Returns the value as a string.
  #
  #   Rational(2).to_s      #=> "2/1"
  #   Rational(-8, 6).to_s  #=> "-4/3"
  #   Rational(1, 2).to_s   #=> "1/2"
  #
  def to_s
    "#{numerator}/#{denominator}"
  end

  #
  # call-seq:
  #   rat <=> numeric -> -1, 0, +1, or nil
  #
  # Returns -1, 0, or +1 depending on whether rat is less than, equal to,
  # or greater than numeric. This is the basis for the tests in the Comparable module.
  # Returns nil if the two values are incomparable.
  #
  #   Rational(2, 3) <=> Rational(2, 3)  #=> 0
  #   Rational(5) <=> 5                  #=> 0
  #   Rational(2, 3) <=> Rational(1, 3)  #=> 1
  #   Rational(1, 3) <=> 1               #=> -1
  #   Rational(1, 3) <=> 0.3             #=> 1
  #
  def <=>(other)
    # An Integer or another Rational is compared exactly, by __cmp, which is
    # what lets a numerator too large for a Float still be told apart and what
    # answers at all in a build carrying no Float. Anything else is compared
    # the way CRuby compares it, through Float.
    c = __cmp(other)
    return c unless false == c
    return nil unless Numeric === other
    self.to_f <=> other.to_f
  rescue
    nil
  end

  #
  # call-seq:
  #   rat.floor(ndigits = 0) -> integer or rational
  #
  # Returns the largest number less than or equal to rat, with ndigits
  # decimal digits (an Integer when ndigits is zero or negative).
  #
  #   Rational(7, 2).floor            #=> 3
  #   Rational(-7, 2).floor           #=> -4
  #   Rational(12345, 100).floor(1)   #=> (617/5)
  #   Rational(12345, 100).floor(-1)  #=> 120
  #
  def floor(ndigits = 0)
    __rounding(ndigits, :floor)
  end

  #
  # call-seq:
  #   rat.ceil(ndigits = 0) -> integer or rational
  #
  # Returns the smallest number greater than or equal to rat, with
  # ndigits decimal digits (an Integer when ndigits is zero or negative).
  #
  #   Rational(7, 2).ceil             #=> 4
  #   Rational(-7, 2).ceil            #=> -3
  #   Rational(12345, 100).ceil(-1)   #=> 130
  #
  def ceil(ndigits = 0)
    __rounding(ndigits, :ceil)
  end

  #
  # call-seq:
  #   rat.truncate(ndigits = 0) -> integer or rational
  #
  # Returns rat truncated toward zero, with ndigits decimal digits (an
  # Integer when ndigits is zero or negative).
  #
  #   Rational(7, 2).truncate         #=> 3
  #   Rational(-7, 2).truncate        #=> -3
  #
  def truncate(ndigits = 0)
    __rounding(ndigits, :truncate)
  end

  #
  # call-seq:
  #   rat.round(ndigits = 0, half: :up) -> integer or rational
  #
  # Returns rat rounded to the nearest number with ndigits decimal digits
  # (an Integer when ndigits is zero or negative). A tie is rounded away
  # from zero (half: :up), to the even neighbour (half: :even), or toward
  # zero (half: :down).
  #
  #   Rational(5, 2).round                #=> 3
  #   Rational(-5, 2).round               #=> -3
  #   Rational(5, 2).round(half: :even)   #=> 2
  #   Rational(5, 2).round(half: :down)   #=> 2
  #   Rational(12345, 100).round(1)       #=> (247/2)
  #
  def round(ndigits = 0, half: :up)
    half = half.to_sym if String === half
    case half
    when nil, :up
      mode = :up
    when :even, :down
      mode = half
    else
      raise ArgumentError, "invalid rounding mode: #{half}"
    end
    __rounding(ndigits, mode)
  end

  #
  # call-seq:
  #   rat.div(numeric) -> integer
  #
  # Returns the quotient of rat and numeric, rounded down to an Integer.
  #
  #   Rational(7, 2).div(Rational(2, 3))   #=> 5
  #   Rational(-7, 2).div(2)               #=> -2
  #
  def div(other)
    raise ZeroDivisionError, "divided by 0" if other == 0
    (self / other).floor
  end

  #
  # call-seq:
  #   rat % numeric       -> rational or float
  #   rat.modulo(numeric) -> rational or float
  #
  # Returns rat - numeric * rat.div(numeric), which has the sign of numeric.
  #
  #   Rational(7, 2) % Rational(2, 3)   #=> (1/6)
  #   Rational(-7, 2) % 2               #=> (1/2)
  #   Rational(7, 2) % 0.75             #=> 0.5
  #
  def %(other)
    self - other * div(other)
  end
  alias modulo %

  #
  # call-seq:
  #   rat.divmod(numeric) -> array
  #
  # Returns [rat.div(numeric), rat % numeric].
  #
  #   Rational(7, 2).divmod(Rational(2, 3))   #=> [5, (1/6)]
  #   Rational(-7, 2).divmod(2)               #=> [-2, (1/2)]
  #
  def divmod(other)
    q = div(other)
    [q, self - other * q]
  end

  #
  # call-seq:
  #   rat.remainder(numeric) -> rational or float
  #
  # Returns what is left of rat divided by numeric with the quotient
  # truncated, which has the sign of rat.
  #
  #   Rational(-7, 2).remainder(2)   #=> (-3/2)
  #   Rational(-7, 2) % 2            #=> (1/2)
  #
  def remainder(other)
    r = self % other
    return r if r == 0 || negative? == (other < 0)
    # NaN is what `%` gives for an infinite numeric
    r == r ? r - other : self
  end

  #
  # call-seq:
  #   rat.rationalize      -> rat
  #   rat.rationalize(eps) -> rational
  #
  # Returns the simplest rational between rat - eps.abs and rat + eps.abs,
  # or rat itself without eps.
  #
  #   Rational(311, 100).rationalize                    #=> (311/100)
  #   Rational(311, 100).rationalize(Rational(1, 100))  #=> (28/9)
  #
  def rationalize(eps = Enumerable::NONE)
    return self if Enumerable::NONE.equal?(eps)
    eps = eps.abs
    return -(-self).rationalize(eps) if negative?
    Rational.__simplest(self - eps, self + eps) || self
  end

  # internal method: the rational of the smallest denominator between a and
  # b, by their continued fractions, or nil if they are equal
  def self.__simplest(a, b)
    return nil if a == b
    p0 = q1 = 0
    p1 = q0 = 1
    until (c = a.ceil) < b
      k = c - 1
      p0, p1 = p1, k * p1 + p0
      q0, q1 = q1, k * q1 + q0
      a, b = 1.quo(b - k), 1.quo(a - k)
    end
    Rational(c * p1 + p0, c * q1 + q0)
  end

  private

  # Scales rat by 10**ndigits and rounds it to an Integer by mode, in
  # Integer arithmetic only, so that the result is exact.
  def __rounding(ndigits, mode)
    raise TypeError, "not an integer" unless Integer === ndigits
    n = numerator
    d = denominator
    if ndigits > 0
      s = 10 ** ndigits
      n *= s
    elsif ndigits < 0
      s = 10 ** -ndigits
      d *= s
    end
    case mode
    when :floor
      q = n / d
    when :ceil
      q = -(-n / d)
    when :truncate
      q = n < 0 ? -(-n / d) : n / d
    else
      a = n < 0 ? -n : n
      t = a * 2 + d
      q = t / (d * 2)
      # a tie, where a/d is k + 1/2 exactly and q is k + 1
      if mode != :up && t % (d * 2) == 0
        q -= 1 if mode == :down || q % 2 == 1
      end
      q = -q if n < 0
    end
    if ndigits > 0
      Rational(q, s)
    elsif ndigits < 0
      q * s
    else
      q
    end
  end
end

class Numeric
  #
  # call-seq:
  #   num.to_r -> rational
  #
  # Returns the value as a rational.
  #
  #   1.to_r        #=> (1/1)
  #   (1+2i).to_r   #=> (1+2i)/1)
  #   nil.to_r      #=> TypeError
  #
  def to_r
    Rational(self, 1)
  end
end

class Integer
  #
  # call-seq:
  #   int.numerator -> int
  #
  # Returns int.
  #
  def numerator
    self
  end

  #
  # call-seq:
  #   int.denominator -> 1
  #
  # Returns 1.
  #
  def denominator
    1
  end

  #
  # call-seq:
  #   int.rationalize(eps = nil) -> rational
  #
  # Returns int as a rational. eps is ignored.
  #
  #   3.rationalize  #=> (3/1)
  #
  def rationalize(_eps = nil)
    to_r
  end
end

class NilClass
  #
  # call-seq:
  #   nil.rationalize(eps = nil) -> (0/1)
  #
  # Returns zero as a rational. eps is ignored.
  #
  def rationalize(_eps = nil)
    to_r
  end
end

class Float
  #
  # call-seq:
  #   float.numerator -> integer
  #
  # Returns the numerator of float.to_r, or float itself if it is not finite.
  #
  #   0.75.numerator  #=> 3
  #
  def numerator
    finite? ? to_r.numerator : self
  end

  #
  # call-seq:
  #   float.denominator -> integer
  #
  # Returns the denominator of float.to_r, or 1 if float is not finite.
  #
  #   0.75.denominator  #=> 4
  #
  def denominator
    finite? ? to_r.denominator : 1
  end

  #
  # call-seq:
  #   float.rationalize      -> rational
  #   float.rationalize(eps) -> rational
  #
  # Returns the simplest rational between float - eps.abs and
  # float + eps.abs. Without eps, it is the simplest one that float
  # stands for.
  #
  #   0.3.rationalize                    #=> (3/10)
  #   0.3.to_r                           #=> (5404319552844595/18014398509481984)
  #   3.14.rationalize(Rational(1, 100)) #=> (22/7)
  #
  def rationalize(eps = Enumerable::NONE)
    unless Enumerable::NONE.equal?(eps)
      eps = eps.abs
      return -(-self).rationalize(eps) if self < 0
      return Rational.__simplest(self - eps, self + eps) || to_r
    end
    return -(-self).rationalize if self < 0
    r = to_r
    # nothing is simpler than a whole number
    return r if r.denominator == 1
    d = 1 << __half_ulp
    n = r.numerator * (d / r.denominator)
    Rational.__simplest(Rational(n - 1, d), Rational(n + 1, d))
  end
end if Object.const_defined?(:Float)
