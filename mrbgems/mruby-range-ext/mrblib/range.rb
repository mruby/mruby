class Range
  ##
  # call-seq:
  #    rng.first    -> obj
  #    rng.first(n) -> an_array
  #
  # Returns the first object in the range, or an array of the first `n`
  # elements.
  #
  #   (10..20).first     #=> 10
  #   (10..20).first(3)  #=> [10, 11, 12]
  #
  def first(*args)
    raise RangeError, "cannot get the first element of beginless range" if self.begin.nil?
    return self.begin if args.empty?

    raise ArgumentError, "wrong number of arguments (given #{args.length}, expected 1)" unless args.length == 1
    nv = args[0]
    n = Integer.__ensure(nv)
    raise ArgumentError, "negative array size (or size too big)" unless 0 <= n
    ary = []
    each do |i|
      break if n <= 0
      ary.push(i)
      n -= 1
    end
    ary
  end

  ##
  # call-seq:
  #    rng.last    -> obj
  #    rng.last(n) -> an_array
  #
  # Returns the last object in the range,
  # or an array of the last `n` elements.
  #
  # Note that with no arguments `last` will return the object that defines
  # the end of the range even if #exclude_end? is `true`.
  #
  #   (10..20).last      #=> 20
  #   (10...20).last     #=> 20
  #   (10..20).last(3)   #=> [18, 19, 20]
  #   (10...20).last(3)  #=> [17, 18, 19]
  def last(*args)
    raise RangeError, "cannot get the last element of endless range" if self.end.nil?
    return self.end if args.empty?

    raise ArgumentError, "wrong number of arguments (given #{args.length}, expected 1)" unless args.length == 1
    nv = args[0]
    n = Integer.__ensure(nv)
    raise ArgumentError, "negative array size (or size too big)" unless 0 <= n
    if Integer === self.begin && Integer === self.end
      ary = []
      return ary if n == 0
      val = self.end
      val -= 1 if exclude_end?
      return ary if val < self.begin
      while n > 0
        ary << val
        break if val == self.begin
        val -= 1
        n -= 1
      end
      return ary.reverse
    end
    return self.to_a.last(n)
  end

  ##
  # call-seq:
  #    rng.max                   -> obj
  #    rng.max {|a,b| block }    -> obj
  #    rng.max(n)                -> an_array
  #    rng.max(n) {|a,b| block } -> an_array
  #
  # Returns the maximum value in the range, which is its end unless that is
  # excluded, or nil if the range is empty. An excluded end has to be an
  # Integer, with an Integer to begin from, unless it is not a number at all:
  # the elements are then walked, as they are for a block.
  #
  # With `n`, returns an array of the `n` last elements, the last first. A
  # block for these needs mruby-enum-ext.
  #
  #   (10..20).max      #=> 20
  #   (10...20).max     #=> 19
  #   (..20).max        #=> 20
  #   ('a'..'z').max    #=> "z"
  #   ('a'...'z').max   #=> "y"
  #   (10..20).max(3)   #=> [20, 19, 18]
  #
  def max(n = nil, &block)
    val = self.begin
    last = self.end
    raise RangeError, "cannot get the maximum of endless range" if last.nil?

    if block || (exclude_end? && !(Numeric === last))
      raise RangeError, "cannot get the maximum of beginless range with custom comparison method" if val.nil?
      return super(&block) if n.nil?
      return super(n, &block) if block
    end

    unless n.nil?
      return last(n).reverse unless Integer === last && (val.nil? || Integer === val)
      n = Integer.__ensure(n)
      raise ArgumentError, "negative array size (or size too big)" if n < 0
      ary = []
      return ary if n == 0 || (val && (exclude_end? ? val >= last : val > last))
      last -= 1 if exclude_end?
      # no step past the last element, which may be the least Integer there is
      while true
        ary << last
        n -= 1
        return ary if n == 0 || last == val
        last -= 1
      end
    end

    cmp = val.nil? ? -1 : val <=> last
    raise ArgumentError, "comparison of #{val.class} with #{last.class} failed" if cmp.nil?
    return nil if cmp > 0
    return last unless exclude_end?

    raise TypeError, "cannot exclude non Integer end value" unless Integer === last
    return nil if cmp == 0
    raise TypeError, "cannot exclude end value with non Integer begin value" unless val.nil? || Integer === val
    last - 1
  end

  ##
  # call-seq:
  #    rng.min                   -> obj
  #    rng.min {|a,b| block }    -> obj
  #    rng.min(n)                -> an_array
  #    rng.min(n) {|a,b| block } -> an_array
  #
  # Returns the minimum value in the range, which is its begin, or nil if the
  # range is empty. The elements are walked for a block alone.
  #
  # With `n`, returns an array of the `n` first elements. A block for these
  # needs mruby-enum-ext.
  #
  #   (10..20).min      #=> 10
  #   (10..).min        #=> 10
  #   ('a'..'z').min    #=> "a"
  #   (10..20).min(3)   #=> [10, 11, 12]
  #
  def min(n = nil, &block)
    val = self.begin
    last = self.end
    raise RangeError, "cannot get the minimum of beginless range" if val.nil?

    if block
      raise RangeError, "cannot get the minimum of endless range with custom comparison method" if last.nil?
      return n.nil? ? super(&block) : super(n, &block)
    end
    return first(n) unless n.nil?

    cmp = last.nil? ? -1 : val <=> last
    raise ArgumentError, "comparison of #{val.class} with #{last.class} failed" if cmp.nil?
    return nil if cmp > 0 || (cmp == 0 && exclude_end?)
    val
  end

  ##
  # call-seq:
  #    rng.minmax                   -> [min, max]
  #    rng.minmax {|a,b| block }    -> [min, max]
  #
  # Returns what #min and #max do, for a block as well.
  #
  #   (10..20).minmax   #=> [10, 20]
  #   (1..2.5).minmax   #=> [1, 2.5]
  #
  def minmax(&block)
    [min(&block), max(&block)]
  end

  ##
  # call-seq:
  #    rng.overlap?(other_range) -> true or false
  #
  # Returns true if self and other_range have at least one element in common,
  # false otherwise.
  #
  #   (1..5).overlap?(4..6) #=> true
  #   (1..5).overlap?(7..9) #=> false
  #
  def overlap?(other)
    raise TypeError, "argument must be a range" unless Range === other

    self_begin = self.begin
    other_end = other.end
    other_excl = other.exclude_end?

    return false if __empty_range?(self_begin, other_end, other_excl)

    other_begin = other.begin
    self_end = self.end
    self_excl = self.exclude_end?

    return false if __empty_range?(other_begin, self_end, self_excl)
    return true if self_begin == other_begin

    return false if __empty_range?(self_begin, self_end, self_excl)
    return false if __empty_range?(other_begin, other_end, other_excl)

    true
  end

  ##
  # call-seq:
  #    rng.step(n = 1) {|obj| block }  -> rng
  #    rng.step(n = 1)                 -> an_enumerator
  #    rng % n                         -> an_enumerator
  #
  # Iterates over the range, adding `n` to each element to get the next
  # one. A negative `n` steps down a numeric range. A range of floats
  # takes each element as `begin + i * n`, so that errors do not add up.
  # A range of strings or symbols with an Integer `n` takes every `n`th
  # element of #each.
  #
  #   (1..10).step(3).to_a         #=> [1, 4, 7, 10]
  #   (1.0...2.0).step(0.5).to_a   #=> [1.0, 1.5]
  #   (10..1).step(-3).to_a        #=> [10, 7, 4, 1]
  #   ("a".."e").step(2).to_a      #=> ["a", "c", "e"]
  #
  def step(n = 1, &block)
    b = self.begin
    e = self.end
    if Numeric === b || (b.nil? && Numeric === e)
      raise TypeError, "#{n.class} can't be coerced into #{(b || e).class}" unless Numeric === n
      raise ArgumentError, "step can't be 0" if n == 0
    end
    return to_enum(:step, n) { nil } unless block
    raise ArgumentError, "#step iteration for beginless ranges is meaningless" if b.nil?

    if Numeric === b && (e.nil? || Numeric === e)
      if Object.const_defined?(:Float) && (Float === b || Float === e || Float === n)
        __float_step(b.to_f, e, n.to_f, exclude_end?, &block)
      else
        __add_step(b, e, n, 0 < n, &block)
      end
    elsif (String === b || Symbol === b) && Integer === n
      raise ArgumentError, "step can't be negative" if n < 0
      raise ArgumentError, "step can't be 0" if n == 0
      i = 0
      each do |v|
        yield v if i % n == 0
        i += 1
      end
    else
      c = (b + n) <=> b
      raise ArgumentError, "step can't be 0" if c == 0
      raise ArgumentError, "#{b.class} can't be stepped by #{n.class}" if c.nil?
      __add_step(b, e, n, 0 < c, &block)
    end
    self
  end

  alias % step

  private def __add_step(v, e, n, up)
    excl = exclude_end?
    while true
      unless e.nil?
        c = v <=> e
        break if c.nil?
        break if up ? (0 < c || (excl && c == 0)) : (c < 0 || (excl && c == 0))
      end
      yield v
      v += n
    end
  end

  # The elements are those of ruby_float_step() of CRuby: begin + i * unit,
  # and the end itself where the product passes it
  private def __float_step(beg, e, unit, excl)
    if e.nil?
      fin = unit < 0 ? -Float::INFINITY : Float::INFINITY
    else
      fin = e.to_f
    end
    count = __float_step_size(beg, fin, unit, excl)
    if unit.infinite?
      yield beg if 0 < count
      return
    end
    i = 0
    while i < count
      d = i * unit + beg
      d = fin if 0 <= unit ? fin < d : d < fin
      yield d
      i += 1
    end
  end

  # Whether there are values and none is past `last`; for #cover?, which
  # needs no more of them than the first that is.
  private def __within?(last)
    any = false
    each do |v|
      cmp = v <=> last
      return false if cmp.nil? || cmp > 0
      any = true
    end
    any
  rescue TypeError
    false # cannot be walked
  end
end
