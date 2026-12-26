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
    return self.to_a.last(n)
  end

  ##
  # call-seq:
  #    rng.max                   -> obj
  #    rng.max {|a,b| block }    -> obj
  #
  # Returns the maximum value in the range. Returns nil if the range is empty
  # or excludes its end and the end is not an Integer. For non-numeric ranges
  # or when a block is given, it delegates to Enumerable#max.
  #
  #   (10..20).max      #=> 20
  #   (10...20).max     #=> 19
  #   ('a'..'z').max    #=> "z"
  #
  def max(&block)
    val = self.begin
    last = self.end
    return super(&block) if block

    raise RangeError, "cannot get the maximum of endless range" if last.nil?

    # fast path for numerics
    if Numeric === val && Numeric === last
      raise TypeError if exclude_end? && !(Integer === last)
      return nil if val > last
      return nil if val == last && exclude_end?

      max = last
      max -= 1 if exclude_end?
      return max
    end

    # delegate to Enumerable
    super()
  end

  ##
  # call-seq:
  #    rng.min                   -> obj
  #    rng.min {|a,b| block }    -> obj
  #
  # Returns the minimum value in the range. For non-numeric ranges or when
  # a block is given, it delegates to Enumerable#min.
  #
  #   (10..20).min      #=> 10
  #   ('a'..'z').min    #=> "a"
  #
  def min(&block)
    val = self.begin
    last = self.end
    if block
      raise RangeError, "cannot get the minimum of endless range with custom comparison method" if last.nil?
      return super(&block)
    end
    return val if last.nil?

    # fast path for numerics
    if Numeric === val && Numeric === last
      return nil if val > last
      return nil if val == last && exclude_end?

      min = val
      return min
    end

    # delegate to Enumerable
    super()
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
