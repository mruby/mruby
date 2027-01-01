##
# Numeric
#
# ISO 15.2.7
class Numeric
  include Comparable
  ##
  # Returns the receiver simply.
  #
  # ISO 15.2.7.4.1
  def +@
    self
  end

  ##
  # Returns the receiver's value, negated.
  #
  # ISO 15.2.7.4.2
  def -@
    -1 * self
  end

  ##
  # Returns the absolute value of the receiver.
  #
  # ISO 15.2.7.4.3
  def abs
    if self < 0
      -self
    else
      self
    end
  end

  # How many values there are from `self` to `num` by `step`, neither self nor
  # step being a Float. The distance between numbers of different signs may
  # overflow where the count does not, so that is not calculated.
  def __step_size(num, step, excl)
    return 0 if num && (step > 0 ? self > num : self < num)
    if num.nil? || num.infinite?
      return Object.const_defined?(:Float) ? Float::INFINITY : nil
    end
    if Integer === self && Integer === step
      # exact, where the distance to a Float may be rounded
      last = step > 0 ? num.floor : num.ceil
      excl = false if last != num
      num = last
    end
    if (self < 0) == (num < 0)
      count, rest = (num - self).divmod(step)
    else
      count, rest = num.divmod(step)
      q, r = divmod(step)
      count -= q
      count -= 1 if step > 0 ? rest < r : rest > r
      rest -= r
    end
    excl && rest == 0 ? count : count + 1
  end
end

##
# Integer
#
# ISO 15.2.8
##
class Integer
  ##
  # Calls the given block once for each Integer
  # from `self` downto `num`.
  #
  # ISO 15.2.8.3.15
  def downto(num, &block)
    unless block
      return to_enum(:downto, num) {
        next 0 unless self >= num
        num.infinite? ? -num : self - num.ceil + 1
      }
    end

    # no step past num, which may be the least Integer there is
    i = self.to_i
    while i > num
      yield i
      i -= 1
    end
    yield i if i >= num
    self
  end

  ##
  # Returns self + 1
  #
  # ISO 15.2.8.3.19
  def next
    self + 1
  end
  # ISO 15.2.8.3.21
  alias succ next

  ##
  # Calls the given block `self` times.
  #
  # ISO 15.2.8.3.22
  def times(&block)
    return to_enum(:times) { self < 0 ? 0 : self } unless block

    i = 0
    while i < self
      yield i
      i += 1
    end
    self
  end

  ##
  # Calls the given block once for each Integer
  # from `self` upto `num`.
  #
  # ISO 15.2.8.3.27
  def upto(num, &block)
    unless block
      return to_enum(:upto, num) {
        next 0 unless self <= num
        num.infinite? ? num : num.floor - self + 1
      }
    end

    # no step past num, which may be the greatest Integer there is
    i = self.to_i
    while i < num
      yield i
      i += 1
    end
    yield i if i <= num
    self
  end

  ##
  # Calls the given block from `self` to `num`
  # incremented by `step` (default 1). They can be
  # given as the keywords `to` and `by` as well.
  #
  def step(num=nil, step=nil, by: nil, to: nil, &block)
    unless to.nil?
      raise ArgumentError, "to is given twice" if num
      num = to
    end
    unless by.nil?
      raise ArgumentError, "step is given twice" if step
      step = by
    end
    step = 1 if step.nil?
    raise ArgumentError, "step can't be 0" if step == 0
    unless block
      return to_enum(:step, num, step) {
        i = __coerce_step_counter(step)
        next i.step(num, step).size unless i.equal?(self)
        __step_size(num, step, false)
      }
    end

    i = __coerce_step_counter(step)
    unless i.equal?(self)
      i.step(num, step, &block)
      return self
    end
    if num == self || step.infinite?
      yield(i) if step > 0 && i <= (num||i) || step < 0 && i >= (num||-i)
    elsif num == nil
      while true
        yield(i)
        i += step
      end
    elsif step > 0
      while i <= num
        yield(i)
        i += step
      end
    else
      while i >= num
        yield(i)
        i += step
      end
    end
    self
  end
end

class Float
  ##
  # Calls the given block from `self` to `num`
  # incremented by `step` (default 1). Each value is `self + i * step`
  # where possible, so that errors do not add up. `num` and `step` can be
  # given as the keywords `to` and `by` as well.
  #
  def step(num=nil, step=nil, by: nil, to: nil, &block)
    unless to.nil?
      raise ArgumentError, "to is given twice" if num
      num = to
    end
    unless by.nil?
      raise ArgumentError, "step is given twice" if step
      step = by
    end
    step = 1 if step.nil?
    raise ArgumentError, "step can't be 0" if step == 0
    unless block
      return to_enum(:step, num, step) {
        num = step > 0 ? Float::INFINITY : -Float::INFINITY if num.nil?
        next (step > 0 ? self <= num : self >= num) ? 1 : 0 if step.infinite?
        next 0 if step > 0 ? self > num : step < 0 && self < num
        # the distance may overflow where the count does not, but that of the
        # quarters can't
        n = __step_count(num, step) || (self / 4).__step_count(num.to_f / 4, step.to_f / 4) ||
            (num - self) / step
        n.infinite? ? n : n.floor + 1
      }
    end

    i = self
    if num == self || step.infinite?
      yield(i) if step > 0 && i <= (num||i) || step < 0 && i >= (num||-i)
    elsif (num.nil? || (step > 0 ? i <= num : i >= num)) && (n = __step_count(num, step))
      step = step.to_f
      num = num.to_f if num
      beg = self
      i = 0
      while i <= n
        v = i * step + beg
        v = num if num && (step > 0 ? num < v : v < num)
        yield(v)
        i += 1
        if i == 0x40000000
          # start counting again before `i` overflows with MRB_INT32
          beg += i * step
          n -= i
          i = 0
        end
      end
    elsif num == nil
      while true
        yield(i)
        i += step
      end
    elsif step > 0
      while i <= num
        yield(i)
        i += step
      end
    else
      while i >= num
        yield(i)
        i += step
      end
    end
    self
  end
end if Object.const_defined?(:Float)
