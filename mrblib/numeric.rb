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
        next 0 if num > self
        n = self - num
        n.infinite? ? n : n.floor + 1
      }
    end

    i = self.to_i
    while i >= num
      yield i
      i -= 1
    end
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
        next 0 if num < self
        n = num - self
        n.infinite? ? n : n.floor + 1
      }
    end

    i = self.to_i
    while i <= num
      yield i
      i += 1
    end
    self
  end

  ##
  # Calls the given block from `self` to `num`
  # incremented by `step` (default 1).
  #
  def step(num=nil, step=1, &block)
    raise ArgumentError, "step can't be 0" if step == 0
    return to_enum(:step, num, step) unless block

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
  # where possible, so that errors do not add up.
  #
  def step(num=nil, step=1, &block)
    raise ArgumentError, "step can't be 0" if step == 0
    return to_enum(:step, num, step) unless block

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
