class Numeric
  # internal method: how many values #step gives from `self` to `num`, for the
  # size of its enumerator, and that of Range#step
  def __step_size(num, step, excl=false)
    if num.nil? && !step.infinite?
      return Object.const_defined?(:Float) ? Float::INFINITY : nil
    end
    # with a Float the values are counted as Floats
    i = __coerce_step_counter(num, step)
    return i.__step_size(num, step) unless i.equal?(self)
    return 0 if step > 0 ? self > num : self < num
    return Float::INFINITY if num.infinite?
    if Integer === self && Integer === step
      # exact, where the distance to a Float may be rounded
      last = step > 0 ? num.floor : num.ceil
      excl &&= last == num
      num = last
    end
    # the distance itself may overflow where the count does not
    q, r = divmod(step)
    count, rest = num.divmod(step)
    count -= q
    (rest == r ? excl : (rest < r) == (step > 0)) ? count : count + 1
  end
end

class Float
  def __step_size(num, step)
    num = step.to_f * INFINITY if num.nil?
    return (step > 0 ? self <= num : self >= num) ? 1 : 0 if step.infinite?
    return 0 if step > 0 ? self > num : step < 0 && self < num
    # 0.5 is the most that #__step_count allows for rounding errors
    n = __step_count(num, step) || (num - self) / step + 0.5
    n.infinite? ? n : n.floor + 1
  end
end if Object.const_defined?(:Float)
