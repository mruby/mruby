##
# Array
#
# ISO 15.2.12
class Array
  ##
  # call-seq:
  #   array.each {|element| ... } -> self
  #   array.each -> Enumerator
  #
  # Calls the given block for each element of `self`
  # and pass the respective element.
  #
  # ISO 15.2.12.5.10
  def each(&block)
    return to_enum(:each) unless block

    idx = 0
    while idx < length
      yield self[idx]
      idx += 1
    end
    self
  end

  ##
  # call-seq:
  #   array.each_index {|index| ... } -> self
  #   array.each_index -> Enumerator
  #
  # Calls the given block for each element of `self`
  # and pass the index of the respective element.
  #
  # ISO 15.2.12.5.11
  def each_index(&block)
    return to_enum(:each_index) unless block

    idx = 0
    while idx < length
      yield idx
      idx += 1
    end
    self
  end

  ##
  # call-seq:
  #   array.collect {|element| ... } -> new_array
  #   array.collect -> new_enumerator
  #
  # Calls the given block for each element of `self`
  # and returns the results in a new array.
  #
  # Enumerable has it too, and takes several values from `each` at a time,
  # which an array never gives.
  def collect(&block)
    return to_enum(:collect) unless block

    ary = []
    idx = 0
    while idx < length
      ary << yield(self[idx])
      idx += 1
    end
    ary
  end

  ##
  # call-seq:
  #   array.map {|element| ... } -> new_array
  #   array.map -> new_enumerator
  #
  # Alias for collect
  alias map collect

  ##
  # call-seq:
  #   array.select {|element| ... } -> new_array
  #   array.select -> new_enumerator
  #
  # Returns a new array of the elements for which the block returns a
  # truthy value.
  def select(&block)
    return to_enum(:select) unless block

    ary = []
    idx = 0
    while idx < length
      elem = self[idx]
      ary << elem if yield(elem)
      idx += 1
    end
    ary
  end

  ##
  # call-seq:
  #   array.collect! {|element| ... } -> self
  #   array.collect! -> new_enumerator
  #
  # Calls the given block for each element of `self`
  # and pass the respective element. Each element will
  # be replaced by the resulting values.
  #
  # ISO 15.2.12.5.7
  def collect!(&block)
    return to_enum(:collect!) unless block
    # An empty array assigns no element below, so nothing else on this path
    # asks whether the receiver may be written to.
    __check_frozen

    idx = 0
    # The block may change the size of the array.
    while idx < size
      self[idx] = yield(self[idx])
      idx += 1
    end
    self
  end

  ##
  # call-seq:
  #   array.map! {|element| ... } -> self
  #   array.map! -> new_enumerator
  #
  # Alias for collect!
  #
  # ISO 15.2.12.5.20
  alias map! collect!

  ##
  # call-seq:
  #   array.sort -> new_array
  #   array.sort {|a, b| ... } -> new_array
  #
  # Returns a new Array whose elements are those from `self`, sorted.
  #
  # With a block, the block orders each pair of elements as it does for
  # `Array#sort!`, which states what the block is to return.
  def sort(&block)
    # Not `dup`, which would answer an instance of the receiver's subclass.
    [*self].sort!(&block)
  end

  ##
  # call-seq:
  #   array.deconstruct -> self
  #
  # Returns self. Used for array pattern matching in case/in expressions.
  #
  def deconstruct
    self
  end

  ##
  # Array is enumerable
  # ISO 15.2.12.3
  include Enumerable
end
