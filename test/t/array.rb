##
# Array ISO Test

assert('Array', '15.2.12') do
  assert_equal(Class, Array.class)
end

assert('Array included modules', '15.2.12.3') do
  assert_true(Array.include?(Enumerable))
end

assert('Array.[]', '15.2.12.4.1') do
  assert_equal([1, 2, 3], Array.[](1,2,3))
end

class SubArray < Array
end

assert('SubArray.[]') do
  a = SubArray[1, 2, 3]
  assert_equal(SubArray, a.class)
end

assert('Array#+', '15.2.12.5.1') do
  assert_equal([1, 1], [1].+([1]))
end

assert('Array#*', '15.2.12.5.2') do
  assert_raise(ArgumentError) do
    # this will cause an exception due to the wrong argument
    [1].*(-1)
  end
  assert_equal([1, 1, 1], [1].*(3))
  assert_equal([], [1].*(0))
  # an empty receiver is not copied a billion times (seconds without -O2)
  assert_equal([], [].*(1_000_000_000))
  assert_equal('abc', ['a', 'b', 'c'].*(''))
  assert_equal('0, 0, 1, {foo: 0}', [0, [0, 1], {foo: 0}].*(', '))
end

assert('Array#<<', '15.2.12.5.3') do
  assert_equal([1, 1], [1].<<(1))
end

assert('Array#[]', '15.2.12.5.4') do
  a = Array.new
  assert_raise(ArgumentError) do
    # this will cause an exception due to the wrong arguments
    a.[]()
  end
  assert_raise(ArgumentError) do
    # this will cause an exception due to the wrong arguments
    a.[](1,2,3)
  end

  assert_equal(2, [1,2,3].[](1))
  assert_equal(nil, [1,2,3].[](4))
  assert_equal(3, [1,2,3].[](-1))
  assert_equal(nil, [1,2,3].[](-4))

  a = [ "a", "b", "c", "d", "e" ]
  assert_equal(["b", "c"], a[1,2])
  assert_equal(["b", "c", "d"], a[1..-2])
  assert_equal(["b", "c", "d", "e"], a[1..])
  assert_equal(["a", "b", "c"], a[..2])
  skip unless Object.const_defined?(:Float)
  assert_equal("b", a[1.1])
end

assert('Array#[] with a Float index that stands for no Integer') do
  # The index is truncated toward zero, so a Float no `mrb_int` holds spells no
  # index at all and is out of range rather than whatever the C cast makes of
  # it: the cast read `Float::NAN` as 0 on AArch64 and as `MRB_INT_MIN` on
  # x86-64, so the same script answered "a" on one and nil on the other. The
  # length argument of the same method has always been read this way.
  skip unless Object.const_defined?(:Float)
  a = [ "a", "b", "c" ]
  inf = Float::INFINITY
  nan = Float::NAN

  assert_raise(RangeError) { a[inf] }
  assert_raise(RangeError) { a[-inf] }
  assert_raise(RangeError) { a[nan] }
  assert_raise(RangeError) { a[1e30] }
  assert_raise(RangeError) { a[inf, 1] }
  assert_raise(RangeError) { a.slice(nan) }
  assert_raise(RangeError) { a[nan] = 1 }
  assert_equal([ "a", "b", "c" ], a)

  # what has to fit a C integer is out of range, not a FloatDomainError
  e = assert_raise(RangeError) { a[nan] }
  assert_equal RangeError, e.class

  # an index a Float does stand for is still truncated toward zero
  assert_equal("b", a[1.9])
  assert_equal("c", a[-1.9])
end

assert('Array#[] redefined on Array itself reaches the redefinition') do
  # `OP_GETIDX` answers `a[1]` from C and `OP_GETIDX0` answers `a[0]` the same
  # way whenever the receiver's class is exactly `Array`, which they may only
  # do while `Array#[]` is still the builtin they reimplement. Both test the
  # receiver against `mrb->idx_class[]`, which the method table drops the
  # moment `Array#[]` is replaced, so a redefinition installed on `Array`
  # itself is honored as in CRuby. The results are read before the operator is
  # put back because the assertions themselves index arrays.
  Array.class_eval do
    alias_method :__aref_before_test, :[]
    def [](*args)
      :overridden
    end
  end
  begin
    a = [7, 8]
    sub = Class.new(Array).new
    got0 = a[0]
    got1 = a[1]
    got_sub = sub[0]
  ensure
    Array.class_eval do
      alias_method :[], :__aref_before_test
      # `remove_method` comes from mruby-metaprog, which the core test build
      # does not have; the saved alias is harmless where it is missing.
      remove_method :__aref_before_test if respond_to?(:remove_method, true)
    end
  end
  assert_equal :overridden, got0
  assert_equal :overridden, got1
  assert_equal :overridden, got_sub
  # Aliasing the original implementation back re-arms the opcodes.
  assert_equal 7, [7, 8][0]
  assert_equal 8, [7, 8][1]
end

assert('Array#[]= redefined on Array itself reaches the redefinition') do
  # `OP_SETIDX` answers `a[0] = 9` from C on the same terms; see the `[]` test
  # above. A redefinition that stores nothing makes the difference visible in
  # the receiver as well as in the return value.
  Array.class_eval do
    alias_method :__aset_before_test, :[]=
    def []=(*args)
      $aset_redefinition_args = args
    end
  end
  begin
    a = [7, 8]
    a[0] = 9
    seen = $aset_redefinition_args
    untouched = a
  ensure
    Array.class_eval do
      alias_method :[]=, :__aset_before_test
      remove_method :__aset_before_test if respond_to?(:remove_method, true)
    end
    $aset_redefinition_args = nil
  end
  assert_equal [0, 9], seen
  assert_equal [7, 8], untouched
  a = [7, 8]
  a[0] = 9
  assert_equal [9, 8], a
end

assert('Array#[]=', '15.2.12.5.5') do
  a = Array.new
  assert_raise(ArgumentError) do
    # this will cause an exception due to the wrong arguments
    a.[]=()
  end
  assert_raise(ArgumentError) do
    # this will cause an exception due to the wrong arguments
    a.[]=(1,2,3,4)
  end
  assert_raise(IndexError) do
    # this will cause an exception due to the wrong arguments
    a = [1,2,3,4,5]
    a[1, -1] = 10
  end

  assert_equal(4, [1,2,3].[]=(1,4))
  assert_equal(3, [1,2,3].[]=(1,2,3))

  a = [1,2,3,4,5]
  a[3..-1] = 6
  assert_equal([1,2,3,6], a)

  a = [1,2,3,4,5]
  a[3..-1] = []
  assert_equal([1,2,3], a)

  a = [1,2,3,4,5]
  a[2...4] = 6
  assert_equal([1,2,6,5], a)

  a = [1,2,3,4,5]
  a[2...] = 6
  assert_equal([1,2,6], a)

  # passing self (#3274)
  a = [1,2,3]
  a[1,0] = a
  assert_equal([1,1,2,3,2,3], a)
  a = [1,2,3]
  a[-1,0] = a
  assert_equal([1,2,1,2,3,3], a)

  # passing self with length above ARY_REPLACE_SHARED_MIN (=20).
  # ary_dup -> ary_replace converts the source to shared as a
  # copy-on-write optimization; without re-modifying `a` afterwards,
  # ARY_CAPA(a) reads from aux.shared's pointer bits and the
  # expand-capa check silently mis-sizes -> heap-buffer-overflow in
  # value_move. Reported via clusterfuzz mruby_fuzzer.
  a = (0..30).to_a
  a[3, 2] = a
  assert_equal(60, a.length)
  assert_equal([0, 1, 2] + (0..30).to_a + (5..30).to_a, a)
end

assert('Array#[]= reads its length from the second argument') do
  a = [1, 2, 3, 4]
  assert_raise(TypeError) { a[0, nil] = 9 }
  assert_raise(TypeError) { a[1, nil] = [9] }
  assert_raise(TypeError) { a[1, "1"] = 9 }
  assert_equal([1, 2, 3, 4], a)
  a[1, 2] = 9
  assert_equal([1, 9, 4], a)
end

assert('Array#clear', '15.2.12.5.6') do
  a = [1]
  a.clear
  assert_equal([], a)
end

assert('Array#collect and #select') do
  a = [1, 2, 3, 4]
  assert_equal [2, 4, 6, 8], a.collect { |x| x * 2 }
  assert_equal [2, 4, 6, 8], a.map { |x| x * 2 }
  assert_equal [2, 4], a.select { |x| x % 2 == 0 }
  assert_equal [1, 2, 3, 4], a
  assert_equal [], [].map { raise }
  assert_equal [], [].select { raise }

  # an element that is an array is still one element
  pairs = [[1, 2], [3, 4]]
  assert_equal [3, 7], pairs.map { |x, y| x + y }
  assert_equal [[[1, 2]], [[3, 4]]], pairs.map { |*x| x }
  assert_equal [[3, 4]], pairs.select { |x, y| y == 4 }

  # the block may change the size of the array
  b = [1, 2, 3, 4]
  assert_equal [1, 2, 3], b.map { |x| b.pop if x == 1; x }
  assert_equal [1, 2], b.select { |x| b.pop if x == 1; true }

  # neither asks the `each` of a subclass
  c = Class.new(Array) { def each; yield :each; end }.new([1, 2])
  assert_equal [[1, 2], Array], [c.map { |x| x }, c.map { |x| x }.class]
  assert_equal [1, 2], c.select { true }
end

assert('Array#collect!', '15.2.12.5.7') do
  a = [1,2,3]
  a.collect! { |i| i + i }
  assert_equal([2,4,6], a)
end

assert('Array#collect! follows the size of the receiver') do
  a = [1, 2, 3, 4]
  seen = []
  a.collect! {|x| seen << x; a.pop if x == 1; x * 10 }
  assert_equal([1, 2, 3], seen)
  assert_equal([10, 20, 30], a)

  a = [1, 2]
  a.map! {|x| a.push(3) if x == 1; x * 10 }
  assert_equal([10, 20, 30], a)
end

assert('Array#collect! on a subclass with its own []') do
  default = Class.new(Array) { def [](i); super || 0; end }
  strict = Class.new(Array) { def [](i); raise IndexError if i >= size; super; end }
  [default, strict].each do |c|
    a = c.new([1, 2, 3])
    seen = []
    a.collect! {|x| seen << x; break if seen.size > 3; x * 10 }
    assert_equal([1, 2, 3], seen)
    assert_equal([10, 20, 30], a.to_a)
  end
end

assert('Array#concat', '15.2.12.5.8') do
  assert_equal([1,2,3,4], [1, 2].concat([3, 4]))

  # passing self (#3302)
  a = [1,2,3]
  a.concat(a)
  assert_equal([1,2,3,1,2,3], a)

  assert_equal([1,2,3,4,5], [1].concat([2, 3], [4, 5]))
  assert_equal([1], [1].concat)
  a = [1]
  assert_equal([1,1,1], a.concat(a, a))
  assert_raise(TypeError) { [1].concat([2], 3) }
  assert_raise(FrozenError) { [1].freeze.concat }
end

assert('Array#delete_at', '15.2.12.5.9') do
  a = [1,2,3]
  assert_equal(2, a.delete_at(1))
  assert_equal([1,3], a)
  assert_equal(nil, a.delete_at(3))
  assert_equal([1,3], a)
  assert_equal(nil, a.delete_at(-3))
  assert_equal([1,3], a)
  assert_equal(3, a.delete_at(-1))
  assert_equal([1], a)
end

assert('Array#delete_at keeps what it returns while the array shrinks') do
  # the strings are held by the array alone, and its capacity shrinks
  a = (1..40).map { |i| "s#{i}" }
  35.times { |i| assert_equal("s#{i + 1}", a.delete_at(0)) }
end

assert('Array#each', '15.2.12.5.10') do
  a = [1,2,3]
  b = 0
  a.each {|i| b += i}
  assert_equal(6, b)
end

assert('Array#each_index', '15.2.12.5.11') do
  a = [1]
  b = nil
  a.each_index {|i| b = i}
  assert_equal(0, b)
end

assert('Array#empty?', '15.2.12.5.12') do
  a = []
  b = [b]
  assert_true([].empty?)
  assert_false([1].empty?)
end

assert('Array#first', '15.2.12.5.13') do
  assert_raise(ArgumentError) do
    # this will cause an exception due to the wrong argument
    [1,2,3].first(-1)
  end
  assert_raise(ArgumentError) do
    # this will cause an exception due to the wrong argument
    [1,2,3].first(1,2)
  end

  assert_nil([].first)

  b = [1,2,3]
  assert_equal(1, b.first)
  assert_equal([], b.first(0))
  assert_equal([1], b.first(1))
  assert_equal([1,2,3], b.first(4))
end

assert('Array#index', '15.2.12.5.14') do
  a = [1,2,3]

  assert_equal(1, a.index(2))
  assert_equal(nil, a.index(0))
end

assert("Array#index (block)") do
  assert_nil (1..10).to_a.index { |i| i % 5 == 0 and i % 7 == 0 }
  assert_equal 34, (1..100).to_a.index { |i| i % 5 == 0 and i % 7 == 0 }
end

assert("Array#index (argument and block)") do
  # the argument is what is searched for, even when it is nil
  assert_equal 1, [1, 2, 3].index(2) { |i| i == 3 }
  assert_equal 1, [1, nil, 3].index(nil) { |i| i == 3 }
  assert_nil [1, 2, 3].index(4) { true }
end

assert('Array#initialize', '15.2.12.5.15') do
  a = [].__send__(:initialize,1)
  b = [].__send__(:initialize,2)
  c = [].__send__(:initialize,2, 1)
  d = [].__send__(:initialize,2) {|i| i}

  assert_equal([nil], a)
  assert_equal([nil,nil], b)
  assert_equal([1,1], c)
  assert_equal([0,1], d)
end

assert('Array#initialize negative size and shrink') do
  assert_raise_with_message(ArgumentError, "negative array size") { Array.new(-1) }
  assert_raise_with_message(ArgumentError, "negative array size") { Array.new(-1, 0) }
  assert_raise_with_message(ArgumentError, "negative array size") { Array.new(-5) {|i| i} }

  a = [1, 2, 3]
  assert_raise_with_message(ArgumentError, "negative array size") { a.__send__(:initialize, -1) }
  assert_equal([1, 2, 3], a)

  assert_equal([], Array.new(0))
  assert_equal([], Array.new)

  a = [1, 2, 3]
  a.__send__(:initialize)
  assert_equal([], a)

  a = [1, 2, 3]
  a.__send__(:initialize, 0)
  assert_equal([], a)

  assert_equal([1, 1], Array.new(2, 1))
  assert_equal([0, 1], Array.new(2) {|i| i})

  a = [1, 2, 3]
  a.__send__(:initialize, 1)
  assert_equal([nil], a)

  a = [1, 2, 3]
  a.__send__(:initialize, 2) {|i| i * 10}
  assert_equal([0, 10], a)

  a = [1, 2, 3]
  a.__send__(:initialize, 5, :x)
  assert_equal([:x, :x, :x, :x, :x], a)

  assert_equal([9, 8], Array.new([9, 8]))
  a = [1, 2, 3]
  a.__send__(:initialize, [9, 8])
  assert_equal([9, 8], a)

  assert_raise(FrozenError) { [1, 2].freeze.__send__(:initialize) }
  assert_raise(FrozenError) { [1, 2].freeze.__send__(:initialize, -1) }

  a = [1, 2, 3, 4, 5]
  b = a[1, 3]
  b.__send__(:initialize, 1, :x)
  assert_equal([:x], b)
  assert_equal([1, 2, 3, 4, 5], a)

  b = a[1, 3]
  b.__send__(:initialize, 5, :y)
  assert_equal([:y, :y, :y, :y, :y], b)
  assert_equal([1, 2, 3, 4, 5], a)

  a = [1, 2, 3, 4]
  a.__send__(:initialize, 4, 0)
  assert_equal([0, 0, 0, 0], a)

  a = [1, 2]
  a.__send__(:initialize, 2, :z)
  assert_equal([:z, :z], a)

  a = [1, 2, 3]
  a.__send__(:initialize, 3, :w)
  assert_equal([:w, :w, :w], a)
end

assert('Array#initialize_copy', '15.2.12.5.16') do
  a = [1,2,3]
  b = [].__send__(:initialize_copy, a)

  assert_equal([1,2,3], b)
end

assert('Array#join', '15.2.12.5.17') do
  a = [1,2,3].join
  b = [1,2,3].join(',')

  assert_equal('123', a)
  assert_equal('1,2,3', b)
end

assert('Array#join nested arrays') do
  assert_equal('1-2-3-4', [1, [2, 3], 4].join('-'))
  assert_equal('12345', [[1, 2], [3, [4, 5]]].join)
end

assert('Array#join detects recursion') do
  a = []
  a << a
  assert_raise(ArgumentError) { a.join }

  x = []
  y = []
  x << y
  y << x
  assert_raise(ArgumentError) { x.join }
end

assert('Array#join deeply nested array does not overflow the C stack') do
  stress
  a = []
  10000.times { a = [a] }
  # join is iterative, so a deeply nested (non-cyclic) array must not overflow
  # the native stack; every leaf here is empty, so the result is "".
  assert_equal('', a.join)
end

assert('Array#join keeps a nested array its to_s drops') do
  # The element's to_s empties the outer array and runs GC while join is
  # still walking the inner one, which nothing else holds any more.
  c = Class.new do
    attr_accessor :outer
    def to_s
      @outer.clear
      GC.start
      100.times { "x" * 100 }
      "e"
    end
  end
  e = c.new
  e.outer = [[e, "a", "b"] + ["c"] * 30, "d"]
  assert_equal("e,a,b," + (["c"] * 30).join(","), e.outer.join(","))
end

assert('Array#last', '15.2.12.5.18') do
  assert_raise(ArgumentError) do
    # this will cause an exception due to the wrong argument
    [1,2,3].last(-1)
  end

  a = [1,2,3]
  assert_equal(3, a.last)
  assert_equal([2,3], a.last(2))
  assert_nil([].last)
  assert_raise(TypeError) { a.last("2") }

  skip unless Object.const_defined?(:Float)
  assert_equal([2,3], a.last(2.0))
end

assert('Array#length', '15.2.12.5.19') do
  a = [1,2,3]

  assert_equal(3, a.length)
end

assert('Array#map!', '15.2.12.5.20') do
  a = [1,2,3]
  a.map! { |i| i + i }
  assert_equal([2,4,6], a)
end

assert('Array#pop', '15.2.12.5.21') do
  a = [1,2,3]
  b = a.pop

  assert_nil([].pop)
  assert_equal([1,2], a)
  assert_equal(3, b)

  assert_raise(FrozenError) { [].freeze.pop }

  # Array#pop with argument
  assert_equal([], [].pop(1))

  a = [1,2,3,4]
  b = a.pop(2)
  assert_equal([1,2], a)
  assert_equal([3,4], b)

  a = [1,2]
  b = a.pop(5)
  assert_equal([], a)
  assert_equal([1,2], b)

  a = [1,2,3]
  assert_equal([], a.pop(0))
  assert_equal([1,2,3], a)

  a = [1,2,3,4,5,6,7,8,9,10,11,12]
  a.shift(2) # a shares its buffer now
  assert_equal([11,12], a.pop(2))
  assert_equal([3,4,5,6,7,8,9,10], a)

  assert_raise(ArgumentError) { [1].pop(-1) }
  assert_raise(FrozenError) { [1].freeze.pop(0) }
end

assert('Array#push', '15.2.12.5.22') do
  a = [1,2,3]
  b = a.push(4)

  assert_equal([1,2,3,4], a)
  assert_equal([1,2,3,4], b)
end

assert('Array#push and #unshift with keywords') do
  # the keywords are the last item, as a hash
  assert_equal([1, {k: 2}], [].push(1, k: 2))
  assert_equal([{k: 2}], [].push(k: 2))
  assert_equal([1, {k: 2}, 3], [3].unshift(1, k: 2))
  assert_equal([{k: 2}, 3], [3].unshift(k: 2))

  # none for an empty splat
  h = {}
  assert_equal([1], [].push(1, **h))
  assert_equal([], [].push(**h))
  assert_equal([1, 3], [3].unshift(1, **h))

  # around the number of arguments that are packed into an array
  (12..16).each do |n|
    items = Array.new(n) { _1 }
    assert_equal(items + [{k: 1}], [].push(*items, k: 1))
    assert_equal(items + [{k: 1}, :z], [:z].unshift(*items, k: 1))
  end
  assert_equal([0,1,2,3,4,5,6,7,8,9,10,11,12,13,{k: 1}],
               [].push(0,1,2,3,4,5,6,7,8,9,10,11,12,13, k: 1))
end

assert('Array#replace', '15.2.12.5.23') do
  a = [1,2,3]
  b = [].replace(a)

  assert_equal([1,2,3], b)
end

assert('Array#reverse', '15.2.12.5.24') do
  a = [1,2,3]
  b = a.reverse

  assert_equal([1,2,3], a)
  assert_equal([3,2,1], b)
end

assert('Array#reverse!', '15.2.12.5.25') do
  a = [1,2,3]
  b = a.reverse!

  assert_equal([3,2,1], a)
  assert_equal([3,2,1], b)
end

assert('Array#rindex', '15.2.12.5.26') do
  a = [1,2,3]

  assert_equal(1, a.rindex(2))
  assert_equal(nil, a.rindex(0))
end

assert("Array#rindex (block)") do
  assert_nil (1..10).to_a.rindex { |i| i % 5 == 0 and i % 7 == 0 }
  assert_equal 69, (1..100).to_a.rindex { |i| i % 5 == 0 and i % 7 == 0 }
end

assert("Array#rindex (argument and block)") do
  # the argument is what is searched for, even when it is nil
  assert_equal 1, [1, 2, 3].rindex(2) { |i| i == 3 }
  assert_equal 1, [1, nil, 3].rindex(nil) { |i| i == 3 }
  assert_nil [1, 2, 3].rindex(4) { true }
end

assert('Array#shift', '15.2.12.5.27') do
  a = [1,2,3]
  b = a.shift

  assert_nil([].shift)
  assert_equal([2,3], a)
  assert_equal(1, b)

  assert_raise(FrozenError) { [].freeze.shift }

  # Array#shift with argument
  assert_equal([], [].shift(1))

  a = [1,2,3]
  b = a.shift(1)
  assert_equal([2,3], a)
  assert_equal([1], b)

  a = [1,2,3,4]
  b = a.shift(3)
  assert_equal([4], a)
  assert_equal([1,2,3], b)

  a = [1,2,3]
  b = a.shift(4)
  assert_equal([], a)
  assert_equal([1,2,3], b)
end

assert('Array#shift refuses a negative count of an empty array') do
  assert_raise(ArgumentError) { [].shift(-1) }
  assert_raise(ArgumentError) { [1].shift(-1) }
end

assert('Array#push and #concat after Array#shift') do
  # a queue that grows and shrinks holds the numbers from `head` on
  queue = []
  head = tail = 0
  [15, 40, 12, 100, 1, 30, 0, 20].each do |size|
    while queue.size < size
      queue << tail
      queue.push(tail + 1, tail + 2)
      queue.concat([tail + 3])
      tail += 4
      assert_equal head, queue.shift
      head += 1
    end
    while queue.size > size
      assert_equal head, queue.shift
      head += 1
    end
    assert_equal((head...tail).to_a, queue)
  end

  # what was taken from the array before does not see what is pushed to it
  array = (0..15).to_a
  array << 16
  array.shift
  slice = array[3, 12]
  copy = array.dup
  array << 17
  copy << :copy
  slice << :slice
  assert_equal((1..17).to_a, array)
  assert_equal((1..16).to_a << :copy, copy)
  assert_equal((4..15).to_a << :slice, slice)

  # itself is what is appended
  array.shift
  array.concat(array)
  assert_equal((2..17).to_a + (2..17).to_a, array)

  array.shift
  array.freeze
  assert_raise(FrozenError) { array << 1 }
  assert_raise(FrozenError) { array.push(1, 2) }
  assert_raise(FrozenError) { array.concat([1]) }
  assert_equal 31, array.size
end

assert('Array#size', '15.2.12.5.28') do
  a = [1,2,3]

  assert_equal(3, a.size)
end

assert('Array#slice', '15.2.12.5.29') do
  a = [*(1..100)]
  b = a.dup

  assert_equal(1, a.slice(0))
  assert_equal(100, a.slice(99))
  assert_nil(a.slice(100))
  assert_equal(100, a.slice(-1))
  assert_equal(99,  a.slice(-2))
  assert_equal(1,   a.slice(-100))
  assert_nil(a.slice(-101))
  assert_equal([1],   a.slice(0,1))
  assert_equal([100], a.slice(99,1))
  assert_equal([],    a.slice(100,1))
  assert_equal([100], a.slice(99,100))
  assert_equal([100], a.slice(-1,1))
  assert_equal([99],  a.slice(-2,1))
  assert_equal([10, 11, 12], a.slice(9, 3))
  assert_equal([10, 11, 12], a.slice(-91, 3))
  assert_nil(a.slice(-101, 2))
  assert_equal([1],   a.slice(0..0))
  assert_equal([100], a.slice(99..99))
  assert_equal([],    a.slice(100..100))
  assert_equal([100], a.slice(99..200))
  assert_equal([100], a.slice(-1..-1))
  assert_equal([99],  a.slice(-2..-2))
  assert_equal([10, 11, 12], a.slice(9..11))
  assert_equal([10, 11, 12], a.slice(-91..-89))
  assert_equal([10, 11, 12], a.slice(-91..-89))
  assert_nil(a.slice(-101..-1))
  assert_nil(a.slice(10, -3))
  assert_equal([], a.slice(10..7))
  assert_equal(b, a)
end

assert('Array#unshift', '15.2.12.5.30') do
  a = [2,3]
  b = a.unshift(1)
  c = [2,3]
  d = c.unshift(0, 1)

  assert_equal([1,2,3], a)
  assert_equal([1,2,3], b)
  assert_equal([0,1,2,3], c)
  assert_equal([0,1,2,3], d)
end

assert('Array#unshift of a long array') do
  a = (0...100).to_a
  300.times { |i| a.unshift(-1 - i) }
  assert_equal (-300...100).to_a, a

  # the free space may be on both sides, or used up
  b = a.dup
  a.push(100).unshift(-301)
  assert_equal (-300...100).to_a, b
  assert_equal (-301..100).to_a, a
  assert_equal (91..100).to_a, a.pop(10)
  a.unshift(*(-400..-302))
  a[0] = :first
  a.concat([91, 92])
  assert_equal [:first] + (-399..92).to_a, a

  a = (0...100).to_a
  a.unshift(*a)
  assert_equal (0...100).to_a * 2, a
  assert_equal (0...100).to_a * 4, a.unshift(*a)

  a.unshift(0).freeze
  assert_raise(FrozenError) { a.unshift(1) }
  assert_equal 401, a.size
end

assert("Array#unshift with shared arrays") do
  a = Array.new(16) { _1 }
  a0 = Array.new(16) { _1 }
  s = a.shift(4)
  a.unshift(*s)
  assert_equal a0, a

  a = Array.new(16) { _1 }
  exp = [-1, *a]
  s = a.shift(4)
  a.unshift(-1, *s) # unshift not in-place because of the extra element
  assert_equal exp, a
end

assert("Array#unshift taking shared self") do
  #define ARY_REPLACE_SHARED_MIN 20
  a = Array.new(32) { _1 }
  a0 = Array.new(32) { _1 }
  a1 = a.dup
  a.unshift(*a1)
  assert_equal(a0 * 2, a)
  assert_equal(a0, a1)

  # the argument shares the buffer and has more elements
  a = Array.new(32) { _1 }
  a1 = a.dup
  a.pop(2)
  a.unshift(*a1)
  assert_equal(a0 + a0[0, 30], a)
  assert_equal(a0, a1)
end


assert('Array#to_ary') do
  a = [1, 2]
  assert_same a, a.to_ary
  sub = Class.new(Array).new
  assert_same sub, sub.to_ary
  assert_true [].respond_to?(:to_ary)
  assert_false Object.new.respond_to?(:to_ary)
end

assert('Array#to_s', '15.2.12.5.31 / 15.2.12.5.32') do
  a = [2, 3,   4, 5]
  a[4] = a
  r1 = a.to_s
  r2 = a.inspect

  assert_equal(r2, r1)
  assert_equal("[2, 3, 4, 5, [...]]", r1)
end

assert('Array#==', '15.2.12.5.33') do
  assert_false(["a", "c"] == ["a", "c", 7])
  assert_true(["a", "c", 7] == ["a", "c", 7])
  assert_false(["a", "c", 7] == ["a", "d", "f"])
end

assert('Array#== checks lengths after an element callback') do
  element = Class.new do
    def initialize(array)
      @array = array
    end

    def ==(other)
      @array.clear
      true
    end
  end
  a = []
  a << element.new(a) << 2

  assert_false(a == [1, 2])
  assert_equal([], a)
end

assert('Array#== takes an element for equal to itself') do
  # `a == b` is answered by `OP_EQ`, which takes two values for equal where
  # they are the same object and dispatches `==` only after. Comparing the
  # elements here with `==` went around that, so an object whose `==` answers
  # false to everything was not equal to itself inside an array while it was
  # outside one. `#index` searches with the first of the two.
  class ArrayEqNever
    def ==(other)
      false
    end
  end
  never = ArrayEqNever.new

  # `never == never` reads true whatever the definition says, `OP_EQ` having
  # answered it from the object; the definition is reached by name.
  assert_false(never.__send__(:==, never))
  assert_true([never] == [never])
  assert_equal(0, [never].index(never))
end

assert('Array#== leaves the answer to an object that has to_ary') do
  list = Class.new do
    def initialize(ary)
      @ary = ary
    end

    def to_ary
      raise "not to be called"
    end

    def ==(other)
      @ary == other
    end
  end

  assert_true([] == list.new([]))
  assert_true([1, 2] == list.new([1, 2]))
  assert_false([1, 2] == list.new([1]))
  assert_false([1, 2] != list.new([1, 2]))
  assert_true([[1]] == [list.new([1])])
  assert_equal(1, [0, [1]].index(list.new([1])))
  assert_false([1].eql?(list.new([1])))

  # the answer is true or false, whatever the method gives
  truthy = Class.new do
    def to_ary; end
    def ==(other) = :yes
  end
  assert_same(true, [1].__send__(:==, truthy.new))

  # without to_ary the object is not asked
  always = Class.new do
    def ==(other) = true
  end
  assert_false([1] == always.new)

  # an object that asks the array back gets an answer
  back = Class.new do
    def to_ary; end
    def ==(other) = other == self
  end
  assert_false([1] == back.new)
end

assert('Array#eql?', '15.2.12.5.34') do
  a1 = [ 1, 2, 3 ]
  a2 = [ 1, 2, 3 ]
  a3 = [ 1.0, 2.0, 3.0 ]

  assert_true(a1.eql? a2)
  assert_false(a1.eql? a3)
end

assert('Array#hash', '15.2.12.5.35') do
  a = [ 1, 2, 3 ]

  assert_true(a.hash.is_a? Integer)
  assert_equal([1,2].hash, [1,2].hash)
  assert_not_equal([1,2].hash, [2,1].hash)
  assert_equal([[1, "a"], nil].hash, [[1, "a"], nil].hash)

  str = Class.new { def hash; "1"; end }
  assert_raise(TypeError) { [str.new].hash }

  # it is the elements that count, not what #each yields
  c = Class.new(Array) { def each; yield 5; end }
  assert_equal([1, 2].hash, c.new([1, 2]).hash)

  # an element may change the array
  a = [1, "2"]
  clear = Class.new { define_method(:hash) { a.clear; 3 } }
  a << clear.new << "4"
  assert_true a.hash.is_a?(Integer)
  assert_equal [], a
end

assert('Array#<=>', '15.2.12.5.36') do
  r1 = [ "a", "a", "c" ]    <=> [ "a", "b", "c" ]   #=> -1
  r2 = [ 1, 2, 3, 4, 5, 6 ] <=> [ 1, 2 ]            #=> +1
  r3 = [ "a", "b", "c" ]    <=> [ "a", "b", "c" ]   #=> 0

  assert_equal(-1, r1)
  assert_equal(+1, r2)
  assert_equal(0, r3)
end

assert('Array#<=> keeps the original comparison length during callbacks') do
  element = Class.new do
    def initialize(array)
      @array = array
    end

    def <=>(other)
      @array.clear
      0
    end
  end
  a = []
  a << element.new(a) << 2

  assert_nil(a <=> [1, 2])
  assert_equal([], a)
end

assert('Array#<=> handles recursive arrays') do
  a = []; a << a
  b = []; b << b
  assert_equal 0, a <=> b
end

# Not ISO specified

assert("Array (Longish inline array)") do
  ary = [[0, 0], [1, 1], [2, 2], [3, 3], [4, 4], [5, 5], [6, 6], [7, 7], [8, 8], [9, 9], [10, 10], [11, 11], [12, 12], [13, 13], [14, 14], [15, 15], [16, 16], [17, 17], [18, 18], [19, 19], [20, 20], [21, 21], [22, 22], [23, 23], [24, 24], [25, 25], [26, 26], [27, 27], [28, 28], [29, 29], [30, 30], [31, 31], [32, 32], [33, 33], [34, 34], [35, 35], [36, 36], [37, 37], [38, 38], [39, 39], [40, 40], [41, 41], [42, 42], [43, 43], [44, 44], [45, 45], [46, 46], [47, 47], [48, 48], [49, 49], [50, 50], [51, 51], [52, 52], [53, 53], [54, 54], [55, 55], [56, 56], [57, 57], [58, 58], [59, 59], [60, 60], [61, 61], [62, 62], [63, 63], [64, 64], [65, 65], [66, 66], [67, 67], [68, 68], [69, 69], [70, 70], [71, 71], [72, 72], [73, 73], [74, 74], [75, 75], [76, 76], [77, 77], [78, 78], [79, 79], [80, 80], [81, 81], [82, 82], [83, 83], [84, 84], [85, 85], [86, 86], [87, 87], [88, 88], [89, 89], [90, 90], [91, 91], [92, 92], [93, 93], [94, 94], [95, 95], [96, 96], [97, 97], [98, 98], [99, 99], [100, 100], [101, 101], [102, 102], [103, 103], [104, 104], [105, 105], [106, 106], [107, 107], [108, 108], [109, 109], [110, 110], [111, 111], [112, 112], [113, 113], [114, 114], [115, 115], [116, 116], [117, 117], [118, 118], [119, 119], [120, 120], [121, 121], [122, 122], [123, 123], [124, 124], [125, 125], [126, 126], [127, 127], [128, 128], [129, 129], [130, 130], [131, 131], [132, 132], [133, 133], [134, 134], [135, 135], [136, 136], [137, 137], [138, 138], [139, 139], [140, 140], [141, 141], [142, 142], [143, 143], [144, 144], [145, 145], [146, 146], [147, 147], [148, 148], [149, 149], [150, 150], [151, 151], [152, 152], [153, 153], [154, 154], [155, 155], [156, 156], [157, 157], [158, 158], [159, 159], [160, 160], [161, 161], [162, 162], [163, 163], [164, 164], [165, 165], [166, 166], [167, 167], [168, 168], [169, 169], [170, 170], [171, 171], [172, 172], [173, 173], [174, 174], [175, 175], [176, 176], [177, 177], [178, 178], [179, 179], [180, 180], [181, 181], [182, 182], [183, 183], [184, 184], [185, 185], [186, 186], [187, 187], [188, 188], [189, 189], [190, 190], [191, 191], [192, 192], [193, 193], [194, 194], [195, 195], [196, 196], [197, 197], [198, 198], [199, 199]]
  h = Hash.new(0)
  ary.each {|p| h[p.class] += 1}
  assert_equal({Array=>200}, h)
end

assert("Array#rindex") do
  class Sneaky
    def ==(*)
      $a.clear
      $a.replace([1])
      false
    end
  end
  $a = [2, 3, 4, 5, 6, 7, 8, 9, 10, Sneaky.new]
  assert_equal 0, $a.rindex(1)
end

assert('Array#sort!') do
  a = [3, 2, 1]
  assert_equal a, a.sort!      # sort! returns self.
  assert_equal [1, 2, 3], a    # it is sorted.
end

assert('Array#sort! keeps every element when the comparison fails') do
  # [2, nil] <=> [2, 0] is nil
  a = [[3, 1], [2, 0], [2, nil]]
  assert_raise(ArgumentError) { a.sort! }
  assert_equal [[2, 0], [2, nil], [3, 1]], a.sort { |x, y| x.inspect <=> y.inspect }

  # A short array and a long one take different routes through the sort. Leave
  # it at each of the comparisons.
  [6, 25].each do |size|
    ascending = Array.new(size) { |i| i }
    n = 0
    left = true
    while left
      n += 1
      count = 0
      left = false
      a = Array.new(size) { |i| i * 7 % size }
      a.sort! do |x, y|
        count += 1
        if count == n
          left = true
          break
        end
        x <=> y
      end
      assert_equal ascending, a.sort
    end
    assert_equal ascending, a
  end
end

assert('Array#sort! does not change copies that the block makes') do
  [6, 30].each do |size|
    a = Array.new(size) { |i| i * 7 % size }
    copies = []
    a.sort! do |x, y|
      b = a.dup
      copies << [b, b.map { |z| z }]
      x <=> y
    end
    assert_equal Array.new(size) { |i| i }, a
    assert_true copies.all? { |b, elements| b == elements }
  end
end

assert('Array#sort answers an Array for a subclass') do
  c = Class.new(Array)
  a = c.new([3, 1, 2])
  assert_equal(Array, a.sort.class)
  assert_equal([1, 2, 3], a.sort)
  assert_equal([3, 2, 1], a.sort {|x, y| y <=> x })
  assert_equal([3, 1, 2], a)
end

assert('Array#sort with a NaN in it') do
  # A NaN stands in no order with anything, so there is no sorted order for an
  # array holding one and the comparison is refused rather than answered. The
  # all-Float array takes a comparison of its own inside the sort, so it is
  # pinned alongside the mixed one, and a longer array is sorted as well
  # because a short one takes a different route through the sort.
  skip unless Object.const_defined?(:Float)
  nan = Float::NAN

  assert_raise(ArgumentError) { [1.0, nan].sort }
  assert_raise(ArgumentError) { [1, nan].sort }
  assert_raise(ArgumentError) { [nan, 1.0].sort }
  assert_raise(ArgumentError) { ([1.0] * 40 + [nan]).sort }
end

assert('Array#sort with a block that answers with something other than an Integer') do
  # The block's answer stands for an ordering, and an Integer is one of the
  # forms it takes rather than the only one: anything else is asked `> 0` and
  # then `< 0`, and is a tie when neither holds. `nil` is the one answer with
  # no order in it. This is the map `Enumerable#max` and `#min` already read
  # their own block through, so an object that orders one orders the other.
  class SortSign
    def initialize(n)
      @n = n
    end

    def >(other)
      @n > other
    end

    def <(other)
      @n < other
    end
  end

  # A short array and a long one take different routes through the sort, so
  # both are ordered here.
  descending = Array.new(40) { |i| 40 - i }
  ascending = Array.new(40) { |i| i + 1 }

  assert_equal [1, 2, 3], [3, 1, 2].sort { |a, b| SortSign.new(a - b) }
  assert_equal ascending, descending.sort { |a, b| SortSign.new(a - b) }
  assert_equal [1, 2, 3], [3, 1, 2].sort! { |a, b| SortSign.new(a - b) }
  assert_equal 3, [3, 1, 2].max { |a, b| SortSign.new(a - b) }

  # An Integer answer is read for its sign alone. -2 is the value the sort
  # keeps for a pair it cannot order, and a block that answered with it used to
  # be taken for one.
  assert_equal [1, 2, 3], [3, 1, 2].sort { |a, b| (a <=> b) * 2 }

  # The wording is the one the rest of the tree gives a pair with no order,
  # `Comparable` and `Enumerable#max` included.
  assert_raise_with_message(ArgumentError, "comparison of Integer with Integer failed") {
    [3, 1, 2].sort { |a, b| nil }
  }
end

assert('Array#sort with a block that answers with a Float') do
  skip unless Object.const_defined?(:Float)

  assert_equal [1, 2, 3], [3, 1, 2].sort { |a, b| (a - b).to_f }
  assert_equal Array.new(40) { |i| i + 1 },
               Array.new(40) { |i| 40 - i }.sort { |a, b| (a - b).to_f }

  # A NaN is greater than and less than nothing at all, so every pair it
  # answers for is a tie and the sort has nothing to order by. Which order it
  # leaves is its own business; that it answers at all is what is asserted.
  assert_equal [1, 2, 3], [3, 1, 2].sort { |a, b| Float::NAN }.sort
end

assert('Array#sort with a block that answers with a big integer') do
  # A big integer is read for its sign, which is the one thing it can say about
  # an ordering. The shift count is a variable because a constant shift out of
  # mrb_int range makes the build fail rather than raise.
  begin
    k = 100
    big = 1 << k
  rescue RangeError
    skip 'requires mruby-bigint'
  end

  assert_equal [1, 2, 3], [3, 1, 2].sort { |a, b| a > b ? big : -big }
  assert_equal Array.new(40) { |i| i + 1 },
               Array.new(40) { |i| 40 - i }.sort { |a, b| a > b ? big : -big }
end

assert('Array#sort of Integers too wide to store inline') do
  # The sort has a route of its own for an array of Integers, which reads each
  # element as a number and writes the sorted order back the same way. Word
  # boxing keeps an Integer past the inline range in an object instead, so that
  # route is not one it can be written back through, and an array holding one
  # is sorted like any other. 2**30 is past what a 32-bit word carries inline
  # and 2**62 past a 64-bit one, so one base or the other is outside it
  # wherever this runs, and a build too narrow for the wider one raises at the
  # shift. A short array and a long one take different routes through the
  # sort, so both are pinned. The shift count is a variable for the reason the
  # big integer test above gives.
  bases = [1 << 30]
  begin
    k = 62
    bases << (1 << k)
  rescue RangeError
  end

  bases.each do |base|
    assert_equal [base, base + 1, base + 2], [base + 2, base, base + 1].sort
    assert_equal Array.new(40) { |i| base + i },
                 Array.new(40) { |i| base + 39 - i }.sort
  end
end

assert('Array#freeze') do
  a = [].freeze
  assert_raise(FrozenError) do
    a[0] = 1
  end
end

assert('Array - a frozen receiver of a call that writes nothing') do
  # Each of these leaves the array as it was and used to return before the
  # write that carries the frozen check.
  assert_raise(FrozenError) { [].freeze.reverse! }
  assert_raise(FrozenError) { [1].freeze.reverse! }
  assert_raise(FrozenError) { [].freeze.sort! }
  assert_raise(FrozenError) { [1].freeze.sort! }
  assert_raise(FrozenError) { [].freeze.collect! { |e| e } }
  assert_raise(FrozenError) { [].freeze.map! { |e| e } }
  assert_raise(FrozenError) { [1, 2].freeze.__send__(:initialize) }
  a = [1, 2].freeze
  assert_raise(FrozenError) { a.replace(a) }
end

assert('Array#delete') do
  a = ["a", "b", "c"]
  assert_equal nil, a.delete("x")
  assert_equal "x", a.delete("x") { _1 }
  assert_equal ["a", "b", "c"], a
  assert_equal "a", a.delete("a")
  assert_equal ["b", "c"], a

  a = [nil]
  assert_equal nil, a.delete(nil) { "?" }
  assert_equal [], a
end

assert('Array#delete accounts for callback changes after the loop') do
  element = Class.new do
    def initialize(array)
      @array = array
    end

    def ==(other)
      @array.clear
      true
    end
  end
  a = []
  a << element.new(a) << 2

  assert_nil(a.delete(1))
  assert_equal([], a)
end

assert('Array#delete when the last == empties the array') do
  # the kept count was written back as the length of the emptied array, whose
  # slots then held the freed buffer's pointer
  e = Object.new
  def e.ary=(a)
    @ary = a
  end
  def e.==(_)
    @ary.clear
    true
  end
  a = [1, 2, 3, e]
  e.ary = a
  assert_raise(RuntimeError) { a.delete(:x) }
  assert_equal [], a
end

assert('Array#delete when == empties the array and matches nothing') do
  element = Class.new do
    def initialize(array)
      @array = array
    end

    def ==(_)
      @array.clear
      false
    end
  end
  a = []
  a << element.new(a)
  assert_nil a.delete(1)
  assert_equal [], a

  a << element.new(a)
  assert_equal :none, a.delete(1) { :none }
  assert_equal [], a
end

assert('Array#hash with self-referencing arrays') do
  a = []
  a << a
  b = []
  b << b
  assert_equal a.hash, b.hash
end

assert('Array shared from an emptied heap array keeps a buffer') do
  # ary_make_shared() shrinks the buffer to the length being carried, and
  # that length can be zero: `pop` leaves the capacity where `clear` gives it
  # back.  Asking mrb_realloc() for no bytes at all would free the buffer and
  # answer NULL, so the shrink asks for one element where there are none, and
  # both arrays are left reading a pointer rather than nothing.
  a = Array.new(200) { |i| i }
  200.times { a.pop }
  skip 'this build keeps an emptied array off the heap' unless AryShared.heap_empty?(a)

  assert_false AryShared.copy_ptr_null?(a)
  # and it is still an array afterwards
  assert_equal 0, a.size
  a.push 1
  assert_equal [1], a
end

assert('Array#== and #eql? with recursive elements') do
  # A pair already being compared is taken as equal and the other elements
  # decide, as CRuby's recursive_equal() does: read the other way, two arrays
  # that hold themselves would each be told apart by that very element.
  a = [1]; a << a
  b = [1]; b << b
  c = [9]; c << c
  d = [1, 2]; d << d
  [:==, :eql?].each do |op|
    assert_true a.__send__(op, a), op.to_s
    assert_true a.__send__(op, b), op.to_s
    assert_false a.__send__(op, c), op.to_s
    # the assumption does not paper over a difference elsewhere
    assert_false a.__send__(op, d), op.to_s
  end
  # a cycle through two arrays rather than one
  e = [1]; f = [1]; e << f; f << e
  g = [1]; h = [1]; g << h; h << g
  assert_true e == g
end

assert('Array#[]= with a length or range end at the Integer limit') do
  # the largest Integer an index may be, 64 or 32 bits
  max = 0x7fffffff
  begin
    m = 0x7fffffffffffffff
    [][m, 0]
    max = m
  rescue RangeError
  end
  a = [1,2,3]
  a[1, max] = 9
  assert_equal([1,9], a)
  a = [1,2,3]
  a[..max] = 9
  assert_equal([9], a)
  a = [1,2,3]
  a[1..max] = []
  assert_equal([1], a)
  assert_raise(IndexError) { [1][max..-max-1] = 2 }
end

assert('Array grown from an odd capacity stops at the length limit') do
  # [x] * n allocates exactly n elements; growing it doubled the
  # capacity past the limit, and pushes into that room checked nothing
  a = [nil] * 70000
  assert_raise(ArgumentError) { 61073.times { a << 1 } }
  assert_equal 131072, a.size
end

assert('Array#inspect overridden with super') do
  c = Class.new(Array) { def inspect; "<1 #{super}>"; end }
  d = Class.new(c) { def inspect; "<2 #{super}>"; end }
  assert_equal "<1 [1]>", c.new([1]).inspect
  assert_equal "<2 <1 [1]>>", d.new([1]).inspect

  a = c.new([1])
  a << a
  assert_equal "<1 [1, <1 [...]>]>", a.inspect
end

assert('Array#==, #eql? and #hash overridden with super') do
  c = Class.new(Array) do
    def ==(other); super; end
    def eql?(other); super; end
    def hash; super; end
  end
  d = Class.new(c) do
    def ==(other); super; end
    def eql?(other); super; end
    def hash; super; end
  end
  [c, d].each do |k|
    a, b = k.new([1]), k.new([2])
    assert_false a == b
    assert_false a.eql?(b)
    assert_not_equal a.hash, b.hash

    a << a
    b = k.new([1])
    b << b
    assert_true a == b
    assert_true a.eql?(b)
  end
end

assert('Array literal with keywords') do
  h, empty = {z: 1}, {}
  x = 1

  assert_equal [1, {k: 2}], [1, k: 2]
  assert_equal [{k: 1, "s" => 2}], [k: 1, "s" => 2]
  assert_equal [1, {x: 1}], [1, x:]
  assert_equal [[1, {k: 2}], [{l: 3}]], [[1, k: 2], [l: 3]]
  assert_equal [1, 2, 3, {k: 4}], [1, *[2, 3], k: 4]

  # a hash made of `**` alone is left out when it is empty
  assert_equal [1, {z: 1}], [1, **h]
  assert_equal [1, {k: 2, z: 1}], [1, k: 2, **h]
  assert_equal [1], [1, **empty]
  assert_equal [], [**empty, **empty]
  assert_equal [1, 2], [*[1], 2, **empty]

  # whatever a program makes of Hash#empty?
  begin
    class Hash
      alias __test_empty? empty?
      def empty? = raise("not to be called")
    end
    a, b = [1, **empty], [1, **h]
  ensure
    class Hash
      alias empty? __test_empty?
      undef __test_empty?
    end
  end
  assert_equal [1], a
  assert_equal [1, {z: 1}], b

  ret = Class.new do
    def two; return 1, k: 2; end
    def splat(h) = (return 1, **h)
  end.new
  assert_equal [1, {k: 2}], ret.two
  assert_equal [1, {z: 1}], ret.splat(h)
  assert_equal [1], ret.splat(empty)
  assert_equal [1, {k: 2}], [0].each { break 1, k: 2 }
  assert_equal [[1, {k: 2}]], [0].map { next 1, k: 2 }
end
