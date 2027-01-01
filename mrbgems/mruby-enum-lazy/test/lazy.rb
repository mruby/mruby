assert("Enumerator::Lazy") do
  a = [1, 2]
  assert_equal Enumerator::Lazy, a.lazy.class
end

assert("Enumerator::Lazy laziness") do
  a = Object.new
  def a.each
    return to_enum :each unless block_given?
    self.b << 10
    yield 1
    self.b << 20
    yield 2
    self.b << 30
    yield 3
    self.b << 40
    yield 4
    self.b << 50
    yield 5
  end
  def a.b(b=nil)
    @b = b if b
    @b
  end

  a.b([])
  assert_equal [1,2], a.each.lazy.take(2).force
  assert_equal [10,20], a.b

  a.b([])
  assert_equal [2,4], a.each.lazy.select{|x|x%2==0}.take(2).force
  assert_equal [10,20,30,40], a.b

  a.b([])
  assert_equal [1], a.each.lazy.take_while{|x|x<2}.take(1).force
  assert_equal [10], a.b

  a.b([])
  assert_equal [1], a.each.lazy.take_while{|x|x<2}.take(4).force
  assert_equal [10,20], a.b
end

assert("Enumerator::Lazy#to_enum") do
  lazy_enum = (0..).lazy.to_enum(:each_slice, 2)
  assert_kind_of Enumerator::Lazy, lazy_enum
  assert_equal [0*1, 2*3, 4*5, 6*7], lazy_enum.map { |a| a.first * a.last }.first(4)
end

assert("Enumerator::Lazy#flat_map with array from block") do
  assert_equal [1, 10, 2, 20, 3, 30], [1, 2, 3].lazy.flat_map {|x| [x, x*10]}.force
end

assert("Enumerator::Lazy#flat_map with non-enumerable from block") do
  assert_equal [1, 2, 3], [1, 2, 3].lazy.flat_map {|x| x}.force
end

assert("Enumerator::Lazy#flat_map flattens only arrays and lazy enumerators") do
  assert_equal [1..2, 3..4], [1, 3].lazy.flat_map {|x| x..x+1}.force
  assert_equal [1, 2, 3, 4], [1, 3].lazy.flat_map {|x| (x..x+1).lazy}.force
  o = Object.new
  def o.to_ary; [:x, :y]; end
  assert_equal [o], [1].lazy.flat_map {|x| o}.force
end

assert("Enumerator::Lazy#flat_map with nested array from block") do
  assert_equal [[1, 2], [3, 4]], [1, 3].lazy.flat_map {|x| [[x, x+1]]}.force
end

assert("Enumerator::Lazy#grep_v") do
  lazy_grep_v = (0..).lazy.grep_v(2..4)
  assert_kind_of Enumerator::Lazy, lazy_grep_v
  assert_equal [0, 1, 5, 6], lazy_grep_v.first(4)
end

assert("Enumerator::Lazy#tap_each") do
  seen = []
  result = [1, 2, 3, 4, 5].lazy.tap_each{|x| seen << x }.select{|x| x % 2 == 0 }.force
  assert_equal [2, 4], result
  assert_equal [1, 2, 3, 4, 5], seen
end

assert("Enumerator::Lazy#tap_each laziness") do
  seen = []
  [1, 2, 3, 4, 5].lazy.tap_each{|x| seen << x }.first(3)
  assert_equal [1, 2, 3], seen
end

assert("Enumerator::Lazy#zip with cycle") do
  e1 = [1, 2, 3].cycle
  e2 = [:a, :b].cycle
  assert_equal [[1,:a],[2,:b],[3,:a]], e1.lazy.zip(e2).first(3)
end

assert("Enumerator::Lazy#zip with arrays and ranges") do
  lz = [1, 2, 3].lazy.zip([4, 5, 6], 7..8)
  assert_equal [[1, 4, 7], [2, 5, 8], [3, 6, nil]], lz.to_a
  assert_equal [[1, 4, 7], [2, 5, 8], [3, 6, nil]], lz.to_a
  assert_equal [[1, 1], [2, 2]], (1..).lazy.zip(1..).first(2)
  assert_raise(TypeError) { [1].lazy.zip(1) }
end

assert("Enumerator::Lazy#with_index") do
  lz = [1, 2, 3].lazy.with_index(1)
  assert_kind_of Enumerator::Lazy, lz
  assert_equal [[1, 1], [2, 2], [3, 3]], lz.map {|x, i| [x, i] }.to_a
  assert_equal [[1, 1], [2, 2], [3, 3]], lz.map {|x, i| [x, i] }.to_a
  assert_equal [0, 2, 6], [1, 2, 3].lazy.with_index.map {|x, i| x * i }.to_a
  assert_equal [0, 2, 6], [1, 2, 3].lazy.each_with_index.map {|x, i| x * i }.to_a
  assert_equal [0, 2], (1..).lazy.with_index.map {|x, i| x * i }.first(2)

  seen = []
  assert_equal [1, 2], [1, 2, 3].lazy.with_index {|x, i| seen << i }.first(2)
  assert_equal [0, 1], seen
end

assert("Enumerator::Lazy with values yielded together") do
  c = Class.new do
    include Enumerable
    def each
      yield 1, 2
      yield 3
      yield [4, 5]
      self
    end
  end
  lz = c.new.lazy
  all = [[1, 2], 3, [4, 5]]

  # one element, an array of them
  assert_equal all, lz.force
  assert_equal [[1, 2]], lz.first(1)
  assert_equal all, lz.select { |x| x }.force
  assert_equal [[1, 2], [4, 5]], lz.reject { |x| x == 3 }.force
  assert_equal [[1, 2], [4, 5]], lz.grep(Array).force
  assert_equal [3], lz.grep_v(Array).force
  assert_equal [3, [4, 5]], lz.drop(1).force
  assert_equal [3, [4, 5]], lz.drop_while { |x, y| y == 2 }.force
  assert_equal [[1, 2], 3], lz.take(2).force
  assert_equal [[1, 2]], lz.take_while { |x, y| y }.first(1)
  assert_equal all, lz.uniq.force
  assert_equal [[[1, 2], 6], [3, 7], [[4, 5], nil]], lz.zip(6..7).force
  assert_equal [[[1, 2], 0], [3, 1], [[4, 5], 2]], lz.with_index.force

  # whole for the block of one of these
  seen = []
  lz.select { |x| seen << x }.force
  lz.tap_each { |x| seen << x }.force
  lz.uniq { |x| seen << x; x }.force
  lz.with_index { |x, i| seen << x }.force
  assert_equal all * 4, seen

  # apart for the block of one of these, wherever in the chain it is
  args = ->(*a) { a }
  apart = [[1, 2], [3], [[4, 5]]]
  assert_equal apart, lz.map(&args).force
  assert_equal apart, lz.flat_map { |*a| [a] }.force
  assert_equal apart, lz.select { true }.drop(0).take(3).uniq.map(&args).force
  seen = []
  lz.take_while { |*a| seen << a }.force
  lz.drop_while { |*a| seen << a }.force
  assert_equal apart * 2, seen

  # #each at the end of a chain gives out one value
  seen = []
  lz.select { true }.each { |x| seen << x }
  assert_equal all, seen

  assert_equal [[0, "a"], [1, "b"]], %w[a b].each_with_index.lazy.map { |s, i| [i, s] }.force
  assert_equal [[2, 1], [nil, 3], [nil, [4, 5]]],
               Enumerator::Lazy.new(c.new) { |y, a, b| y << [b, a] }.force
end

assert("Enumerator::Lazy enumerated again") do
  drop = (1..5).lazy.drop(2)
  drop_while = (1..5).lazy.drop_while { |x| x < 3 }
  take = (1..5).lazy.take(2)
  uniq = [1, 1, 2].lazy.uniq
  uniq_block = (1..5).lazy.uniq { |x| x % 2 }
  2.times do
    assert_equal [3, 4, 5], drop.force
    assert_equal [3, 4, 5], drop_while.force
    assert_equal [1, 2], take.force
    assert_equal [1, 2], uniq.force
    assert_equal [1, 2], uniq_block.force
  end

  # one enumeration inside another
  assert_equal [[1, 1], [1, 2], [2, 1], [2, 2]], take.flat_map { |x| take.map { |y| [x, y] } }.force
  # left before its end
  assert_equal 3, drop.first
  assert_equal [3, 4, 5], drop.force
end

assert("Enumerator::Lazy#grep and #grep_v with a block") do
  assert_equal [4, 6], (1..5).lazy.grep(2..3) { |x| x * 2 }.force
  assert_equal [2, 8, 10], (1..5).lazy.grep_v(2..3) { |x| x * 2 }.force
  assert_equal [nil, nil], (1..5).lazy.grep(2..3) { nil }.force
  assert_equal [[0, "a"]], ["a"].each_with_index.lazy.grep(Array) { |s, i| [i, s] }.force
  assert_equal [[0, "a"]], ["a"].each_with_index.lazy.grep_v(String) { |s, i| [i, s] }.force

  # called as the elements are asked for
  seen = []
  lz = (1..).lazy.grep(Integer) { |x| seen << x; x }
  assert_equal [], seen
  assert_equal [1, 2], lz.first(2)
  assert_equal [1, 2], seen
end

assert("Enumerator::Lazy#take with negative or non-integer size") do
  assert_raise(ArgumentError) { [1, 2, 3].lazy.take(-1) }
  assert_raise(TypeError) { [1, 2, 3].lazy.take("2") }
  assert_equal [1, 2], [1, 2, 3].lazy.take(2).force
  assert_equal [], [1, 2, 3].lazy.take(0).force
end

assert("Enumerator::Lazy#drop with negative or non-integer size") do
  assert_raise(ArgumentError) { [1, 2, 3].lazy.drop(-1) }
  assert_raise(TypeError) { [1, 2, 3].lazy.drop("2") }
  assert_equal [3], [1, 2, 3].lazy.drop(2).force
  assert_equal [1, 2, 3], [1, 2, 3].lazy.drop(0).force
end

assert("Enumerator::Lazy#compact") do
  # raises when more elements are taken than the result needs
  src = Enumerator.new {|y| y << 1; y << nil; y << false; y.yield 2, nil; raise "ran too far" }
  assert_equal [1, false, [2, nil]], src.lazy.compact.first(3)
  assert_equal [2, 4], [1, nil, 2].lazy.compact.map {|i| i * 2 }.force
end

assert("Enumerator::Lazy methods that stay lazy") do
  # raises when more elements are taken than the result needs
  src = Enumerator.new {|y|
    i = 0
    while true
      i += 1
      raise "ran too far" if i > 20
      y << i
    end
  }.lazy

  assert_equal [2, 4], src.filter {|i| i % 2 == 0 }.first(2)
  assert_equal [4, 8], src.filter_map {|i| i * 2 if i % 2 == 0 }.first(2)
  assert_equal [[0, [1, 2]], [1, [3, 4, 5]]], src.chunk {|i| i.div(3) }.first(2)
  assert_equal [[1, 2], [3, 4, 5]], src.chunk {|i| i.div(3) }.map {|_, a| a }.first(2)
  assert_equal [3, 12], src.chunk_while {|_, i| i % 3 != 0 }.map {|a| a.sum }.first(2)
  assert_equal [3, 12], src.slice_when {|_, i| i % 3 == 0 }.map {|a| a.sum }.first(2)
  assert_equal [3, 12], src.slice_before {|i| i % 3 == 0 }.map {|a| a.sum }.first(2)
  assert_equal [6, 15], src.slice_after {|i| i % 3 == 0 }.map {|a| a.sum }.first(2)

  # the block of filter_map is given values yielded together one by one
  pairs = Enumerator.new {|y| y.yield 1, 2; y.yield 3, 4 }.lazy
  assert_equal [3, 7], pairs.filter_map {|a, b| a + b }.force
  assert_equal [1, 3], pairs.filter_map {|a| a }.force
  assert_equal [[1, 2], [3, 4]], pairs.filter {|a| a }.force
end

assert("Enumerator::Lazy#take and #take_while after #chunk") do
  # the group that ends the enumeration is not given out twice
  a = [1, 2, 3].lazy
  assert_equal [[1, [1]]], a.chunk {|i| i }.take(1).to_a
  assert_equal [[1]], a.chunk_while { false }.take(1).to_a
  assert_equal [[1]], a.chunk_while { false }.take_while {|g| g != [2] }.to_a
  assert_equal [[0, [1]], [1, [2, 3]]], a.take(3).chunk {|i| i.div(2) }.to_a
  assert_equal [], a.take(0).to_a
end

assert("Enumerator::Lazy methods without a block") do
  assert_raise(ArgumentError) { [].lazy.select }
  assert_raise(ArgumentError) { [].lazy.filter }
  assert_raise(ArgumentError) { [].lazy.filter_map }
  assert_raise(ArgumentError) { [].lazy.map }
  assert_raise(ArgumentError) { [].lazy.flat_map }
  assert_raise(ArgumentError) { [].lazy.reject }
  assert_raise(ArgumentError) { [].lazy.take_while }
  assert_raise(ArgumentError) { [].lazy.drop_while }
  assert_raise(ArgumentError) { [].lazy.chunk_while }
  assert_raise(ArgumentError) { [].lazy.tap_each }
end

assert("Enumerator::Lazy#inspect") do
  lz = (1..3).lazy
  assert_equal "#<Enumerator::Lazy: 1..3>", lz.inspect
  assert_equal "#<Enumerator::Lazy: #<Enumerator::Lazy: 1..3>:map>", lz.map {|i| i }.inspect
  assert_equal "#<Enumerator::Lazy: #<Enumerator::Lazy: #<Enumerator::Lazy: 1..3>:compact>:take(2)>", lz.compact.take(2).inspect
  assert_equal '#<Enumerator::Lazy: #<Enumerator::Lazy: 1..3>:zip(["a"], [nil])>', lz.zip(["a"], [nil]).inspect
  assert_equal "#<Enumerator::Lazy: #<Enumerator::Lazy: 1..3>:each_slice(2)>", lz.each_slice(2).inspect
  assert_equal "#<Enumerator::Lazy: [1]:each>", Enumerator::Lazy.new([1]) {|y, v| y << v }.inspect
  assert_equal "#<Enumerator::Lazy: [1](:a)>", [1].lazy.each(:a).inspect
  assert_equal "#<Enumerator::Lazy: [1]:each(:a)>", Enumerator::Lazy.new([1]) {|y, v| y << v }.each(:a).inspect
end

assert("Enumerator::Lazy does not rescue StopIteration") do
  a = [1, 2, 3]
  stop = ->(i) { raise StopIteration if i == 2; i }
  assert_raise(StopIteration) { a.lazy.map(&stop).to_a }
  assert_raise(StopIteration) { a.lazy.select(&stop).map {|i| i }.to_a }
  assert_raise(StopIteration) { a.lazy.each(&stop) }
  # such as one of an enumerator that runs out in the block
  e = [10, 20].each
  assert_raise(StopIteration) { a.lazy.map {|i| i + e.next }.to_a }
end

assert("Enumerator::Lazy#size") do
  a = [4, 5, 6, 7]
  assert_equal 4, a.lazy.size
  assert_equal 4, a.lazy.map {|i| i }.size
  assert_equal 4, a.lazy.zip([1]).size
  assert_equal 4, a.lazy.with_index.size
  assert_equal 4, a.lazy.each_with_index.map {|i, _| i }.size
  assert_equal 0, a.lazy.take(0).size
  assert_equal 2, a.lazy.take(2).size
  assert_equal 4, a.lazy.take(9).size
  assert_equal 2, a.lazy.drop(2).size
  assert_equal 0, a.lazy.drop(9).size
  assert_equal 2, a.lazy.map {|i| i }.take(3).drop(1).size
  assert_equal 2, a.lazy.each_slice(3).size

  # how many elements these give is not known before they are enumerated
  assert_nil a.lazy.select {|i| i }.size
  assert_nil a.lazy.reject {|i| i }.size
  assert_nil a.lazy.flat_map {|i| [i] }.size
  assert_nil a.lazy.take_while {|i| i }.size
  assert_nil a.lazy.uniq.size
  assert_nil a.lazy.select {|i| i }.take(2).size
  assert_nil Enumerator.new {|y| y << 1 }.lazy.map {|i| i }.size

  # the size is the one at the time of the call
  b = [1]
  lazy = b.lazy.map {|i| i }
  b << 2
  assert_equal 2, lazy.size
end

assert("Enumerator::Lazy#size of an endless one") do
  skip unless Object.const_defined?(:Float)
  inf = Float::INFINITY
  assert_equal inf, loop.lazy.size
  assert_equal inf, loop.lazy.map { 1 }.drop(3).size
  assert_equal 3, loop.lazy.map { 1 }.take(3).size
end

assert("Enumerator::Lazy.new with a size") do
  assert_equal 7, Enumerator::Lazy.new([1, 2], 7) {|y, v| y << v }.size
  assert_equal 8, Enumerator::Lazy.new([1, 2], -> { 8 }) {|y, v| y << v }.size
  assert_nil Enumerator::Lazy.new([1, 2]) {|y, v| y << v }.size
  assert_equal [1, 2], Enumerator::Lazy.new([1, 2], 7) {|y, v| y << v }.to_a
end

assert("Enumerator::Lazy#to_enum with a block for the size") do
  e = (1..5).lazy.to_enum(:each_slice, 2) {|n| [:size, n] }
  assert_equal [:size, 2], e.size
  assert_equal [[1, 2], [3, 4], [5]], e.to_a
end

assert("Enumerator::Lazy#eager") do
  seen = []
  e = [1, 2, 3, 4].lazy.map {|i| seen << i; i * 2 }.eager
  assert_equal Enumerator, e.class
  assert_equal [], seen
  assert_equal [2, 4], e.first(2)
  assert_equal [1, 2], seen

  assert_equal [3, 5, 7, 9], e.map {|i| i + 1 }
  assert_equal [4, 8], e.select {|i| i % 4 == 0 }
  assert_equal [2, 4, 2], [e.next, e.next, e.rewind.next]
  assert_equal [3, 5], e.lazy.map {|i| i + 1 }.first(2)

  assert_equal 4, e.size
  assert_nil [1, 2].lazy.select {|i| i }.eager.size
end
