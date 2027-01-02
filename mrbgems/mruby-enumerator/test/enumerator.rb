@obj = Object.new
class << @obj
  include Enumerable
  def foo *a
    a.each { |x| yield x }
  end
end

def assert_take(exp, enumerator)
  result = []
  n = exp.size
  enumerator.each do |v|
    result << v
    n -= 1
    break if n == 0
  end if n > 0
  assert_equal exp, result
end

assert 'Enumerator.class' do
  assert_equal Class, Enumerator.class
end

assert 'Enumerator.superclass' do
  assert_equal Object, Enumerator.superclass
end

assert 'Enumerator.new' do
  assert_equal [0,1,2], 3.times.map{|i| i}.sort
  assert_equal [:x,:y,:z], [:x,:y,:z].each.map{|i| i}.sort
  assert_equal [[:x,1],[:y,2]], {x:1, y:2}.each.map{|i| i}.sort
  assert_equal [1,2,3], @obj.to_enum(:foo, 1,2,3).to_a
  assert_take [1,2,3], Enumerator.new { |y| i = 0; loop { y << (i += 1) } }
  assert_raise(ArgumentError) { Enumerator.new }

  # examples
  fib = Enumerator.new do |y|
    a = b = 1
    loop do
      y << a
      a, b = b, a + b
    end
  end
  assert_take [1,1,2,3,5,8,13,21,34,55], fib
end

assert 'Enumerator#initialize_copy' do
  assert_equal [1, 2, 3], @obj.to_enum(:foo, 1, 2, 3).dup.to_a
  e = @obj.to_enum :foo, 1, 2, 3
  assert_nothing_raised { assert_equal(1, e.next) }
  assert_raise(TypeError) { e.dup }

  e = Enumerator.new { |y| i = 0; loop { y << (i += 1) } }.dup
  assert_nothing_raised { assert_equal(1, e.next) }
  assert_raise(TypeError) { e.dup }
end

assert 'Enumerator#with_index' do
  assert_equal([[1,0],[2,1],[3,2]], @obj.to_enum(:foo, 1, 2, 3).with_index.to_a)
  assert_equal([[1,5],[2,6],[3,7]], @obj.to_enum(:foo, 1, 2, 3).with_index(5).to_a)
  a = []
  @obj.to_enum(:foo, 1, 2, 3).with_index(10).with_index(20) { |*i| a << i }
  assert_equal [[[1, 10], 20], [[2, 11], 21], [[3, 12], 22]], a
end

assert 'Enumerator#with_index string offset' do
  assert_raise(TypeError){ @obj.to_enum(:foo, 1, 2, 3).with_index('1').to_a }
end

assert 'Enumerator#each_with_index' do
  assert_equal([[1,0],[2,1],[3,2]], @obj.to_enum(:foo, 1, 2, 3).each_with_index.to_a)
  a = []
  @obj.to_enum(:foo, 1, 2, 3).each_with_index {|*i| a << i}
  assert_equal([[1, 0], [2, 1], [3, 2]], a)
end

assert 'Enumerator#with_object' do
  obj = [0, 1]
  ret = (1..10).each.with_object(obj) {|i, memo|
    memo[0] += i
    memo[1] *= i
  }
  assert_true(obj.equal?(ret))
  assert_equal([55, 3628800], ret)
end

assert 'Enumerator#with_object arguments' do
  to_three = Enumerator.new do |y|
    3.times do |x|
      y << x
    end
  end

  a = []
  to_three_with_string = to_three.with_object("foo")
  to_three_with_string.each do |x,string|
    a << "#{string}:#{x}"
  end
  assert_equal ["foo:0","foo:1","foo:2"], a
end

assert 'Enumerator#inspect' do
  e = (0..10).each
  assert_equal('#<Enumerator: 0..10:each>', e.inspect)
  e = 'FooObject'.enum_for(:foo, 1)
  assert_equal('#<Enumerator: "FooObject":foo(1)>', e.inspect)
  e = 'FooObject'.enum_for(:foo, 1, 2, 3)
  assert_equal('#<Enumerator: "FooObject":foo(1, 2, 3)>', e.inspect)
  e = nil.enum_for(:to_s)
  assert_equal('#<Enumerator: nil:to_s>', e.inspect)
  e = [1].to_enum(:foo, "a", nil, [:b])
  assert_equal('#<Enumerator: [1]:foo("a", nil, [:b])>', e.inspect)
end

assert 'Enumerator#each' do
  o = Object.new
  def o.each(ary)
    ary << 1
    yield
  end
  ary = []
  e = o.to_enum.each(ary)
  e.next
  assert_equal([1], ary)
end

assert 'Enumerator#each arguments' do
  obj = Object.new

  def obj.each_arg(a, b=:b, *rest)
    yield a
    yield b
    yield rest
    :method_returned
  end

  enum = obj.to_enum :each_arg, :a, :x

  assert_equal [:a, :x, []], enum.each.to_a
  assert_true enum.each.equal?(enum)
  assert_equal :method_returned, enum.each { |elm| elm }

  assert_equal [:a, :x, [:y, :z]], enum.each(:y, :z).to_a
  assert_false enum.each(:y, :z).equal?(enum)
  assert_equal :method_returned, enum.each(:y, :z) { |elm| elm }
end

assert 'Enumerator#next' do
  e = 3.times
  3.times { |i|
    assert_equal i, e.next
  }
  assert_raise(StopIteration) { e.next }
end

assert 'Enumerator#next_values' do
  o = Object.new
  def o.each
    yield
    yield 1
    yield 1, 2
  end
  e = o.to_enum
  assert_equal nil, e.next
  assert_equal 1, e.next
  assert_equal [1,2], e.next
  e = o.to_enum
  assert_equal [], e.next_values
  assert_equal [1], e.next_values
  assert_equal [1,2], e.next_values
end

assert 'Enumerator#peek' do
  a = [1]
  e = a.each
  assert_equal 1, e.peek
  assert_equal 1, e.peek
  assert_equal 1, e.next
  assert_raise(StopIteration) { e.peek }
  assert_raise(StopIteration) { e.peek }
end

assert 'Enumerator#peek modify' do
  o = Object.new
  def o.each
    yield 1,2
  end
  e = o.to_enum
  a = e.peek
  a << 3
  assert_equal([1,2], e.peek)
end

assert 'Enumerator#peek_values' do
  o = Object.new
  def o.each
    yield
    yield 1
    yield 1, 2
  end
  e = o.to_enum
  assert_equal nil, e.peek
  assert_equal nil, e.next
  assert_equal 1, e.peek
  assert_equal 1, e.next
  assert_equal [1,2], e.peek
  assert_equal [1,2], e.next
  e = o.to_enum
  assert_equal [], e.peek_values
  assert_equal [], e.next_values
  assert_equal [1], e.peek_values
  assert_equal [1], e.next_values
  assert_equal [1,2], e.peek_values
  assert_equal [1,2], e.next_values
  e = o.to_enum
  assert_equal [], e.peek_values
  assert_equal nil, e.next
  assert_equal [1], e.peek_values
  assert_equal 1, e.next
  assert_equal [1,2], e.peek_values
  assert_equal [1,2], e.next
  e = o.to_enum
  assert_equal nil, e.peek
  assert_equal [], e.next_values
  assert_equal 1, e.peek
  assert_equal [1], e.next_values
  assert_equal [1,2], e.peek
  assert_equal [1,2], e.next_values
end

assert 'Enumerator#peek_values modify' do
  o = Object.new
  def o.each
    yield 1,2
  end
  e = o.to_enum
  a = e.peek_values
  a << 3
  assert_equal [1,2], e.peek
end

assert 'Enumerator#feed' do
  o = Object.new
  def o.each(ary)
    ary << yield
    ary << yield
    ary << yield
  end
  ary = []
  e = o.to_enum :each, ary
  e.next
  e.feed 1
  e.next
  e.feed 2
  e.next
  e.feed 3
  assert_raise(StopIteration) { e.next }
  assert_equal [1,2,3], ary
end

assert 'Enumerator#feed mixed' do
  o = Object.new
  def o.each(ary)
    ary << yield
    ary << yield
    ary << yield
  end
  ary = []
  e = o.to_enum :each, ary
  e.next
  e.feed 1
  e.next
  e.next
  e.feed 3
  assert_raise(StopIteration) { e.next }
  assert_equal [1,nil,3], ary
end

assert 'Enumerator#feed nil and false' do
  o = Object.new
  def o.each(ary)
    3.times { ary << yield }
  end
  ary = []
  e = o.to_enum :each, ary
  e.next
  e.feed false
  assert_raise(TypeError) { e.feed 1 }
  e.next
  e.feed nil
  assert_raise(TypeError) { e.feed 1 }
  e.next
  e.feed true
  assert_raise(StopIteration) { e.next }
  assert_equal [false, nil, true], ary
end

assert 'Enumerator#feed twice' do
  o = Object.new
  def o.each(ary)
    ary << yield
    ary << yield
    ary << yield
  end
  ary = []
  e = o.to_enum :each, ary
  e.feed 1
  assert_raise(TypeError) { e.feed 2 }
end

assert 'Enumerator#feed before first next' do
  o = Object.new
  def o.each(ary)
    ary << yield
    ary << yield
    ary << yield
  end
  ary = []
  e = o.to_enum :each, ary
  e.feed 1
  e.next
  e.next
  assert_equal [1], ary
end

assert 'Enumerator#feed yielder' do
  x = nil
  e = Enumerator.new {|y| x = y.yield; 10 }
  e.next
  e.feed 100
  assert_raise(StopIteration) { e.next }
  assert_equal 100, x
end

assert 'Enumerator#rewind' do
  e = @obj.to_enum(:foo, 1, 2, 3)
  assert_equal 1, e.next
  assert_equal 2, e.next
  e.rewind
  assert_equal 1, e.next
  assert_equal 2, e.next
  assert_equal 3, e.next
  assert_raise(StopIteration) { e.next }
end

assert 'Enumerator#rewind clear feed' do
  o = Object.new
  def o.each(ary)
    ary << yield
    ary << yield
    ary << yield
  end
  ary = []
  e = o.to_enum(:each, ary)
  e.next
  e.feed 1
  e.next
  e.feed 2
  e.rewind
  e.next
  e.next
  assert_equal([1,nil], ary)
end

assert 'Enumerator#rewind clear' do
  o = Object.new
  def o.each(ary)
    ary << yield
    ary << yield
    ary << yield
  end
  ary = []
  e = o.to_enum :each, ary
  e.next
  e.feed 1
  e.next
  e.feed 2
  e.rewind
  e.next
  e.next
  assert_equal [1,nil], ary
end

assert 'Enumerator::Generator' do
  # note: Enumerator::Generator is a class just for internal
  g = Enumerator::Generator.new {|y| y << 1 << 2 << 3; :foo }
  g2 = g.dup
  a = []
  assert_equal(:foo, g.each {|x| a << x })
  assert_equal([1, 2, 3], a)
  a = []
  assert_equal(:foo, g2.each {|x| a << x })
  assert_equal([1, 2, 3], a)
end

assert 'Enumerator::Generator args' do
  g = Enumerator::Generator.new {|y, x| y << 1 << 2 << 3; x }
  a = []
  assert_equal(:bar, g.each(:bar) {|x| a << x })
  assert_equal([1, 2, 3], a)
end

assert 'Enumerator::Yielder' do
  # note: Enumerator::Yielder is a class just for internal
  a = []
  y = Enumerator::Yielder.new {|x| a << x }
  assert_equal(y, y << 1 << 2 << 3)
  assert_equal([1, 2, 3], a)

  a = []
  y = Enumerator::Yielder.new {|x| a << x }
  assert_equal([1], y.yield(1))
  assert_equal([1, 2], y.yield(2))
  assert_equal([1, 2, 3], y.yield(3))

  assert_raise(LocalJumpError) { Enumerator::Yielder.new }
end

assert 'next after StopIteration' do
  a = [1]
  e = a.each
  assert_equal(1, e.next)
  assert_raise(StopIteration) { e.next }
  assert_raise(StopIteration) { e.next }
  e.rewind
  assert_equal(1, e.next)
  assert_raise(StopIteration) { e.next }
  assert_raise(StopIteration) { e.next }
end

assert 'gc' do
  assert_nothing_raised do
    1.times do
      foo = [1,2,3].to_enum
      GC.start
    end
    GC.start
  end
end

assert 'nested iteration' do
  def (o = Object.new).each
    yield :ok1
    yield [:ok2, :x].each.next
  end
  e = o.to_enum
  assert_equal :ok1, e.next
  assert_equal :ok2, e.next
  assert_raise(StopIteration) { e.next }
end

assert 'Kernel#to_enum' do
  e = nil
  assert_equal Enumerator, [].to_enum.class
  assert_nothing_raised { e = [].to_enum(:_not_implemented_) }
  assert_raise(NoMethodError) { e.first }
end

assert 'modifying existing methods' do
  assert_equal Enumerator, loop.class
  e = 3.times
  i = 0
  loop_ret = loop {
    assert_equal i, e.next
    i += 1
  }
end

assert 'Integer#times' do
  a = 3
  b = a.times
  c = []
  b.with_object(c) do |i, obj|
    obj << i
  end
  assert_equal 3, a
  assert_equal Enumerator, b.class
  assert_equal [0,1,2], c
end

assert 'Enumerable#each_with_index' do
  assert_equal [['a',0],['b',1],['c',2]], ['a','b','c'].each_with_index.to_a
end

assert 'Enumerable#map' do
  a = [1,2,3]
  b = a.map
  c = b.with_index do |i, index|
    [i*i, index*index]
  end
  assert_equal [1,2,3], a
  assert_equal [[1,0],[4,1],[9,4]], c
end

assert 'Enumerable#find_all' do
  assert_equal [[3,4]], [[1,2],[3,4],[5,6]].find_all.each{ |i| i[1] == 4 }
end

assert 'Array#each_index' do
  a = [1,2,3]
  b = a.each_index
  c = []
  b.with_index do |index1,index2|
    c << [index1+2,index2+5]
  end
  assert_equal [1,2,3], a
  assert_equal [[2,5],[3,6],[4,7]], c
end

assert 'Array#map!' do
  a = [1,2,3]
  b = a.map!
  b.with_index do |i, index|
    [i*i, index*index]
  end
  assert_equal [[1,0],[4,1],[9,4]], a
end

assert 'Hash#each' do
  a = {a:1,b:2}
  b = a.each
  c = []
  b.each do |k,v|
    c << [k,v]
  end
  assert_equal [[:a,1], [:b,2]], c.sort
end

assert 'Hash#each_key' do
  assert_equal [:a,:b], {a:1,b:2}.each_key.to_a.sort
end

assert 'Hash#each_value' do
  assert_equal [1,2], {a:1,b:2}.each_value.to_a.sort
end

assert 'Hash#select' do
  h = {1=>2,3=>4,5=>6}
  hret = h.select.with_index {|a,_b| a[1] == 4}
  assert_equal({3=>4}, hret)
  assert_equal({1=>2,3=>4,5=>6}, h)
end

assert 'Hash#select!' do
  h = {1=>2,3=>4,5=>6}
  hret = h.select!.with_index {|a,_b| a[1] == 4}
  assert_equal h, hret
  assert_equal({3=>4}, h)
end

assert 'Hash#reject' do
  h = {1=>2,3=>4,5=>6}
  hret = h.reject.with_index {|a,_b| a[1] == 4}
  assert_equal({1=>2,5=>6}, hret)
  assert_equal({1=>2,3=>4,5=>6}, h)
end

assert 'Hash#reject!' do
  h = {1=>2,3=>4,5=>6}
  hret = h.reject!.with_index {|a,_b| a[1] == 4}
  assert_equal h, hret
  assert_equal({1=>2,5=>6}, h)
end

assert 'Range#each' do
  a = (1..5)
  b = a.each
  c = []
  b.each do |i|
    c << i
  end
  assert_equal [1,2,3,4,5], c
end

assert 'Enumerable#zip' do
  assert_equal [[1, 10], [2, 11], [3, 12]], [1,2,3].zip(10..)
  assert_equal [[1, 4, 7], [2, 5, 8], [3, 6, nil]], (1..3).zip([4, 5, 6, 0], 7..8)
  assert_equal [[1, 4], [2, nil], [3, nil]], [1,2,3].zip([4])

  ret = []
  assert_equal nil, [1,2,3].zip(10..) { |i| ret << i }
  assert_equal [[1, 10], [2, 11], [3, 12]], ret

  assert_raise(TypeError) { [1].zip(1) }

  # the argument adds to the receiver while it is read
  a = [1]
  e = Enumerator.new { |y| 5.times { |i| a << i; y << i } }
  assert_equal [1, 0], a.zip(e) { |v| break v }
  assert_equal [1, 0], a
end

assert 'Enumerator.produce' do
  assert_raise(ArgumentError) { Enumerator.produce }

  # Without initial object
  passed_args = []
  enum = Enumerator.produce {|obj| passed_args << obj; (obj || 0).succ }
  assert_equal Enumerator, enum.class
  assert_take [1, 2, 3], enum
  assert_equal [nil, 1, 2], passed_args

  # With initial object
  passed_args = []
  enum = Enumerator.produce(1) {|obj| passed_args << obj; obj.succ }
  assert_take [1, 2, 3], enum
  assert_equal [1, 2], passed_args

  # Raising StopIteration
  words = %w[The quick brown fox jumps over the lazy dog]
  enum = Enumerator.produce { words.shift or raise StopIteration }
  assert_equal %w[The quick brown fox jumps over the lazy dog], enum.to_a

  # Raising StopIteration
  object = [[[["abc", "def"], "ghi", "jkl"], "mno", "pqr"], "stuv", "wxyz"]
  enum = Enumerator.produce(object) {|obj|
    obj.respond_to?(:first) or raise StopIteration
    obj.first
  }
  assert_nothing_raised {
    assert_equal [
      [[[["abc", "def"], "ghi", "jkl"], "mno", "pqr"], "stuv", "wxyz"],
      [[["abc", "def"], "ghi", "jkl"], "mno", "pqr"],
      [["abc", "def"], "ghi", "jkl"],
      ["abc", "def"],
      "abc",
    ], enum.to_a
  }
end

assert("Enumerable#chunk") do
  chunk = [1, 2, 3, 1, 2].chunk
  assert_equal Enumerator, chunk.class
  result = chunk.with_index { |elt, i| elt - i }.to_a
  assert_equal [[1, [1, 2, 3]], [-2, [1, 2]]], result

  assert_equal Enumerator, [].chunk {}.class

  e = [1, 2, 3]
  recorded = []
  e.chunk { |x| recorded << x }.to_a
  assert_equal [1, 2, 3], recorded

  e = [1, 2, 3, 2, 3, 2, 1]
  result = e.chunk { |x| x < 3 && 1 || 0 }.to_a
  assert_equal [[1, [1, 2]], [0, [3]], [1, [2]], [0, [3]], [1, [2, 1]]], result

  e = [1, 2, 3]
  assert_equal [[1, 2], [3]], e.chunk { |x| x > 2 }.map(&:last)

  e = [1, 2, 3, 2, 1]
  result = e.chunk { |x| x < 2 && :_alone }.to_a
  assert_equal [[:_alone, [1]], [false, [2, 3, 2]], [:_alone, [1]]], result

  e = [[1, 2]]
  inner_value = []
  e.chunk { |*x| inner_value << x }.to_a
  assert_equal [[[1, 2]]], inner_value

  e = [1, 2, 3, 3, 2, 1]
  result = e.chunk { |x| x == 2 ? :_separator : 1 }.to_a
  assert_equal [[1, [1]], [1, [3, 3]], [1, [1]]], result

  e = [1, 2, 3, 2, 1]
  result = e.chunk { |x| x == 2 ? nil : 1 }.to_a
  assert_equal [[1, [1]], [1, [3]], [1, [1]]], result


  # the keys are compared with ==, not with ===
  assert_equal [[Integer, [1, 2]]], [1, 2].chunk { Integer }.to_a
  assert_equal [[1..3, [1, 2]]], [1, 2].chunk { 1..3 }.to_a
  assert_equal [[Integer, [1]], [5, [2]]], [1, 2].chunk { |x| x == 1 ? Integer : 5 }.to_a
  assert_equal [[1..3, [1]], [2, [2]]], [1, 2].chunk { |x| x == 1 ? (1..3) : 2 }.to_a

  # the same object is the same key, whatever its == answers
  key = Object.new
  def key.==(other) = false
  assert_equal [[1, 2]], [1, 2].chunk { key }.map(&:last)
  if Object.const_defined?(:Float)
    nan = Float::NAN
    assert_equal [[1, 2]], [1, 2].chunk { nan }.map(&:last)
  end

  e = [1, 2, 3, 2, 1]
  assert_raise(RuntimeError) { e.chunk { |x| :_arbitrary }.to_a }

  e = [1, 2, 3]
  assert_raise(ArgumentError) { e.chunk(1) {} }

  e = [1, 2, 3, 2, 1]
  enum = e.chunk { |x| true }
  assert_nil enum.size
end

assert("Enumerable#chunk_while") do
  a = [1,2,4,9,10,11,12,15,16,19,20,21]
  b = a.chunk_while {|i, j| i+1 == j }
  assert_equal [[1, 2], [4], [9, 10, 11, 12], [15, 16], [19, 20, 21]], b.to_a
  c = b.map {|a| a.length < 3 ? a : "#{a.first}-#{a.last}" }
  assert_equal [[1, 2], [4], "9-12", [15, 16], "19-21"], c

  a = [0, 9, 2, 2, 3, 2, 7, 5, 9, 5]
  assert_equal [[0], [9], [2], [2], [3], [2], [7], [5], [9], [5]], a.chunk_while {|i, j| false }.to_a
  assert_equal [[0, 9], [2, 2, 3], [2, 7], [5, 9], [5]], a.chunk_while {|i, j| i <= j }.to_a

  a = [7, 5, 9, 2, 0, 7, 9, 4, 2, 0]
  assert_equal [[7, 5, 9], [2, 0], [7, 9], [4, 2, 0]], a.chunk_while {|i, j| i % 2 == j % 2 }.to_a
  assert_raise(ArgumentError) { a.chunk_while }
end

assert("Enumerable#slice_when") do
  a = [1, 2, 4, 5, 7]
  e = a.slice_when {|i, j| i + 1 != j }
  assert_equal [[1, 2], [4, 5], [7]], e.to_a
  assert_equal [[1, 2], [4, 5], [7]], e.to_a
  assert_equal [[1]], [1].slice_when { true }.to_a
  assert_equal [], [].slice_when { true }.to_a
  assert_raise(ArgumentError) { a.slice_when }
end

assert("Enumerable#slice_before") do
  a = [1, 2, 4, 5, 7]
  e = a.slice_before {|i| i % 2 == 0 }
  assert_equal [[1], [2], [4, 5, 7]], e.to_a
  assert_equal [[1], [2], [4, 5, 7]], e.to_a
  assert_equal [[1, 2], [4], [5], [7]], a.slice_before(4..7).to_a
  assert_equal [[1, 2, 4, 5, 7]], a.slice_before(1).to_a
  assert_equal [], [].slice_before(1).to_a
  assert_raise(ArgumentError) { a.slice_before }
  assert_raise(ArgumentError) { a.slice_before(1, 2) }
  assert_raise(ArgumentError) { a.slice_before(1) { true } }
end

assert("Enumerable#slice_after") do
  a = [1, 2, 4, 5, 7]
  e = a.slice_after {|i| i % 2 == 0 }
  assert_equal [[1, 2], [4], [5, 7]], e.to_a
  assert_equal [[1, 2], [4], [5, 7]], e.to_a
  assert_equal [[1, 2, 4], [5], [7]], a.slice_after(4..7).to_a
  assert_equal [], [].slice_after(1).to_a
  assert_raise(ArgumentError) { a.slice_after }
  assert_raise(ArgumentError) { a.slice_after(1, 2) }
  assert_raise(ArgumentError) { a.slice_after(1) { true } }
end

assert("Enumerable#slice_when, #slice_before and #slice_after with values yielded together") do
  e = Enumerator.new {|y| y.yield 1, 2; y.yield 3, 4; y.yield 5, 6 }
  assert_equal [[[1, 2]], [[3, 4], [5, 6]]], e.slice_when {|a, b| a == [1, 2] && b == [3, 4] }.to_a
  assert_equal [[[1, 2]], [[3, 4], [5, 6]]], e.slice_before([3, 4]).to_a
  assert_equal [[[1, 2], [3, 4]], [[5, 6]]], e.slice_after {|a, b| b == 4 }.to_a
end

assert('Enumerable#chunk, #chunk_while and Enumerator#with_object with values yielded together') do
  c = Class.new do
    include Enumerable
    def each; yield 1, 2; yield 3, 4; self; end
  end
  e = c.new
  assert_equal [[true, [[1, 2], [3, 4]]]], e.chunk { |x| x.size == 2 }.to_a
  assert_equal [[[1, 2], [3, 4]]], e.chunk_while { |a, b| a[1] + 1 == b[0] }.to_a
  a = []
  e.to_enum.with_object(:o) { |x, o| a << [x, o] }
  assert_equal [[[1, 2], :o], [[3, 4], :o]], a
end

assert("Enumerator#size") do
  a = [1, 2]
  e = a.to_enum(:each) { a.size * 10 }
  a << 3
  assert_equal 30, e.size
  assert_equal 30, e.dup.size
  assert_equal [1, 2, 3], e.to_a
  assert_equal [[4, 5]], [a.enum_for(:foo, 4, 5) { |*args| args }.size]
  assert_nil a.enum_for(:foo) { nil }.size
  assert_nil a.enum_for(:foo, 4) { 1 }.each(5).size

  assert_equal 3, Enumerator.new(3) { |y| y << 1 }.size
  assert_equal 42, Enumerator.new(-> { 42 }) { |y| y << 1 }.size
  assert_nil Enumerator.new { |y| y << 1 }.size

  assert_equal 3, a.each.size
  assert_equal 3, a.each.with_index.size
  assert_nil Object.new.to_enum(:foo).size
  assert_nil a.index.size
  assert_nil a.rindex.size
  assert_nil 5.to_enum(:foo).size
  assert_nil "abc".to_enum(:foo).size
end

assert("Enumerator#to_a of a method that looks at the value of its block") do
  assert_equal [1, 2, 3], [1, 2, 3].find.to_a
  assert_equal [1, 2, 3], (1..3).find.entries
  h = {a: 1, b: 2}
  assert_equal [[:a, 1], [:b, 2]], h.reject!.to_a
  assert_equal({a: 1, b: 2}, h)
end

assert 'Kernel#loop gives an infinite size' do
  skip unless Object.const_defined?(:Float)
  assert_equal Float::INFINITY, loop.size
  assert_equal Float::INFINITY, loop.with_index.size
end

assert("Enumerator#size of the enumerators of Integer and String") do
  assert_equal 5, 5.times.size
  assert_equal 0, -5.times.size
  assert_equal 3, 5.upto(7).size
  assert_equal 0, 5.upto(4).size
  assert_equal 5, 5.downto(1).size
  assert_equal 0, 5.downto(6).size
  assert_equal 5, 5.times.with_index.size
  assert_equal 3, "abc".each_byte.size
  if Object.const_defined?(:Float)
    assert_equal Float::INFINITY, 1.upto(Float::INFINITY).size
    assert_equal Float::INFINITY, 1.downto(-Float::INFINITY).size
    assert_equal 0, 1.upto(-Float::INFINITY).size
    assert_equal 0, 1.upto(Float::NAN).size
    assert_equal 0, 1.downto(Float::NAN).size
    assert_equal 3, 1.upto(3.5).size
    assert_equal 4, 5.downto(1.5).size
    e = 5.downto(1.0000000000000002)
    assert_equal e.to_a.size, e.size
  end
end

assert("Enumerator#size of the enumerators of Integer#step") do
  assert_equal 4, 1.step(10, 3).size
  assert_equal 3, 1.step(9, 3).size
  assert_equal 1, 1.step(1, 3).size
  assert_equal 0, 1.step(0, 3).size
  assert_equal 4, 10.step(1, -3).size
  assert_equal 0, 1.step(10, -3).size
  assert_equal 4, 1.step(by: 3, to: 10).size
  assert_equal 4, 1.step(10, 3).with_index.size
  assert_equal 2, -2147483647.step(1, 2147483647).size
  assert_equal 2, 2147483647.step(-1, -2147483647).size
  assert_equal 3, -5.step(5, 4).size
  assert_equal 3, 5.step(-5, -4).size
  assert_raise(ArgumentError) { 1.step("a").size }
end

assert("Enumerator#size of the enumerators of #step with a Float") do
  skip unless Object.const_defined?(:Float)
  inf = Float::INFINITY
  assert_equal 3, 1.0.step(2.0, 0.5).size
  assert_equal 3, 2.0.step(1.0, -0.5).size
  assert_equal 0, 1.0.step(2.0, -0.5).size
  assert_equal 11, 1.0.step(2.0, 0.1).size
  assert_equal 3, 1.step(2, 0.5).size
  assert_equal 2, 1.step(2.5).size
  assert_equal 3, 10.step(2.5, -3).size
  assert_equal 2, -1.step(0.75).size
  # as a Float the distance is as big as the end
  [25, 60].each do |n|
    last = 2.0 ** n
    size = last.to_i rescue next # with MRB_INT32
    assert_equal size, 1.step(last).size
  end
  assert_equal inf, 1.step.size
  assert_equal inf, 1.0.step(by: -2).size
  assert_equal inf, 1.step(inf, 2).size
  assert_equal inf, 1.0.step(-inf, -2).size
  assert_equal 0, 1.step(-inf, 2).size
  assert_equal 1, 1.step(5, inf).size
  big = 1.5 * 2.0 ** (2.0 ** 200 == inf ? 127 : 1023)
  assert_equal inf, (-big).step(big, big).size # the distance overflows
  assert_equal 1, big.step(big, 0.5).size
  assert_equal 8, (-big).step(-big * 0.3, big * 0.1).size
  assert_equal 0, 1.step(5, -inf).size
  assert_raise(FloatDomainError) { 1.step(Float::NAN).size }
  assert_raise(FloatDomainError) { 1.step(5, Float::NAN).size }
end

assert('size of Numeric#step without a limit needs no #to_f') do
  skip unless Object.const_defined?(:Float)
  assert_equal Float::INFINITY, Class.new(Numeric).new.step.size
  assert_equal Float::INFINITY, Class.new(Numeric).new.step(by: -1).size
end
