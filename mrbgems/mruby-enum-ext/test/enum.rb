##
# Enumerable(Ext) Test

assert("Enumerable#drop") do
  a = [1, 2, 3, 4, 5, 0]

  assert_equal [4, 5, 0], a.drop(3)
  assert_equal [], a.drop(6)
end

assert("Enumerable#drop_while") do
  a = [1, 2, 3, 4, 5, 0]
  assert_equal [3, 4, 5, 0], a.drop_while {|i| i < 3 }
end

assert("Enumerable#take") do
  a = [1, 2, 3, 4, 5, 0]
  assert_equal [1, 2, 3], a.take(3)
end

assert("Enumerable#take_while") do
  a = [1, 2, 3, 4, 5, 0]
  assert_equal [1, 2], a.take_while {|i| i < 3}
end

assert("Enumerable#each_cons") do
  a = []
  r = 1..5
  b = r.each_cons(3){|e| a << e}
  assert_equal [[1, 2, 3], [2, 3, 4], [3, 4, 5]], a
  assert_same r, b
end

assert("Enumerable#each_slice") do
  a = []
  r = 1..10
  b = r.each_slice(3){|e| a << e}
  assert_equal [[1, 2, 3], [4, 5, 6], [7, 8, 9], [10]], a
  assert_same r, b
end

assert("Enumerable#group_by") do
  r = (1..6).group_by {|i| i % 3 }
  assert_equal [3, 6], r[0]
  assert_equal [1, 4], r[1]
  assert_equal [2, 5], r[2]
end

assert("Enumerable#sort_by") do
  assert_equal ["car", "train", "bicycle"], %w{car bicycle train}.sort_by {|e| e.length}
end

assert("Array#sort_by!") do
  a = %w{car bicycle train}
  assert_same a, a.sort_by! {|e| e.length}
  assert_equal ["car", "train", "bicycle"], a

  # without a block, an Enumerator that sorts in place by the block it is given
  a = %w{b a c}
  e = a.sort_by!
  assert_kind_of Enumerator, e
  assert_same a, e.with_index {|_, i| -i}
  assert_equal ["c", "a", "b"], a
end

assert("Array#sort_by returns the elements it walked") do
  a = [3, 1, 2]
  assert_equal([1, 2, 3], a.sort_by {|x| a[0] = 0 if x == 2; x })
  assert_equal([0, 1, 2], a)

  a = [3, 1, 2]
  assert_equal([1, 2, 3], a.sort_by {|x| a.clear if x == 2; x })

  a = [3, 1, 2]
  a.sort_by! {|x| a.clear if x == 2; x }
  assert_equal([1, 2, 3], a)

  # equal keys keep their order, and the elements are not compared
  o = Object.new
  assert_equal([o, nil, 1], [o, nil, 1].sort_by { 0 })
end

assert("Array#sort_by! asks a frozen receiver before the block runs") do
  called = false
  assert_raise(FrozenError) { [1].freeze.sort_by! { called = true } }
  assert_false(called)
end

assert("Enumerable#first") do
  a = Object.new
  a.extend Enumerable
  def a.each
    yield 1
    yield 2
    yield 3
  end
  assert_equal 1, a.first
  assert_equal [1, 2], a.first(2)
  assert_equal [1, 2, 3], a.first(10)
  a = Object.new
  a.extend Enumerable
  def a.each
  end
  assert_nil a.first
end

assert("Enumerable#count") do
  a = [1, 2, 4, 2]
  assert_equal 4, a.count
  assert_equal 2, a.count(2)
  assert_equal 3, a.count{|x| x % 2 == 0}
end

assert("Enumerable#flat_map") do
  assert_equal [1, 2, 3, 4], [1, 2, 3, 4].flat_map { |e| e }
  assert_equal [1, -1, 2, -2, 3, -3, 4, -4], [1, 2, 3, 4].flat_map { |e| [e, -e] }
  assert_equal [1, 2, 100, 3, 4, 100], [[1, 2], [3, 4]].flat_map { |e| e + [100] }
  # only an array is flattened: to_ary is not consulted
  assert_equal [1..2, 3..4], [1..2, 3..4].flat_map { |e| e }
  assert_equal [{a: 1}], [{a: 1}].flat_map { |e| e }
  o = Object.new
  def o.to_ary; [:x, :y]; end
  assert_equal [o, 1], [o, 1].flat_map { |e| e }
end

assert("Enumerable#max_by") do
  assert_equal "albatross", %w[albatross dog horse].max_by { |x| x.length }
end

assert("Enumerable#min_by") do
  assert_equal "dog", %w[albatross dog horse].min_by { |x| x.length }
end

assert("Enumerable#minmax") do
  a = %w(albatross dog horse)
  assert_equal ["albatross", "horse"], a.minmax
  assert_equal ["dog", "albatross"], a.minmax { |a, b| a.length <=> b.length }
end

assert("Enumerable#minmax_by") do
  assert_equal ["dog", "albatross"], %w(albatross dog horse).minmax_by { |x| x.length }
end

assert("Enumerable#none?") do
  assert_true %w(ant bear cat).none? { |word| word.length == 5 }
  assert_false %w(ant bear cat).none? { |word| word.length >= 4 }
  assert_true [].none?
  assert_true [nil, false].none?
  assert_false [nil, true].none?
end

assert("Enumerable#one?") do
  assert_true %w(ant bear cat).one? { |word| word.length == 4 }
  assert_false %w(ant bear cat).one? { |word| word.length > 4 }
  assert_false %w(ant bear cat).one? { |word| word.length < 4 }
  assert_false [nil, true, 99].one?
  assert_true [nil, true, false].one?
  assert_true [ nil, true, 99 ].one?(Integer)
  assert_false [].one?
  assert_true [nil, true, false].one?(NilClass)
end

assert("Enumerable#all? (enhancement)") do
  assert_false [1, 2, nil].all?(Integer)
  assert_true [1, 2, 3].all?(Numeric)
end

assert("Enumerable#any? (enhancement)") do
  assert_true [nil, true, 99].any?(Integer)
  assert_false [1, 2, 3].any?(Array)
end

assert("Enumerable#each_with_object") do
  assert_equal [2, 4, 6, 8, 10, 12, 14, 16, 18, 20], (1..10).each_with_object([]) { |i, a| a << i*2 }
  assert_raise(ArgumentError) { (1..10).each_with_object() { |i, a| a << i*2 } }
end

assert("Enumerable#reverse_each") do
  r = (1..3)
  a = []
  assert_same r, r.reverse_each { |v| a << v }
  assert_equal [3, 2, 1], a
end

assert("Enumerable#cycle") do
  a = []
  ["a", "b", "c"].cycle(2) { |v| a << v }
  assert_equal ["a", "b", "c", "a", "b", "c"], a
  assert_raise(TypeError) { ["a", "b", "c"].cycle("a") { |v| a << v } }

  empty = Class.new do
    include Enumerable
    def each
    end
  end
  assert_nil empty.new.cycle { break :nope }
end

assert("Enumerable#find_index") do
  assert_nil (1..10).find_index { |i| i % 5 == 0 and i % 7 == 0 }
  assert_equal 34, (1..100).find_index { |i| i % 5 == 0 and i % 7 == 0 }
  assert_equal 49 ,(1..100).find_index(50)
end

assert("Enumerable#zip") do
  a = [ 4, 5, 6 ]
  b = [ 7, 8, 9 ]
  assert_equal [[4, 7], [5, 8], [6, 9]], a.zip(b)
  assert_equal [[1, 4, 7], [2, 5, 8], [3, 6, 9]], [1, 2, 3].zip(a, b)
  assert_equal [[1, 4, 7], [2, 5, 8]], [1, 2].zip(a, b)
  assert_equal [[4, 1, 8], [5, 2, nil], [6, nil, nil]], a.zip([1, 2], [8])

  ret = []
  assert_equal nil, a.zip([1, 2], [8]) { |i| ret << i }
  assert_equal [[4, 1, 8], [5, 2, nil], [6, nil, nil]], ret

  assert_raise(TypeError) { [1].zip(1) }
end

assert("Enumerable#zip with an infinite sequence") do
  skip unless Object.const_defined?(:Enumerator)
  assert_equal [["a", 1], ["b", 2]], %w[a b].zip(1..)
  assert_equal [["a", 1], ["b", 2], ["c", 1]], %w[a b c].zip([1, 2].cycle)
end

assert("Enumerable#to_h") do
  c = Class.new {
    include Enumerable
    def each
      yield [1,2]
      yield [3,4]
    end
  }
  h0 = {1=>2, 3=>4}
  h = c.new.to_h
  assert_equal Hash, h.class
  assert_equal h0, h
  assert_equal({1=>4,3=>8}, c.new.to_h{|k,v|[k,v*2]})
end

assert("Enumerable#to_h with a multi-value yield") do
  c = Class.new {
    include Enumerable
    def each
      yield 1, 2
      yield 3, 4
    end
  }
  assert_equal({2=>1, 4=>3}, c.new.to_h{|k,v|[v,k]})
  assert_equal({1=>4, 3=>8}, c.new.to_h(&->(k, v) { [k, v*2] }))
  assert_equal({0=>1, 1=>2}, [1, 2].each_with_index.to_h{|x,i|[i,x]})
end

assert("Enumerable#compact") do
  e = Object.new
  e.extend(Enumerable)
  def e.each
    yield 1
    yield nil
    yield false
    yield
    yield nil, nil
  end
  assert_equal [1, false, [nil, nil]], e.compact
  assert_equal [1, 2, 3], (1..3).compact
end

assert("Enumerable#filter_map") do
  assert_equal [4, 8, 12, 16, 20], (1..10).filter_map{|i| i * 2 if i%2==0}
end

assert("Enumerable#tally") do
  assert_equal({"a"=>1, "b"=>2, "c"=>1}, ["a", "b", "c", "b"].tally)
end

assert("Enumerable#grep_v") do
  a = [1, 2, 3, 4, 5, 0]
  assert_equal [1, 5, 0], a.grep_v(2..4)
  assert_equal [1, 2, 3, 4, 5, 0], a.grep_v(6..8)
  assert_equal [2, 4, 6, 8, 10], a.grep_v(0) {|v| v * 2}
end

assert("Enumerable#each_entry") do
  each_entry_test = Class.new {
    include Enumerable
    def each
      yield 1
      yield 1, 2
      yield
    end
  }
  e = each_entry_test.new
  a = []
  e.each_entry {|v|
    a.push(v)
  }
  assert_equal 1, a[0]
  assert_equal [1,2], a[1]
  assert_equal nil, a[2]
end

assert('Enumerable size arguments reject a redefined converter') do
  # `n.__to_int` was a dispatch the argument could redefine, and `take` then
  # called `to_i` on whatever came back, so neither call was a type check.
  evil = Class.new { def __to_int; 2; end }.new
  sneaky = Class.new { def __to_int; self; end; def to_i; 3; end }.new
  assert_raise(TypeError) { (1..9).take(evil) }
  assert_raise(TypeError) { (1..9).drop(evil) }
  assert_raise(TypeError) { (1..9).take(sneaky) }
  assert_equal [1, 2], (1..9).take(2)
end

assert('Enumerable#minmax - a comparison with no answer') do
  # The same rule as Enumerable#max and #min, which this walks in one pass.
  assert_raise(ArgumentError) { [1, 2].minmax { |a, b| nil } }

  if Object.const_defined?(:Float)
    assert_raise(ArgumentError) { [1.0, Float::NAN, 2.0].minmax }
  end

  # A pair of different kinds stands in no order either.
  assert_raise(ArgumentError) { [1, 'a'].minmax }

  assert_equal [1, 3], [3, 1, 2].minmax
  assert_equal [1, 3], [3, 1, 2].minmax { |a, b| a <=> b }

  # The first element is never compared, and an empty collection has none.
  assert_equal ['a', 'a'], ['a'].minmax
  assert_equal [nil, nil], [].minmax
end

assert('Enumerable#max_by, #min_by and #minmax_by - a comparison with no answer') do
  # The same rule as Enumerable#max, #min and #minmax, walked by the block's
  # values rather than by the elements.
  if Object.const_defined?(:Float)
    nan = Float::NAN
    assert_raise(ArgumentError) { [1.0, nan].max_by { |x| x } }
    assert_raise(ArgumentError) { [nan, 1.0].max_by { |x| x } }
    assert_raise(ArgumentError) { [1.0, nan].min_by { |x| x } }
    assert_raise(ArgumentError) { [nan, 1.0].min_by { |x| x } }
    assert_raise(ArgumentError) { [1.0, nan].minmax_by { |x| x } }
    assert_raise(ArgumentError) { [nan, 1.0].minmax_by { |x| x } }
  end

  # A pair of different kinds stands in no order either.
  assert_raise(ArgumentError) { ['a', 1].max_by { |x| x } }
  assert_raise(ArgumentError) { ['a', 1].min_by { |x| x } }
  assert_raise(ArgumentError) { ['a', 1].minmax_by { |x| x } }

  # A block answering nil orders nothing and moves nothing: `nil <=> nil` is 0,
  # so the first element stands.
  assert_equal 1, [1, 2].max_by { nil }
  assert_equal 1, [1, 2].min_by { nil }
  assert_equal [1, 1], [1, 2].minmax_by { nil }

  assert_equal 3, [2, 1, 3].max_by { |x| x }
  assert_equal 1, [2, 1, 3].min_by { |x| x }
  assert_equal [1, 3], [2, 1, 3].minmax_by { |x| x }

  # The first element's value is never compared, and an empty collection has
  # no element at all.
  assert_equal 'a', ['a'].max_by { |x| x }
  assert_nil [].max_by { |x| x }
  assert_equal [nil, nil], [].minmax_by { |x| x }
end

assert('Enumerable#minmax_by - the block is asked once an element') do
  # Both bounds are placed against the one value the block gave, so the count
  # is the count #max_by and #min_by make rather than twice it.
  calls = 0
  assert_equal [1, 3], [2, 1, 3].minmax_by { |x| calls += 1; x }
  assert_equal 3, calls
end

assert('Array#minmax - the walk made in C') do
  # The same move as Array#max and #min: without a block the walk is in C.
  assert_equal [nil, nil], [].minmax
  assert_equal [5, 5], [5].minmax
  assert_equal [1, 3], [3, 1, 2].minmax
  assert_equal ["a", "b"], ["b", "a"].minmax
  assert_equal [3, 1], [3, 1, 2].minmax {|x, y| y <=> x }
  assert_raise(ArgumentError) { [1, "a"].minmax }
  assert_raise(ArgumentError) { [1, "a"].minmax {|x, y| x <=> y } }

  cls = Class.new do
    include Comparable
    def initialize(v, a); @v = v; @a = a; end
    attr_reader :v
    def <=>(o); @a.clear; @v <=> o.v; end
  end
  a = []
  3.times {|i| a << cls.new(i, a) }
  assert_equal 2, a.minmax.size
end

assert('Range#count') do
  assert_equal 3, (1..3).count
  assert_equal 2, (1...3).count
  assert_equal 0, (1...1).count
  assert_equal 0, (3..1).count
  assert_equal 1, (1..3).count(2)
  assert_equal 2, (1..3).count { |x| x > 1 }
  # not walked, which would take too long
  assert_equal 2**29, (1..2**29).count
end

assert('Range#count with floats') do
  skip unless Object.const_defined?(:Float)
  assert_equal 3, (1..3.5).count
  assert_equal Float::INFINITY, (1..).count
  assert_equal Float::INFINITY, (..1).count
  assert_equal Float::INFINITY, ("a"..).count
  assert_equal Float::INFINITY, (1..Float::INFINITY).count
  assert_equal 0, (1..-Float::INFINITY).count
end

assert('Array#count - the walk made in C') do
  # `Enumerable#count` reaches an element through a call to `each`, a block
  # call and a `__svalue` send, then compares it with `==`. An Array reads its
  # length off itself, and an argument is counted by a walk made in C where
  # the pair is compared with `mrb_equal()`, as `Array#index` compares one.
  a = [1, 2, 4, 2]
  assert_equal 4, a.count
  assert_equal 0, [].count
  assert_equal 2, a.count(2)
  assert_equal 0, a.count(3)
  assert_equal 3, a.count {|x| x % 2 == 0}     # the block form, through super

  # an argument decides even where a block came with it, as in CRuby, where
  # `Enumerable#count` took the block
  assert_equal 2, a.count(2) {|x| true}

  # an element is taken for equal to itself before `==` is asked anything
  never = Class.new { def ==(other); false; end }.new
  assert_equal 1, [never].count(never)
end

assert('Array#count - a comparison that runs Ruby') do
  # `==` can run Ruby, which can empty the array being walked. The C walk
  # reads the length and the pointer afresh each time round.
  cls = Class.new do
    def initialize(a); @a = a; end
    def ==(o); @a.clear; false; end
  end
  a = [1, 2]
  a << cls.new(a)
  assert_equal 0, a.count(:missing)
  assert_equal 0, a.size
end

assert("Array#count - a comparison that answers with a fresh object") do
  # What a call leaves behind in the GC arena is its return value, and a count
  # walks every element rather than returning at the first true one, so an `==`
  # answering with a fresh object each time would pile them up. The walk drops
  # what a turn left before the next one adds to it, which is what keeps a
  # fixed arena from filling with the length of the array.
  cls = Class.new { def ==(o); "truthy"; end }
  a = Array.new(300) { cls.new }
  assert_equal 300, a.count(:x)
end

assert('Enumerable#count - an argument decides over a block') do
  # CRuby counts by the argument and warns that the block is unused. The block
  # was tested first here, so a block passed alongside an argument took over
  # the count. Array#count answers by the argument, and so does every other
  # Enumerable now.
  cls = Class.new do
    include Enumerable
    def each; yield 1; yield 2; yield 2; end
  end
  e = cls.new
  assert_equal 2, e.count(2) {|x| true }
  assert_equal 2, e.count(2)
  assert_equal 3, e.count
  assert_equal 3, e.count {|x| true }
  assert_equal 1, (1..4).count(2) {|x| true }
  assert_equal 1, ({a: 1, b: 2}).count([:a, 1]) {|x| true }

  # an element is taken for equal to itself, as `rb_equal()` takes it
  never = Class.new { def ==(other); false; end }.new
  one = Class.new do
    include Enumerable
    define_method(:each) {|&b| b.call(never) }
  end.new
  assert_equal 1, one.count(never)
end

assert('Enumerable#count and #find_index take an element for equal to itself') do
  # CRuby compares an element with `rb_equal()`, which answers for an object
  # and itself before it asks `==`, so a `==` that denies its own receiver does
  # not hide it, and a `==` that accepts anything is still asked about another
  # object. `Array#count` walks in C and compares the same way; the walk made
  # in Ruby compares through `Array#__svalue_eq`, which answers what
  # `mrb_equal()` answers in C and hands a `==` written in Ruby back.
  never = Class.new { def ==(other); false; end }.new
  always = Class.new { def ==(other); true; end }.new
  e = Class.new do
    include Enumerable
    define_method(:each) {|&b| b.call(never); b.call(always) }
  end.new
  assert_equal 2, e.count(never)        # itself, and `always` accepts it too
  assert_equal 1, e.count(always)
  assert_equal 1, e.count(Object.new)
  assert_equal 0, e.find_index(never)
  assert_equal 1, e.find_index(always)
  assert_equal 1, e.find_index(Object.new)
  assert_nil [never].find_index(Object.new)
end

assert('Enumerable#count sends a `==` written in Ruby in the VM it runs in') do
  # `Array#__svalue_eq` answers `:send` for such a `==` instead of calling it
  # from C, so a `Fiber.yield` inside it has no C frame to cross, as in CRuby.
  yielder = Class.new { def ==(other); Fiber.yield(:asked); true; end }.new
  e = Class.new do
    include Enumerable
    define_method(:each) {|&b| b.call(yielder) }
  end.new
  f = Fiber.new { e.count(Object.new) }
  assert_equal :asked, f.resume
  assert_equal 1, f.resume
end

assert("Array#count with a NaN") do
  # A NaN is equal to no value, its own included, so `count` cannot find one by
  # what it is equal to; it searches for the object, and every NaN made is one
  # of its own, so that two made apart are two objects.
  skip unless Object.const_defined?(:Float)
  z = [0.0][0]
  a = z / z
  b = z / z

  assert_equal 1, [a].count(a)
  assert_equal 0, [a].count(b)
  assert_equal 2, [a, a].count(a)
end

assert("Array#minmax keeps the pair it returns out of reach") do
  skip unless Object.const_defined?(:ObjectSpace)
  seen = []
  c = Class.new do
    attr_reader :v
    def initialize(v); @v = v; end
    define_method(:<=>) do |o|
      ObjectSpace.each_object(Array) { |a| seen << a }
      @v <=> o.v
    end
  end
  a = [c.new(2), c.new(1), c.new(3)]
  r = a.minmax
  assert_equal [1, 3], r.map(&:v)
  assert_false seen.any? { |x| x.equal?(r) }
end

assert('Enumerable extensions pass values yielded together to the block as one') do
  c = Class.new do
    include Enumerable
    def each; yield 1, 2; yield 3, 4; self; end
  end
  e = c.new
  assert_equal({[1, 2] => [[1, 2]], [3, 4] => [[3, 4]]}, e.group_by { |x| x })
  assert_equal({2 => [[1, 2]], 4 => [[3, 4]]}, e.group_by { |x, y| y })
  assert_equal({2 => [[1, 2]], 4 => [[3, 4]]}, e.group_by(&->(x, y) { y }))
  assert_equal({2 => [[1, 2], [3, 4]]}, e.group_by(&:size))
  assert_equal [1, 2], e.min_by { |x| x[1] }
  assert_equal [3, 4], e.max_by { |x| x[1] }
  assert_equal [[1, 2], [3, 4]], e.minmax_by { |x| x[1] }
  assert_equal 6, e.sum { |x| x[1] }
  assert_equal [[3, 4]], e.drop_while { |x| x == [1, 2] }
  assert_equal [[1, 2], [3, 4]], e.grep_v(Integer) { |x| x }
  a = []
  e.cycle(2) { |x| a << x }
  assert_equal [[1, 2], [3, 4], [1, 2], [3, 4]], a
  a = []
  assert_equal [[1, 2], [3, 4]], e.uniq { |x| a << x; x }
  assert_equal [1, 3], a
end

assert("Enumerable#each_slice, #each_cons and #cycle without a block have a size") do
  skip "Enumerator is not available" unless Object.const_defined?(:Enumerator)
  a = [1, 2, 3]
  assert_equal 2, a.each_slice(2).size
  assert_equal 1, a.each_slice(3).size
  assert_equal 0, [].each_slice(3).size
  assert_equal 2, a.each_cons(2).size
  assert_equal 0, a.each_cons(4).size
  assert_equal 6, a.cycle(2).size
  assert_equal 0, a.cycle(-1).size
  assert_equal 0, [].cycle.size
  assert_nil a.take_while.size
end

assert('Enumerable#max and #min with a number') do
  h = {b: 1, a: 2, c: 3}
  assert_equal [[:c, 3], [:b, 1]], h.max(2)
  assert_equal [[:a, 2], [:b, 1]], h.min(2)
  assert_equal [[:a, 2], [:b, 1]], h.max(2) { |x, y| y <=> x }
  assert_equal [[:c, 3], [:b, 1]], h.min(2) { |x, y| y <=> x }
  assert_equal [], h.max(0)
  assert_equal [], h.min(0) { raise "not called" }
  assert_equal [[:c, 3], [:b, 1], [:a, 2]], h.max(9)
  assert_equal [:c, 3], h.max(nil)
  assert_equal [:a, 2], h.min(nil)
  assert_raise(ArgumentError) { h.max(-1) }
  assert_raise(ArgumentError) { h.min(-1) }
  assert_raise(TypeError) { h.max("a") }
end

assert('Enumerable#max_by and #min_by with a number') do
  a = %w[albatross dog horse]
  assert_equal %w[albatross horse], a.max_by(2) { |x| x.size }
  assert_equal %w[dog horse], a.min_by(2) { |x| x.size }
  assert_equal [], a.max_by(0) { |x| raise "not called" }
  e = Class.new do
    include Enumerable
    def each
      yield 1, 9
      yield 3, 4
    end
  end.new
  assert_equal [[1, 9]], e.max_by(1, &->(_x, y) { y })
  assert_equal [[3, 4]], e.min_by(1, &->(_x, y) { y })
  assert_equal [[3, 4]], e.max_by(1) { |x| x }
  assert_equal "dog", a.min_by(nil) { |x| x.size }
  assert_equal %w[albatross horse], a.max_by(2).each { |x| x.size }
  assert_equal [[:b, 1]], {a: 2, b: 1}.min_by(1) { |_, v| v }
  assert_raise(ArgumentError) { a.max_by(-1) { |x| x.size } }
  assert_raise(ArgumentError) { a.min_by(-1) { |x| x.size } }
end

assert('Enumerable#sum') do
  assert_equal 0, [].sum
  assert_equal 6, [1, 2, 3].sum
  assert_equal 16, [1, 2, 3].sum(10)
  assert_equal 12, (1..3).sum { |i| i * 2 }
  assert_equal "abc", ["b", "c"].sum("a")
  assert_equal [1, 2], [[1], [2]].sum([])
  assert_raise(TypeError) { ["a"].sum }
end

assert('Enumerable#sum of Floats') do
  skip unless Object.const_defined?(:Float)
  # `==` of what is off by a bit is false, where assert_equal allows for it
  assert_true [0.1, 0.2, 0.3].sum == 0.6
  assert_true [0.1, 0.2, 0.3].sum(0.0) == 0.6
  assert_true [3, 0.1, 0.2].sum == 3.3
  assert_true (1..3).sum { |i| i / 10.0 } == 0.6
  assert_true [1e30, 1.0, -1e30].sum == 1.0
  assert_true [0.1, 0.2, 0.3].sum(1) == 1.6

  inf = 1.0 / 0.0
  assert_equal inf, [1.0, inf, 1].sum
  assert_true [inf, 1.0, -inf].sum.nan?
  assert_true [1.0, 0.0 / 0.0, 1.0].sum.nan?

  assert_raise(TypeError) { [0.1, nil].sum }
  assert_raise(TypeError) { [0.1, "a"].sum }
  # what is no number is added by its own `+`
  assert_equal [0.1, 1], [0.1].sum([]) { |x| [x, 1] }
end

assert("Hash#first") do
  h = {}
  assert_nil h.first
  assert_equal [], h.first(2)
  h[nil] = false
  h[1] = 2
  assert_equal [nil, false], h.first
  assert_equal [[nil, false], [1, 2]], h.first(3)
  assert_raise(ArgumentError) { h.first(-1) }

  # emptied from the front by #delete and #shift, and filled again
  h = {}
  100.times { |i| h[i] = -i }
  a = []
  until h.empty?
    k, v = h.first
    a << k
    assert_equal(-k, v)
    k % 3 == 0 ? h.shift : h.delete(k)
    h[k + 100] = -k - 100 if k < 40
  end
  assert_equal (0...140).to_a, a
  assert_nil h.first

  # it goes by #each where that is another one
  c = Class.new(Hash) { def each; yield [:own, 1]; end }
  h = c.new
  h[1] = 2
  assert_equal [:own, 1], h.first
  h = {1 => 2}
  def h.each; yield [:single, 1]; end
  assert_equal [:single, 1], h.first
end
