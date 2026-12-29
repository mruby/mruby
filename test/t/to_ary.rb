##
# Blocks that take their one argument apart (MRB_USE_TO_ARY)

class TestToAry
  attr_reader :calls
  def initialize(*a) @a = a end
  def to_ary; @calls = (@calls || 0) + 1; @a end
end

def to_ary_yield(x) yield(x) end

def to_ary_skip
  skip "requires MRB_USE_TO_ARY" unless Object.respond_to?(:__masgn_ary)
end

assert('a block does not call to_ary without MRB_USE_TO_ARY') do
  skip "built with MRB_USE_TO_ARY" if Object.respond_to?(:__masgn_ary)
  o = TestToAry.new(1, 2)
  assert_equal [o, nil], to_ary_yield(o) { |a, b| [a, b] }
  assert_nil o.calls
end

assert('a block takes its one argument apart with to_ary') do
  to_ary_skip
  o = TestToAry.new(1, 2, 3)
  assert_equal [1, 2], to_ary_yield(o) { |a, b| [a, b] }
  assert_equal 1, o.calls
  assert_equal 1, to_ary_yield(o) { |a,| a }
  assert_equal [1, [2, 3]], to_ary_yield(o) { |a, *b| [a, b] }
  assert_equal [1, [2], 3], to_ary_yield(o) { |a, *b, c| [a, b, c] }
  assert_equal [1, 2, 3, 9], to_ary_yield(o) { |a, b, c = 8, d = 9| [a, b, c, d] }
  assert_equal [1, 2, 5], to_ary_yield(o) { |a, b, k: 5| [a, b, k] }
  assert_equal [1, 2], Proc.new { |a, b| [a, b] }.call(o)
  assert_equal [[1, 2]], [o].map { |a, b| [a, b] }
  # a splat hands the arguments over in an array
  assert_equal [1, [2, 3]], Proc.new { |a, *b| [a, b] }.call(*[o])
  # what the block was given stays reachable from it
  assert_equal [1, 2, 7], (Proc.new { |a, b, &blk| [a, b, blk.call] }.call(o) { 7 })
end

assert('a block that keeps its argument whole does not call to_ary') do
  to_ary_skip
  o = TestToAry.new(1, 2)
  assert_same o, to_ary_yield(o) { |a| a }
  assert_same o, to_ary_yield(o) { |a = 9| a }
  assert_equal [o], to_ary_yield(o) { |*a| a }
  assert_equal [o, 3], to_ary_yield(o) { |a, k: 3| [a, k] }
  assert_equal [o, 3], Proc.new { |a, b| [a, b] }.call(o, 3)
  assert_raise(ArgumentError) { to_ary_yield(o, &->(a, b) { }) }
  assert_nil o.calls
end

assert('which to_ary a block calls, and what it may answer') do
  to_ary_skip
  take = Proc.new { |a, b| [a, b] }

  o = Class.new { def to_ary; nil end }.new
  assert_equal [o, nil], take.call(o)

  o = Class.new { def to_ary; 1 end }.new
  assert_raise(TypeError) { take.call(o) }

  o = Class.new { def to_ary; raise "boom" end }.new
  assert_raise_with_message(RuntimeError, "boom") { take.call(o) }

  o = Class.new { private def to_ary; [7, 8] end }.new
  assert_equal [7, 8], take.call(o)

  o = Class.new {
    def method_missing(m, *a) m == :to_ary ? [5, 6] : super end
    def respond_to_missing?(m, priv) m == :to_ary end
  }.new
  assert_equal [5, 6], take.call(o)

  o = Object.new
  assert_equal [o, nil], take.call(o)
  assert_equal [o, nil], take.call(*[o])

  s = Class.new(Array) { def to_ary; [9, 9] end }.new([1, 2])
  assert_equal [1, 2], take.call(s)

  o = Class.new(BasicObject).new
  assert_nil take.call(o)[1]
end

assert('method_missing and respond_to? stand in for to_ary') do
  to_ary_skip
  take = Proc.new { |a, b| [a, b] }

  # method_missing is tried unasked, and its NoMethodError is a no
  o = Class.new { def method_missing(m, *a) [5, 6] end }.new
  assert_equal [5, 6], take.call(o)
  o = Class.new { def method_missing(m, *a) super end }.new
  assert_equal [o, nil], take.call(o)
  o = Class.new { def method_missing(m, *a) raise "boom" end }.new
  assert_raise_with_message(RuntimeError, "boom") { take.call(o) }

  # respond_to_missing? can rule it out, or vouch for it
  o = Class.new {
    def method_missing(m, *a) [5, 6] end
    def respond_to_missing?(m, priv) false end
  }.new
  assert_equal [o, nil], take.call(o)
  o = Class.new {
    def method_missing(m, *a) super end
    def respond_to_missing?(m, priv) true end
  }.new
  assert_raise(NoMethodError) { take.call(o) }
  o = Class.new { def respond_to_missing?(m, priv) true end }.new
  assert_equal [o, nil], take.call(o)
  # method_missing is what answers then, whatever the hook has defined
  o = Class.new {
    def respond_to_missing?(m, priv) (def self.to_ary; [3, 4] end) if m == :to_ary; true end
    def method_missing(m, *a) [1, 2] end
  }.new
  assert_equal [1, 2], take.call(o)
  o = Class.new {
    def respond_to_missing?(m, priv) (def self.method_missing(m, *a) [5, 6] end); true end
  }.new
  assert_equal [5, 6], take.call(o)
  o = Class.new {
    undef_method :method_missing
    def respond_to_missing?(m, priv) true end
  }.new
  assert_equal [o, nil], take.call(o)

  # and so can a respond_to? of the object's own
  o = Class.new {
    def respond_to?(m, priv = false) false end
    def to_ary; [5, 6] end
  }.new
  assert_equal [o, nil], take.call(o)
  o = Class.new { def respond_to?(m, priv = false) true end }.new
  assert_equal [o, nil], take.call(o)
  o = Class.new {
    def respond_to?(m) m == :to_ary end
    def to_ary; [5, 6] end
  }.new
  assert_equal [5, 6], take.call(o)

  # one written in C, taking the name only: `equal?` says no
  o = Class.new {
    alias respond_to? equal?
    def to_ary; [5, 6] end
  }.new
  assert_equal nil, take.call(o)[1]
  # and an alias of one written in Ruby
  o = Class.new {
    def name_only(m) m == :to_ary end
    alias respond_to? name_only
    def to_ary; [5, 6] end
  }.new
  assert_equal [5, 6], take.call(o)

  o = Class.new(BasicObject) { def method_missing(m, *a) [5, 6] end }.new
  assert_equal [5, 6], take.call(o)
end

assert('to_ary in an assignment compiled ahead by mrbc') do
  # The build gives this file an `mrbc` that agrees with it on the macro.
  o = TestToAry.new(1, 2, 3)
  a, *b = o
  if Object.respond_to?(:__masgn_ary)
    assert_equal [1, [2, 3]], [a, b]
  else
    assert_equal [o, []], [a, b]
  end
end

assert('to_ary that grows the stack and leaves garbage') do
  to_ary_skip
  c = Class.new do
    def deep(n) n == 0 ? 0 : 1 + deep(n - 1) end
    def to_ary; deep(200); GC.start; ["a" * 3, "b" * 3] end
  end
  r = Proc.new { |a, *b, &blk| GC.start; [a, b, blk.call] }.call(c.new) { "c" * 3 }
  assert_equal ["aaa", ["bbb"], "ccc"], r
end
