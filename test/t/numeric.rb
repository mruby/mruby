##
# Numeric ISO Test

def assert_step(exp, receiver, args, inf: false)
  act = []
  ret = receiver.step(*args) do |i|
    act << i
    break if inf && exp.size == act.size
  end
  expr = "#{receiver.inspect}.step(#{args.map(&:inspect).join(', ')})"
  assert "assert_step" do
    assert_true(exp.eql?(act), "#{expr}: counters", assertion_diff(exp, act))
    assert_same(receiver, ret, "#{expr}: return value") unless inf
  end
end

assert('Numeric', '15.2.7') do
  assert_equal(Class, Numeric.class)
end

assert('Numeric#infinite?') do
  assert_nil 1.infinite?
end

assert('Numeric#+@', '15.2.7.4.1') do
  assert_equal(+1, +1)
end

assert('Numeric#-@', '15.2.7.4.2') do
  assert_equal(-1, -1)

  skip unless Object.const_defined?(:Float)
  pzero = 0.0
  nzero = -0.0
  assert_float(-Float::INFINITY, 1.0 / -pzero)
  assert_float(Float::INFINITY, 1.0 / -nzero)
  assert_equal("-0.0", (-pzero).to_s)
  assert_equal("0.0", (-nzero).to_s)
end

assert('Numeric#abs', '15.2.7.4.3') do
  assert_equal(1, 1.abs)
  skip unless Object.const_defined?(:Float)
  assert_equal(1.0, -1.abs)
end

assert('Numeric#/', '15.2.8.3.4') do
  n = Class.new(Numeric){ def /(x); 15.1;end }.new

  assert_equal(2, 10/5)
  assert_equal(0, 1/16)
  assert_equal(15.1, n/10)
  assert_raise(TypeError){ 1/n }
  assert_raise(TypeError){ 1/nil }
end

# Not ISO specified

assert('Numeric#**') do
  assert_equal(8, 2 ** 3)
  assert_equal(-8, -2 ** 3)
  assert_equal(1, 2 ** 0)
  skip unless Object.const_defined?(:Float)
  assert_equal(1.0, 2.2 ** 0)
  assert_equal(0.5, 2 ** -1)
  assert_equal(8.0, 2.0**3)
end

assert('Numeric#step') do
  assert_raise(ArgumentError) { 1.step(2, 0) { break } }
  assert_step([2, 3, 4], 2, [4])
  assert_step([10, 8, 6, 4, 2], 10, [1, -2])
  assert_step([], 2, [1, 3])
  assert_step([], -2, [-1, -3])
  assert_step([10, 11, 12, 13], 10, [], inf: true)
  assert_step([10, 7, 4], 10, [nil, -3], inf: true)

  skip unless Object.const_defined?(:Float)
  inf = Float::INFINITY
  assert_raise(ArgumentError) { 1.step(2, 0.0) { break } }
  assert_step([2, 3, 4], 2, [4.0])
  assert_step([7.0, 4.0, 1.0, -2.0], 7, [-4, -3.0])
  assert_step([2.0, 3.0, 4.0], 2.0, [4])
  assert_step([10.0, 11.0, 12.0, 13.0], 10.0, [], inf: true)
  assert_step([10.0, 7.0, 4.0], 10, [nil, -3.0], inf: true)
  assert_step([1.0], 1, [nil, inf])
  assert_step([1.0], 1, [nil, -inf])
  assert_step([1.0], 1, [3, inf])
  assert_step([], 1, [-3, inf])
  assert_step([], 1, [3, -inf])
  assert_step([1.0], 1, [-3, -inf])
  assert_step([1.0], 1, [inf, inf])
  assert_step([], 1, [inf, -inf])
  assert_step([], 1, [-inf, inf])
  assert_step([1.0], 1, [-inf, -inf])
  assert_step([], inf, [2])
  assert_step([], inf, [-2])
  assert_step([], inf, [2, 3])
  assert_step([inf, inf, inf], inf, [2, -3], inf: true)
  assert_step([], inf, [2, inf])
  assert_step([inf], inf, [2, -inf])
  assert_step([], inf, [-2, inf])
  assert_step([inf], inf, [-2, -inf])
  assert_step([], inf, [-2, 3])
  assert_step([inf, inf, inf], inf, [-2, -3], inf: true)
  assert_step([inf], inf, [inf])
  assert_step([], inf, [-inf])
  assert_step([inf], inf, [inf, inf])
  assert_step([inf], inf, [inf, -inf])
  assert_step([inf], inf, [-inf, -inf])
  assert_step([-inf, -inf, -inf], -inf, [2], inf: true)
  assert_step([-inf, -inf, -inf], -inf, [-2], inf: true)
  assert_step([-inf, -inf, -inf], -inf, [2, 3], inf: true)
  assert_step([], -inf, [2, -3])
  assert_step([-inf], -inf, [2, inf])
  assert_step([], -inf, [2, -inf])
  assert_step([-inf], -inf, [-2, inf])
  assert_step([], -inf, [-2, -inf])
  assert_step([-inf, -inf, -inf], -inf, [-2, 3], inf: true)
  assert_step([], -inf, [-2, -3])
  assert_step([-inf, -inf, -inf], -inf, [inf], inf: true)
  assert_step([-inf], -inf, [-inf])
  assert_step([-inf], -inf, [inf, inf])
  assert_step([], -inf, [inf, -inf])
  assert_step([-inf], -inf, [-inf, -inf])
end

assert('Numeric#step with keywords') do
  step = ->(recv, *args, **kw) {
    a = []
    assert_same(recv, recv.step(*args, **kw) { |i| a << i; break recv if a.size == 4 })
    a
  }
  assert_equal [1, 3, 5, 7], step.(1, by: 2, to: 8)
  assert_equal [5, 3, 1], step.(5, by: -2, to: 1)
  assert_equal [1, 2, 3], step.(1, to: 3)
  assert_equal [1, 3, 5, 7], step.(1, by: 2)
  assert_equal [1, 3], step.(1, 4, by: 2)
  assert_equal [1, 2, 3], step.(1, 3, nil)
  assert_equal [1, 2, 3], step.(1, by: nil, to: 3)

  assert_raise(ArgumentError) { 1.step(by: 0, to: 3) { break } }
  assert_raise(ArgumentError) { 1.step(3, to: 4) { break } }
  assert_raise(ArgumentError) { 1.step(3, 1, by: 1) { break } }
  assert_raise(ArgumentError) { 1.step(foo: 1) { break } }
  assert_raise(ArgumentError) { 1.step(to: false) { break } }
  assert_raise(NoMethodError) { 1.step(3, false) { break } }
end

assert('Numeric#step with keywords and Float') do
  skip unless Object.const_defined?(:Float)
  a = []
  1.0.step(by: 0.5, to: 2) { |i| a << i }
  1.step(by: -0.5, to: 0) { |i| a << i }
  assert_equal [1.0, 1.5, 2.0, 1.0, 0.5, 0.0], a
  assert_raise(ArgumentError) { 1.0.step(3, to: 4) { break } }
  assert_raise(ArgumentError) { 1.0.step(3, 1, by: 1) { break } }
end

assert('Numeric#step does not add up errors') do
  skip unless Object.const_defined?(:Float)
  assert_step([1.0, 1.1, 1.2, 1.3], 1.0, [1.3, 0.1])
  assert_step([1.0, 1.1, 1.2, 1.3], 1, [1.3, 0.1])
  assert_step([1.0, 0.75, 0.5, 0.25, 0.0], 1.0, [0, -0.25])

  a = []
  0.0.step(1.0, 0.1) { |x| a << x }
  assert_equal 11, a.size
  assert_equal 1.0, a.last

  a = []
  1.step(0, -0.1) { |x| a << x }
  assert_equal 11, a.size
  assert_equal 0.0, a.last

  a = []
  0.0.step(nil, 0.1) { |x| a << x; break if a.size == 11 }
  assert_equal 1.0, a.last
end

def step_values(from, *args)
  a = []
  from.step(*args) { |x| a << x; break if a.size == 6 }
  a
end

assert('Numeric#step from infinity') do
  skip unless Object.const_defined?(:Float)
  inf = Float::INFINITY
  assert_equal [inf] * 6, step_values(inf)
  assert_equal [-inf] * 6, step_values(-inf, nil, -1)
  assert_equal [inf] * 6, step_values(inf, 5, -1)
end

# has <=>, but no to_f
class StepLimitTest < Numeric
  def initialize(v); @v = v; end
  def <=>(o); @v <=> o; end
end

assert('Numeric#step to a limit without to_f') do
  skip unless Object.const_defined?(:Float)
  assert_equal [0.0, 1.0, 2.0], step_values(0.0, StepLimitTest.new(2.0), 1)
end

assert('Numeric#step with a big Integer step') do
  skip unless Object.const_defined?(:Float)
  # multiples of the step do not fit an Integer
  begin
    bits = 62
    step = 1 << bits
  rescue RangeError
    step = 1 << 30
  end
  f = step.to_f
  assert_equal [0.0, f, f * 2, f * 3], step_values(0.0, f * 3, step)
  assert_equal [0.0, -f, -f * 2, -f * 3], step_values(0.0, -f * 3, -step)
end

assert('Numeric#step over more than the biggest Float') do
  skip unless Object.const_defined?(:Float)
  big = 1.0
  big *= 2 until (big * 2).infinite?
  assert_equal [-big, 0.0, big], step_values(-big, big, big)
  assert_equal [big, 0.0, -big], step_values(big, -big, -big)
end

assert('Numeric#step close to the biggest Float') do
  skip unless Object.const_defined?(:Float)
  big = 1.0
  big *= 2 until (big * 2).infinite?
  inf = Float::INFINITY
  assert_equal [0.0, big], step_values(0.0, big * 1.5, big)
  assert_equal [-big, 0.0, big, inf, inf, inf], step_values(-big, nil, big)
end

# A Numeric of its own, which converts to Float with to_f
class ToFTestFour < Numeric
  def to_f; 4.0; end
end

class ToFTestBad < Numeric
  def to_f; "4"; end
end

assert('a Numeric converts to Float with its to_f') do
  skip unless Object.const_defined?(:Float)
  assert_equal 5.5, 1.5 + ToFTestFour.new
  assert_equal 5.0, 1 + ToFTestFour.new
  assert_raise(TypeError) { 1.5 + ToFTestBad.new }
  # to_f is asked of a Numeric only
  o = Object.new
  def o.to_f; 4.0; end
  assert_raise(TypeError) { 1.5 + o }
end

# answers to_f through method_missing, and says so in respond_to_missing?
class ToFTestMissing < Numeric
  def method_missing(name, *args)
    name == :to_f ? 4.0 : super
  end
  def respond_to_missing?(name, priv = false)
    name == :to_f || super
  end
end

assert('a Numeric whose to_f is answered by method_missing') do
  skip unless Object.const_defined?(:Float)
  assert_equal 5.5, 1.5 + ToFTestMissing.new
end

assert('mrb_as_float conversions and TypeError messages') do
  skip unless Object.const_defined?(:Float)
  assert_equal 4.5, 1.5 + 3
  assert_equal 4.5, 1.5 + 3.0
  assert_raise_with_message(TypeError, "can't convert nil into Float") { 1.5 + nil }
  assert_raise(TypeError) { 1.5 + false }
  assert_raise(TypeError) { 1.5 + "3.0" }
  big = begin
    1 << 70
  rescue RangeError
    nil
  end
  assert_equal big.to_f, 0.0 + big if big
end

assert('Numeric#step of a subclass') do
  c = Class.new(Numeric) do
    attr_reader :v
    def initialize(v) @v = v end
    def +(o) self.class.new(@v + o) end
    def <=>(o) @v <=> (self.class === o ? o.v : o) end
  end
  steps = ->(*args) do
    a = []
    recv = c.new(1)
    assert_same recv, recv.step(*args) { |i| a << i }
    a.map { |i| assert_kind_of(c, i); i.v }
  end
  assert_equal [1, 2, 3], steps.call(3)
  assert_equal [1, 3], steps.call(c.new(4), 2)
  assert_equal [1, 0, -1], steps.call(-1, -1)
  assert_equal [], steps.call(0)
end
