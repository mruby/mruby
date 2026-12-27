assert('Object#instance_exec') do
  class KlassWithSecret
    def initialize
      @secret = 99
    end
  end
  k = KlassWithSecret.new
  assert_equal 104, k.instance_exec(5) {|x| @secret+x }
end

assert('super in a block given to Object#instance_exec') do
  base = Class.new { def foo(n); [:base, n]; end }
  sub = Class.new(base) { def foo(n); instance_exec(n + 1) { |x| super(x) }; end }
  assert_equal [:base, 2], sub.new.foo(1)
end

assert('Object#tap') do
  ret = []
  (1..10)                 .tap {|x| ret << "original: #{x.inspect}"}
     .to_a                .tap {|x| ret << "array: #{x.inspect}"}
     .select {|x| x%2==0} .tap {|x| ret << "evens: #{x.inspect}"}
     .map { |x| x*x }     .tap {|x| ret << "squares: #{x.inspect}"}

  assert_equal [
    "original: 1..10",
    "array: [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]",
    "evens: [2, 4, 6, 8, 10]",
    "squares: [4, 16, 36, 64, 100]"
  ], ret
  assert_equal(:tap_ok, Class.new {def m; tap{return :tap_ok}; end}.new.m)
end

assert('instance_exec on primitives with class and module definition') do
  begin
    class A
      1.instance_exec do
        class B
        end
      end
    end

    assert_kind_of Class, A::B
  ensure
    Object.__send__(:remove_const,:A)
  end

  begin
    class A
      1.instance_exec do
        module B
        end
      end
    end

    assert_kind_of Module, A::B
  ensure
    Object.__send__(:remove_const,:A)
  end
end

assert('argument forwarding via instance_exec') do
  assert_equal [[], {}, nil], instance_exec { |*args, **kw, &blk| [args, kw, blk] }
  assert_equal [[1, 2, 3], {}, nil], instance_exec(1, 2, 3) { |*args, **kw, &blk| [args, kw, blk] }
  assert_equal [[], { a: 1 }, nil], instance_exec(a: 1) { |*args, **kw, &blk| [args, kw, blk] }
end

assert('argument forwarding via instance_exec from c') do
  assert_equal [[], {}, nil], instance_exec_from_c { |*args, **kw, &blk| [args, kw, blk] }
  assert_equal [[1, 2, 3], {}, nil], instance_exec_from_c(1, 2, 3) { |*args, **kw, &blk| [args, kw, blk] }

  # currently there is no easy way to call a method from C passing keyword arguments
  #assert_equal [[], { a: 1 }, nil], instance_exec_from_c(a: 1) { |*args, **kw, &blk| [args, kw, blk] }
end

module InstanceExecGivenClassMaker
  # Run in a method, so that the block's cref is this module rather than the
  # class `mrb_proc_new()` falls back to when a block at the top level of a
  # compiled test file has no cref to answer with.
  def self.on(o); o.instance_exec { def from_block; end; [1].each { def from_nested_block; end } }; end
end

assert('a `def` in a block given to instance_exec adds to the receiver') do
  # `mrb_object_exec()` set the class the frame runs under without marking
  # the frame as given one, so a `def` in the block, or in a block made in
  # it, went to the cref of the block, `Object` for a script, where an
  # `instance_eval` block was marked and answered the singleton class.
  o = Object.new
  InstanceExecGivenClassMaker.on(o)
  assert_true o.respond_to?(:from_block)
  assert_true o.respond_to?(:from_nested_block)
  assert_false Object.new.respond_to?(:from_block, true)
  assert_false Object.new.respond_to?(:from_nested_block, true)
end

module InstanceExecGivenMethodMaker
  # Run in a method, for the same reason as above.
  def self.on(o); o.instance_exec { def direct; def from_direct; end; end; def in_block; [1].each { def from_block; end }; end }; end
end

assert('a `def` in a method written in a block given to instance_exec adds to the receiver') do
  # The method carries the singleton class the block was given, not the
  # cref of the block, so a `def` in its body, or in a block made there,
  # adds to the receiver as the `def` written in the block does.
  o = Object.new
  InstanceExecGivenMethodMaker.on(o)
  o.direct
  o.in_block
  assert_true o.respond_to?(:from_direct)
  assert_true o.respond_to?(:from_block)
  assert_false Object.new.respond_to?(:from_direct, true)
  assert_false Object.new.respond_to?(:from_block, true)
end
