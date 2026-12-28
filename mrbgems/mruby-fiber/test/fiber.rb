begin
  $fiber_test_activity = __FILE__

  assert('Fiber.new') do
    f = Fiber.new{}
    assert_kind_of Fiber, f
  end

  assert('Fiber#resume') do
    f = Fiber.new{|x| x }
    assert_equal 2, f.resume(2)
  end

  assert('Fiber#transfer') do
    ary = []
    f2 = nil
    f1 = Fiber.new{
      ary << f2.transfer(:foo)
      :ok
    }
    f2 = Fiber.new{
      ary << f1.transfer(:baz)
      :ng
    }
    assert_equal(:ok, f1.transfer)
    assert_equal([:baz], ary)
    assert_false f1.alive?
  end

  assert('Fiber#alive?') do
    f = Fiber.new{ Fiber.yield }
    f.resume
    assert_true f.alive?
    f.resume
    assert_false f.alive?
  end

  assert('Fiber#==') do
    root = Fiber.current
    assert_equal root, root
    assert_equal root, Fiber.current
    assert_false root != Fiber.current
    f = Fiber.new {
      assert_false root == Fiber.current
    }
    f.resume
    assert_false f == root
    assert_true f != root
  end

  assert('Fiber.yield') do
    f = Fiber.new{|x| Fiber.yield x }
    assert_equal 3, f.resume(3)
    assert_true f.alive?
  end

  assert('FiberError') do
    assert_equal StandardError, FiberError.superclass
  end

  assert('Fiber iteration') do
    f1 = Fiber.new{
      [1,2,3].each{|x| Fiber.yield(x)}
    }
    f2 = Fiber.new{
      [9,8,7].each{|x| Fiber.yield(x)}
    }
    a = []
    3.times {
      a << f1.resume
      a << f2.resume
    }
    assert_equal [1,9,2,8,3,7], a
  end

  assert('Fiber with splat in the block argument list') {
    assert_equal([1], Fiber.new{|*x|x}.resume(1))
  }

  assert('Fiber raises on resume when dead') do
    assert_raise(FiberError) do
      f = Fiber.new{}
      f.resume
      assert_false f.alive?
      f.resume
    end
  end

  assert('Yield raises when called on root fiber') do
    assert_raise(FiberError) { Fiber.yield }
  end

  assert('Double resume of Fiber') do
    f1 = Fiber.new {}
    f2 = Fiber.new {
      f1.resume
      assert_raise(FiberError) { f2.resume }
      Fiber.yield 0
    }
    assert_equal 0, f2.resume
    f2.resume
    assert_false f1.alive?
    assert_false f2.alive?
  end

  assert('Recursive resume of Fiber') do
    f1, f2 = nil, nil
    f1 = Fiber.new { assert_raise(FiberError) { f2.resume } }
    f2 = Fiber.new {
      f1.resume
      Fiber.yield 0
    }
    f3 = Fiber.new {
      f2.resume
    }
    assert_equal 0, f3.resume
    f2.resume
    assert_false f1.alive?
    assert_false f2.alive?
    assert_false f3.alive?
  end

  assert('Root fiber resume') do
    root = Fiber.current
    assert_raise(FiberError) { root.resume }
    f = Fiber.new {
      assert_raise(FiberError) { root.resume }
    }
    f.resume
    assert_false f.alive?
  end

  assert('Fiber without block') do
    assert_raise(ArgumentError) { Fiber.new }
  end


  assert('Transfer to self.') do
    result = []
    f = Fiber.new { result << :start; f.transfer; result << :end }
    f.transfer
    assert_equal [:start, :end], result

    result = []
    f = Fiber.new { result << :start; f.transfer; result << :end }
    f.resume
    assert_equal [:start, :end], result
  end

  assert('Resume transferred fiber') do
    f = Fiber.new {
      assert_raise(FiberError) { f.resume }
    }
    f.transfer
  end

  assert('Root fiber transfer.') do
    result = nil
    root = Fiber.current
    f = Fiber.new {
      result = :ok
      root.transfer
    }
    f.transfer
    assert_true f.alive?
    assert_equal :ok, result
  end

  assert('Break nested fiber with root fiber transfer') do
    root = Fiber.current

    result = nil
    f2 = nil
    f1 = Fiber.new {
      root.transfer(f2.transfer)
      result = :f1
    }
    f2 = Fiber.new {
      result = :to_root
      root.transfer :from_f2
      result = :f2
    }
    assert_equal :from_f2, f1.transfer
    assert_equal :to_root, result
    assert_equal :f2, f2.transfer
    assert_equal :f2, result
    assert_false f2.alive?
    assert_equal nil, f1.transfer
    assert_equal :f1, f1.transfer
    assert_equal :f1, result
    assert_false f1.alive?
  end

  assert('Fiber#transfer goes back to the innermost resumed fiber at the end') do
    ary = []
    f = Fiber.new {
      Fiber.new { ary << 1 }.transfer
      ary << 2
      Fiber.yield 3
      ary << 4
      5
    }
    assert_equal 3, f.resume
    assert_equal 5, f.resume
    assert_equal [1, 2, 4], ary
    assert_false f.alive?

    # not to the one that transferred, which is left as it is
    ary = []
    inner = nil
    outer = Fiber.new {
      middle = Fiber.new {
        inner = Fiber.new {
          Fiber.new { ary << :leaf }.transfer
          ary << :inner
        }
        inner.resume
        ary << :middle
      }
      middle.transfer
      ary << :outer
    }
    outer.resume
    assert_equal [:leaf, :outer], ary
    assert_false outer.alive?
    # here the one that was resumed is gone
    inner.transfer
    assert_equal [:leaf, :outer, :inner, :middle], ary
  end

  # needs MRB_GC_STRESS and AddressSanitizer to show for sure
  assert('Fiber#transfer goes back to a fiber that nothing else refers to') do
    root = Fiber.current
    ary = []
    # ends in a fiber that only the `prev` of another one refers to
    run = ->(&blk) {
      inner = nil
      Fiber.new {
        Fiber.new {
          inner = Fiber.new {
            Fiber.new { }.transfer
            ary << :inner
          }
          inner.resume
          blk.call
        }.transfer
      }.resume
      GC.start
      ary.clear
      inner.transfer
    }

    run.call { ary << :middle }
    assert_equal [:inner, :middle], ary

    # the arguments are on the stack of the fiber that is left
    assert_equal ["a1", "a2"], run.call { i = 0; root.transfer("a#{i += 1}", "a#{i += 1}") }
    run.call {
      args = Array.new(20) { |i| "a#{i}" }
      Fiber.new { |*a| ary << a.size << a[19] }.transfer(*args)
    }
    assert_equal [:inner, 20, "a19"], ary

    e = assert_raise(RuntimeError) { run.call { raise "middle" } }
    assert_equal "middle", e.message
  end

  assert('Fiber#transfer goes back to the innermost resumed fiber on an exception') do
    f = Fiber.new {
      begin
        Fiber.new { raise "foo" }.transfer
      rescue => e
        [e.message, Fiber.yield(1)]
      end
    }
    assert_equal 1, f.resume
    assert_equal ["foo", 2], f.resume(2)
  end

  assert('Fiber.yield after a transfer there and back') do
    f = Fiber.new {
      Fiber.new { f.transfer(1) }.transfer
      Fiber.yield 2
      3
    }
    assert_equal 2, f.resume
    assert_equal 3, f.resume
  end

  assert('CRuby Fiber#transfer test.') do
    ary = []
    f2 = nil
    f1 = Fiber.new{
      ary << f2.transfer(:foo)
      :ok
    }
    f2 = Fiber.new{
      ary << f1.transfer(:baz)
      :ng
    }
    assert_equal :ok, f1.transfer
    assert_equal [:baz], ary
  end
ensure
  $fiber_test_activity = nil
end

assert('symbol GC keeps the symbols a suspended fiber holds') do
  stress
  # A fiber that is not running is neither the current context nor the root
  # one, so its stack is a root of its own.
  f = Fiber.new do
    s = "fiber_symbol_gc_probe".to_sym
    Fiber.yield
    s.equal?("fiber_symbol_gc_probe".to_sym)
  end
  f.resume
  GC.start
  i = 0
  while i < 6000
    "fiber-symbol-gc-filler-#{i}".to_sym
    i += 1
  end
  GC.start
  assert_true f.resume
end

assert('Fiber instance variables') do
  c = Class.new(Fiber) { attr_accessor :tag }
  f = c.new { Fiber.yield 1; 2 }
  f.tag = "tag"
  assert_equal 1, f.resume
  GC.start
  assert_equal "tag", f.tag
  assert_equal 2, f.resume
  assert_equal "tag", f.tag
end

assert('Fiber[] and Fiber[]=') do
  Fiber[:fiber_test_key] = 1
  assert_equal 1, Fiber[:fiber_test_key]
  assert_equal 1, Fiber["fiber_test_key"]
  GC.start
  assert_equal 1, Fiber[:fiber_test_key]
  assert_raise(TypeError) { Fiber[1] }

  # a new fiber starts from a copy of the storage of the one that makes it
  seen = Fiber.new do
    s = Fiber[:fiber_test_key]
    Fiber[:fiber_test_key] = 2
    Fiber[:fiber_test_child] = 3
    s
  end.resume
  assert_equal 1, seen
  assert_equal 1, Fiber[:fiber_test_key]
  assert_nil Fiber[:fiber_test_child]

  Fiber[:fiber_test_key] = nil
  assert_false Fiber.current.storage.key?(:fiber_test_key)
end

assert('Fiber.new(storage:)') do
  assert_equal({a: 1}, Fiber.new(storage: {a: 1}) { Fiber.current.storage }.resume)
  assert_nil Fiber.new(storage: nil) { Fiber.current.storage }.resume
  assert_raise(TypeError) { Fiber.new(storage: 1) { } }
  assert_raise(TypeError) { Fiber.new(storage: {"a" => 1}) { } }
end

assert('Fiber#storage and Fiber#storage=') do
  f = Fiber.current
  saved = f.storage
  f.storage = {fiber_test_s: 1}
  copy = f.storage
  copy[:fiber_test_s] = 2
  assert_equal 1, Fiber[:fiber_test_s]
  assert_raise(ArgumentError) { Fiber.new { }.storage }
  f.storage = saved
end

assert('call level limit counts nested fibers') do
  # each level yields from C, so it nests on the C stack; the fibers must not
  # reset the depth count that stops the recursion
  o = Object.new
  def o.down
    instance_eval { Fiber.new { down }.resume }
  end
  assert_raise(SystemStackError) { o.down }

  # resuming the same fiber again and again does not add up
  gen = Fiber.new { loop { Fiber.yield 1 } }
  t = 0
  Fiber.new { 2000.times { t += gen.resume } }.resume
  assert_equal 2000, t
  a = b = nil
  a = Fiber.new { 1000.times { b.transfer }; :a }
  b = Fiber.new { loop { a.transfer } }
  assert_equal :a, a.resume
end

assert('closure of a fiber that ends while the GC is marking') do
  mode = GC.generational_mode
  interval = GC.interval_ratio
  step = GC.step_ratio
  begin
    # keeps the GC in its mark phase most of the time
    GC.generational_mode = false
    GC.interval_ratio = 101
    GC.step_ratio = 5

    procs = []
    fibers = []
    1000.times do |i|
      f = Fiber.new { x = "value-#{i}"; procs << -> { x }; Fiber.yield }
      f.resume
      fibers << f
      fibers.shift.resume if fibers.size > 50
    end
    bad = 0
    procs.each_with_index { |pr, i| bad += 1 unless pr.call == "value-#{i}" }
    assert_equal 0, bad
  ensure
    GC.step_ratio = step
    GC.interval_ratio = interval
    GC.generational_mode = mode
  end
end

assert('$! of a fiber that stops in a rescue clause') do
  stopped = lambda do
    f = Fiber.new do
      begin
        raise 'fiber'
      rescue
        Fiber.yield $!.message
        raise
      end
    end
    assert_equal 'fiber', f.resume
    f
  end

  # nothing is rescued here, so there is nothing to raise again
  f = stopped.call
  assert_nil $!
  assert_equal '', (begin; raise; rescue => e; e.message; end)

  # both raise their own exception again
  begin
    begin
      raise 'main'
    rescue
      f = stopped.call
      assert_equal 'main', $!.message
      raise
    end
  rescue => e
    assert_equal 'main', e.message
    assert_equal 'fiber', (begin; f.resume; rescue => e2; e2.message; end)
    assert_equal 'main', $!.message
  end

  # nor is it the cause of what is raised here
  f = stopped.call
  e = begin; raise 'other'; rescue => x; x; end
  assert_nil e.cause

  # a fiber starts with none
  assert_nil (begin; raise 'main'; rescue; Fiber.new { $! }.resume; end)
end
