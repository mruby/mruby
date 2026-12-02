# MonitorMixin: a Monitor an object carries as its own

class MixinBox
  include MonitorMixin
  attr_reader :args
  def initialize(a, k: nil, &blk)
    super()
    @args = [a, k, blk ? blk.call : nil]
  end
end

assert("MonitorMixin::ConditionVariable is Monitor::ConditionVariable") do
  assert_same Monitor::ConditionVariable, MonitorMixin::ConditionVariable
end

assert("MonitorMixin#initialize forwards the arguments and sets up the monitor") do
  b = MixinBox.new(1, k: 2) { 3 }
  assert_equal [1, 2, 3], b.args
  assert_false b.mon_locked?
  assert_nil b.mon_enter
  assert_true b.mon_owned?
  assert_true b.mon_try_enter
  assert_true b.try_mon_enter
  b.mon_exit; b.mon_exit; b.mon_exit
  assert_false b.mon_locked?
  assert_raise_with_message(ThreadError, "current fiber not owner") { b.mon_exit }
  assert_equal 7, b.synchronize { 7 }
  assert_equal 8, b.mon_synchronize { 8 }
end

assert("MonitorMixin by extend") do
  o = Object.new.extend(MonitorMixin)
  assert_equal 1, o.synchronize { o.mon_enter; o.mon_exit; 1 }
  assert_false o.mon_locked?
end

def mixin_cond_through_threads
  b = MixinBox.new(0)
  c = b.new_cond
  ready = false
  t = Thread.new { b.synchronize { c.wait_until { ready }; :done } }
  Thread.pass until t.stop?
  b.synchronize { ready = true; c.signal }
  assert_equal :done, t.value
end
assert("MonitorMixin new_cond works across threads (root)") { mixin_cond_through_threads }
assert("MonitorMixin new_cond works across threads (task)") { run_in_task { mixin_cond_through_threads } }

class SkipsMixinInit
  include MonitorMixin
  def initialize; end          # never reaches MonitorMixin#initialize
end

assert("new_cond initializes an object whose initialize skipped the mixin") do
  o = SkipsMixinInit.new
  c = o.new_cond
  assert_kind_of Monitor::ConditionVariable, c
  assert_equal 1, o.synchronize { 1 }
  assert_nil o.__send__(:mon_initialize)             # already initialized by new_cond: quiet
  assert_equal 2, o.synchronize { 2 }
end

assert("mon_initialize twice raises, a dup starts over") do
  b = MixinBox.new(1)
  assert_raise_with_message(ThreadError, "already initialized") { b.__send__(:mon_initialize) }
  d = b.dup
  d.__send__(:mon_initialize)                        # a different object_id: allowed
  assert_equal 1, d.synchronize { 1 }
  assert_false b.mon_locked?
end

assert("MonitorMixin hides its initialize helpers") do
  b = MixinBox.new(1)
  assert_raise(NoMethodError) { b.mon_initialize }
  assert_raise(NoMethodError) { b.mon_check_owner }
end

class ForwardBase
  attr_reader :args
  def initialize(a, k: nil, &blk)
    @args = [a, k, blk ? blk.call : nil]
  end
end

class ForwardChild < ForwardBase
  include MonitorMixin
end

assert("MonitorMixin#initialize forwards every argument up the chain") do
  c = ForwardChild.new(1, k: 2) { 3 }
  assert_equal [1, 2, 3], c.args
  assert_false c.mon_locked?                        # mon_initialize ran after super
  assert_equal :ok, c.synchronize { :ok }
end
