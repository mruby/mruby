# Monitor: a reentrant lock owned by a fiber, with condition variables

assert("Monitor is a class and Thread::Monitor is the same class") do
  assert_same Monitor, Thread::Monitor
end

assert("Monitor is reentrant and counts its levels") do
  m = Monitor.new
  assert_false m.mon_locked?
  assert_nil m.enter
  assert_nil m.enter
  assert_true m.mon_locked?
  assert_true m.mon_owned?
  assert_nil m.exit
  assert_true m.mon_locked?
  assert_nil m.exit
  assert_false m.mon_locked?
  assert_false m.mon_owned?
  assert_raise_with_message(ThreadError, "current fiber not owner") { m.exit }
end

assert("Monitor#try_enter") do
  m = Monitor.new
  assert_true m.try_enter
  assert_true m.try_enter          # recursive
  other = Thread.new { [m.try_enter, m.mon_locked?, m.mon_owned?] }.value
  assert_equal [false, true, false], other
  m.exit; m.exit
  assert_true Thread.new { m.try_enter }.value
end

assert("Monitor owner is the fiber") do
  m = Monitor.new
  m.enter
  r = Fiber.new do
    [m.mon_owned?, (begin; m.exit; :no; rescue ThreadError => e; e.message; end), m.try_enter]
  end.resume
  m.exit
  assert_equal [false, "current fiber not owner", false], r
end

def monitor_excludes
  m = Monitor.new
  counter = 0
  ts = []
  4.times do
    ts << Thread.new do
      20.times do
        m.synchronize do
          m.synchronize do          # a nested level inside the critical section
            v = counter
            Thread.pass
            counter = v + 1
          end
        end
      end
    end
  end
  ts.each(&:join)
  assert_equal 80, counter
end
assert("Monitor#synchronize excludes other threads (root)") { monitor_excludes }
assert("Monitor#synchronize excludes other threads (task)") { run_in_task { monitor_excludes } }

assert("Monitor#synchronize returns the block value and releases on raise") do
  m = Monitor.new
  assert_equal 42, m.synchronize { 42 }
  assert_raise_with_message(RuntimeError, "boom") { m.synchronize { raise "boom" } }
  assert_false m.mon_locked?
end

def try_enter_does_not_wait
  m = Monitor.new
  t = Thread.new { m.synchronize { sleep } }
  Thread.pass until t.stop?
  assert_false m.try_enter
  assert_true m.mon_locked?
  t.kill; t.join
  assert_false m.mon_locked?
end
assert("Monitor#try_enter returns false at once while another thread holds it (root)") { try_enter_does_not_wait }
assert("Monitor#try_enter returns false at once while another thread holds it (task)") { run_in_task { try_enter_does_not_wait } }

assert("Monitor aliases") do
  m = Monitor.new
  assert_true m.try_mon_enter
  assert_true m.mon_try_enter
  m.mon_exit; m.mon_exit
  assert_nil m.mon_enter
  m.mon_exit
  assert_equal 1, m.mon_synchronize { 1 }
end

# Condition variables made by new_cond

def cond_wait_releases_every_level
  m = Monitor.new
  c = m.new_cond
  ready = false
  t = Thread.new do
    m.enter; m.enter; m.enter
    r = m.synchronize { c.wait_until { ready }; [m.mon_owned?, m.mon_locked?] }   # waited at count 4
    m.exit; m.exit; m.exit
    r << m.mon_locked?
  end
  Thread.pass until t.stop?
  probe = Thread.new { got = m.try_enter; m.exit if got; got }
  assert_true probe.value                              # no level is held by the waiter
  m.synchronize do
    ready = true
    c.signal
  end
  assert_equal [true, true, false], t.value            # lock back after the wait, free after three exits
end
assert("Monitor cond wait releases every level and restores them (root)") { cond_wait_releases_every_level }
assert("Monitor cond wait releases every level and restores them (task)") { run_in_task { cond_wait_releases_every_level } }

def wait_for_cond_returns_true
  m = Monitor.new
  c = m.new_cond
  r = nil
  t = Thread.new { m.synchronize { r = c.wait } }
  Thread.pass until t.stop?
  m.synchronize { c.signal }
  t.join
  assert_true r
end
assert("Monitor::ConditionVariable#wait returns true when signalled (root)") { wait_for_cond_returns_true }
assert("Monitor::ConditionVariable#wait returns true when signalled (task)") { run_in_task { wait_for_cond_returns_true } }

assert("Monitor::ConditionVariable requires the owner") do
  m = Monitor.new
  c = m.new_cond
  assert_kind_of Monitor::ConditionVariable, c
  assert_raise_with_message(ThreadError, "current fiber not owner") { c.wait }
  assert_raise_with_message(ThreadError, "current fiber not owner") { c.signal }
  assert_raise_with_message(ThreadError, "current fiber not owner") { c.broadcast }
  m.synchronize { c.signal; c.broadcast }               # nothing raised, no waiter
end

def cond_wait_times_out
  m = Monitor.new
  c = m.new_cond
  r = m.synchronize { m.enter; x = c.wait(0.01); [x, m.mon_owned?] }   # count 2 while waiting
  # true at the deadline too: ConditionVariable#wait returns itself there (CRuby: false)
  m.exit
  assert_equal [true, true], r
  assert_false m.mon_locked?
end
assert("Monitor cond wait with a timeout returns and restores the count (root)") { cond_wait_times_out }
assert("Monitor cond wait with a timeout returns and restores the count (task)") { run_in_task { cond_wait_times_out } }

def cond_wait_while_and_broadcast
  m = Monitor.new
  c = m.new_cond
  items = []
  consumers = []
  3.times do
    consumers << Thread.new { m.synchronize { c.wait_while { items.empty? }; items.shift } }
  end
  Thread.pass until consumers.all? { |t| t.stop? }
  m.synchronize { items.push(1, 2, 3); c.broadcast }
  assert_equal [1, 2, 3], consumers.map(&:value).sort
end
assert("wait_while with broadcast wakes every consumer (root)") { cond_wait_while_and_broadcast }
assert("wait_while with broadcast wakes every consumer (task)") { run_in_task { cond_wait_while_and_broadcast } }

def kill_inside_monitor_releases_it
  m = Monitor.new
  c = m.new_cond
  log = []
  a = Thread.new { m.synchronize { begin; sleep; ensure; log << :a; end } }
  Thread.pass until a.stop?
  a.kill; a.join
  assert_false m.mon_locked?
  b = Thread.new { m.synchronize { m.synchronize { begin; c.wait; ensure; log << [:b, m.mon_owned?]; end } } }
  Thread.pass until b.stop?
  b.kill; b.join
  assert_equal [:a, [:b, true]], log                   # the waiter re-entered before its ensure ran
  assert_false m.mon_locked?
  assert_true m.try_enter
  m.exit
end
assert("Thread#kill inside synchronize or a cond wait releases the monitor (root)") { kill_inside_monitor_releases_it }
assert("Thread#kill inside synchronize or a cond wait releases the monitor (task)") { run_in_task { kill_inside_monitor_releases_it } }

# Kill and raise threads at the places their timeslices happen to end while
# they use the monitor, then check that it was left free every time
class MonitorStressError < StandardError; end

def monitor_interrupt_stress(rounds)
  prev = Thread.report_on_exception
  Thread.report_on_exception = false
  m = Monitor.new
  c = m.new_cond
  work = [
    -> { loop { m.synchronize { } } },
    -> { loop { m.synchronize { m.synchronize { } } } },
    -> { loop { m.synchronize { c.wait } } },
    -> { loop { m.synchronize { c.signal }; Thread.pass } },
    -> { loop { m.synchronize { c.wait(0.001) } } },
  ]
  ts = []
  rounds.times do |i|
    ts = work.map { |w| Thread.new(&w) }
    (i % 7 + 1).times { Thread.pass }
    j = 0
    while j < ts.size
      (i + j) % 2 == 0 ? ts[j].kill : ts[j].raise(MonitorStressError)
      j += 1
    end
    ts.each do |t|
      begin
        t.join
      rescue MonitorStressError
      end
    end
    waiters = c.instance_variable_get(:@cond).instance_variable_get(:@waiters).size
    assert_equal [false, 0], [m.mon_locked?, waiters], "round #{i}"
    assert_true m.try_enter, "round #{i}"
    m.exit
  end
ensure
  ts.each { |t| t.kill }         # a failed round leaves no worker running
  Thread.report_on_exception = prev
end
assert("Monitor survives kill and raise anywhere (root)") { monitor_interrupt_stress(12) }
assert("Monitor survives kill and raise anywhere (task)") { run_in_task { monitor_interrupt_stress(12) } }

# Leaving synchronize other than by falling off the end of the block

def monitor_return_early(m)
  m.synchronize { return :early }
end

assert("Monitor#synchronize leaves the monitor on break, return and throw") do
  m = Monitor.new
  assert_equal 5, m.synchronize { break 5 }
  assert_false m.mon_locked?
  assert_equal :early, monitor_return_early(m)
  assert_false m.mon_locked?
  m.synchronize { m.synchronize { break } }         # the inner break leaves one level
  assert_false m.mon_locked?
  if respond_to?(:catch, true)
    assert_equal :thrown, catch(:tag) { m.synchronize { throw :tag, :thrown } }
    assert_false m.mon_locked?
  end
  probe = Thread.new { got = m.try_enter; m.exit if got; got }
  assert_true probe.value
end

assert("Monitor#synchronize raises when the block left the monitor itself") do
  m = Monitor.new
  assert_raise_with_message(ThreadError, "current fiber not owner") { m.synchronize { m.exit } }
  assert_false m.mon_locked?
  assert_raise_with_message(RuntimeError, "boom") { m.synchronize { m.exit; raise "boom" } }
  assert_false m.mon_locked?
end

assert("a copied Monitor has lock state of its own") do
  a = Monitor.new
  a.enter
  b = a.dup
  c = a.clone
  assert_equal [false, false], [b.mon_locked?, c.mon_locked?]
  assert_true b.try_enter
  assert_true c.try_enter
  b.exit
  c.exit
  assert_true a.mon_owned?                     # the original kept its level
  a.exit
  assert_equal [false, false, false], [a.mon_locked?, b.mon_locked?, c.mon_locked?]
end

assert("a Monitor cannot be frozen, as its owner and count must stay writable") do
  m = Monitor.new
  assert_raise(TypeError) { m.freeze }
  assert_false m.frozen?
  m.synchronize { }                            # still usable
  assert_false m.mon_locked?
end
