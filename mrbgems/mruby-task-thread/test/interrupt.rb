# Thread#kill and Thread#raise reach a thread where it stopped, so its
# rescue and ensure clauses run.

def kill_runs_ensure
  m = Mutex.new
  log = []
  t = Thread.new do
    m.synchronize do
      begin
        sleep
      rescue => e
        log << e.class             # Kill is no StandardError
      ensure
        log << :ensure
      end
    end
  end
  Thread.pass until t.stop?
  assert_true m.locked?
  assert_same t, t.kill
  assert_equal ["aborting", true], [t.status, t.alive?]
  assert_same t, t.join
  assert_equal [:ensure], log
  assert_equal [false, false], [t.status, m.locked?]
  assert_same t, t.kill            # a dead thread takes no more
end
assert("Thread#kill runs the ensure clauses and gives the locks back (root)") { kill_runs_ensure }
assert("Thread#kill runs the ensure clauses and gives the locks back (task)") { run_in_task { kill_runs_ensure } }

def kill_while_waiting
  m = Mutex.new
  cv = ConditionVariable.new
  q = Queue.new
  held = Mutex.new
  held.lock
  threads = [
    Thread.new { q.pop },
    Thread.new { held.synchronize { } },
    Thread.new { m.synchronize { cv.wait(m) } },
  ]
  Thread.pass until threads.all? { |t| t.stop? }
  threads.each { |t| t.kill }
  threads.each { |t| t.join }
  held.unlock
  assert_equal [false, false, false], threads.map { |t| t.status }
  assert_equal [false, false, 0], [m.locked?, held.locked?, q.num_waiting]
end
assert("Thread#kill reaches a thread waiting on a queue, a lock or a condition (root)") { kill_while_waiting }
assert("Thread#kill reaches a thread waiting on a queue, a lock or a condition (task)") { run_in_task { kill_while_waiting } }

assert("Thread.exit runs the ensure clauses") do
  log = []
  t = Thread.new do
    begin
      Thread.exit
      log << :no
    ensure
      log << :ensure
    end
  end
  t.join
  assert_equal [[:ensure], false], [log, t.status]
end

assert("Thread#kill reaches a thread that only computes") do
  n = 0
  t = Thread.new { n += 1 while true }
  Thread.new { sleep_ms 20; t.kill }.join
  t.join
  assert_true n > 0
  assert_equal false, t.status
end

def raise_is_rescued
  q = Queue.new
  seen = nil
  t = Thread.new do
    begin
      q.pop
    rescue ArgumentError => e
      seen = e.message
      :rescued
    end
  end
  Thread.pass until t.stop?
  assert_nil t.raise(ArgumentError, "stop")
  assert_equal :rescued, t.value
  assert_equal "stop", seen
  assert_nil t.raise(ArgumentError)   # dead
end
assert("Thread#raise is rescued in the thread (root)") { raise_is_rescued }
assert("Thread#raise is rescued in the thread (task)") { run_in_task { raise_is_rescued } }

assert("Thread#raise unrescued ends the thread with the exception") do
  prev = Thread.report_on_exception
  Thread.report_on_exception = false
  begin
    a = Thread.new { sleep }
    b = Thread.new { sleep }
    c = Thread.new { sleep }
    Thread.pass until a.stop? && b.stop? && c.stop?
    a.raise
    b.raise("text")
    c.raise(RangeError.new("object"))
    assert_raise_with_message(RuntimeError, "unhandled exception") { a.join }
    assert_raise_with_message(RuntimeError, "text") { b.join }
    assert_raise_with_message(RangeError, "object") { c.join }
    assert_nil a.status
    d = Thread.new { sleep }
    assert_raise(TypeError) { d.raise(1) }
    d.kill
  ensure
    Thread.report_on_exception = prev
  end
end

assert("Thread#raise on the current thread") do
  assert_raise_with_message(ArgumentError, "self") { Thread.current.raise(ArgumentError, "self") }
end

def raise_in_main
  main = Thread.current
  # raise only once main sleeps: raised before it is inside the block, the
  # exception would escape the assertion
  Thread.new { Thread.pass until main.stop?; main.raise(ArgumentError, "to main") }
  assert_raise_with_message(ArgumentError, "to main") { sleep 10 }
end
assert("Thread#raise reaches the main thread where it waits (root)") { raise_in_main }
assert("Thread#raise reaches the main thread where it waits (task)") { run_in_task { raise_in_main } }

def abort_on_exception_reaches_main
  prev = Thread.report_on_exception
  Thread.report_on_exception = false
  begin
    main = Thread.current
    # raise only once main sleeps, as in raise_in_main
    t = Thread.new do
      Thread.current.abort_on_exception = true
      Thread.pass until main.stop?
      raise RangeError, "fatal"
    end
    assert_raise_with_message(RangeError, "fatal") { sleep 10 }
    assert_nil t.status
  ensure
    Thread.report_on_exception = prev
  end
end
assert("abort_on_exception raises the exception in the main thread (root)") { abort_on_exception_reaches_main }
assert("abort_on_exception raises the exception in the main thread (task)") do
  prev = Thread.__set_main(nil)     # the task below is the main program
  begin
    run_in_task { abort_on_exception_reaches_main }
  ensure
    Thread.__set_main(prev)
  end
end

# Kill and raise threads at the places their timeslices happen to end while
# they use the primitives, then check that no lock, room token or waiter
# was left behind
class InterruptStressError < StandardError; end

def interrupt_stress(rounds)
  prev = Thread.report_on_exception
  Thread.report_on_exception = false
  m = Mutex.new
  cv = ConditionVariable.new
  sq = SizedQueue.new(3)
  work = [
    -> { loop { m.synchronize { } } },
    -> { loop { m.synchronize { cv.wait(m) } } },
    -> { loop { m.synchronize { cv.signal }; Thread.pass } },
    -> { loop { sq.push(1); sq.pop } },
    -> { loop { m.synchronize { m.sleep(1) } } },
  ]
  ts = []
  rounds.times do |i|
    ts = work.map { |w| Thread.new(&w) }
    (i % 7 + 1).times { Thread.pass }
    j = 0
    while j < ts.size
      (i + j) % 2 == 0 ? ts[j].kill : ts[j].raise(InterruptStressError)
      j += 1
    end
    ts.each do |t|
      begin
        t.join
      rescue InterruptStressError
      end
    end
    n = sq.size
    k = 0
    begin
      loop { sq.push(0, true); k += 1 }
    rescue ThreadError
    end
    sq.clear
    assert_equal [false, 3, 0], [m.locked?, n + k, cv.instance_variable_get(:@waiters).size], "round #{i}"
  end
ensure
  ts.each { |t| t.kill }         # a failed round leaves no worker running
  Thread.report_on_exception = prev
end
assert("primitives survive kill and raise anywhere (root)") { interrupt_stress(12) }
assert("primitives survive kill and raise anywhere (task)") do
  prev = Thread.__set_main(nil)
  begin
    run_in_task { interrupt_stress(12) }
  ensure
    Thread.__set_main(prev)
  end
end

def handle_interrupt_holds
  log = []
  q = Queue.new
  t = Thread.new do
    Thread.handle_interrupt(Object => :never) do
      q.pop                               # not woken by the raise
      log << :popped
      Thread.handle_interrupt(Object => :immediate) do
        Thread.pass while true            # taken here
      end
    end
  rescue ArgumentError
    log << :rescued
  end
  Thread.pass until t.stop?
  t.raise(ArgumentError)
  Thread.pass
  assert_equal "sleep", t.status
  q.push(1)
  t.join
  assert_equal [:popped, :rescued], log
end
assert("Thread.handle_interrupt :never holds a raise past a wait (root)") { handle_interrupt_holds }
assert("Thread.handle_interrupt :never holds a raise past a wait (task)") { run_in_task { handle_interrupt_holds } }

def handle_interrupt_on_blocking
  log = []
  t = Thread.new do
    Thread.handle_interrupt(Exception => :on_blocking) do
      Thread.current.raise(ArgumentError)   # held: no wait yet
      log << Thread.pending_interrupt?
      Thread.pass
      log << :passed
      sleep                                 # taken here
      log << :slept
    end
  rescue ArgumentError
    log << :rescued
  end
  t.join
  assert_equal [true, :passed, :rescued], log
end
assert("Thread.handle_interrupt :on_blocking takes a raise at the wait (root)") { handle_interrupt_on_blocking }
assert("Thread.handle_interrupt :on_blocking takes a raise at the wait (task)") { run_in_task { handle_interrupt_on_blocking } }

assert("Thread.handle_interrupt arguments") do
  assert_raise(ArgumentError) { Thread.handle_interrupt(Object => :never) }
  assert_raise(ArgumentError) { Thread.handle_interrupt(Object => :sometimes) { } }
  assert_raise(TypeError) { Thread.handle_interrupt(:never) { } }
  assert_equal :v, Thread.handle_interrupt(Object => :never) { :v }
  assert_false Thread.pending_interrupt?
end

assert("a raise made before the thread first runs ends it with the exception") do
  prev = Thread.report_on_exception
  Thread.report_on_exception = false
  begin
    t = Thread.new { :never }
    t.raise(ArgumentError, "early")
    assert_raise_with_message(ArgumentError, "early") { t.join }
  ensure
    Thread.report_on_exception = prev
  end
end

assert("a dying thread is not killed again") do
  log = []
  t = Thread.new do
    begin
      sleep
    ensure
      log << :ensure
      Thread.pass
    end
  end
  Thread.pass until t.stop?
  t.kill
  Thread.pass
  t.kill
  t.raise(ArgumentError)
  t.join
  assert_equal [[:ensure], false], [log, t.status]
end

# A raise made while a woken wait takes its mutex back arrives once it has:
# the mutex is the thread's again when the exception reaches it, as in CRuby
class RelockError < StandardError; end

def relock_holds_raise(kind)
  m = Mutex.new
  cv = ConditionVariable.new
  owned = nil
  t = Thread.new do
    m.synchronize do
      begin
        kind == :cv ? cv.wait(m) : m.sleep
      rescue RelockError
        owned = m.owned?
      end
    end
  end
  Thread.pass until t.stop?
  token = m.instance_eval { @token }
  m.synchronize do
    kind == :cv ? cv.signal : t.wakeup
    Thread.pass until token.num_waiting > 0   # woken, it waits for the mutex
    t.raise(RelockError)
  end
  t.join
  assert_true owned
  assert_false m.locked?
end

assert("a raise waits for ConditionVariable#wait to take the mutex back (root)") { relock_holds_raise(:cv) }
assert("a raise waits for ConditionVariable#wait to take the mutex back (task)") { run_in_task { relock_holds_raise(:cv) } }
assert("a raise waits for Mutex#sleep to take the mutex back (root)") { relock_holds_raise(:sleep) }
assert("a raise waits for Mutex#sleep to take the mutex back (task)") { run_in_task { relock_holds_raise(:sleep) } }
