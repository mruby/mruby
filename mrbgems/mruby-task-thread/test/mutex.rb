# Mutex: a lock owned by a fiber, waited for in the scheduler

def mutex_excludes
  m = Mutex.new
  counter = 0
  ts = []
  4.times do
    ts << Thread.new do
      20.times do
        m.synchronize do
          v = counter
          sleep_ms 1
          counter = v + 1
        end
      end
    end
  end
  ts.each(&:join)
  assert_equal 80, counter
end

assert("Mutex excludes (root)") { mutex_excludes }
assert("Mutex excludes (task)") { run_in_task { mutex_excludes } }

assert("Mutex state") do
  m = Mutex.new
  a = [m.locked?, m.try_lock, m.locked?, m.owned?, m.try_lock]
  other = Thread.new { [m.try_lock, m.owned?] }.value
  m.unlock
  assert_equal [false, true, true, true, false], a
  assert_equal [false, false], other
  assert_false m.locked?
  assert_same m, m.lock
  assert_same m, m.unlock
end

assert("recursive lock raises") do
  m = Mutex.new
  m.lock
  assert_raise_with_message(ThreadError, "deadlock; recursive locking") { m.lock }
  m.unlock
end

assert("a Mutex is owned by a fiber") do
  m = Mutex.new
  m.lock
  r = Fiber.new { [m.owned?, (begin; m.lock; rescue ThreadError => e; e.class; end)] }.resume
  m.unlock
  assert_equal [false, ThreadError], r
end

assert("unlock when not locked, or by another thread, raises") do
  m = Mutex.new
  assert_raise(ThreadError) { m.unlock }
  m.lock
  r = Thread.new { begin; m.unlock; :no; rescue ThreadError; :raised; end }.value
  m.unlock
  assert_equal :raised, r
end

def mutex_sleep_releases
  m = Mutex.new
  log = []
  t = Thread.new { m.synchronize { log << :t } }
  r = :none
  m.synchronize do
    r = m.sleep(0.01)
    log << :main
  end
  t.join
  assert_equal [:t, :main], log
  assert_nil r                           # nil: the timeout ran out
  assert_false m.locked?
end

assert("Mutex#sleep releases the lock and takes it back (root)") { mutex_sleep_releases }
assert("Mutex#sleep releases the lock and takes it back (task)") { run_in_task { mutex_sleep_releases } }

def mutex_contended
  m = Mutex.new
  t = Thread.new { m.synchronize { sleep_ms 10 } }
  Thread.pass until m.locked?
  assert_true m.locked?
  m.lock
  assert_true m.owned?
  m.unlock
  t.join
end

assert("a contended lock waits for the holder (root)") { mutex_contended }
assert("a contended lock waits for the holder (task)") { run_in_task { mutex_contended } }

assert("lock inside a C call raises ThreadError on a task") do
  err = nil
  run_in_task do
    m = Mutex.new
    t = Thread.new { m.synchronize { sleep_ms 20 } }
    Thread.pass until m.locked?
    begin
      [1, 2].sort { |a, b| m.lock; a <=> b }
    rescue ThreadError => e
      err = e
    end
    t.join
  end
  assert_kind_of ThreadError, err
end

assert("Thread::Mutex is Mutex") do
  assert_same Mutex, Thread::Mutex
end

assert("Mutex#sleep rejects a bad duration before letting anything run") do
  m = Mutex.new
  ran = false
  t = Thread.new { ran = true }
  m.synchronize { assert_raise(ArgumentError) { m.sleep(-1) } }
  assert_false ran
  t.join
end

def mutex_sleep_woken_early
  m = Mutex.new
  sleeper = Thread.current
  waker = Thread.new { Thread.pass until sleeper.stop?; sleeper.wakeup }
  start = Task.tick
  r = m.synchronize { m.sleep(10) }      # ten seconds, unless woken
  waker.join
  assert_true Task.tick - start < 5000
  assert_equal 0, r                      # the seconds slept
  assert_false m.locked?
end

assert("Thread#wakeup ends a timed Mutex#sleep early (root)") { mutex_sleep_woken_early }
assert("Thread#wakeup ends a timed Mutex#sleep early (task)") { run_in_task { mutex_sleep_woken_early } }
