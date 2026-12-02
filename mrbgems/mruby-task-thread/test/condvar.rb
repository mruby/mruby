# ConditionVariable: each waiter parks on a queue of its own

def cv_signal_order
  m = Mutex.new
  cv = ConditionVariable.new
  ready = false
  log = []
  t = Thread.new { m.synchronize { cv.wait(m) until ready; log << :woken } }
  Thread.pass
  m.synchronize { ready = true; log << :signal; cv.signal }
  t.join
  assert_equal [:signal, :woken], log
end

assert("ConditionVariable wait and signal (root)") { cv_signal_order }
assert("ConditionVariable wait and signal (task)") { run_in_task { cv_signal_order } }

def cv_wait_timeout
  m = Mutex.new
  cv = ConditionVariable.new
  owned = m.synchronize { assert_nil cv.wait(m, 0.01); m.owned? }     # nil: the timeout ran out
  assert_true owned
  assert_false m.locked?
end

assert("ConditionVariable wait with a timeout takes the lock back (root)") { cv_wait_timeout }
assert("ConditionVariable wait with a timeout takes the lock back (task)") { run_in_task { cv_wait_timeout } }

def cv_wait_signalled
  m = Mutex.new
  cv = ConditionVariable.new
  r = :none
  t = Thread.new { m.synchronize { r = cv.wait(m, 10) } }
  Thread.pass until t.stop?
  m.synchronize { cv.signal }
  t.join
  assert_equal 0, r                      # the seconds waited, as Mutex#sleep answers
end

assert("ConditionVariable wait answers the seconds waited when signalled (root)") { cv_wait_signalled }
assert("ConditionVariable wait answers the seconds waited when signalled (task)") { run_in_task { cv_wait_signalled } }

def cv_broadcast
  m = Mutex.new
  cv = ConditionVariable.new
  go = false
  woken = []
  ts = [1, 2].map { |i| Thread.new { m.synchronize { cv.wait(m) until go; woken << i } } }
  Thread.pass
  Thread.pass
  m.synchronize { go = true; cv.broadcast }
  ts.each(&:join)
  assert_equal [1, 2], woken.sort
end

assert("ConditionVariable broadcast wakes every waiter (root)") { cv_broadcast }
assert("ConditionVariable broadcast wakes every waiter (task)") { run_in_task { cv_broadcast } }

assert("signal and broadcast with no waiter return self") do
  cv = ConditionVariable.new
  assert_same cv, cv.signal
  assert_same cv, cv.broadcast
end

assert("Thread::ConditionVariable is ConditionVariable") do
  assert_same ConditionVariable, Thread::ConditionVariable
end

assert("wait on an unlocked mutex raises and leaves no waiter behind") do
  m = Mutex.new
  cv = ConditionVariable.new
  assert_raise(ThreadError) { cv.wait(m) }
  go = false
  woken = false
  t = Thread.new { m.synchronize { cv.wait(m) until go; woken = true } }
  Thread.pass
  m.synchronize { go = true; cv.signal } # the only waiter is the live one
  t.join
  assert_true woken
end

assert("signal passes over a waiter whose thread was killed") do
  m = Mutex.new
  cv = ConditionVariable.new
  go = false
  log = []
  a = Thread.new { m.synchronize { cv.wait(m) until go; log << :a } }
  Thread.pass until a.stop?
  b = Thread.new { m.synchronize { cv.wait(m) until go; log << :b } }
  Thread.pass until b.stop?
  a.kill
  m.synchronize { go = true; cv.signal }
  b.join
  assert_equal [:b], log
end
