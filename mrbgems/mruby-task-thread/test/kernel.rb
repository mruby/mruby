# Kernel#sleep under this gem: threads run while one sleeps, on the root
# context too, and Thread#wakeup ends the sleep.

assert("sleep on the root context lets the threads run") do
  log = []
  Thread.new { log << :ran }
  assert_equal 0, sleep(0)
  assert_equal [:ran], log
end

assert("sleep on the root context is ended by Thread#wakeup") do
  Thread.new { Thread.main.wakeup }
  start = Task.tick
  sleep 10
  assert_true Task.tick - start < 5000
end

assert("sleep on a task is ended by Thread#wakeup") do
  run_in_task do
    log = []
    t = Thread.new { sleep; log << :forever }
    u = Thread.new { sleep 10; log << :timed }
    Thread.pass until t.stop? && u.stop?
    assert_equal "sleep", t.status
    start = Task.tick
    t.wakeup
    u.wakeup
    t.join
    u.join
    assert_equal [:forever, :timed], log.sort
    assert_true Task.tick - start < 5000
  end
end

assert("sleep with no duration and nothing to wake it") do
  assert_raise(ThreadError) { sleep }
end

assert("sleep arguments") do
  assert_raise(ArgumentError) { sleep(-1) }
  assert_raise(ArgumentError) { sleep(1, 2) }
  assert_raise(TypeError) { sleep("1") }
  assert_equal 0, Kernel.sleep(0)
end

assert("sleep on a task inside a block called from C") do
  run_in_task do
    # A Hash's default proc is called from C: the thread cannot give the
    # CPU away there, and the sleep is mruby-task's own, which blocks
    parkable = nil
    h = Hash.new do |_, k|
      parkable = Thread.__parkable?
      sleep(0.01)
    end
    assert_equal 0, h[1]
    assert_false parkable
  end
end
