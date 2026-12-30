# Sleep/usleep tests (from mruby-sleep)
# Note: Use minimal sleep times to avoid test slowdown

assert("sleep accepts non-negative values") do
  assert_nothing_raised { sleep(0) }
end

assert("sleep accepts non-negative float values") do
  skip unless Object.const_defined?(:Float)
  assert_nothing_raised { sleep(0.0) }
  assert_nothing_raised { sleep(-0.0) }
end

assert("sleep raises ArgumentError for negative integer") do
  assert_raise(ArgumentError) { sleep(-1) }
end

assert("sleep raises ArgumentError for negative float") do
  skip unless Object.const_defined?(:Float)
  assert_raise(ArgumentError) { sleep(-0.1) }
end

assert("usleep accepts non-negative values") do
  assert_nothing_raised { usleep(0) }
end

assert("usleep raises ArgumentError for negative value") do
  assert_raise(ArgumentError) { usleep(-100) }
end

# Task creation tests

assert("Task.new creates a task") do
  task = Task.new { }
  assert_kind_of Task, task
end

assert("Task.new accepts name") do
  task = Task.new(name: "test") { }
  assert_equal "test", task.name
end

assert("Task.new accepts priority") do
  task = Task.new(priority: 100) { }
  assert_equal 100, task.priority
end

assert("Task.new raises without block") do
  assert_raise(ArgumentError) { Task.new }
end

# self in the block of a task

class TaskSelfTest
  attr_reader :seen, :count

  def initialize
    @count = 1
    @seen = []
  end

  def start
    Task.new do
      @seen << self
      @count += 1
      bump
      [10].each { |n| @count += n }
    end
  end

  def start_with(&block)
    Task.new(&block)
  end

  def start_nested
    Task.new { Task.new { @seen << self }.join }
  end

  def start_counter
    Task.new { sleep 0; @count }
  end

  def start_fiber
    Task.new { Fiber.new { @seen << self }.resume }
  end

  private

  def bump
    @count += 100
  end
end

assert("Task.new - self is that of the block") do
  obj = TaskSelfTest.new
  obj.start
  Task.run
  assert_equal 1, obj.seen.size
  assert_same obj, obj.seen[0]
  assert_equal 112, obj.count
end

assert("Task.new - self of a block made elsewhere") do
  seen = nil
  here = self
  TaskSelfTest.new.start_with { seen = self }
  Task.run
  assert_same here, seen

  obj = Object.new
  obj.instance_eval { Task.new { seen = self } }
  Task.run
  assert_same obj, seen
end

assert("Task.new - self in a task and in a fiber of a task") do
  skip unless Object.const_defined?(:Fiber)
  obj = TaskSelfTest.new
  obj.start_nested
  obj.start_fiber
  Task.run
  assert_equal 2, obj.seen.size
  assert_same obj, obj.seen[0]
  assert_same obj, obj.seen[1]
end

assert("Task.new - self outlives the method that made the block") do
  tasks = []
  5.times { tasks << TaskSelfTest.new.start_counter }
  GC.start
  Task.run
  assert_equal [1] * 5, tasks.map { |t| t.value }
end

# Task state tests

assert("Task#status returns symbol") do
  task = Task.new { }
  status = task.status
  assert_true [:READY, :RUNNING, :WAITING, :SUSPENDED, :DORMANT, :UNKNOWN].include?(status)
end

assert("new task has READY status") do
  task = Task.new { }
  assert_equal :READY, task.status
end

assert("Task#inspect returns formatted string") do
  task = Task.new(name: "test") { }
  inspect_str = task.inspect
  assert_kind_of String, inspect_str
  assert_true inspect_str.include?("Task")
  assert_true inspect_str.include?("test")
end

assert("Task#inspect shows status") do
  task = Task.new { }
  inspect_str = task.inspect
  assert_true inspect_str.include?("READY") || inspect_str.include?("DORMANT")
end

# Task control methods

assert("Task#suspend doesn't raise") do
  task = Task.new { }
  assert_nothing_raised { task.suspend }
  # Clean up: a suspended task left in q_suspended_ keeps a later
  # Task.run from terminating (the scheduler idles waiting on it
  # instead of exiting).
  task.terminate
end

assert("Task#resume doesn't raise") do
  task = Task.new { }
  assert_nothing_raised { task.resume }
end

assert("Task#terminate doesn't raise") do
  task = Task.new { }
  assert_nothing_raised { task.terminate }
end

assert("Task#close removes task and is idempotent") do
  ready_count = Task.stat[:ready][:count]
  task = Task.new { }
  assert_equal ready_count + 1, Task.stat[:ready][:count]
  assert_nil task.close
  assert_equal ready_count, Task.stat[:ready][:count]
  assert_nil task.close
  assert_raise(ArgumentError) { task.status }
end

assert("Task#close rejects current task") do
  assert_raise(RuntimeError) { Task.current.close }
end

# Task.current tests

assert("Task.current in root context") do
  # In root context, Task.current might be nil or a special value
  current = Task.current
  assert_true current.nil? || current.kind_of?(Task)
end

# Task.pass tests

assert("Task.pass yields control") do
  assert_nothing_raised { Task.pass }
end

# Task.stat tests

assert("Task.stat returns hash") do
  stat = Task.stat
  assert_kind_of Hash, stat
end

assert("Task.stat includes tick") do
  stat = Task.stat
  assert_true stat.has_key?(:tick)
  assert_kind_of Integer, stat[:tick]
end

assert("Task.stat includes wakeup_tick") do
  stat = Task.stat
  assert_true stat.has_key?(:wakeup_tick)
  assert_kind_of Integer, stat[:wakeup_tick]
end

assert("Task.stat includes queue counts") do
  stat = Task.stat
  [:ready, :waiting, :suspended, :dormant].each do |queue|
    assert_true stat.has_key?(queue), "Missing queue: #{queue}"
    assert_kind_of Hash, stat[queue]
    assert_true stat[queue].has_key?(:count)
    assert_kind_of Integer, stat[queue][:count]
    assert_true stat[queue].has_key?(:tasks)
    assert_kind_of Array, stat[queue][:tasks]
  end
end

assert("Task.stat tracks task counts") do
  stat_before = Task.stat
  ready_before = stat_before[:ready][:count]

  task1 = Task.new { sleep 0 }
  task2 = Task.new { sleep 0 }

  stat_after = Task.stat
  ready_after = stat_after[:ready][:count]

  assert_equal ready_before + 2, ready_after
end

# Priority tests

assert("Task.new accepts different priorities") do
  low = Task.new(priority: 200) { }
  high = Task.new(priority: 50) { }
  med = Task.new(priority: 128) { }

  assert_equal 200, low.priority
  assert_equal 50, high.priority
  assert_equal 128, med.priority
end

# Name handling

assert("Task with string name") do
  task = Task.new(name: "string_name") { }
  assert_equal "string_name", task.name
end

assert("Task without name returns (noname)") do
  task = Task.new { }
  assert_equal "(noname)", task.name
end

class TaskGetClosingName
  def initialize(task)
    @task = task
  end

  def ==(other)
    @task.close
    true
  end
end

assert("Task.get does not call a name's == while walking the queues") do
  task = Task.new(name: "task_get_target") { }
  task.name = TaskGetClosingName.new(task)
  assert_nil Task.get("task_get_other")
  assert_equal :READY, task.status
  task.close
  found = Task.new(name: "task_get_found") { }
  assert_same found, Task.get("task_get_found")
  found.close
end

# Edge cases

assert("Task.new with block doesn't execute immediately") do
  executed = false
  task = Task.new { executed = true }
  # Block should not execute until scheduler runs
  assert_false executed
end

assert("Task.run inside Task.run is a noop") do
  assert_nothing_raised do
    Task.new { Task.run }
    Task.run
  end
end

assert("Task#value returns exception object for unhandled task errors") do
  child = nil

  Task.new do
    child = Task.new { raise "boom" }
  end

  Task.run

  result = child.value
  assert_kind_of RuntimeError, result
  assert_equal "boom", result.message
end

assert("Task#terminate on self triggers context switch to next task") do
  order = []

  Task.new(priority: 50) do
    order << :a_start
    Task.current.terminate  # self-terminate - must switch away
    order << :a_zombie      # should never execute
  end

  Task.new(priority: 100) do
    order << :b_runs
  end

  Task.run

  assert_equal [:a_start, :b_runs], order
  assert_false order.include?(:a_zombie)
end

assert("Task#terminate on self in a block that C code called") do
  zombie = 0
  pr = nil
  Task.new do
    n = 7
    begin
      [2, 1, 3].sort { pr = -> { n += 1 }; Task.current.terminate }
      zombie += 1
    rescue ArgumentError
      zombie += 1
    end
  end
  # Hash#[] is an instruction, not a call: the task ends at the next call
  Task.new { h = Hash.new { Task.current.terminate; 5 }; h[1]; h.size; zombie += 1 }
  Task.new { (0..1000).to_a.sort! { |a, b| Task.current.terminate; b <=> a }; zombie += 1 }
  Task.run
  assert_equal 0, zombie
  # the locals of the frames it left outlive them
  assert_equal [8, 9], [pr.call, pr.call]
end

assert("sleep() no-arg suspends the calling task, not another") do
  order = []

  # high-priority task (runs first) - calls sleep() to suspend itself
  high = Task.new(priority: 50) do
    order << :high_start
    sleep                 # should suspend THIS task, not low
    order << :high_resume
  end

  # low-priority task - should keep running after high suspends
  low = Task.new(priority: 200) do
    order << :low_runs
    high.resume           # wake high back up
  end

  Task.run

  assert_equal [:high_start, :low_runs, :high_resume], order
end

assert("join inside a block called from C fails instead of running on") do
  # A C caller cannot be switched away from. join used to park the task,
  # set the switch flag and return at once, so the statement after join
  # ran before the target had ended.
  target = Task.new(priority: 200) { :target }
  err = nil
  Task.new(priority: 50) do
    begin
      TaskTest.yield_from_c { target.join }
    rescue => e
      err = e
    end
  end
  Task.run
  assert_kind_of RuntimeError, err
  assert_equal "can't join across C function boundary", err.message
  assert_equal :target, target.value
end

assert("join of a finished task inside a block called from C returns its value") do
  target = Task.new { :done }
  Task.run
  got = nil
  Task.new { got = TaskTest.yield_from_c { target.join } }
  Task.run
  assert_equal :done, got
end

assert("join inside a synchronously executed proc fails instead of stalling") do
  target = Task.new { :never_joined }
  assert_kind_of RuntimeError, TaskTest.run_sync { target.join }
  Task.run
  assert_equal :never_joined, target.value
end

assert("exception raised from C after blocking past the timeslice is rescuable") do
  # TaskTest.block_then_raise busy-blocks longer than a timeslice before
  # raising, so task.switching is pending when the exception dispatches.
  # A pending switch must not preempt the catch-handler dispatch: honoring
  # it between catch_handler_find and OP_EXCEPT swallowed the exception
  # into the task result, and the rescue below saw nothing.
  result = nil

  Task.new do
    result =
      begin
        TaskTest.block_then_raise(50)
        :not_raised
      rescue RuntimeError => e
        "caught #{e.message}"
      end
  end

  Task.run

  assert_equal "caught raised after blocking", result
end

# A fiber is a point a task cannot be switched away from: Fiber#resume runs
# it under a nested mrb_vm_exec, and the scheduler resumes a task at the
# task's own context. A switch honored inside the fiber returned early from
# that exec, so resume answered nil and the task died without a trace.
# TaskTest.block(50) outlasts the timeslice, so a switch is pending after it.

assert("a fiber body that outlives the timeslice runs to its end") do
  skip unless Object.const_defined?(:Fiber)
  result = nil
  Task.new do
    result = Fiber.new { TaskTest.block(50); :done }.resume
  end
  Task.run
  assert_equal :done, result
end

assert("a fiber resumed with a switch pending runs to its end") do
  skip unless Object.const_defined?(:Fiber)
  result = nil
  Task.new do
    TaskTest.block(50)
    result = Fiber.new { :done }.resume
  end
  Task.run
  assert_equal :done, result
end

assert("a fiber resumed under a C frame with a switch pending runs to its end") do
  skip unless Object.const_defined?(:Fiber)
  result = nil
  Task.new do
    TaskTest.block(50)
    result = TaskTest.yield_from_c { Fiber.new { :done }.resume }
  end
  Task.run
  assert_equal :done, result
end

assert("Fiber.yield and a second resume across pending switches") do
  skip unless Object.const_defined?(:Fiber)
  seen = []
  Task.new do
    f = Fiber.new { Fiber.yield :first; TaskTest.block(50); :second }
    seen << f.resume
    TaskTest.block(50)
    seen << f.resume
    seen << f.alive?
  end
  Task.run
  assert_equal [:first, :second, false], seen
end

assert("a switch pending inside a fiber is honored once the fiber returns") do
  skip unless Object.const_defined?(:Fiber)
  skip "a slice ends on a count of reductions under MRB_USE_REDUCTION" if TaskTest.respond_to?(:reduction_budget)
  order = []
  Task.new do
    Fiber.new { TaskTest.block(50) }.resume
    order << :first_task
  end
  Task.new { order << :second_task }
  Task.run
  assert_equal [:second_task, :first_task], order
end

assert("sleep in a task does not end early") do
  # part of the tick the sleep starts in has passed already, so as many ticks
  # as fit in the time are not enough. A tick that comes late can hide that.
  ticks = []
  Task.new do
    10.times do
      start = Task.tick
      sleep_ms 8
      ticks << Task.tick - start
    end
  end
  Task.run
  assert_operator ticks.min, :>, 8
end

assert("sleep inside a fiber parks the task and lets the others run") do
  skip unless Object.const_defined?(:Fiber)
  order = []
  Task.new do
    order << Fiber.new { usleep(20_000); order << :woke; :slept }.resume
  end
  Task.new { order << :other }
  Task.run
  assert_equal [:other, :woke, :slept], order
end

assert("Task.current inside a fiber resumed outside any task is the main task") do
  skip unless Object.const_defined?(:Fiber)
  assert_equal Task.current, Fiber.new { Task.current }.resume
end

assert("Task.current and Task.pass inside a fiber") do
  skip unless Object.const_defined?(:Fiber)
  current = nil
  order = []
  task = Task.new do
    order << Fiber.new do
      current = Task.current
      Task.pass
      order << :passed
      :returned
    end.resume
  end
  Task.new { order << :other }
  Task.run
  assert_equal task, current
  assert_equal [:other, :passed, :returned], order
end

# Resuming a fiber writes RESUMED, then RUNNING, over the CREATED status of
# the task's own context. The end of the task body was told from the end of
# a fiber body by that status, so it went to fiber_terminate(), which freed
# the task's stacks; a task run again on its context (as picoruby-sandbox
# runs each irb line) then stopped without running its new body.
assert("a task that resumed a fiber runs a new body after reset_context") do
  skip unless Object.const_defined?(:Fiber)
  t = Task.new { Fiber.new { :fiber }.resume }
  Task.run
  assert_equal :fiber, t.value
  TaskTest.rerun(t) { :second }
  Task.run
  assert_equal :second, t.value
  # a fiber left suspended is abandoned by the reset, not resumed
  TaskTest.rerun(t) { f = Fiber.new { Fiber.yield 1; 2 }; f.resume }
  Task.run
  assert_equal 1, t.value
  TaskTest.rerun(t) { :fourth }
  Task.run
  assert_equal :fourth, t.value
end

assert("a task terminated in a rescue clause runs a new body with $! unset") do
  t = Task.new { begin; raise "first"; rescue; Task.current.terminate; end }
  Task.run
  TaskTest.rerun(t) { $!.inspect }
  Task.run
  assert_equal "nil", t.value
end

assert("exception raised from C after blocking is not leaked into Task#value") do
  child = nil

  Task.new do
    child = Task.new do
      begin
        TaskTest.block_then_raise(50)
      rescue RuntimeError
        :rescued
      end
    end
  end

  Task.run

  assert_equal :rescued, child.value
end

# Scheduler hook tests (mrb_task_set_scheduler_hook)

assert("scheduler hook fires at every scheduler entry") do
  TaskTest.install_probe_hook(0)
  c0 = TaskTest.probe_count(0)
  Task.pass            # entry: task_run_one_iteration (root-context Task.pass)
  c1 = TaskTest.probe_count(0)
  TaskTest.run_once    # entry: mrb_task_run_once
  c2 = TaskTest.probe_count(0)
  Task.new(name: "hook_noop") { }
  Task.run             # entry: task_run_body loop
  c3 = TaskTest.probe_count(0)
  TaskTest.clear_hook
  assert_true c0 + 1 <= c1
  assert_true c1 + 1 <= c2
  assert_true c2 + 1 <= c3
end

assert("scheduler hook wakes a queue-blocked task in the same iteration") do
  q = Task::Queue.new
  ran = []
  t = Task.new(name: "hook_waker") do
    ran << q.pop
  end
  Task.pass  # runs the task until it parks inside q.pop
  TaskTest.install_wake_hook(q)
  # The hook fires before the ready-queue read, so the push it makes must
  # wake the task and get it selected within this single Task.pass. If the
  # hook ran after the read, a second pass would be needed.
  Task.pass
  TaskTest.clear_hook
  assert_equal [42], ran
end

assert("setting a new scheduler hook replaces the previous one") do
  TaskTest.install_probe_hook(0)
  Task.pass
  a_after_first = TaskTest.probe_count(0)
  TaskTest.install_probe_hook(1)
  Task.pass
  TaskTest.clear_hook
  assert_equal a_after_first, TaskTest.probe_count(0)
  assert_true 1 <= TaskTest.probe_count(1)
end

assert("scheduler hook cleared with NULL stops firing") do
  TaskTest.install_probe_hook(0)
  Task.pass
  fired = TaskTest.probe_count(0)
  TaskTest.clear_hook
  Task.pass
  Task.pass
  assert_true 1 <= fired
  assert_equal fired, TaskTest.probe_count(0)
end

# Trace hook tests (mrb_task_set_trace_hook, MRB_USE_TASK_TRACE builds only)

assert("trace hook records the switches of two tasks joined by join") do
  skip "requires MRB_USE_TASK_TRACE" unless TaskTest.respond_to?(:trace_start)
  TaskTest.trace_start
  a = Task.new(name: "trace_a") { Task.pass; :a }
  b = Task.new(name: "trace_b") { a.join; :b }
  Task.run
  TaskTest.trace_stop
  assert_equal [
    [0, :create,     :ready,   :none],
    [1, :create,     :ready,   :none],
    [0, :switch_in,  :running, :none],
    [0, :switch_out, :ready,   :none],  # Task.pass
    [1, :switch_in,  :running, :none],
    [1, :switch_out, :waiting, :join],
    [0, :switch_in,  :running, :none],
    [0, :switch_out, :dormant, :none],  # finished
    [1, :state,      :ready,   :none],  # woken by the join target
    [1, :switch_in,  :running, :none],
    [1, :switch_out, :dormant, :none],
  ], TaskTest.trace_log([a, b])
end

assert("trace hook records a queue wakeup made by another task") do
  skip "requires MRB_USE_TASK_TRACE" unless TaskTest.respond_to?(:trace_start)
  q = Task::Queue.new
  TaskTest.trace_start
  c = Task.new(name: "trace_c") { q.pop }
  d = Task.new(name: "trace_d") { q.push 1 }
  Task.run
  TaskTest.trace_stop
  assert_equal [
    [0, :create,     :ready,   :none],
    [1, :create,     :ready,   :none],
    [0, :switch_in,  :running, :none],
    [0, :switch_out, :waiting, :queue],
    [1, :switch_in,  :running, :none],
    [0, :state,      :ready,   :none],  # woken by q.push, reported from d
    [1, :switch_out, :ready,   :none],  # the push hands the CPU over
    [0, :switch_in,  :running, :none],
    [0, :switch_out, :dormant, :none],
    [1, :switch_in,  :running, :none],
    [1, :switch_out, :dormant, :none],
  ], TaskTest.trace_log([c, d])
end

assert("trace hook reports suspend, resume and terminate as state changes") do
  skip "requires MRB_USE_TASK_TRACE" unless TaskTest.respond_to?(:trace_start)
  q = Task::Queue.new
  TaskTest.trace_start
  e = Task.new(name: "trace_e") { q.pop }
  f = Task.new(name: "trace_f") { q.pop }
  Task.pass  # e parks in q.pop
  Task.pass  # f parks in q.pop
  e.suspend
  e.resume
  f.terminate
  q.push 1
  Task.run
  TaskTest.trace_stop
  assert_equal [
    [0, :create,     :ready,     :none],
    [1, :create,     :ready,     :none],
    [0, :switch_in,  :running,   :none],
    [0, :switch_out, :waiting,   :queue],
    [1, :switch_in,  :running,   :none],
    [1, :switch_out, :waiting,   :queue],
    [0, :state,      :suspended, :queue],
    [0, :state,      :waiting,   :queue],
    [1, :state,      :dormant,   :queue],
    [0, :state,      :ready,     :none],   # woken by q.push from the root
    [0, :switch_in,  :running,   :none],
    [0, :switch_out, :dormant,   :none],
  ], TaskTest.trace_log([e, f])
end

assert("trace hook cleared with NULL stops recording") do
  skip "requires MRB_USE_TASK_TRACE" unless TaskTest.respond_to?(:trace_start)
  TaskTest.trace_start
  TaskTest.trace_stop
  Task.new(name: "trace_untraced") { Task.pass }
  Task.run
  assert_equal 0, TaskTest.trace_count
end

# Envs on a task stack must be detached before the stack is freed

assert("closure escaping a closed task survives GC") do
  t = Task.new(name: "escaper") do
    a1 = 1; a2 = 2; a3 = 3; a4 = 4; a5 = 5; a6 = 6
    $task_escaped_proc = -> { a1 + a2 + a3 + a4 + a5 + a6 }
    Task.current.suspend
  end
  Task.pass
  assert_equal 21, $task_escaped_proc.call
  t.terminate
  t.close                 # frees the task's stack
  GC.start                # marks the escaped env; must not read freed memory
  junk = []
  i = 0
  while i < 200
    junk << "x" * 64      # reuse the freed stack region
    i += 1
  end
  GC.start
  assert_equal 21, $task_escaped_proc.call
  $task_escaped_proc = nil
end

assert("closure escaping a task whose context is reinitialized survives GC") do
  t = Task.new(name: "reinit") do
    b1 = 7; b2 = 8; b3 = 9
    $task_escaped_proc2 = -> { b1 + b2 + b3 }
    Task.current.suspend
  end
  Task.pass
  assert_equal 24, $task_escaped_proc2.call
  t.terminate
  # Reuse the task's context for another proc: the old stack is freed
  # inside mrb_task_init_context, with the escaped env still pointing at it.
  TaskTest.reinit_context(t) { 0 }
  GC.start
  junk = []
  i = 0
  while i < 200
    junk << "y" * 48
    i += 1
  end
  GC.start
  assert_equal 24, $task_escaped_proc2.call
  $task_escaped_proc2 = nil
  t.close
end

assert("closure escaping a synchronously executed proc survives GC") do
  result = TaskTest.run_sync do
    c1 = 10; c2 = 20
    $task_escaped_proc3 = -> { c1 + c2 }
    "sync-result"
  end
  # The teardown frees the temporary task's stack; both the returned
  # object and the escaped env must survive it.
  assert_equal "sync-result", result
  GC.start
  junk = []
  i = 0
  while i < 200
    junk << "z" * 48
    i += 1
  end
  GC.start
  assert_equal 30, $task_escaped_proc3.call
  assert_equal "sync-result", result
  $task_escaped_proc3 = nil
end

assert("an exception in a synchronously executed proc comes back as its value") do
  # Unhandled exceptions are returned, not raised, so that the temporary
  # task is always torn down: a longjmp past mrb_execute_proc_synchronously()
  # used to leave that task queued with a freed stack and mrb->c pointing at
  # it, which corrupted every later call on the root context.
  result = TaskTest.run_sync { raise ArgumentError, "sync boom" }
  assert_kind_of ArgumentError, result
  assert_equal "sync boom", result.message
  assert_equal :ok, TaskTest.run_sync { :ok }
end

assert("sleep inside a synchronously executed proc fails instead of stalling") do
  # The temporary task of mrb_execute_proc_synchronously() has no scheduler
  # to hand the CPU to. Parking it in sleep used to leave the caller's loop
  # re-entering mrb_vm_exec() forever, since the VM returns at once while a
  # task switch is pending.
  assert_kind_of RuntimeError, TaskTest.run_sync { sleep_ms 1 }
  assert_kind_of RuntimeError, TaskTest.run_sync { sleep }
  assert_equal :ok, TaskTest.run_sync { :ok }
end

assert("a pending task switch does not stall a synchronous execution") do
  # Waking a queue waiter from the root context (what a host's event
  # callback does) leaves task.switching set until the scheduler runs
  # again. A synchronous execution entered in that window used to return
  # from mrb_vm_exec() before its first instruction, forever.
  q = Task::Queue.new
  got = []
  Task.new { got << q.pop }
  TaskTest.run_once
  q.push(7)
  assert_equal :ok, TaskTest.run_sync { :ok }
  Task.run
  assert_equal [7], got
end

assert("a block run by instance_eval on an immediate does not end the task") do
  # The block's frame has no target class (an Integer, a Float and a Symbol
  # have no singleton class). Returning from it used to leave mrb_vm_exec()
  # as if the task had switched contexts: the task ended early, and a
  # later slice resumed it on a frame already gone.
  recvs = [1, :sym]
  recvs << 1.5 if Object.const_defined?(:Float)
  got = []
  recvs.each do |recv|
    Task.new do
      r = recv.instance_eval { 7 }
      got << [recv, r]
      r = recv.instance_eval { Task.pass; 8 }
      got << [recv, r]
    end
  end
  Task.run
  assert_equal recvs.size * 2, got.size
  recvs.each do |recv|
    assert_include got, [recv, 7]
    assert_include got, [recv, 8]
  end

  assert_equal [7, :after], TaskTest.run_sync { [1.instance_eval { 7 }, :after] }
end

assert("def in instance_eval on an immediate still raises in a task") do
  err = nil
  Task.new do
    begin
      1.instance_eval { def u2_never_defined; end }
    rescue TypeError => e
      err = e
    end
  end
  Task.run
  assert_kind_of TypeError, err
  assert_false Integer.method_defined?(:u2_never_defined)
end

# Fiber.current gives a task's own context a Fiber object. That context is part
# of the mrb_task, so the object must neither free it nor outlive it unawares.
assert("Fiber.current in a task") do
  skip unless Object.const_defined?(:Fiber)
  fib = nil
  same = nil
  alive = nil
  Task.new do
    fib = Fiber.current
    same = fib == Fiber.current
    alive = fib.alive?
  end
  Task.run
  assert_kind_of Fiber, fib
  assert_true same
  assert_true alive
  assert_false fib.alive?
  assert_raise(FiberError) { fib.resume }
end

assert("a Fiber from Fiber.current outlives its closed task") do
  skip unless Object.const_defined?(:Fiber)
  fib = nil
  task = Task.new { fib = Fiber.current }
  Task.run
  task.close
  GC.start
  assert_false fib.alive?
  assert_raise(FiberError) { fib.resume }
  assert_raise(FiberError) { fib.transfer }
  assert_kind_of String, fib.inspect
  assert_raise(RuntimeError) { fib.__send__(:initialize) {} }
end

assert("a Fiber from Fiber.current outlives a synchronous execution") do
  skip unless Object.const_defined?(:Fiber)
  fib = TaskTest.run_sync { Fiber.current }
  GC.start
  assert_kind_of Fiber, fib
  assert_false fib.alive?
end

assert("a fiber transfers back to Fiber.current of its own task") do
  skip unless Object.const_defined?(:Fiber)
  got = nil
  Task.new do
    task_fiber = Fiber.current
    got = Fiber.new { task_fiber.transfer(:back) }.transfer
  end
  Task.run
  assert_equal :back, got
end

assert("a fiber that was transferred to ends in its task") do
  skip unless Object.const_defined?(:Fiber)
  ary = []
  task = Task.new do
    back = Fiber.current
    f = Fiber.new { ary << 1; back.transfer; ary << 3; :f }
    f.transfer
    ary << 2
    ary << f.transfer
    ary << (Fiber.new { raise "foo" }.transfer rescue $!.message)
    :task
  end
  Task.run
  assert_equal [1, 2, 3, :f, "foo"], ary
  assert_equal :task, task.value
end

assert("Fiber.yield in a task outside of a fiber") do
  skip unless Object.const_defined?(:Fiber)
  after = nil
  task = Task.new do
    begin
      Fiber.yield 1
    rescue FiberError => e
      after = e.class
    end
    :done
  end
  Task.run
  assert_equal FiberError, after
  assert_equal :done, task.value
end

assert("a task cannot switch to Fiber.current of another task") do
  skip unless Object.const_defined?(:Fiber)
  fib = nil
  done = false
  errs = []
  Task.new do
    fib = Fiber.current
    Task.pass until done
  end
  Task.new do
    Task.pass until fib
    begin
      fib.resume
    rescue FiberError => e
      errs << e
    end
    begin
      fib.transfer
    rescue FiberError => e
      errs << e
    end
    done = true
  end
  Task.run
  assert_equal 2, errs.size
end

assert("a task cannot resume Fiber.current of the root context") do
  skip unless Object.const_defined?(:Fiber)
  root = Fiber.current
  err = nil
  Task.new do
    begin
      root.resume
    rescue FiberError => e
      err = e
    end
  end
  Task.run
  assert_kind_of FiberError, err
end

# The svars array goes with the context; LeakSanitizer catches one left behind.
assert("a task frees its special variables") do
  closed = Task.new { TaskTest.set_svar }
  Task.new { TaskTest.set_svar }  # freed with the heap
  Task.run
  closed.close
  assert_nil TaskTest.run_sync { TaskTest.set_svar }
end

# Fiber.current gives a task's own context a Fiber object without making the
# task a fiber: it stays preemptible, and its cooperative calls still park it.
assert("a task that asked for Fiber.current is still preempted") do
  skip unless Object.const_defined?(:Fiber)
  skip "a slice ends on a count of reductions under MRB_USE_REDUCTION" if TaskTest.respond_to?(:reduction_budget)
  order = []
  Task.new do
    Fiber.current
    TaskTest.block(50)
    order << :first_task
  end
  Task.new { order << :second_task }
  Task.run
  assert_equal [:second_task, :first_task], order
end

assert("Task.current and Task.pass after Fiber.current in a task") do
  skip unless Object.const_defined?(:Fiber)
  current = nil
  passed = false
  task = Task.new do
    Fiber.current
    current = Task.current
    Task.pass
    passed = true
  end
  Task.run
  assert_equal task, current
  assert_true passed
end

assert("Task.current after Fiber.current on the root context") do
  skip unless Object.const_defined?(:Fiber)
  main = Task.current
  Fiber.current
  assert_equal main, Task.current
end

assert("Task#join and Queue#pop inside a fiber") do
  skip unless Object.const_defined?(:Fiber)
  order = []
  q = Task::Queue.new
  worker = Task.new { usleep(10_000); order << :worker; q.push(:item) }
  Task.new do
    order << Fiber.new do
      worker.join
      q.pop
    end.resume
  end
  Task.run
  assert_equal [:worker, :item], order
end

assert("a task parked in nested fibers comes back through them") do
  skip unless Object.const_defined?(:Fiber)
  order = []
  Task.new do
    outer = Fiber.new do
      inner = Fiber.new do
        usleep(10_000)
        Fiber.yield :yielded
        :inner_done
      end
      order << inner.resume
      Task.pass
      order << inner.resume
      :outer_done
    end
    order << outer.resume
  end
  Task.new { order << :other }
  Task.run
  assert_equal [:other, :yielded, :inner_done, :outer_done], order
end

assert("an exception raised after a fiber was parked reaches its resumer") do
  skip unless Object.const_defined?(:Fiber)
  err = nil
  Task.new do
    begin
      Fiber.new { Task.pass; raise "after park" }.resume
    rescue => e
      err = e.message
    end
  end
  Task.new {}
  Task.run
  assert_equal "after park", err
end

assert("what a parked fiber holds survives a GC") do
  skip unless Object.const_defined?(:Fiber)
  got = nil
  Task.new do
    got = Fiber.new do
      s = "kept" * 10
      usleep(10_000)
      s
    end.resume
  end
  Task.new do
    100.times { "garbage" * 10 }
    GC.start
  end
  Task.run
  assert_equal "kept" * 10, got
end

assert("a fiber left parked by a closed task is over") do
  skip unless Object.const_defined?(:Fiber)
  fib = nil
  pr = nil
  task = Task.new do
    fib = Fiber.new do
      v = 42
      pr = lambda { v }
      Task.pass while true
    end
    fib.resume
  end
  Task.new do
    Task.pass until pr
    task.terminate
  end
  Task.run
  task.close
  GC.start
  assert_false fib.alive?
  assert_raise(FiberError) { fib.resume }
  assert_equal 42, pr.call
end

assert("a task that terminates itself inside a fiber stops") do
  skip unless Object.const_defined?(:Fiber)
  fib = nil
  after = false
  task = Task.new do
    fib = Fiber.new { Task.current.terminate; Task.pass; after = true }
    fib.resume
    after = true
  end
  Task.run
  task.close
  GC.start
  assert_false after
  assert_false fib.alive?
end

assert("a fiber under a C frame or entered by transfer stays unswitchable") do
  skip unless Object.const_defined?(:Fiber)
  order = []
  raised = []
  Task.new do
    TaskTest.yield_from_c do
      Fiber.new do
        usleep(10_000)
        order << :c_frame_slept
        begin
          Task.pass
        rescue RuntimeError => e
          raised << e.class
        end
      end.resume
    end
    back = Fiber.current
    Fiber.new do
      begin
        Task.pass
      rescue RuntimeError => e
        raised << e.class
      end
      back.transfer
    end.transfer
  end
  Task.new { order << :other }
  Task.run
  assert_equal [:c_frame_slept, :other], order
  assert_equal [RuntimeError, RuntimeError], raised
end

# The symbol GC walks objects and the running context. A waiting task's
# stack, and the name and value a task keeps in C, are reached by neither.
assert("symbol GC keeps the symbols a task holds") do
  stress
  q = Task::Queue.new
  local = nil
  waiter = Task.new { v = "gc-task-local-#{1}".to_sym; q.pop; local = v.to_s }
  named = Task.new { "gc-task-value-#{1}".to_sym }
  named.name = "gc-task-name-#{1}".to_sym
  Task.new do
    6000.times { |i| "gc-filler-task-#{i}".to_sym }
    GC.start
    q.push 1
  end
  Task.run
  assert_equal "gc-task-local-1", local
  assert_equal "gc-task-name-1", named.name.to_s
  assert_equal "gc-task-value-1", named.value.to_s

  main = Task.current
  saved = main.name
  begin
    main.name = "gc-task-main-name-#{1}".to_sym
    6000.times { |i| "gc-filler-task-main-#{i}".to_sym }
    GC.start
    assert_equal "gc-task-main-name-1", main.name.to_s
  ensure
    main.name = saved
  end
end

# A blocking call asks to be switched away from, and the task must stop before
# its next instruction however the call was reached.
class TaskTestNap
  def nap; usleep(1000); end
end
class TaskTestSuperNap < TaskTestNap
  def nap; super; end
end
class TaskTestMissingNap
  def method_missing(name, *args); usleep(1000); end
end
def tasktest_yield; yield; end

{
  "a plain call"      => -> { usleep(1000) },
  "send"              => -> { send(:usleep, 1000) },
  "__send__"          => -> { __send__(:usleep, 1000) },
  "super"             => -> { TaskTestSuperNap.new.nap },
  "a lambda"          => -> { -> { usleep(1000) }.call },
  "a proc"            => -> { Proc.new { usleep(1000) }.call },
  "yield"             => -> { tasktest_yield { usleep(1000) } },
  "a block of times"  => -> { 1.times { usleep(1000) } },
  "method_missing"    => -> { TaskTestMissingNap.new.anything },
  "Task.pass"         => -> { Task.pass },
  "Task.pass by send" => -> { Task.send(:pass) },
}.each do |how, nap|
  assert("a task that blocks through #{how} stops there") do
    order = []
    Task.new { order << :before; nap.call; order << :after }
    Task.new { order << :other }
    Task.run
    assert_equal [:before, :other, :after], order
  end
end

# A proc that is a C function parks the task with no method call around it.
def tasktest_yield_task; yield Task.current; end

{
  "Proc#call" => ->(park) { park.call(Task.current) },
  "yield"     => ->(park) { tasktest_yield_task(&park) },
}.each do |how, nap|
  assert("a task parked by a C function proc through #{how} stops there") do
    order = []
    park = TaskTest.suspending_proc
    parked = Task.new { order << :before; nap.call(park); order << :after }
    Task.new { order << :other; parked.resume }
    Task.run
    assert_equal [:before, :other, :after], order
  end
end

# MRB_USE_REDUCTION builds only: a slice is a count of sends and taken jumps.
# The loops below take their bound from a local, so that nothing in them
# returns from a C function and each test meets one kind of stop only.
assert("a slice of reductions ends at the same place every time") do
  skip "requires MRB_USE_REDUCTION" unless TaskTest.respond_to?(:reduction_budget)
  n = TaskTest.reduction_budget * 4
  run = -> {
    last = nil
    switches = [nil] * 64
    count = 0
    2.times do |me|
      Task.new do
        i = 0
        while i < n
          if last != me
            switches[count] = i
            count += 1
            last = me
          end
          i += 1
        end
      end
    end
    Task.run
    [count, switches]
  }
  first = run.call
  assert_true first[0] > 4
  assert_equal first, run.call
end

assert("a task spinning inside a fiber gives way when its slice ends") do
  skip "requires MRB_USE_REDUCTION" unless TaskTest.respond_to?(:reduction_budget)
  skip unless Object.const_defined?(:Fiber)
  n = TaskTest.reduction_budget * 4
  first_done = false
  seen = nil
  Task.new do
    Fiber.new { i = 0; i += 1 while i < n }.resume
    first_done = true
  end
  Task.new { seen = first_done }
  Task.run
  assert_false seen
end

assert("a task that asked for Fiber.current gives way when its slice ends") do
  skip "requires MRB_USE_REDUCTION" unless TaskTest.respond_to?(:reduction_budget)
  skip unless Object.const_defined?(:Fiber)
  n = TaskTest.reduction_budget * 4
  first_done = false
  seen = nil
  Task.new do
    Fiber.current
    i = 0
    i += 1 while i < n
    first_done = true
  end
  Task.new { seen = first_done }
  Task.run
  assert_false seen
end

# Calls and nothing else: no jump is taken and no C function returns, so the
# task can only stop where it enters a method.
class TaskTestDive
  def initialize(below); @below = below; end
  def go; @below.go; end
end
class TaskTestDiveEnd
  def go; end
end
def tasktest_dive10(d)
  d.go; d.go; d.go; d.go; d.go; d.go; d.go; d.go; d.go; d.go
end
def tasktest_dive100(d)
  tasktest_dive10(d); tasktest_dive10(d); tasktest_dive10(d); tasktest_dive10(d); tasktest_dive10(d)
  tasktest_dive10(d); tasktest_dive10(d); tasktest_dive10(d); tasktest_dive10(d); tasktest_dive10(d)
end

assert("a task that only calls methods gives way when its slice ends") do
  skip "requires MRB_USE_REDUCTION" unless TaskTest.respond_to?(:reduction_budget)
  dive = TaskTestDiveEnd.new
  i = 0
  while i < 40
    dive = TaskTestDive.new(dive)
    i += 1
  end
  skip "the slice is longer than this test dives" if TaskTest.reduction_budget > 8000
  first_done = false
  seen = nil
  Task.new do
    tasktest_dive100(dive); tasktest_dive100(dive); tasktest_dive100(dive)
    first_done = true
  end
  Task.new { seen = first_done }
  Task.run
  assert_false seen
end

# Task#raise

# A task that runs the block under a rescue and an ensure, recording which
# of them the exception reached
def task_raise_target(log, name, &blk)
  Task.new do
    begin
      blk.call
      log << [name, :done]
    rescue ArgumentError => e
      log << [name, :rescue, e.message]
    ensure
      log << [name, :ensure]
    end
    log << [name, :after]
  end
end

assert("Task#raise reaches a task where it waits") do
  log = []
  q = Task::Queue.new
  other = Task.new { sleep 100 }
  targets = {
    sleep:   task_raise_target(log, :sleep)   { sleep 100 },
    pop:     task_raise_target(log, :pop)     { q.pop },
    suspend: task_raise_target(log, :suspend) { sleep },
    join:    task_raise_target(log, :join)    { other.join },
    fiber:   task_raise_target(log, :fiber)   { Fiber.new { sleep 100 }.resume },
  }
  Task.new do
    Task.pass                       # every target reaches its wait
    targets.each_value { |t| t.raise(ArgumentError, "stop") }
    other.terminate
  end
  Task.run
  targets.each_key do |name|
    assert_equal [[name, :rescue, "stop"], [name, :ensure], [name, :after]],
                 log.select { |entry| entry[0] == name }
  end
  assert_equal 0, q.num_waiting
end

assert("Task#raise reaches a task that only computes") do
  log = []
  t = task_raise_target(log, :spin) { i = 0; i += 1 while true }
  Task.new { sleep_ms 20; t.raise(ArgumentError, "stop") }
  Task.run
  assert_equal [[:spin, :rescue, "stop"], [:spin, :ensure], [:spin, :after]], log
end

assert("Task#raise unrescued ends the task with the exception") do
  ran = false
  t = Task.new { ran = true }
  assert_same t, t.raise(RangeError, "early")   # before its first slice
  u = Task.new { sleep 100 }
  Task.new { Task.pass; u.raise }
  Task.run
  assert_false ran
  assert_equal :DORMANT, t.status
  assert_kind_of RangeError, t.value
  assert_kind_of RuntimeError, u.value
  assert_equal "unhandled exception", u.value.message
end

assert("Task#raise on the current task and on a finished one") do
  seen = nil
  t = Task.new do
    begin
      Task.current.raise(TypeError, "self")
    rescue TypeError => e
      seen = e.message
    end
  end
  Task.run
  assert_equal "self", seen
  assert_nil t.raise(TypeError, "late")
  assert_raise(TypeError) { Task.new { }.raise(1) }
end

assert("Task.__raise_mode on blocking holds a Task#raise until the task waits") do
  log = []
  t = Task.new do
    Task.__raise_mode = 1
    begin
      Task.pass                     # the raise is made meanwhile
      log << :passed
      sleep_ms 1                    # and taken here
      log << :slept
    rescue ArgumentError
      log << :rescued
    end
  end
  Task.new { t.raise(ArgumentError) }
  Task.run
  assert_equal [:passed, :rescued], log
end

assert("Task.__raise_mode on blocking lets a Task#raise wake a waiting task") do
  log = []
  q = Task::Queue.new
  t = Task.new do
    Task.__raise_mode = 1
    begin
      q.pop
    rescue ArgumentError
      log << :rescued
    end
  end
  Task.new { Task.pass; t.raise(ArgumentError) }
  Task.run
  assert_equal [:rescued], log
  assert_equal 0, q.num_waiting
end

assert("Task.__raise_mode never holds a Task#raise past a wait") do
  log = []
  q = Task::Queue.new
  t = Task.new do
    Task.__raise_mode = 2
    begin
      q.pop                         # not woken by the raise
      log << :popped
      sleep_ms 1
      log << :slept
      Task.__raise_mode = 0         # taken at the next switch
      i = 0
      i += 1 while true
    rescue ArgumentError
      log << :rescued
    end
  end
  Task.new { Task.pass; t.raise(ArgumentError); Task.pass; q.push(1) }
  Task.run
  assert_equal [:popped, :slept, :rescued], log
end

assert("Task#raise on the current task held by its raise mode") do
  log = []
  Task.new do
    Task.__raise_mode = 1
    begin
      Task.current.raise(ArgumentError)
      log << :held
      sleep_ms 1
    rescue ArgumentError
      log << :rescued
    end
  end
  Task.run
  assert_equal [:held, :rescued], log
end

assert("Task.__raise_mode on the root context and its range") do
  assert_nil Task.__raise_mode
  assert_raise(ArgumentError) { Task.__raise_mode = 3 }
  mode = nil
  Task.new { mode = Task.__raise_mode }
  Task.run
  assert_equal 0, mode
end

assert("Task#raise on a task the exception's #initialize closes") do
  # the raise kept the task it fetched before making the exception, and
  # wrote to it after #initialize had freed it
  victim = nil
  killer = Class.new(StandardError) do
    define_method(:initialize) do |msg = nil|
      v = victim
      if v
        victim = nil
        v.close
      end
      super(msg)
    end
  end
  q = Task::Queue.new
  victim = Task.new { q.pop }
  v = victim
  err = nil
  Task.new do
    Task.pass
    begin
      v.raise(killer, "boom")
    rescue ArgumentError => e
      err = e
    end
  end
  Task.run
  assert_kind_of ArgumentError, err
  assert_raise(ArgumentError) { v.status }
end

assert("a task is made without the constant that names its class") do
  task_class = Task
  begin
    Object.__send__(:remove_const, :Task)
    GC.start
    a = task_class.new { :a }
    Object.const_set(:Task, Class.new)
    b = task_class.new { :b }
    c = TaskTest.run_sync { task_class.current.class }
  ensure
    Object.__send__(:remove_const, :Task) if Object.const_defined?(:Task)
    Object.const_set(:Task, task_class)
  end
  Task.run
  assert_equal [Task, Task, Task], [a.class, b.class, c]
  assert_equal [:a, :b], [a.value, b.value]
end
