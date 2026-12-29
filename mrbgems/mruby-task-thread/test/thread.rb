assert("Thread is a class") do
  assert_kind_of Class, Thread
end

# The two C helpers: which context runs, and one scheduler step from the root

assert("Thread.__on_task? is false on the root context and true on a task") do
  assert_false Thread.__on_task?
  seen = nil
  Task.new { seen = Thread.__on_task? }
  Task.run
  assert_true seen
end

assert("Thread.__step runs one ready task from the root context") do
  ran = false
  Task.new { ran = true }
  assert_true Thread.__step
  assert_true ran
  assert_false Thread.__step   # idle: returns false after one tick
end

assert("Thread.__step refuses to run on a task") do
  err = nil
  Task.new { begin; Thread.__step; rescue RuntimeError => e; err = e; end }
  Task.run
  assert_kind_of RuntimeError, err
end

# Thread creation, join and value, on a task (the shape of a program that
# runs as a task) and on the root context (bin/mruby, this test's own body)

assert("ThreadError and ClosedQueueError") do
  assert_equal StandardError, ThreadError.superclass
  assert_equal StopIteration, ClosedQueueError.superclass
end

assert("Thread.new needs a block") do
  assert_raise(ThreadError) { Thread.new }
end

assert("value, args, join returns the thread (root)") do
  assert_equal 2, Thread.new { 1 + 1 }.value
  assert_equal 12, Thread.new(3, 4) { |a, b| a * b }.value
  t = Thread.new { }
  assert_same t, t.join
end

assert("value, args, join returns the thread (task)") do
  run_in_task do
    assert_equal 2, Thread.new { 1 + 1 }.value
    assert_equal 12, Thread.new(3, 4) { |a, b| a * b }.value
    t = Thread.new { }
    assert_same t, t.join
  end
end

def other_backref_scope
  [-> { "other" =~ /other/ }, -> { $~ && $~[0] }]
end

assert("a thread has a `$~` of its own") do
  skip unless Object.const_defined?(:Regexp)
  "main" =~ /(ai)/
  assert_nil Thread.new { $~ }.value
  threads = [1, 2, 3].map do |i|
    Thread.new do
      "thread #{i}" =~ /(\d)/
      Thread.pass
      seen = [$1]
      seen << Fiber.new { a = $~; "f#{i}" =~ /f\d/; Thread.pass; [a, $~[0]] }.resume
      # a block written in the same scope is called in the thread
      seen << [0].map { $1 }[0]
    end
  end
  assert_equal [["1", [nil, "f1"], "1"], ["2", [nil, "f2"], "2"], ["3", [nil, "f3"], "3"]], threads.map(&:value)
  assert_equal "ai", $1

  # the `$~` of another scope stays there
  match, last = other_backref_scope
  assert_equal "x", Thread.new { "x" =~ /(x)/; match.call; $1 }.value
  assert_equal "other", last.call
end

assert("join with a limit returns nil while the thread runs, then the thread (root)") do
  t = Thread.new { sleep_ms 20 }
  assert_nil t.join(0)
  assert_same t, t.join
end

assert("join with a limit returns nil while the thread runs, then the thread (task)") do
  run_in_task do
    t = Thread.new { sleep_ms 20 }
    assert_nil t.join(0)
    assert_same t, t.join
  end
end

assert("exception is re-raised on join and value (root)") do
  t = Thread.new { Thread.current.report_on_exception = false; raise ArgumentError, "boom" }
  assert_raise_with_message(ArgumentError, "boom") { t.join }
  assert_raise(ArgumentError) { t.value }
  assert_false t.alive?
end

assert("exception is re-raised on join and value (task)") do
  run_in_task do
    t = Thread.new { Thread.current.report_on_exception = false; raise ArgumentError, "boom" }
    assert_raise_with_message(ArgumentError, "boom") { t.join }
    assert_raise(ArgumentError) { t.value }
    assert_false t.alive?
  end
end

assert("Thread.current and Thread.main") do
  assert_same Thread.main, Thread.current
  inner = Thread.new { [Thread.current == Thread.main, Thread.current.class] }.value
  assert_equal [false, Thread], inner
end

assert("joining self or main raises ThreadError") do
  assert_raise(ThreadError) { Thread.current.join }
  err = nil
  Thread.new { begin; Thread.main.join; rescue ThreadError => e; err = e; end }.join
  assert_kind_of ThreadError, err
end

assert("a raw Task is adopted by Thread.current") do
  seen = nil
  Task.new { seen = Thread.current }
  Task.run
  assert_kind_of Thread, seen
  assert_not_same Thread.main, seen
end

assert("join from inside a C call raises ThreadError on a task") do
  err = nil
  run_in_task do
    t = Thread.new { sleep_ms 10 }
    begin
      [1, 2].sort { |a, b| t.join; a <=> b }
    rescue ThreadError => e
      err = e
    end
    t.join
  end
  assert_kind_of ThreadError, err
end

assert("Thread.__ms") do
  assert_equal 10, Thread.__ms(0.01) if Object.const_defined?(:Float)
  assert_equal 2000, Thread.__ms(2)
  assert_raise(TypeError) { Thread.__ms("1") }
  assert_raise(ArgumentError) { Thread.__ms(-1) }
end

assert("a wait on the root context with no live task is a deadlock") do
  t = Thread.new { sleep }           # suspended: not READY, not WAITING
  assert_raise_with_message(ThreadError, "No live threads left. Deadlock?") { t.join }
  t.kill
end

assert("main is re-adopted after a main task ends") do
  prev = Thread.__set_main(nil)
  firsts = []
  Task.new { firsts << Thread.main }
  Task.run
  seconds = []
  Task.new { seconds << Thread.main; seconds << Thread.current }
  Task.run
  Thread.__set_main(prev)
  assert_not_same firsts[0], seconds[0]
  assert_same seconds[0], seconds[1]
end

# What the at_exit blocks see of a program that ran as a task: they run on
# the root context, once its task has ended. The block here gets a main
# program that is a task to be made, and the threads of mrbtest are put back.
def with_no_main_thread
  root = Thread.current
  task = Task.current
  prev = Thread.__set_main(nil)
  begin
    yield
  ensure
    Thread.__set_main(prev)
    Thread.__by_task[task] = root
  end
  assert_same root, Thread.current
end

assert("the main thread goes on on the root context after its task ended") do
  with_no_main_thread do
    main = nil
    Task.new do
      main = Thread.current
      main[:local] = 1
      main.thread_variable_set(:var, 2)
      Thread.new { Thread.pass }.join
    end
    Task.run
    cur = Thread.current
    assert_same main, cur
    assert_same main, Thread.main
    assert_equal [1, 2], [cur[:local], cur.thread_variable_get(:var)]
    assert_equal ["run", true], [main.status, main.alive?]
    assert_equal [main], Thread.list
    assert_same main, Thread.new { Thread.main }.value
    assert_true Thread.new { main.wakeup; true }.value
  end
end

assert("the main thread on the root context keeps its locals when one is written first") do
  with_no_main_thread do
    main = nil
    Task.new { main = Thread.current; main[:a] = 1 }
    Task.run
    main[:b] = 2
    assert_equal [1, 2], [main[:a], main[:b]]
  end
end

assert("the main thread on the root context keeps its locals when another fiber asks first") do
  with_no_main_thread do
    main = nil
    Task.new { main = Thread.current; main[:a] = 1 }
    Task.run
    assert_equal [main, nil], Fiber.new { [Thread.current, Thread.current[:a]] }.resume
    assert_equal 1, Thread.current[:a]
  end
end

assert("the main thread on the root context keeps its locals when a fiber adopted it") do
  with_no_main_thread do
    main = nil
    Task.new do
      main = Fiber.new { Thread.current }.resume
      main[:a] = 1
    end
    Task.run
    assert_equal 1, Thread.current[:a]
  end
end

assert("the main thread does not read as asleep on the root context") do
  with_no_main_thread do
    main = nil
    task = Task.new { main = Thread.current; Thread.stop }
    Thread.__step until main && main.stop?
    task.terminate
    assert_same main, Thread.current
    assert_equal ["run", false], Thread.new { [main.status, main.stop?] }.value
  end
end

# Thread.__fork calls __note_child_main in the child. With a program on the
# root context the forking thread is noted, for that program to end with it
# there; a main program that is a task leaves none to end.
assert("a forked child of a main program that is a task has no program on the root context") do
  with_no_main_thread do
    noted = :none
    Task.new do
      Thread.main
      Thread.new { Thread.__note_child_main; noted = Thread.instance_variable_get(:@child_main) }.join
    end
    Task.run
    Thread.instance_variable_set(:@child_main, nil)
    assert_nil noted
  end
end

assert("the main thread is alive on the root context whatever is asked of it first") do
  [[:alive?, true], [:status, "run"], [:stop?, false]].each do |m, expected|
    with_no_main_thread do
      main = nil
      Task.new { main = Thread.current }
      Task.run
      assert_equal expected, main.__send__(m), m.to_s
    end
  end
  with_no_main_thread do
    main = nil
    Task.new { main = Thread.current }
    Task.run
    assert_same main, main.wakeup
    assert_raise(IndexError) { main.raise(IndexError, "x") }
  end
end

assert("a thread made on the root context after the main task ended is not ended with it") do
  with_no_main_thread do
    old = nil
    task = Task.new { old = Thread.new { sleep } }
    # the watchdog of the main task has not run yet when it has ended
    Thread.__step until task.status == :DORMANT
    fresh = Thread.new { sleep_ms 5; :ran }
    assert_equal :ran, fresh.value
    old.join
    assert_false old.alive?
  end
end

assert("a watchdog that comes late passes over the threads made on the root context") do
  with_no_main_thread do
    main = nil
    Task.new { main = Thread.current }
    Task.run
    fresh = Thread.new { sleep_ms 5; :ran }
    Thread.__kill_all(main)            # as the watchdog does
    assert_equal :ran, fresh.value
  end
end

# Status, kill, locals, variables, name, priority, storage, the watchdog

assert("status and alive?") do
  run_in_task do
    t = Thread.new { sleep_ms 100 }
    Thread.pass until t.stop?
    assert_equal ["run", "sleep", true], [Thread.current.status, t.status, t.alive?]
    t.kill
    t.join
    assert_equal [false, false], [t.status, t.alive?]
  end
end

assert("a thread that died by exception has status nil") do
  t = Thread.new { Thread.current.report_on_exception = false; raise "x" }
  begin; t.join; rescue RuntimeError; end
  assert_nil t.status
end

def join_killed_thread
  t = Thread.new { sleep }
  k = Thread.new { sleep_ms 5; t.kill }
  k.join
  assert_same t, t.join
  assert_equal [false, nil], [t.status, t.value]
end

assert("join on a thread killed by another thread (root)") { join_killed_thread }
assert("join on a thread killed by another thread (task)") { run_in_task { join_killed_thread } }

assert("fiber-locals are per thread, thread variables too") do
  Thread.current[:x] = :main
  inner = Thread.new { a = Thread.current[:x]; Thread.current[:x] = :inner; [a, Thread.current[:x]] }.value
  assert_equal [[nil, :inner], :main], [inner, Thread.current[:x]]
  Thread.current.thread_variable_set(:v, 1)
  assert_equal [nil, 1], [Thread.new { Thread.current.thread_variable_get(:v) }.value, Thread.current.thread_variable_get(:v)]
  assert_true Thread.current.key?(:x)
  assert_true Thread.current.thread_variable?(:v)
  assert_equal :dflt, Thread.current.fetch(:nope, :dflt)
  assert_include Thread.current.keys, :x
  assert_include Thread.current.thread_variables, :v
end

assert("Fiber storage is inherited by a new thread") do
  Fiber[:req] = "abc"
  r = Thread.new { a = Fiber[:req]; Fiber[:req] = "inner"; a }.value
  assert_equal ["abc", "abc"], [r, Fiber[:req]]
end

assert("a thread made inside a thread") do
  Fiber[:lvl] = 1
  r = Thread.new { Fiber[:lvl] = 2; Thread.new { Fiber[:lvl] }.value }.value
  assert_equal 2, r
end

assert("name, priority, inspect") do
  t = Thread.new { sleep }
  t.name = "w"
  assert_equal "w", t.name
  assert_equal "main", Thread.main.name
  t.priority = 2
  assert_equal 2, t.priority
  assert_include t.inspect, "@w"
  t.kill
end

assert("Thread.list and Thread.pass") do
  t = Thread.new { sleep }
  assert_include Thread.list, t
  assert_nil Thread.pass
  t.kill
  t.join
  assert_not_include Thread.list, t
end

assert("the watchdog ends remaining threads when a main task ends") do
  prev = nil
  Task.new do
    prev = Thread.__set_main(nil)       # let this task be adopted as main
    Thread.new { sleep }                # would keep Task.run from returning
  end
  Task.run                              # returns only if the watchdog killed it
  Thread.__set_main(prev)
  assert_true true
end

assert("no watchdog on the root context") do
  Thread.new { }.join
  Task.run                              # returns at once: nothing waits on main
  assert_true true
end

assert("Thread.stop and wakeup") do
  run_in_task do
    log = []
    t = Thread.new { log << :a; Thread.stop; log << :b }
    Thread.pass until t.stop?            # a wakeup before the stop would be lost, as in CRuby
    assert_equal ["sleep", true], [t.status, t.stop?]
    t.wakeup
    t.join
    assert_equal [:a, :b], log
    assert_raise_with_message(ThreadError, "killed thread") { t.wakeup }
  end
end

assert("a finished thread's task is released when observed or swept") do
  t = Thread.new { :x }
  t.join
  assert_nil t.__task
  assert_equal false, t.status
  u = Thread.new { :y }
  Thread.__wait_until { !u.alive? }     # alive? observes and closes
  assert_nil u.__task
end

# Task ownership: only tasks Thread.new made are released

assert("a raw Task adopted by Thread.current keeps its value and status") do
  raw = Task.new { Thread.current[:x] = 1; 42 }
  Task.run
  Thread.list                           # observes the adopted wrapper
  assert_equal 42, raw.value
  assert_equal :DORMANT, raw.status
end

assert("the watchdog does not become the main thread") do
  prev = Thread.__set_main(nil)
  Task.new { Thread.new { sleep } }
  Task.run
  names = Thread.__by_task.keys.map { |t| t.name }
  Thread.__set_main(prev)
  assert_not_include names, "Thread watchdog"
end

assert("a thread that ends itself with Thread.exit is swept") do
  t = Thread.new { Thread.exit; :no }
  # runs it to its exit; one turn may not be enough on a slow machine
  Thread.pass until t.__task.status == :DORMANT
  Thread.new { }.join                   # the sweep
  assert_nil t.__task
  assert_equal false, t.status
end

# Review fixes

assert("Thread#[] is fiber-local") do
  Thread.current[:fl] = :outer
  inner = Fiber.new { Thread.current[:fl] = :inner; Thread.current[:fl] }.resume
  assert_equal [:inner, :outer], [inner, Thread.current[:fl]]
  t = Thread.new { Thread.current[:early] }
  t[:early] = :set_before_run          # the thread's own fiber gets it
  assert_equal :set_before_run, t.value
end

assert("Thread.stop on the root context is woken by Thread#wakeup") do
  log = []
  Thread.new { Thread.pass; log << :wake; Thread.main.wakeup }
  Thread.stop
  log << :back
  assert_equal [:wake, :back], log
end

assert("a retired watchdog's task is released") do
  prev = Thread.__set_main(nil)
  before = Task.list.select { |t| t.name == "Thread watchdog" }.size
  2.times do
    Task.new { Thread.new { sleep } }
    Task.run
  end
  after = Task.list.select { |t| t.name == "Thread watchdog" }.size
  Thread.__set_main(prev)
  assert_true after - before <= 1       # the first program's was closed by the second
end

assert("Thread.list adopts the main thread") do
  prev = Thread.__set_main(nil)
  listed = Thread.list
  main = Thread.main
  Thread.__set_main(prev)
  assert_include listed, main
end

assert("a wakeup made during Thread.stop's first step is kept") do
  Thread.new { Thread.main.wakeup }    # wakes before the root starts waiting
  Thread.stop
  assert_true true
end

assert("reading a fiber-local makes no entry for the fiber") do
  before = Thread.current.__send__(:instance_variable_get, :@locals).size rescue nil
  skip "needs instance_variable_get" unless before
  Fiber.new { Thread.current[:nothing] }.resume
  assert_equal before, Thread.current.__send__(:instance_variable_get, :@locals).size
end

assert("a root wait on a thread parked on a queue nobody pushes is a deadlock") do
  q = Task::Queue.new
  t = Thread.new { q.pop }
  assert_raise_with_message(ThreadError, "No live threads left. Deadlock?") { t.join }
  t.kill
end

assert("a root wait with a timed wait pending is not a deadlock") do
  t = Thread.new { sleep_ms 30; :slept }
  assert_equal :slept, t.value
end

assert("an adopted wrapper of an ended raw task is dropped by the sweep") do
  raw = Task.new { Thread.current }
  Task.run
  assert_true Thread.__by_task.key?(raw)
  Thread.new { }.join                   # sweeps
  assert_false Thread.__by_task.key?(raw)
  assert_equal :DORMANT, raw.status     # never closed: not this gem's task
end

assert("a timed join on an adopted task's thread returns when the task ends") do
  run_in_task do
    holder = []
    Task.new { holder << Thread.current; sleep_ms 30 }
    Thread.pass until holder[0]
    start = Task.tick
    assert_same holder[0], holder[0].join(5)
    assert_true Task.tick - start < 2000
  end
end

assert("Thread#fetch takes one default and passes the key to its block") do
  assert_raise(ArgumentError) { Thread.current.fetch(:missing, :a, :b) }
  assert_equal "missing", Thread.current.fetch("missing") { |k| k }
  assert_equal :dflt, Thread.current.fetch(:missing, :dflt)
  e = assert_raise(KeyError) { Thread.current.fetch(:missing) }
  assert_same Thread.current, e.receiver
  assert_equal :missing, e.key
end

assert("a bare raise in a rescue clause raises the exception of its own thread") do
  threads = [2, 6, 4].map do |ms|
    Thread.new do
      Thread.current.report_on_exception = false
      begin
        raise "failed #{ms}"
      rescue
        sleep_ms ms
        raise
      end
    end
  end
  assert_equal ["failed 2", "failed 6", "failed 4"], threads.map { |t|
    begin
      t.join
    rescue => e
      e.message
    end
  }
end
