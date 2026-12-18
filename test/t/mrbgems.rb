##
# mrbgems loader test

assert('mrb_gem_init_by_name initializes a lazy gem on demand') do
  # build_config/ci/gcc-clang.rb marks mruby-catch lazy in one of its builds.
  # Where the gem is initialized at boot, or is not in the build at all, the
  # function knows no lazy gem of that name and the test has nothing to check.
  had_catch = respond_to?(:catch, true)
  # Asked for from a C method (the helper), as a stub that initializes the
  # gem and then forwards its own arguments would: the gem's Ruby code runs
  # above the method's frame, and the method reads its receiver and
  # arguments back as they were.
  arg = "a" * 3
  inited, recv, args = Mrbtest.gem_init_by_name_in_frame("mruby-catch", arg, 7, :s)
  skip "mruby-catch is not a lazy gem in this build" unless inited

  assert_same Mrbtest, recv
  assert_same arg, args[0]
  assert_equal ["aaa", 7, :s], args
  assert_false had_catch
  assert_true respond_to?(:catch, true)
  assert_equal 1, catch(:tag) { throw :tag, 1 }

  # already initialized: still a lazy gem of the build, and nothing runs twice
  assert_true Mrbtest.gem_init_by_name("mruby-catch")
end

assert('mrb_gem_init_by_name knows no gem that is not lazy') do
  assert_false Mrbtest.gem_init_by_name("mruby-no-such-gem")
end

assert('mrb_gem_init_by_name leaves the lazy dependencies to the caller') do
  # The same build marks mruby-task-monitor, mruby-task-thread and mruby-task
  # lazy, each depending on the next. Asked for the monitor, the function
  # initializes the monitor alone: its Ruby code reopens Thread (a bare class
  # here) and names the thread's methods inside its own only.
  thread_joins = -> { Object.const_defined?(:Thread) && Thread.method_defined?(:join) }
  had_monitor = Object.const_defined?(:Monitor)
  had_thread = thread_joins.call
  skip "mruby-task-monitor is not a lazy gem in this build" unless Mrbtest.gem_init_by_name("mruby-task-monitor")

  assert_false had_monitor
  assert_false had_thread
  assert_true Object.const_defined?(:Monitor)
  assert_false thread_joins.call

  # the dependencies, initialized by the caller afterwards in their order;
  # the monitor is recorded and not run again
  assert_true Mrbtest.gem_init_by_name("mruby-task")
  assert_true Mrbtest.gem_init_by_name("mruby-task-thread")
  assert_true thread_joins.call
  assert_true Mrbtest.gem_init_by_name("mruby-task-monitor")
  # (not synchronize itself: it wants Fiber, an eager gem this state lacks)
  assert_true Monitor.method_defined?(:synchronize)
end
