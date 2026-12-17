##
# mrbgems loader test

assert('mrb_gem_init_by_name initializes a lazy gem on demand') do
  # build_config/ci/gcc-clang.rb marks mruby-catch lazy in one of its builds.
  # Where the gem is initialized at boot, or is not in the build at all, the
  # function knows no lazy gem of that name and the test has nothing to check.
  had_catch = respond_to?(:catch, true)
  skip "mruby-catch is not a lazy gem in this build" unless Mrbtest.gem_init_by_name("mruby-catch")

  assert_false had_catch
  assert_true respond_to?(:catch, true)
  assert_equal 1, catch(:tag) { throw :tag, 1 }

  # already initialized: still a lazy gem of the build, and nothing runs twice
  assert_true Mrbtest.gem_init_by_name("mruby-catch")
end

assert('mrb_gem_init_by_name knows no gem that is not lazy') do
  assert_false Mrbtest.gem_init_by_name("mruby-no-such-gem")
end

assert('mrb_gem_init_by_name_nodeps leaves the lazy dependencies to the caller') do
  # The same build marks mruby-task-monitor, mruby-task-thread and mruby-task
  # lazy, each depending on the next. The variant initializes the monitor
  # alone: its Ruby code reopens Thread (a bare class here) and names the
  # thread's methods inside its own only; the caller has promised to see to
  # them.
  thread_joins = -> { Object.const_defined?(:Thread) && Thread.method_defined?(:join) }
  had_monitor = Object.const_defined?(:Monitor)
  had_thread = thread_joins.call
  skip "mruby-task-monitor is not a lazy gem in this build" unless Mrbtest.gem_init_by_name_nodeps("mruby-task-monitor")

  assert_false had_monitor
  assert_false had_thread
  assert_true Object.const_defined?(:Monitor)
  assert_false thread_joins.call

  # the dependency, initialized by the caller afterwards with its own
  # dependency; the monitor is recorded and not run again, by either function
  assert_true Mrbtest.gem_init_by_name("mruby-task-thread")
  assert_true thread_joins.call
  assert_true Mrbtest.gem_init_by_name("mruby-task-monitor")
  assert_true Mrbtest.gem_init_by_name_nodeps("mruby-task-monitor")
  # (not synchronize itself: it wants Fiber, an eager gem this state lacks)
  assert_true Monitor.method_defined?(:synchronize)
end

assert('mrb_gem_init_by_name_nodeps knows no gem that is not lazy') do
  assert_false Mrbtest.gem_init_by_name_nodeps("mruby-no-such-gem")
end
