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
