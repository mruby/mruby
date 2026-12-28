MRuby::Gem::Specification.new('mruby-task-thread') do |spec|
  spec.license = 'MIT'
  spec.author  = 'mruby developers'
  spec.summary = 'Thread, Mutex, ConditionVariable and Queue over mruby-task'

  spec.add_dependency 'mruby-task', core: 'mruby-task'
  # Lock owners are fibers, and a new thread inherits the Fiber storage of
  # the fiber that made it.
  spec.add_dependency 'mruby-fiber', core: 'mruby-fiber'
  # mruby-thread on mgem-list defines the same classes over OS threads
  spec.add_conflict 'mruby-thread'
  # IO.select is made to wait as a thread does where mruby-io is in the build
  # (initialized before this gem, as a gembox lists it); its tests need it
  spec.add_test_dependency 'mruby-io', core: 'mruby-io'
  # So are Process.waitpid and the others where mruby-process is; the tests
  # start the children with mruby-process-spawn, which brings mruby-process
  spec.add_test_dependency 'mruby-process-spawn', core: 'mruby-process-spawn'
  if build.gems.any? {|g| g.name == 'mruby-regexp'}
    spec.add_test_dependency 'mruby-regexp', core: 'mruby-regexp'
  end

  # test/helper.rb holds what the other test files share, so it loads first
  helper = "#{spec.dir}/test/helper.rb"
  spec.test_rbfiles.unshift(helper) if spec.test_rbfiles.delete(helper)
end
