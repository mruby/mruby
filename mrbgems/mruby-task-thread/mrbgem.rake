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

  # test/helper.rb holds what the other test files share, so it loads first
  helper = "#{spec.dir}/test/helper.rb"
  spec.test_rbfiles.unshift(helper) if spec.test_rbfiles.delete(helper)
end
