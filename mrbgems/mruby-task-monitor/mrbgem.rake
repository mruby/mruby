MRuby::Gem::Specification.new('mruby-task-monitor') do |spec|
  spec.license = 'MIT'
  spec.author  = 'mruby developers'
  spec.summary = 'Monitor and MonitorMixin over mruby-task-thread'

  spec.add_dependency 'mruby-task-thread', core: 'mruby-task-thread'

  # test/helper.rb holds what the other test files share, so it loads first
  helper = "#{spec.dir}/test/helper.rb"
  spec.test_rbfiles.unshift(helper) if spec.test_rbfiles.delete(helper)
end
