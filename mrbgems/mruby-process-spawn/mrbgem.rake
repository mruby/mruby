MRuby::Gem::Specification.new('mruby-process-spawn') do |spec|
  spec.license = 'MIT'
  spec.authors = ['Akira Matsuda', 'mruby developers']
  spec.summary = 'Process.spawn, Kernel#spawn and Kernel#system'

  # The child is waited for with Process.waitpid, and its status is a
  # Process::Status in $?.
  spec.add_dependency 'mruby-process', core: 'mruby-process'

  # The tests send a child's output to a pipe or a file and read it back,
  # and name the Errno classes a failed spawn raises.
  spec.add_test_dependency 'mruby-io', core: 'mruby-io'
  spec.add_test_dependency 'mruby-errno', core: 'mruby-errno'
end
