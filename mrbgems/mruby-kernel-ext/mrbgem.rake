MRuby::Gem::Specification.new('mruby-kernel-ext') do |spec|
  spec.license = 'MIT'
  spec.author  = 'mruby developers'
  spec.summary = 'extensional function-like methods'
  spec.add_test_dependency('mruby-string-ext', :core => 'mruby-string-ext')

  # A test reads the arity of Thread.each_caller_location, which code that
  # runs on several Rubies asks; it skips where the build has no Method.
  if build.gems.any? {|g| g.name == 'mruby-method'}
    spec.add_test_dependency('mruby-method', :core => 'mruby-method')
  end
end
