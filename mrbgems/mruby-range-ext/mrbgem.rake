MRuby::Gem::Specification.new('mruby-range-ext') do |spec|
  spec.license = 'MIT'
  spec.author  = 'mruby developers'
  spec.summary = 'Range class extension'
  # Range#step with no block returns an Enumerator (the tests take the
  # first elements of an endless one), and steps a range of strings or
  # symbols by their #succ
  spec.add_test_dependency 'mruby-enumerator', core: 'mruby-enumerator'
  spec.add_test_dependency 'mruby-enum-ext', core: 'mruby-enum-ext'
  spec.add_test_dependency 'mruby-string-ext', core: 'mruby-string-ext'
  spec.add_test_dependency 'mruby-symbol-ext', core: 'mruby-symbol-ext'
end
