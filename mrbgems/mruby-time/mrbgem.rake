MRuby::Gem::Specification.new('mruby-time') do |spec|
  spec.license = 'MIT'
  spec.author  = 'mruby developers'
  spec.summary = 'standard Time class'
  spec.add_test_dependency 'mruby-rational', core: 'mruby-rational'
end
