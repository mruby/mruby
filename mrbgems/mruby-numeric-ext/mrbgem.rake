MRuby::Gem::Specification.new('mruby-numeric-ext') do |spec|
  spec.cc.limit_optimization(2)
  spec.license = 'MIT'
  spec.author  = 'mruby developers'
  spec.summary = 'Numeric class extension'
end
