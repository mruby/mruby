MRuby::Gem::Specification.new('mruby-bigint') do |spec|
  spec.cc.limit_optimization(2)
  spec.license = 'MIT'
  spec.author  = 'mruby developers'
  spec.summary = 'Integer class extension to multiple-precision'
  spec.build.defines << "MRB_USE_BIGINT"

  spec.add_test_dependency('mruby-numeric-ext', :core => 'mruby-numeric-ext')
  # A test looks through ObjectSpace for a Bigint an operation dropped; it
  # skips where the build has none.
  if build.gems.any? {|g| g.name == 'mruby-objectspace'}
    spec.add_test_dependency 'mruby-objectspace', core: 'mruby-objectspace'
  end

  spec.build.libmruby_core_objs << Dir.glob(File.join(__dir__, "core/**/*.c")).map { |fn|
    objfile(fn.relative_path_from(__dir__).pathmap("#{spec.build_dir}/%X"))
  }
end
