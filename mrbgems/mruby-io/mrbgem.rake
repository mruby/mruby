MRuby::Gem::Specification.new('mruby-io') do |spec|
  spec.cc.limit_optimization(2)
  spec.license = 'MIT'
  spec.authors = ['Internet Initiative Japan Inc.', 'mruby developers']
  spec.summary = 'IO and File class'

  spec.build.defines << "HAVE_MRUBY_IO_GEM"
  # IO::EAGAINWaitReadable is an Errno::EAGAIN, and so has to be made after it
  if build.gems.any? {|g| g.name == 'mruby-errno'}
    spec.add_dependency 'mruby-errno', core: 'mruby-errno'
  end
  spec.add_test_dependency 'mruby-time', core: 'mruby-time'
  spec.add_test_dependency 'mruby-errno', core: 'mruby-errno'
  spec.add_test_dependency 'mruby-kernel-ext', core: 'mruby-kernel-ext'
  spec.add_test_dependency 'mruby-objectspace', core: 'mruby-objectspace'
  spec.add_test_dependency 'mruby-metaprog', core: 'mruby-metaprog'

  if spec.for_windows?
    spec.linker.libraries << "ws2_32"
  end
end
