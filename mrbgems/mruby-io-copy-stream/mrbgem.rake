MRuby::Gem::Specification.new('mruby-io-copy-stream') do |spec|
  spec.license = 'MIT'
  spec.authors = ['Akira Matsuda', 'mruby developers']
  spec.summary = 'IO.copy_stream'

  spec.add_dependency 'mruby-io', core: 'mruby-io'
end
