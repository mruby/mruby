MRuby::Gem::Specification.new('mruby-io-stat') do |spec|
  spec.license = 'MIT'
  spec.authors = 'mruby developers'
  spec.summary = 'File::Stat, File.stat, File.lstat and IO#stat'

  spec.add_dependency 'mruby-io', core: 'mruby-io'
  spec.add_dependency 'mruby-time', core: 'mruby-time'
  # ksss/mruby-file-stat defines File::Stat as well, on its own data type
  spec.add_conflict 'mruby-file-stat'
end
