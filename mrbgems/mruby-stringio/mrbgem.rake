MRuby::Gem::Specification.new('mruby-stringio') do |spec|
  spec.license = 'MIT'
  spec.authors = ['ksss', 'mruby developers']
  spec.summary = 'StringIO, an IO over a String'
  spec.description = "StringIO as CRuby's: a String read and written through IO's methods (read, write, gets, each_line, puts, printf, seek, rewind, ...)."

  spec.add_dependency 'mruby-enumerator', core: 'mruby-enumerator'
  # printf is format's
  spec.add_dependency 'mruby-sprintf', core: 'mruby-sprintf'
end
