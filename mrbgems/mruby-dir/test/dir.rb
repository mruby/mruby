assert('Dir') do
  assert_equal(Class, Dir.class)
end

assert('DirTest.setup') do
  assert_nothing_raised{DirTest.setup}
  assert_equal 0, Dir.mkdir(DirTest.sandbox + "/日本語")
end

assert('Dir.chdir') do
  assert_equal 0, Dir.chdir(DirTest.sandbox)
  assert_equal DirTest::ENOENT, DirTest.operation_errno(:chdir, DirTest.sandbox + "/nosuchdir")
end

assert('Dir.entries') do
  a = Dir.entries(DirTest.sandbox)
  assert_true a.include?("a")
  assert_true a.include?("b")
end

assert('Dir.children') do
  children = Dir.children(DirTest.sandbox)
  assert_true children.include?("a")
  assert_true children.include?("b")
  assert_false children.include?(".")
  assert_false children.include?("..")
end

assert('Dir.exist?') do
  assert_true Dir.exist?(DirTest.sandbox)
  assert_true Dir.exist?(DirTest.sandbox + "/日本語")
  assert_false Dir.exist?(DirTest.sandbox + "/nosuchdir")
end

assert('Dir.foreach') do
  a = []
  Dir.foreach(DirTest.sandbox) { |s| a << s }
  assert_true a.include?("a")
  assert_true a.include?("b")
end

assert('Dir.each_child') do
  a = []
  assert_nil Dir.each_child(DirTest.sandbox) { |s| a << s }
  assert_true a.include?("a")
  assert_true a.include?("b")
  assert_false a.include?(".")
  assert_false a.include?("..")
end

assert('Dir.getwd') do
  s = Dir.getwd
  assert_true s.kind_of? String

  name = "半角アルファベットや記号以外が使われた長いディレクトリ名"
  path = DirTest.sandbox + "/" + name
  Dir.mkdir(path)
  Dir.chdir(path) do
    assert_true Dir.getwd.include?(name)
  end
end

assert('Dir.mkdir') do
  m1 = DirTest.sandbox + "/mkdir1"
  m2 = DirTest.sandbox + "/mkdir2"
  assert_equal 0, Dir.mkdir(m1)
  assert_equal 0, Dir.mkdir(m2, 0765)

  assert_equal DirTest::EEXIST, DirTest.operation_errno(:mkdir, m1)
end

assert('Dir.delete') do
  japanese = DirTest.sandbox + "/delete-日本語"
  Dir.mkdir(japanese)
  assert_equal 0, Dir.delete(japanese)

  s = DirTest.sandbox + "/delete"
  Dir.mkdir(s)
  assert_true Dir.exist?(s)

  Dir.delete(s)
  assert_false Dir.exist?(s)
end

assert('Dir.open') do
  assert_equal DirTest::ENOENT, DirTest.operation_errno(:open, DirTest.sandbox + "/nosuchdir")

  a = []
  Dir.open(DirTest.sandbox) { |d|
    d.each_child { |s| a << s }
  }
  assert_true a.include?("a")
  assert_true a.include?("b")
end

assert('Dir#initialize and Dir#close') do
  d = Dir.new(".")
  assert_true d.instance_of?(Dir)
  assert_nil d.close
end

assert('Dir#close') do
  d = Dir.new(".")
  assert_nothing_raised{d.close}
  assert_nil d.close            # closing it again does nothing
  assert_raise(IOError) { d.read }
end

assert('Dir#each_child') do
  a = []
  d = Dir.open(DirTest.sandbox)
  d.each_child { |s| a << s }
  d.close
  assert_true a.include?("a")
  assert_true a.include?("b")
end

assert('Dir#read') do
  a = []
  d = Dir.open(DirTest.sandbox)
  while s = d.read
    a << s
  end
  d.close
  assert_true a.include?("a")
  assert_true a.include?("b")

  japanese = DirTest.sandbox + "/日本語"
  child = japanese + "/子"
  Dir.mkdir(child)
  begin
    names = []
    d = Dir.open(japanese)
    while s = d.read
      names << s
    end
    d.close
    assert_true names.include?("子")
  ensure
    Dir.delete(child) if Dir.exist?(child)
  end
end

assert('Dir#rewind') do
  d = Dir.open(DirTest.sandbox)
  while d.read; end

  assert_equal d, d.rewind

  a = []
  while s = d.read
    a << s
  end
  d.close
  assert_true a.include? "a"
  assert_true a.include? "b"
end

# Note: behaviors of seekdir(3) and telldir(3) are so platform-dependent
# that we cannot write portable tests here.

assert('Dir#tell') do
  n = nil
  begin
    Dir.open(DirTest.sandbox) { |d|
      n = d.tell
    }
    assert_true n.is_a? Integer
  rescue NotImplementedError => e
    skip e.message
  end
end

assert('Dir#seek') do
  d1 = Dir.open(DirTest.sandbox)
  d1.read
  begin
    n = d1.tell
    d1.read
    d2 = d1.seek(n)
    assert_equal d1, d2
  rescue NotImplementedError => e
    skip e.message
  end
end

assert('Dir position methods on a frozen directory') do
  # neither tell nor seek is implemented on Windows
  tell = Dir.method_defined?(:tell)
  methods = [:read, :rewind]
  methods << :tell if tell
  methods.each do |method|
    d = Dir.open(DirTest.sandbox)
    begin
      d.freeze
      assert_raise(FrozenError) { d.__send__(method) }
    ensure
      d.close
    end
  end

  skip "Dir#seek is not implemented" unless tell && Dir.method_defined?(:seek)
  d = Dir.open(DirTest.sandbox)
  begin
    pos = d.tell
    d.freeze
    assert_raise(FrozenError) { d.seek(pos) }
  ensure
    d.close
  end
end

assert('Dir methods take an object with to_path for a path') do
  # an object that stands for a path, as a Pathname does
  path = Object.new
  def path.to_path
    DirTest.sandbox + "/topath"
  end
  assert_equal 0, Dir.mkdir(path)
  assert_true Dir.exist?(path)
  assert_true Dir.empty?(path)
  assert_equal [".", ".."], Dir.entries(path).sort
  assert_equal [], Dir.children(path)
  d = Dir.new(path)
  names = []
  d.each { |name| names << name }
  assert_equal [".", ".."], names.sort
  d.close
  Dir.chdir(path) { assert_true Dir.getwd.include?("topath") }
  assert_equal 0, Dir.delete(path)
  assert_false Dir.exist?(path)
  assert_raise(TypeError) { Dir.exist?(1) }
end

# The size of the sandbox's "日本語" among the names: 9 for a binary
# string, and "日本語".size, 3 where strings are UTF-8, for a UTF-8 one.
def dir_test_jp_size(names)
  names.each { |n| return n.size if n.bytesize == 9 }
  nil
end

assert('Dir methods take encoding:') do
  d = DirTest.sandbox
  utf8 = "日本語".size
  assert_equal 9, dir_test_jp_size(Dir.children(d, encoding: "BINARY"))
  assert_equal 9, dir_test_jp_size(Dir.entries(d, encoding: "ascii-8bit"))
  assert_equal utf8, dir_test_jp_size(Dir.children(d, encoding: "UTF-8"))
  assert_equal utf8, dir_test_jp_size(Dir.children(d, encoding: nil))
  # an encoding mruby does not have gives UTF-8 names, as mruby-io reads it
  assert_equal utf8, dir_test_jp_size(Dir.entries(d, encoding: "EUC-JP"))

  a = []
  Dir.each_child(d, encoding: "BINARY") { |n| a << n }
  assert_equal 9, dir_test_jp_size(a)
  a = []
  Dir.foreach(d, encoding: "BINARY") { |n| a << n }
  assert_equal 9, dir_test_jp_size(a)

  dir = Dir.new(d, encoding: "BINARY")
  a = []
  while n = dir.read
    a << n
  end
  dir.close
  assert_equal 9, dir_test_jp_size(a)
  a = []
  Dir.open(d, encoding: "BINARY") { |x| x.each_child { |n| a << n } }
  assert_equal 9, dir_test_jp_size(a)

  assert_raise(TypeError) { Dir.children(d, encoding: 1) }
  assert_raise(ArgumentError) { Dir.children(d, no_such_option: 1) }
end

class DirTestReinitPath
  def initialize(dir)
    @dir = dir
  end

  def to_path
    @dir.instance_eval { initialize(DirTest.sandbox) }
    DirTest.sandbox
  end
end

assert('Dir#initialize keeps its arguments when to_path initializes the Dir again') do
  dir = Dir.new(DirTest.sandbox)
  path = DirTestReinitPath.new(dir)
  dir.instance_eval { initialize(path, encoding: "BINARY") }
  a = []
  while n = dir.read
    a << n
  end
  dir.close
  assert_equal 9, dir_test_jp_size(a)
end

assert('DirTest.teardown') do
  GC.start
  assert_nothing_raised{DirTest.teardown}
end
