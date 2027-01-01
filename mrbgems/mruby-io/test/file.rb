##
# File Test

MRubyIOTestUtil.io_test_setup

def assert_dirname_with_level(path, results)
  assert('dirname with level') do
    assert_raise(ArgumentError) { File.dirname path, -1 }
    results.each do |level, expect|
      assert_equal expect, File.dirname(path, level)
    end
  end
end

assert('File.class', '15.2.21') do
  assert_equal Class, File.class
end

assert('File.superclass', '15.2.21.2') do
  assert_equal IO, File.superclass
end

assert('File#initialize', '15.2.21.4.1') do
  io = File.open($mrbtest_io_rfname, "r")
  assert_nil io.close
  assert_nil io.close
end

assert('File.new with keyword options') do
  io = File.new($mrbtest_io_rfname, mode: "r")
  assert_equal $mrbtest_io_msg, io.read
  io.close

  # a descriptor with autoclose: false stays open behind the File
  io = File.open($mrbtest_io_rfname, "r")
  dup = File.new(io.fileno, autoclose: false, path: "given")
  assert_equal "given", dup.path
  assert_false dup.autoclose?
  dup.close
  assert_true dup.closed?
  assert_equal $mrbtest_io_msg, io.read
  io.close

  # an unknown keyword is accepted
  io = File.new($mrbtest_io_rfname, "r", binmode: true)
  assert_equal $mrbtest_io_msg, io.read
  io.close
end

assert('File#path', '15.2.21.4.2') do
  io = File.open($mrbtest_io_rfname, "r")
  assert_equal $mrbtest_io_msg, io.read
  assert_equal $mrbtest_io_rfname, io.path
  io.close
  assert_equal $mrbtest_io_rfname, io.path
  assert_true io.closed?
end

assert('File#to_path') do
  File.open($mrbtest_io_rfname, "r") do |io|
    assert_equal $mrbtest_io_rfname, io.to_path
  end
  io = File.new(IO.sysopen($mrbtest_io_rfname), path: "given")
  assert_equal "given", io.to_path
  io.close
end

assert('File.basename') do
  assert_equal '', File.basename('')
  assert_equal '/', File.basename('//')
  assert_equal 'a', File.basename('/a/')
  assert_equal 'b', File.basename('/a/b')
  assert_equal 'b', File.basename('../a/b')
  assert_raise(ArgumentError) { File.basename("/a/b\0") }
end

assert('File.split') do
  assert_equal ['/home/gumby', '.profile'], File.split('/home/gumby/.profile')
  assert_equal ['.', 'foo'], File.split('foo')
  assert_equal ['/', '/'], File.split('/')
  assert_equal ['/a', 'b'], File.split('/a/b/')
  assert_equal ['.', ''], File.split('')
end

assert('File.basename with suffix') do
  assert_equal 'foo', File.basename('foo.rb', '.rb')
  assert_equal 'foo.rb', File.basename('foo.rb', '.py')
  assert_equal 'foo.tar', File.basename('foo.tar.gz', '.gz')
  assert_equal 'foo.tar.gz', File.basename('foo.tar.gz', '.zip')
  assert_equal '.profile', File.basename('.profile', '.sh')
  assert_equal 'foo', File.basename('foo.', '.')
  assert_equal 'foo', File.basename('foo', '')
  assert_equal 'foo.rb', File.basename('foo.rb', '')
  assert_equal 'foo.rb', File.basename('foo.rb', '.RB') # case-sensitive
end

assert('File.basename with .* suffix') do
  assert_equal 'foo', File.basename('foo.rb', '.*')
  assert_equal 'foo.tar', File.basename('foo.tar.gz', '.*')
  assert_equal 'foo', File.basename('foo', '.*')
  assert_equal 'foo', File.basename('foo.', '.*')
  assert_equal 'foo.', File.basename('foo..', '.*')
  assert_equal 'foo', File.basename('foo.*', '.*')
  assert_equal '.profile', File.basename('.profile', '.*')
  assert_equal '.a', File.basename('.a.rb', '.*')
  assert_equal '..foo', File.basename('..foo', '.*')
  assert_equal '..foo', File.basename('..foo.rb', '.*')
  assert_equal '.', File.basename('.', '.*')
  assert_equal '..', File.basename('..', '.*')
  assert_equal '...', File.basename('...', '.*')
  assert_equal '', File.basename('', '.*')
  assert_equal '/', File.basename('/', '.*')
  assert_equal '/', File.basename('///', '.*')
  assert_equal 'foo', File.basename('/a.b/foo.rb/', '.*')
  assert_equal 'foo', File.basename('/a.b/foo/', '.*')
end

if MRubyIOTestUtil.win?
  assert('File.basename (for Windows)') do
    assert_equal '/',  File.basename('/')
    assert_equal '/',  File.basename('//a')
    assert_equal '/',  File.basename('//a/')
    assert_equal '/',  File.basename('//a/b')
    assert_equal '/',  File.basename('//a/b/')
    assert_equal 'c',  File.basename('//a/b/c')
    assert_equal 'c',  File.basename('//a/b/c/')
    assert_equal '/',  File.basename("\\\\a\\b")
    assert_equal '',   File.basename('c:')
    assert_equal '/',  File.basename('c:/')
    assert_equal 'a',  File.basename('c:/a')
    assert_equal 'a',  File.basename('c:/a/')
    assert_equal 'b',  File.basename('c:/a/b')
    assert_equal '/',  File.basename("c:\\")
  end
else
  assert('File.basename (for generic)') do
    assert_equal '/',  File.basename('/')
    assert_equal 'a',  File.basename('//a')
    assert_equal 'a',  File.basename('//a/')
    assert_equal 'b',  File.basename('//a/b')
    assert_equal 'b',  File.basename('//a/b/')
    assert_equal 'c',  File.basename('//a/b/c')
    assert_equal 'c',  File.basename('//a/b/c/')
    assert_equal 'c:', File.basename('c:')
    assert_equal 'c:', File.basename('c:/')
    assert_equal 'a',  File.basename('c:/a')
    assert_equal 'a',  File.basename('c:/a/')
    assert_equal 'b',  File.basename('c:/a/b')
  end
end

assert('File.dirname') do
  assert_equal '.',    File.dirname('')
  assert_equal '.',    File.dirname('a')
  assert_equal '/',    File.dirname('/a')
  assert_equal '/',    File.dirname('/a/')
  assert_equal 'a',    File.dirname('a/b')
  assert_equal 'a',    File.dirname('a/b/')
  assert_equal 'a/b',  File.dirname('a/b/c')
  assert_equal '/a',   File.dirname('/a/b')
  assert_equal '/a',   File.dirname('/a/b/')
  assert_equal '/a/b', File.dirname('/a/b/c')
  assert_equal '/a/b', File.dirname('/a/b/c/')
  assert_equal '/',    File.dirname('/a//')
  assert_equal '/a',   File.dirname('/a//b')
  assert_equal '/a/b', File.dirname('/a/b//c//')
end

assert('File.dirname (with level)') do
  assert_dirname_with_level '', { 0 => '.', 1 => '.', 2 => '.' }
  assert_dirname_with_level 'a', { 0 => 'a', 1 => '.', 2 => '.' }
  assert_dirname_with_level '/a', { 0 => '/a', 1 => '/', 2 => '/' }
  assert_dirname_with_level '/a/', { 0 => '/a/', 1 => '/', 2 => '/' }
  assert_dirname_with_level 'a/b', { 0 => 'a/b', 1 => 'a', 2 => '.' }
  assert_dirname_with_level 'a/b/', { 0 => 'a/b/', 1 => 'a', 2 => '.' }
  assert_dirname_with_level 'a/b/c', { 0 => 'a/b/c', 1 => 'a/b', 2 => 'a' }
  assert_dirname_with_level 'a/b/c/d', { 0 => 'a/b/c/d', 1 => 'a/b/c', 2 => 'a/b' }
end

unless MRubyIOTestUtil.win?
  assert('File.dirname (not Windows)') do
    assert_equal '/a',   File.dirname('//a//b/')
  end
else
  assert('File.dirname (on Windows)') do
    assert_equal 'c:.',           File.dirname('c:')
    assert_equal 'c:.',           File.dirname('c:a')
    assert_equal 'c:.',           File.dirname('c:a/')
    assert_equal 'c:a',           File.dirname('c:a/b')
    assert_equal 'c:/',           File.dirname('c:/')
    assert_equal 'c:/',           File.dirname('c:/a')
    assert_equal 'c:/',           File.dirname('c:/a/')
    assert_equal 'c:/a',          File.dirname('c:/a/b')
    assert_equal '//.',           File.dirname('//.')
    assert_equal '//.',           File.dirname('//./')
    assert_equal '//./a',         File.dirname('//./a')
    assert_equal '//./a',         File.dirname('//./a/')
    assert_equal '//./a',         File.dirname('//./a/b')
    assert_equal '//./a/b',       File.dirname('//./a/b/c')
    assert_equal '//?',           File.dirname('//?/')
    assert_equal '//?/a',         File.dirname('//?/a')
    assert_equal '//?/a',         File.dirname('//?/a/')
    assert_equal '//?/a',         File.dirname('//?/a/b')
    assert_equal '//host1',       File.dirname('//host1/')
    assert_equal '//host1/a',     File.dirname('//host1/a')
    assert_equal '//host1/a',     File.dirname('//host1/a/')
    assert_equal '//host1/a',     File.dirname('//host1/a/b')
  end
end

assert('File.extname') do
  assert_equal '.txt', File.extname('foo/foo.txt')
  assert_equal '.gz', File.extname('foo/foo.tar.gz')
  assert_equal '', File.extname('foo/bar')
  assert_equal '', File.extname('foo/.bar')
  assert_equal '', File.extname('foo.txt/bar')
  assert_equal '', File.extname('.foo')
  assert_equal '.rb', File.extname('.a.rb')
  assert_equal '.', File.extname('foo.')
  assert_equal '', File.extname('..')
  assert_equal '', File.extname('foo/..')
  assert_equal '', File.extname('..foo')
  assert_equal '.rb', File.extname('..foo.rb')
  assert_equal '.', File.extname('..foo.')
end

assert('File#flock') do
  skip 'flock is not implemented on this platform' unless File.method_defined?(:flock)
  f = File.open $mrbtest_io_rfname
  begin
    assert_equal(f.flock(File::LOCK_SH), 0)
    assert_equal(f.flock(File::LOCK_UN), 0)
    assert_equal(f.flock(File::LOCK_EX | File::LOCK_NB), 0)
    assert_equal(f.flock(File::LOCK_UN), 0)
  ensure
    f.close
  end
end

assert('File#atime') do
  begin
    File.open("#{$mrbtest_io_wfname}.atime", 'w') do |f|
      assert_equal Time, f.mtime.class
      File.open("#{$mrbtest_io_wfname}.atime", 'r') do |f2|
        assert_equal true, f.atime == f2.atime
      end
    end
  ensure
    File.delete("#{$mrbtest_io_wfname}.atime")
  end
end

assert('File#ctime') do
  begin
    File.open("#{$mrbtest_io_wfname}.ctime", 'w') do |f|
      assert_equal Time, f.ctime.class
      File.open("#{$mrbtest_io_wfname}.ctime", 'r') do |f2|
        assert_equal true, f.ctime == f2.ctime
      end
    end
  ensure
    File.delete("#{$mrbtest_io_wfname}.ctime")
  end
end

assert('File#mtime') do
  begin
    File.open("#{$mrbtest_io_wfname}.mtime", 'w') do |f|
      assert_equal Time, f.mtime.class
      File.open("#{$mrbtest_io_wfname}.mtime", 'r') do |f2|
        assert_equal true, f.mtime == f2.mtime
      end
    end
  ensure
    File.delete("#{$mrbtest_io_wfname}.mtime")
  end
end

assert('File.utime') do
  path = "#{$mrbtest_io_wfname}.utime"
  File.write(path, "")
  begin
    assert_equal 1, File.utime(1000000000, 1234567890, path)
    File.open(path) { |f| assert_equal 1234567890, f.mtime.to_i }
    assert_equal 1, File.utime(Time.at(1300000000), Time.at(1400000000, 500000), path)
    File.open(path) { |f| assert_equal 1400000000, f.mtime.to_i }
    if Object.const_defined?(:Float)
      File.utime(0, 1500000000.75, path)
      File.open(path) { |f| assert_equal 1500000000, f.mtime.to_i }
      # before the Epoch: -1.5 is 2 seconds back plus half a second;
      # _utime() on Windows refuses a time before the Epoch
      unless MRubyIOTestUtil.win?
        File.utime(0, -1.5, path)
        File.open(path) { |f| assert_equal(-2, f.mtime.to_i) }
      end
    end
    now = Time.now.to_i
    File.utime(nil, nil, path)
    File.open(path) { |f| assert_true now - 1 <= f.mtime.to_i }
    File.utime(0, 1234567890, path)
    File.utime(0, nil, path)
    File.open(path) { |f| assert_true now - 1 <= f.mtime.to_i }
    assert_equal 2, File.utime(0, 0, path, path)
    assert_equal 0, File.utime(0, 0)
    assert_raise(Errno::ENOENT) { File.utime(0, 0, "#{path}.none") }
    assert_raise(TypeError) { File.utime("0", 0, path) }
  ensure
    File.delete(path)
  end
end

assert('File#size and File#truncate') do
  fname = "#{$mrbtest_io_wfname}.resize"
  begin
    File.open(fname, 'w') do |f|
      assert_equal 0, f.size
      assert_equal 0, f.truncate(100)
      assert_equal 100, f.size
      assert_equal 0, f.pos
      assert_equal 0, f.truncate(5)
      assert_equal 5, f.size
    end
  ensure
    File.delete(fname)
  end
end

assert('File.join') do
  assert_equal "a/b", File.join("a//", "/b")
  assert_equal "a/", File.join("a//", "/")
  assert_equal "/a/b/", File.join("/a//", "/b/")
  assert_equal "a//b", File.join("a//", "b")

  assert_equal "", File.join()
  assert_equal "a", File.join("a")
  assert_equal "/a", File.join("/a")
  assert_equal "a/", File.join("a/")
  assert_equal "a/b/c", File.join("a", "b", "c")
  assert_equal "/a/b/c", File.join("/a", "b", "c")
  assert_equal "a/b/c/", File.join("a", "b", "c/")
  assert_equal "a/b/c", File.join("a/", "/b/", "/c")
  assert_equal "a/b/c", File.join(["a", "b", "c"])
  assert_equal "a/b/c", File.join("a", ["b", ["c"]])

  a = ["a"]
  assert_equal "a/a", File.join(a, a)
  a << a
  assert_raise(ArgumentError) { File.join(a) }
  b = ["b"]
  b << [b]
  assert_raise(ArgumentError) { File.join("x", b) }
end

class MRubyIOTestGrowingPath
  def initialize(ary); @ary = ary; end
  def to_path; 8.times { @ary << "c" }; "a"; end
end

assert('File.join with a to_path that grows the array being joined') do
  ary = ["b"]
  ary.unshift(MRubyIOTestGrowingPath.new(ary))
  assert_equal "a/b" + "/c" * 8, File.join(ary)
end

class MRubyIOTestPathScan
  attr_reader :found
  def initialize(first = nil); @first = first; end
  def to_path
    return (@s = "a".dup) unless @first
    s = @first.instance_eval { @s }
    @found = 0
    ObjectSpace.each_object(Array) { |a| @found += 1 if a.any? { |e| e.equal?(s) } }
    "b"
  end
end

assert('File.join keeps the components it gathered out of ObjectSpace') do
  first = MRubyIOTestPathScan.new
  second = MRubyIOTestPathScan.new(first)
  assert_equal "a/b", File.join(first, second)
  assert_equal 0, second.found
end

assert('File.realpath') do
  dir = MRubyIOTestUtil.mkdtemp("mruby-io-test.XXXXXX")
  begin
    sep = File::ALT_SEPARATOR || File::SEPARATOR
    relative_path = "#{File.basename(dir)}#{sep}realpath_test"
    path = "#{MRubyIOTestUtil.getwd}#{sep}#{relative_path}"
    File.open(path, "w"){}
    assert_equal path, File.realpath(relative_path)

    unless MRubyIOTestUtil.win?
      path1 = File.realpath($mrbtest_io_rfname)
      path2 = File.realpath($mrbtest_io_symlinkname)
      assert_equal path1, path2
    end
  ensure
    File.delete path rescue nil
    MRubyIOTestUtil.rmdir dir
  end

  assert_raise(ArgumentError) { File.realpath("TO\0DO") }
end

assert("File.readlink") do
  begin
    exp = File.basename($mrbtest_io_rfname)
    act = File.readlink($mrbtest_io_symlinkname)
    assert_equal exp, act
  rescue NotImplementedError => e
    skip e.message
  end
end

assert("File.readlink fails with non-symlink") do
  begin
    e2 = nil
    assert_raise(Errno::EINVAL) {
      begin
        File.readlink($mrbtest_io_rfname)
      rescue NotImplementedError => e
        e2 = e
      end
    }
    raise e2 if e2
  rescue NotImplementedError => e
    skip e.message
  end
end

if MRubyIOTestUtil.win?
  assert('File.expand_path (for windows)') do
    drive = MRubyIOTestUtil.getwd[0, 2]
    alt1 = (drive.downcase != "c:") ? "c:" : "x:"
    alt2 = (drive.downcase != "d:") ? "d:" : "y:"

    assert_equal "#{drive}/",    File.expand_path("..", "/tmp"),       "parent path with base_dir (1)"
    assert_equal "#{drive}/tmp", File.expand_path("..", "/tmp/mruby"), "parent path with base_dir (2)"

    assert_equal "#{drive}/home", File.expand_path("/home"),      "absolute"
    assert_equal "#{drive}/home", File.expand_path("/home", "."), "absolute with base_dir"

    assert_equal "#{drive}/hoge", File.expand_path("/tmp/..//hoge")
    assert_equal "//tmp/hoge", File.expand_path("////tmp/..///////hoge")

    assert_equal "#{drive}/", File.expand_path("../../../..", "/")

    assert_equal "#{drive}/", File.expand_path(([".."] * 100).join("/"))

    assert_equal "#{alt1}/x/y", File.expand_path("#{alt1}y", "/x")
    assert_equal "#{alt2}/x/y", File.expand_path("#{alt2}y", "/x")
    assert_equal "#{alt1}/x", File.expand_path("#{alt1}x", "#{alt2}y")
    assert_equal "#{alt1}/y/x", File.expand_path("#{alt1}x", "./y")
  end
else
  assert('File.expand_path') do
    assert_equal "/",    File.expand_path("..", "/tmp"),       "parent path with base_dir (1)"
    assert_equal "/tmp", File.expand_path("..", "/tmp/mruby"), "parent path with base_dir (2)"

    assert_equal "/home", File.expand_path("/home"),      "absolute"
    assert_equal "/home", File.expand_path("/home", "."), "absolute with base_dir"

    assert_equal "/hoge", File.expand_path("/tmp/..//hoge")
    assert_equal "/hoge", File.expand_path("////tmp/..///////hoge")

    assert_equal "/", File.expand_path("../../../..", "/")

    assert_equal "/", File.expand_path(([".."] * 100).join("/"))

    assert_equal "/x/c:y", File.expand_path("c:y", "/x")
  end
end

assert('File.expand_path, File.absolute_path and File.realpath take nil for no directory') do
  assert_equal File.expand_path("x"), File.expand_path("x", nil)
  assert_equal File.absolute_path("x"), File.absolute_path("x", nil)
  assert_equal File.realpath("."), File.realpath(".", nil)
  assert_raise(TypeError) { File.expand_path(nil, nil) }
end

assert('File.expand_path (with getenv(3))') do
  skip unless MRubyIOTestUtil.const_defined?(:ENV_HOME)

  assert_equal MRubyIOTestUtil::ENV_HOME, File.expand_path("~/"),      "home"
  assert_equal MRubyIOTestUtil::ENV_HOME, File.expand_path("~/", "/"), "home with base_dir"

  assert_equal "#{MRubyIOTestUtil::ENV_HOME}/user", File.expand_path("user", MRubyIOTestUtil::ENV_HOME), "relative with base_dir"
end

assert('File.absolute_path') do
  assert_equal File.expand_path("./~"), File.absolute_path("~")
  assert_equal File.expand_path("./~user1"), File.absolute_path("~user1")
end

if MRubyIOTestUtil.win?
  assert('File.absolute_path? (for windows)') do
    assert_true File.absolute_path?("c:/")
    assert_true File.absolute_path?("c:/a")
    assert_true File.absolute_path?("//")
    assert_true File.absolute_path?("//?")
    assert_true File.absolute_path?("//?/")
    assert_false File.absolute_path?("")
    assert_false File.absolute_path?("/")
    assert_false File.absolute_path?("c:")
  end
else
  assert('File.absolute_path?') do
    assert_true File.absolute_path?("/")
    assert_true File.absolute_path?("/a")
    assert_true File.absolute_path?("/a/b/")
    assert_false File.absolute_path?("")
    assert_false File.absolute_path?("a")
    assert_false File.absolute_path?("a/b/")
    assert_false File.absolute_path?("c:/")
  end
end

assert('File.path') do
  assert_equal "", File.path("")
  assert_equal "a/b/c", File.path("a/b/c")
  assert_equal "a/../b/./c", File.path("a/../b/./c")
  assert_raise(TypeError) { File.path(nil) }
  assert_raise(TypeError) { File.path(123) }
end

assert('File.symlink') do
  target_name = "/usr/bin"
  if !File.exist?(target_name)
    skip("target directory of File.symlink is not found")
  end

  begin
    tmpdir = MRubyIOTestUtil.mkdtemp("mruby-io-test.XXXXXX")
  rescue => e
    skip e.message
  end

  symlink_name = "#{tmpdir}/test-bin-dummy"
  begin
    assert_equal 0, File.symlink(target_name, symlink_name)
    assert_equal true, File.symlink?(symlink_name)
  rescue NotImplementedError => e
    skip e.message
  ensure
    File.delete symlink_name rescue nil
    MRubyIOTestUtil.rmdir tmpdir rescue nil
  end
end

assert('File.chmod') do
  path = "#{$mrbtest_io_wfname}.chmod-test"
  File.open(path, 'w') {}
  begin
    assert_equal 1, File.chmod(0400, path)
    # An execute bit is nothing a Windows mode carries; the call takes it
    # and leaves the file writable rather than refusing the mode.
    assert_equal 1, File.chmod(0755, path)
    File.open(path, 'w') {}
  ensure
    # On Windows, must restore write permission before deletion
    File.chmod(0600, path) rescue nil
    File.delete(path)
  end
end

assert('File#chmod') do
  skip 'no fchmod here' unless File.method_defined?(:chmod)

  path = "#{$mrbtest_io_wfname}.fchmod-test"
  file = File.open(path, 'w')
  begin
    assert_equal 0, file.chmod(0700)
    # a file is executable by its extension on Windows
    assert_true File.executable?(path) unless MRubyIOTestUtil.win?
    assert_equal 0, file.chmod(0600)
    assert_false File.executable?(path)
    assert_true File.writable?(path)
    assert_raise(TypeError) { file.chmod('0600') }
    file.close
    assert_raise(IOError) { file.chmod(0600) }
  ensure
    file.close unless file.closed?
    File.chmod(0600, path) rescue nil
    File.delete(path)
  end
end

assert('File#chmod changes the open file, not one its path names later') do
  skip 'no fchmod here' unless File.method_defined?(:chmod)
  # both are in other gems
  skip 'needs Dir and File.stat' unless Object.const_defined?(:Dir) && File.respond_to?(:stat)

  dir = "#{$mrbtest_io_wfname}.fchmod-dir"
  pwd = Dir.pwd
  Dir.mkdir(dir)
  begin
    Dir.chdir(dir)
    Dir.mkdir('sub')
    File.open('item', 'w') {}
    File.open('sub/item', 'w') {}
    File.open('item') do |f|       # to read, which is enough
      Dir.chdir('sub')
      assert_equal 0, f.chmod(0400)
    end
    Dir.chdir('..')
    assert_equal 0, File.stat('item').mode & 0200
    assert_not_equal 0, File.stat('sub/item').mode & 0200
    File.open('item') { |f| f.chmod(0600) }
    assert_not_equal 0, File.stat('item').mode & 0200
  ensure
    ['item', 'sub/item'].each { |f| File.chmod(0600, f) rescue nil; File.delete(f) rescue nil }
    Dir.rmdir('sub') rescue nil
    Dir.chdir(pwd)
    Dir.rmdir(dir)
  end
end

assert('File.chown') do
  skip 'no owners here' unless File.respond_to?(:chown)

  path = "#{$mrbtest_io_wfname}.chown-test"
  File.open(path, 'w') {}
  begin
    # nil and -1 leave the owner or the group as it is
    assert_equal 1, File.chown(nil, nil, path)
    assert_equal 2, File.chown(-1, nil, path, path)
    assert_equal 0, File.chown(nil, nil)
    assert_raise(TypeError) { File.chown('root', nil, path) }
    # made out here, as they raise RangeError themselves in a build with
    # neither the Integer nor the bigint for them
    max, min = (2**32 - 1 rescue nil), (-2**31 - 1 rescue nil)
    if max && min
      assert_equal 0, File.chown(max, max)
      assert_raise(RangeError) { File.chown(max + 1, nil, path) }
      assert_raise(RangeError) { File.chown(nil, min, path) }
    end
    assert_raise(ArgumentError) { File.chown(nil) }
  ensure
    File.delete(path)
  end
  assert_raise(Errno::ENOENT) { File.chown(nil, nil, path) }
end

assert('File#chown') do
  skip 'no owners here' unless File.method_defined?(:chown)

  path = "#{$mrbtest_io_wfname}.fchown-test"
  file = File.open(path, 'w')
  begin
    assert_equal 0, file.chown(nil, nil)
    assert_equal 0, file.chown(-1, -1)
    assert_raise(TypeError) { file.chown(nil, 'wheel') }
    file.close
    assert_raise(IOError) { file.chown(nil, nil) }
  ensure
    file.close unless file.closed?
    File.delete(path)
  end
end

assert('File.open - a mode with an execute bit') do
  path = "#{$mrbtest_io_wfname}.exec-test"
  begin
    File.open(path, 'w', 0755) { |f| f.write 'x' }
    assert_equal 'x', File.open(path) { |f| f.read }
  ensure
    File.chmod(0600, path) rescue nil
    File.delete(path) rescue nil
  end
end

assert('File#inspect') do
  f = File.new($mrbtest_io_rfname)
  assert_equal "#<File:#{$mrbtest_io_rfname}>", f.inspect
  f.close
  assert_equal "#<File:#{$mrbtest_io_rfname} (closed)>", f.inspect

  fd = IO.sysopen($mrbtest_io_rfname)
  f = File.new(fd)
  assert_equal "#<File:fd #{fd}>", f.inspect
  f.close
  assert_equal "#<File:(closed)>", f.inspect
end

assert('File.new with perm:') do
  path = "#{$mrbtest_io_wfname}.perm-test"
  probe = "#{$mrbtest_io_wfname}.perm-probe"
  begin
    # where the caller writes whatever the bits say (root), a read-only
    # file tells nothing; see File.umask below
    File.open(probe, 'w') {}
    File.chmod(0400, probe)
    enforced = begin
      File.open(probe, 'w') {}
      false
    rescue Errno::EACCES
      true
    end

    f = File.new(path, File::WRONLY | File::CREAT | File::EXCL, perm: 0400)
    f.write "a"
    f.close
    assert_equal "a", File.read(path)
    assert_raise(Errno::EACCES) { File.open(path, 'w') {} } if enforced
    assert_raise(ArgumentError) { File.new(path, "r", 0644, perm: 0600) }
    File.new(path, "r", 0644, perm: nil).close
  ensure
    File.chmod(0600, path) rescue nil
    File.chmod(0600, probe) rescue nil
    File.delete(path) rescue nil
    File.delete(probe) rescue nil
  end
end

assert('File.umask') do
  path = "#{$mrbtest_io_wfname}.umask-test"
  probe = "#{$mrbtest_io_wfname}.umask-probe"
  old = File.umask
  begin
    # A caller that overrides permissions, root on POSIX, writes to a file
    # whatever its bits say, so a read-only file is asked first whether it
    # refuses this one; the second half means nothing where it does not.
    File.open(probe, 'w') {}
    File.chmod(0400, probe)
    enforced = begin
      File.open(probe, 'w') {}
      false
    rescue Errno::EACCES
      true
    end

    # 0022 keeps the owner's write bit, so the file it made opens for writing
    File.umask(0022)
    File.open(path, 'w') {}
    assert_nothing_raised { File.open(path, 'w') {} }
    File.delete(path)

    if enforced
      # 0222 takes it from everyone, so the file it made refuses to
      File.umask(0222)
      File.open(path, 'w') {}
      assert_raise(Errno::EACCES) { File.open(path, 'w') {} }
    end
  ensure
    File.umask(old)
    [probe, path].each do |f|
      File.chmod(0600, f) rescue nil
      File.delete(f) rescue nil
    end
  end
end

assert('File.open with "x" mode') do
  File.unlink $mrbtest_io_wfname rescue nil
  assert_nothing_raised do
    File.open($mrbtest_io_wfname, "wx") {}
  end
  assert_raise(Errno::EEXIST) do
    File.open($mrbtest_io_wfname, "wx") {}
  end

  File.unlink $mrbtest_io_wfname rescue nil
  assert_nothing_raised do
    File.open($mrbtest_io_wfname, "w+x") {}
  end
  assert_raise(Errno::EEXIST) do
    File.open($mrbtest_io_wfname, "w+x") {}
  end

  assert_raise(ArgumentError) do
    File.open($mrbtest_io_wfname, "rx") {}
  end

  assert_raise(ArgumentError) do
    File.open($mrbtest_io_wfname, "ax") {}
  end
end

assert('File.birthtime and File#birthtime') do
  path = "#{$mrbtest_io_wfname}.birth"
  File.open(path, "w") {}
  begin
    birth = File.birthtime(path)
    assert_equal Time, birth.class
    assert_true birth <= File.mtime(path)
    File.open(path) do |f|
      assert_equal birth, f.birthtime
      # an IO is asked for its file's time
      assert_equal birth, File.birthtime(f)
    end
    assert_raise(Errno::ENOENT) { File.birthtime("#{path}.none") }
  rescue NotImplementedError => e
    skip e.message
  ensure
    File.delete(path)
  end
end

assert('File.atime, File.mtime and File.ctime') do
  path = "#{$mrbtest_io_wfname}.times"
  File.open(path, "w") {}
  begin
    File.utime(1000000000, 1100000000, path)
    assert_equal Time, File.atime(path).class
    assert_equal 1000000000, File.atime(path).to_i
    assert_equal 1100000000, File.mtime(path).to_i
    assert_equal Time, File.ctime(path).class
    File.open(path) do |f|
      assert_equal f.mtime, File.mtime(path)
      assert_equal f.ctime, File.ctime(path)
      # an IO is asked for its file's times
      assert_equal 1100000000, File.mtime(f).to_i
    end
  ensure
    File.delete(path)
  end
  assert_raise(Errno::ENOENT) { File.mtime(path) }
  assert_raise(Errno::ENOENT) { File.atime(path) }
  assert_raise(Errno::ENOENT) { File.ctime(path) }
end

assert('File times keep the fraction of the second') do
  skip "whole seconds on Windows" if MRubyIOTestUtil.win?

  path = "#{$mrbtest_io_wfname}.fraction"
  File.open(path, "w") {}
  begin
    File.utime(Time.at(1000000000, 250000), Time.at(1100000000, 123456), path)
    assert_equal 250000, File.atime(path).usec
    assert_equal 123456, File.mtime(path).usec
    assert_equal Time.at(1100000000, 123456), File.mtime(path)
    File.open(path) do |f|
      assert_equal 1100000000, f.mtime.to_i
      assert_equal 123456, f.mtime.usec
      assert_equal 250000, f.atime.usec
      assert_equal f.ctime, File.ctime(path)
    end
    File.utime(0, Time.at(1100000000, 123457), path)
    assert_true File.mtime(path) > Time.at(1100000000, 123456)
    # before the Epoch
    File.utime(0, Time.at(-2, 500000), path)
    assert_equal Time.at(-2, 500000), File.mtime(path)
  ensure
    File.delete(path)
  end
end

# an object that stands for a path, as a Pathname does
class MRubyIOTestPath
  def initialize(path)
    @path = path
  end

  def to_path
    @path
  end
end

assert('File methods take an object with to_path for a path') do
  rfname = $mrbtest_io_rfname
  path = MRubyIOTestPath.new(rfname)
  assert_equal rfname, File.path(path)
  assert_true File.exist?(path)
  assert_true File.file?(path)
  assert_false File.directory?(path)
  assert_equal $mrbtest_io_msg.size, File.size(path)
  assert_equal File.basename(rfname), File.basename(path)
  assert_equal File.basename(rfname, ".*"), File.basename(path, ".*")
  assert_equal File.dirname(rfname), File.dirname(path)
  assert_equal File.extname(rfname), File.extname(path)
  assert_equal File.split(rfname), File.split(path)
  assert_equal File.expand_path(rfname), File.expand_path(path)
  # an absolute directory the platform spells its own way
  dir = File.dirname(File.expand_path(rfname))
  assert_equal File.expand_path("x", dir), File.expand_path("x", MRubyIOTestPath.new(dir))
  assert_equal File.realpath(rfname), File.realpath(path)
  assert_equal "a/b/c", File.join(MRubyIOTestPath.new("a"), ["b", MRubyIOTestPath.new("c")])
  assert_true File.absolute_path?(MRubyIOTestPath.new(dir))
  assert_raise(TypeError) { File.exist?(Object.new) }
  assert_raise(TypeError) { File.path(1) }
end

assert('File.open takes an object with to_path for a path') do
  path = MRubyIOTestPath.new($mrbtest_io_rfname)
  File.open(path) do |f|
    assert_equal $mrbtest_io_rfname, f.path
    assert_equal $mrbtest_io_msg, f.read
  end
  assert_equal $mrbtest_io_msg, File.read(path)
  # a File stands for its path
  File.open($mrbtest_io_rfname) do |f|
    assert_equal $mrbtest_io_rfname, File.path(f)
    File.open(f) { |g| assert_equal $mrbtest_io_msg, g.read }
  end
end

assert('File.chmod, File.rename and File.delete take an object with to_path') do
  wfname = $mrbtest_io_wfname
  moved = wfname + ".moved"
  File.open(wfname, "w") {}
  assert_equal 1, File.chmod(0644, MRubyIOTestPath.new(wfname))
  assert_equal 0, File.rename(MRubyIOTestPath.new(wfname), MRubyIOTestPath.new(moved))
  assert_true File.exist?(moved)
  assert_equal 1, File.delete(MRubyIOTestPath.new(moved))
  assert_false File.exist?(moved)
end

# a path whose to_path runs a block first
class MRubyIOTestPathHook < MRubyIOTestPath
  def initialize(path, &hook)
    super(path)
    @hook = hook
  end

  def to_path
    @hook.call
    super
  end
end

assert('File.expand_path, File.absolute_path and File.basename read a string argument after to_path') do
  # to_path moves the other argument out of its embedded buffer, so a pointer
  # taken before it no longer points at the string's bytes
  long = "/" + "b" * 100
  dir = "/a"
  assert_equal File.expand_path("x", long),
               File.expand_path(MRubyIOTestPathHook.new("x") { dir.replace(long) }, dir)
  dir = "/a"
  assert_equal File.absolute_path("x", long),
               File.absolute_path(MRubyIOTestPathHook.new("x") { dir.replace(long) }, dir)
  sfx = ".rb"
  ext = "g" * 100
  assert_equal "foo", File.basename(MRubyIOTestPathHook.new("d/foo" + ext) { sfx.replace(ext) }, sfx)
end

assert('File.chmod and File.chown hold all of their names while to_path runs') do
  path = "#{$mrbtest_io_wfname}.names-test"
  calls = 0
  name = MRubyIOTestPathHook.new(path) do
    calls += 1
    GC.start
    # takes the memory of a list of names that was freed
    Array.new(50) { Array.new(4) }
  end
  File.open(path, "w") {}
  begin
    assert_equal 4, File.chmod(0600, name, name, name, name)
    assert_equal 4, calls
    if File.respond_to?(:chown)
      assert_equal 4, File.chown(nil, nil, name, name, name, name)
      assert_equal 8, calls
    end
  ensure
    File.delete(path)
  end
end

MRubyIOTestUtil.io_test_cleanup
