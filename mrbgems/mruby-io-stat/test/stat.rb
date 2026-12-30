##
# File::Stat of mruby-io-stat

$stat_test_count = 0

def stat_test_file
  $stat_test_count += 1
  path = "mruby-io-stat-test-#{$stat_test_count}"
  File.open(path, "w") { |io| io.write "hello" }
  yield path
ensure
  File.delete(path) rescue nil
end

def stat_test_win?
  !File::ALT_SEPARATOR.nil?
end

assert("File.stat") do
  stat_test_file do |path|
    st = File.stat(path)
    assert_kind_of File::Stat, st
    assert_equal 5, st.size
    assert_true st.file?
    assert_false st.directory?
    assert_equal "file", st.ftype
    assert_equal 5, st.size?
    assert_false st.zero?
    assert_kind_of Integer, st.dev
    assert_kind_of Integer, st.ino
    assert_kind_of Integer, st.nlink
    assert_kind_of Integer, st.uid
    assert_kind_of Integer, st.gid
    assert_kind_of Integer, st.blksize
    assert_kind_of Integer, st.blocks
    assert_equal File.mtime(path), st.mtime
    assert_equal File.atime(path), st.atime
    assert_equal File.ctime(path), st.ctime
  end
  assert_raise(SystemCallError) { File.stat("mruby-io-stat-test-none") }
end

assert("File::Stat.new") do
  stat_test_file do |path|
    st = File::Stat.new(path)
    assert_equal 5, st.size
    assert_equal File.stat(path).ino, st.ino
  end
  assert_raise(SystemCallError) { File::Stat.new("mruby-io-stat-test-none") }
end

assert("File::Stat of a directory") do
  st = File.stat(".")
  assert_true st.directory?
  assert_false st.file?
  assert_equal "directory", st.ftype
end

assert("File::Stat of an empty file") do
  stat_test_file do |path|
    File.open(path, "w") {}
    st = File.stat(path)
    assert_true st.zero?
    assert_nil st.size?
  end
end

assert("IO#stat") do
  stat_test_file do |path|
    File.open(path) do |io|
      st = io.stat
      assert_equal 5, st.size
      assert_equal File.stat(path).ino, st.ino unless stat_test_win?
    end
  end
end

assert("File.lstat and File#lstat") do
  skip "no symbolic links" unless File.respond_to?(:symlink)
  stat_test_file do |path|
    link = "#{path}-link"
    begin
      File.symlink(path, link)
      assert_true File.lstat(link).symlink?
      assert_equal "link", File.lstat(link).ftype
      assert_false File.stat(link).symlink?
      assert_true File.stat(link).file?
      File.open(link) do |io|
        assert_true io.lstat.symlink?
        assert_false io.stat.symlink?
      end
    ensure
      File.delete(link) rescue nil
    end
  end
end

assert("File::Stat#mode and permission bits") do
  skip "no permission bits for others" if stat_test_win?
  stat_test_file do |path|
    File.chmod(0644, path)
    st = File.stat(path)
    assert_equal 0100644, st.mode
    assert_equal 0644, st.world_readable?
    assert_nil st.world_writable?
    assert_false st.setuid?
    assert_false st.setgid?
    assert_false st.sticky?
    File.chmod(0600, path)
    assert_nil File.stat(path).world_readable?
  end
end

assert("File::Stat#owned?, readable?, writable?, executable?") do
  skip "the port cannot tell who owns a file" unless File::Stat.method_defined?(:owned?)
  stat_test_file do |path|
    File.chmod(0644, path)
    st = File.stat(path)
    assert_true st.owned?
    assert_true st.readable?
    assert_true st.writable?
    assert_false st.executable?
    File.chmod(0755, path)
    assert_true File.stat(path).executable?
  end
end

assert("File::Stat#<=>") do
  stat_test_file do |path|
    a = File.stat(path)
    b = File.stat(path)
    assert_equal 0, a <=> b
    assert_true a == b
    assert_nil a <=> 1
  end
end

assert("File::Stat times keep the fraction of the second") do
  skip "whole seconds on Windows" if stat_test_win?
  stat_test_file do |path|
    File.utime(Time.at(1000000000, 250000), Time.at(1100000000, 123456), path)
    a = File.stat(path)
    assert_equal 250000, a.atime.usec
    assert_equal 123456, a.mtime.usec
    assert_equal File.ctime(path), a.ctime
    File.utime(0, Time.at(1100000000, 123457), path)
    b = File.stat(path)
    assert_equal(-1, a <=> b)
    assert_true a < b
  end
end

assert("File::Stat#dup") do
  stat_test_file do |path|
    a = File.stat(path)
    b = a.dup
    assert_equal a.ino, b.ino
    assert_equal a.size, b.size
  end
end

assert("File::Stat#inspect") do
  stat_test_file do |path|
    s = File.stat(path).inspect
    assert_equal "#<File::Stat dev=0x", s[0, 19]
    assert_true s.include?("size=5")
  end
end
