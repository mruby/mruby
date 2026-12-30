##
# IO.popen with the commands Process.spawn takes

module PopenTestUtil
  def self.reason
    return "IO.popen is not available" unless IO.respond_to?(:_popen)
    # not where the port has no spawn, or mruby-io is there for the tests only
    return "IO.popen does not use Process.spawn" unless Process.respond_to?(:__popen_io)
    nil
  end

  def self.read(*args, **opts)
    IO.popen(*args, **opts) { |io| io.read }
  end
end

assert('IO.popen runs an Array without a shell') do
  skip PopenTestUtil.reason if PopenTestUtil.reason
  assert_equal "a b $HOME *\n", PopenTestUtil.read(["echo", "a b", "$HOME", "*"])
  assert_equal "\n", PopenTestUtil.read(["echo"])
  assert_equal "zz\n", PopenTestUtil.read([["sh", "zz"], "-c", 'echo "$0"'])
  # one element is a program too, not a command line
  assert_raise(Errno::ENOENT) { IO.popen(["echo hi"]) }
  assert_raise(Errno::ENOENT) { IO.popen(["-"]) }
end

assert('IO.popen with an Array sets $? and the pid') do
  skip PopenTestUtil.reason if PopenTestUtil.reason
  io = IO.popen(["sh", "-c", "exit 3"])
  pid = io.pid
  assert_kind_of Integer, pid
  io.close
  assert_equal 3, $?.exitstatus
  assert_equal pid, $?.pid
end

assert('IO.popen with an Array and a mode') do
  skip PopenTestUtil.reason if PopenTestUtil.reason
  twoway = Proc.new do |io|
    io.write "abc"
    io.close_write
    io.read
  end
  assert_equal "abc", IO.popen(["cat"], "r+", &twoway)
  assert_equal "abc", IO.popen(["cat"], mode: "r+", &twoway)
  assert_equal "abc", IO.popen(["cat"], File::RDWR, &twoway)
  r, w = IO.pipe
  IO.popen(["cat"], "w", out: w) { |io| io.write "to the child" }
  w.close
  assert_equal "to the child", r.read
  r.close
  assert_raise(ArgumentError) { IO.popen(["echo"], "zz") }
  assert_raise(TypeError) { IO.popen(["echo"], false) }
  assert_raise(TypeError) { IO.popen(["echo"], mode: false) }
  # a + of the encodings is no access
  assert_equal "", PopenTestUtil.read(["cat"], "r:UTF-8:+", in: "/dev/null")
  assert_raise(ArgumentError) { IO.popen(["echo"], "r", mode: "r") }
  assert_raise(ArgumentError) { IO.popen(["echo", { mode: "r" }]) }
end

assert('IO.popen with an environment') do
  skip PopenTestUtil.reason if PopenTestUtil.reason
  assert_equal "1\n", PopenTestUtil.read({ "X" => "1" }, "echo $X")
  assert_equal "1\n", PopenTestUtil.read({ "X" => "1" }, ["sh", "-c", "echo $X"], "r")
  assert_equal "1\n", PopenTestUtil.read([{ "X" => "1" }, "sh", "-c", "echo $X"])
  assert_equal "[]\n", PopenTestUtil.read({ "HOME" => nil }, "echo [$HOME]")
  assert_equal "[] 1\n", PopenTestUtil.read({ "X" => "1" }, "echo [$HOME] $X", unsetenv_others: true)
  assert_equal "[]\n", PopenTestUtil.read(["sh", "-c", "echo [$HOME]", { unsetenv_others: true }])
end

assert('IO.popen takes the redirections of Process.spawn') do
  skip PopenTestUtil.reason if PopenTestUtil.reason
  both = "echo e >&2; echo o"
  assert_equal "e\no\n", PopenTestUtil.read(both, err: [:child, :out])
  assert_equal "e\no\n", PopenTestUtil.read(["sh", "-c", both], err: [:child, :out])
  assert_equal "e\no\n", PopenTestUtil.read(["sh", "-c", both, { err: [:child, :out] }])
  assert_equal "o\n", PopenTestUtil.read(["sh", "-c", both], err: "/dev/null")
  assert_equal "", PopenTestUtil.read(["cat"], in: "/dev/null")
end

assert('IO.popen refuses a redirection of the end it holds') do
  skip PopenTestUtil.reason if PopenTestUtil.reason
  assert_raise(ArgumentError) { IO.popen("echo o", out: "/dev/null") }
  assert_raise(ArgumentError) { IO.popen(["cat"], "w", in: "/dev/null") }
  assert_raise(ArgumentError) { IO.popen("echo o", 1 => "/dev/null") }
  assert_raise(ArgumentError) { IO.popen(["cat"], "w", 0 => "/dev/null") }
  assert_raise(ArgumentError) { IO.popen(["cat"], "r+", [:err, :in] => "/dev/null") }
end

assert('IO.popen redirects a descriptor its pipes have here') do
  skip PopenTestUtil.reason if PopenTestUtil.reason
  r, w = IO.pipe
  first = r.fileno
  r.close
  w.close
  # more than the pipes take, so one of them is theirs
  fd = first
  while fd < first + 6
    assert_equal "x\n", PopenTestUtil.read(["echo", "x"], fd => "/dev/null")
    out = IO.popen(["cat"], "r+", fd => "/dev/null") do |io|
      io.write "y"
      io.close_write
      io.read
    end
    assert_equal "y", out
    fd += 1
  end
end

assert('IO.popen does not wait for a byte order mark') do
  skip PopenTestUtil.reason if PopenTestUtil.reason
  # as in CRuby, the mark is not skipped: it was read before the child started
  assert_equal "\xEF\xBB\xBFhi", PopenTestUtil.read(["printf", '\357\273\277hi'], "r:bom|utf-8")
  assert_equal "hi", PopenTestUtil.read("printf hi", "r:BOM|UTF-8")
  assert_equal "hi", PopenTestUtil.read("printf hi", "r:BOM|BOM|UTF-8")
end

assert('IO.popen leaves its arguments alone') do
  skip PopenTestUtil.reason if PopenTestUtil.reason
  cmd = [{ "X" => "1" }, "sh", "-c", "echo $X", { err: [:child, :out] }]
  assert_equal "1\n", PopenTestUtil.read(cmd)
  assert_equal [{ "X" => "1" }, "sh", "-c", "echo $X", { err: [:child, :out] }], cmd
end

assert('IO.popen refuses what is no command') do
  skip PopenTestUtil.reason if PopenTestUtil.reason
  assert_raise(ArgumentError) { IO.popen([]) }
  assert_raise(TypeError) { IO.popen(["echo", 1]) }
  assert_raise(TypeError) { IO.popen(nil) }
end

assert('IO.popen closes the pipes of a command it cannot start') do
  skip PopenTestUtil.reason if PopenTestUtil.reason
  # the descriptors two pipes get, which a leaked one would shift
  free = Proc.new do
    ios = IO.pipe + IO.pipe
    fds = ios.map { |io| io.fileno }
    ios.each { |io| io.close }
    fds
  end
  # which would close a leaked one, too
  disabled = GC.disable
  begin
    before = free.call
    3.times { assert_raise(Errno::ENOENT) { IO.popen(["no-such-command"], "r+") } }
    assert_equal before, free.call
  ensure
    GC.enable unless disabled
  end
end

assert('IO.popen("-") and a command line still work') do
  skip PopenTestUtil.reason if PopenTestUtil.reason
  assert_equal "x\n", PopenTestUtil.read("echo x")
  assert_equal "x\n", `echo x`
  out = IO.popen("-") { |io| io ? io.read : $stdout.write("child") }
  assert_equal "child", out
end
