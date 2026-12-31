##
# Process.spawn, Kernel#spawn and Kernel#system Test

module SpawnTestUtil
  # Why a test that needs a child is skipped: the Windows port has no spawn
  # yet (Process.spawn raises NotImplementedError there), and mruby-process
  # declares no wait there.
  def self.reason
    return "Process.spawn is not available" unless Process.respond_to?(:__spawn)
    return "Process.waitpid is not available" unless Process.respond_to?(:waitpid)
    nil
  end

  # Run the command spawn takes with its output sent to a pipe, wait for it,
  # and return what it wrote
  def self.output(*args, **opts)
    r, w = IO.pipe
    pid = Process.spawn(*args, out: w, **opts)
    w.close
    out = r.read
    r.close
    Process.waitpid(pid)
    out
  end

  # A new empty file for a test to write, made by spawn itself rather than
  # through IO.popen, which a build can leave out
  def self.tempfile
    output("mktemp").chomp
  end
end

assert('Process.spawn is there with a wait on POSIX') do
  skip "not POSIX" unless File::ALT_SEPARATOR.nil?
  assert_true Process.respond_to?(:__spawn)
  assert_true Process.respond_to?(:waitpid)
end

assert('Process.spawn runs a command line through the shell') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  pid = Process.spawn("exit 3")
  assert_kind_of Integer, pid
  assert_equal pid, Process.waitpid(pid)
  assert_equal 3, $?.exitstatus
end

assert('Process.spawn runs a program with arguments without a shell') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  assert_equal "$HOME *\n", SpawnTestUtil.output("echo", "$HOME *")
  pid = Process.spawn("sh", "-c", "exit 4")
  Process.waitpid(pid)
  assert_equal 4, $?.exitstatus
end

assert('Process.spawn takes the program and its argv[0] as a pair') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  assert_equal "zz\n", SpawnTestUtil.output(["sh", "zz"], "-c", 'echo "$0"')
end

assert('Process.spawn runs a command line without metacharacters as words') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  # no shell, so the program is not found rather than exiting 127
  assert_raise(SystemCallError) { Process.spawn("mruby-spawn-no-such-command") }
  assert_raise(SystemCallError) { Process.spawn("  mruby-spawn-no-such-command  a ") }
  assert_raise(SystemCallError) { Process.spawn("") }
  assert_equal 127, $?.exitstatus
  # a file that is not a program, by path and through PATH
  assert_raise(SystemCallError) { Process.spawn("/dev/null", "x") }
  assert_raise(SystemCallError) { Process.spawn("./mruby-spawn-no-such-command", "x") }
  assert_equal "a b\n", SpawnTestUtil.output("echo  a\tb")
  # only a space and a tab part words
  assert_raise(SystemCallError) { Process.spawn("true\r") }
  assert_raise(SystemCallError) { Process.spawn("true\v") }
  assert_raise(SystemCallError) { Process.spawn("true\f") }
end

assert('Process.spawn gives a shell what only a shell can run') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  assert_equal "1\n", SpawnTestUtil.output("echo 1 2>/dev/null")
  assert_equal "v\n", SpawnTestUtil.output("V=v; echo $V")
  # a variable assignment, and a builtin that is no program
  assert_equal "w\n", SpawnTestUtil.output("V=w sh -c 'echo $V'")
  pid = Process.spawn("mruby-spawn-no-such-command 2>/dev/null")
  Process.waitpid(pid)
  assert_equal 127, $?.exitstatus
end

assert('Process.spawn with an environment') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  out = SpawnTestUtil.output({"MRB_SPAWN_TEST" => "v"}, "sh", "-c", 'echo "$MRB_SPAWN_TEST"')
  assert_equal "v\n", out
  out = SpawnTestUtil.output({"HOME" => nil}, "sh", "-c", 'echo "${HOME-unset}"')
  assert_equal "unset\n", out
  assert_raise(TypeError) { Process.spawn({:MRB_SPAWN_TEST => "v"}, "true") }
  assert_raise(TypeError) { Process.spawn({"MRB_SPAWN_TEST" => 1}, "true") }
end

assert('Process.spawn with unsetenv_others:') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  home = ["sh", "-c", 'echo "${HOME-unset} $MRB_SPAWN_TEST"']
  env = {"MRB_SPAWN_TEST" => "v"}
  skip "HOME is not set" if SpawnTestUtil.output(*home) == "unset \n"
  assert_equal "unset \n", SpawnTestUtil.output(*home, unsetenv_others: true)
  assert_equal "unset v\n", SpawnTestUtil.output(env, *home, unsetenv_others: true)
  assert_equal "unset v\n", SpawnTestUtil.output(env, home[2], unsetenv_others: true)
  assert_equal "unset \n", SpawnTestUtil.output({"MRB_SPAWN_TEST" => nil}, *home, unsetenv_others: true)
  assert_not_equal "unset \n", SpawnTestUtil.output(*home, unsetenv_others: false)
  assert_not_equal "unset \n", SpawnTestUtil.output(*home, unsetenv_others: nil)
  assert_true system(env, 'test "${HOME-unset}" = unset', unsetenv_others: true)
  assert_raise(ArgumentError) { Process.spawn("true", unsetenv_others: 1) }
  assert_raise(ArgumentError) { Process.spawn("true", "unsetenv_others" => true) }
end

assert('Process.spawn redirects to an IO and from one') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  r, w = IO.pipe
  w.write "from a pipe"
  w.close
  assert_equal "from a pipe", SpawnTestUtil.output("cat", in: r)
  r.close
end

assert('Process.spawn redirects to a path') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  path = SpawnTestUtil.tempfile
  begin
    pid = Process.spawn("echo", "one", out: path)
    Process.waitpid(pid)
    pid = Process.spawn("echo", "two", out: [path, "a"])
    Process.waitpid(pid)
    assert_equal "one\ntwo\n", File.read(path)
    assert_equal "one\ntwo\n", SpawnTestUtil.output("cat", in: path)
    pid = Process.spawn("sh", "-c", "echo three >&2", err: [path, "w", 0600])
    Process.waitpid(pid)
    assert_equal "three\n", File.read(path)
  ensure
    File.delete(path)
  end
end

assert('Process.spawn redirects to the child\'s own descriptor') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  assert_equal "e\n", SpawnTestUtil.output("sh", "-c", "echo e >&2", err: [:child, :out])
  r, w = IO.pipe
  pid = Process.spawn("sh", "-c", "echo o; echo e >&2", [:out, :err] => w)
  w.close
  assert_equal "o\ne\n", r.read
  r.close
  Process.waitpid(pid)
end

assert('Process.spawn opens a path once for an Array key') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  path = SpawnTestUtil.tempfile
  begin
    pid = Process.spawn("sh", "-c", "printf out; printf err >&2", [:out, :err] => path)
    Process.waitpid(pid)
    assert_equal "outerr", File.read(path)
  ensure
    File.delete(path)
  end
end

assert('Process.spawn opens a path for an Array key with :in to read') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  path = SpawnTestUtil.tempfile
  begin
    File.open(path, "w") { |f| f.write "kept" }
    pid = Process.spawn("sh", "-c", "echo x 2>/dev/null", [:out, :in] => path)
    Process.waitpid(pid)
    assert_equal "kept", File.read(path)
  ensure
    File.delete(path)
  end
end

assert('Process.spawn takes an empty Array key and opens nothing') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  path = SpawnTestUtil.tempfile
  File.delete(path)
  pid = Process.spawn("true", [] => path)
  Process.waitpid(pid)
  assert_equal 0, $?.exitstatus
  assert_false File.exist?(path)
end

assert('Process.spawn follows a chain of the child\'s own descriptors') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  path = SpawnTestUtil.tempfile
  begin
    pid = Process.spawn("sh", "-c", "echo o; echo e >&2",
                        out: [:child, :err], err: [:child, 3], 3 => [path, "w"])
    Process.waitpid(pid)
    assert_equal "o\ne\n", File.read(path)
  ensure
    File.delete(path)
  end
end

assert('Process.spawn refuses a cycle of the child\'s own descriptors') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  assert_raise(ArgumentError) do
    Process.spawn("true", out: [:child, :err], err: [:child, :out])
  end
  assert_raise(ArgumentError) do
    Process.spawn("true", 3 => [:child, :out], out: [:child, :err], err: [:child, :out])
  end
  assert_raise(ArgumentError) { Process.spawn("true", out: [:child, :out]) }
end

assert('Process.spawn refuses a descriptor named twice') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  assert_raise(ArgumentError) { Process.spawn("true", out: 1, 1 => 2) }
  assert_raise(ArgumentError) { Process.spawn("true", [:out, :err] => 2, err: 1) }
end

assert('Process.spawn redirects by descriptor number') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  r, w = IO.pipe
  pid = Process.spawn("sh", "-c", "echo e >&2", 2 => w.fileno)
  w.close
  assert_equal "e\n", r.read
  r.close
  Process.waitpid(pid)
end

assert('Process.spawn closes a descriptor') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  out = SpawnTestUtil.output("sh", "-c", "echo e >&2 && echo written || echo closed", err: :close)
  assert_equal "closed\n", out
end

assert('Process.spawn refuses what it does not know') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  assert_raise(ArgumentError) { Process.spawn("true", foo: 1) }
  assert_raise(ArgumentError) { Process.spawn("true", out: Object.new) }
  assert_raise(ArgumentError) { Process.spawn }
  assert_raise(TypeError) { Process.spawn(1) }
end

assert('Kernel#spawn') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  assert_true Kernel.respond_to?(:spawn, true)
  pid = spawn("exit 2")
  Process.waitpid(pid)
  assert_equal 2, $?.exitstatus
end

assert('Kernel#system') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  assert_true system("true")
  assert_equal 0, $?.exitstatus
  assert_false system("exit 5")
  assert_equal 5, $?.exitstatus
  assert_false system("sh", "-c", "kill -9 $$")
  assert_true $?.signaled?
  # the command could not be run at all
  assert_nil system("mruby-spawn-no-such-command")
  # as in CRuby, $? says the command could not be run
  assert_equal 127, $?.exitstatus
  assert_true system("true")
  assert_nil system("")
  assert_equal 127, $?.exitstatus
  assert_false system("mruby-spawn-no-such-command 2>/dev/null")
  assert_equal 127, $?.exitstatus
end

assert('Kernel#system takes what Process.spawn takes') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  path = SpawnTestUtil.tempfile
  begin
    assert_true system({"MRB_SPAWN_TEST" => "env"}, "echo $MRB_SPAWN_TEST", out: path)
    assert_equal "env\n", File.read(path)
  ensure
    File.delete(path)
  end
  assert_raise(ArgumentError) { system("true", foo: 1) }
end

assert('Kernel#system with exception: true') do
  skip SpawnTestUtil.reason if SpawnTestUtil.reason
  assert_true system("true", exception: true)
  e = assert_raise(RuntimeError) { system("exit 5", exception: true) }
  assert_equal "Command failed with exit 5: exit 5", e.message
  e = assert_raise(RuntimeError) { system("sh", "-c", "exit 6", exception: true) }
  assert_equal "Command failed with exit 6: sh", e.message
  e = assert_raise(RuntimeError) { system("sh", "-c", "kill -9 $$", exception: true) }
  assert_equal "Command failed with SIGKILL (signal 9): sh", e.message
  assert_raise(SystemCallError) { system("mruby-spawn-no-such-command", exception: true) }
end
