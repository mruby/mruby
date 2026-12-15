# Process.waitpid and the others as a thread takes them, where mruby-process
# is in the build: the other threads run while one waits for a child. The
# children are mruby-process-spawn's, which the Windows port does not start.

if Object.const_defined?(:Process) && Process.respond_to?(:waitpid) &&
   Process.respond_to?(:spawn)
  windows = Object.const_defined?(:File) && !File::ALT_SEPARATOR.nil?
  has_pipe = Object.const_defined?(:IO) && IO.respond_to?(:pipe)

  assert("Process.waitpid lets the other threads run while it waits") do
    skip "no child process on Windows" if windows
    skip "no IO.pipe" unless has_pipe
    run_in_task do
      IO.pipe do |r, w|
        pid = Process.spawn("sh", "-c", "read x", in: r)
        ticks = []
        t = Thread.new do
          3.times { ticks << 1; Thread.pass }
          w.write("x\n")
        end
        assert_equal pid, Process.waitpid(pid)
        ran_meanwhile = ticks.size
        t.join
        assert_equal 3, ran_meanwhile
        assert_true $?.success?
      end
    end
  end

  assert("Process.waitpid lets the other threads run on the root context") do
    skip "no child process on Windows" if windows
    skip "no IO.pipe" unless has_pipe
    IO.pipe do |r, w|
      pid = Process.spawn("sh", "-c", "read x", in: r)
      ticks = []
      t = Thread.new do
        3.times { ticks << 1; Thread.pass }
        w.write("x\n")
      end
      assert_equal pid, Process.wait(pid)
      ran_meanwhile = ticks.size
      t.join
      assert_equal 3, ran_meanwhile
    end
  end

  assert("Process.waitpid2 and wait2 answer the status") do
    skip "no child process on Windows" if windows
    run_in_task do
      pid = Process.spawn("exit 3")
      done, status = Process.waitpid2(pid)
      assert_equal pid, done
      assert_equal 3, status.exitstatus
      assert_equal 3, $?.exitstatus
      pid = Process.spawn("exit 4")
      done, status = Process.wait2(pid)
      assert_equal pid, done
      assert_equal 4, status.exitstatus
    end
  end

  assert("Kernel#system lets the other threads run while it waits") do
    skip "no child process on Windows" if windows
    skip "no Kernel#system" unless Kernel.respond_to?(:system, true)
    skip "no IO.pipe" unless has_pipe
    run_in_task do
      IO.pipe do |r, w|
        ticks = []
        t = Thread.new do
          3.times { ticks << 1; Thread.pass }
          w.write("x\n")
        end
        assert_true system("sh", "-c", "read x", in: r)
        ran_meanwhile = ticks.size
        t.join
        assert_equal 3, ran_meanwhile
      end
    end
  end

  assert("Process.waitpid with WNOHANG answers at once") do
    skip "no child process on Windows" if windows
    skip "no IO.pipe" unless has_pipe
    run_in_task do
      IO.pipe do |r, w|
        pid = Process.spawn("sh", "-c", "read x", in: r)
        assert_nil Process.waitpid(pid, Process::WNOHANG)
        w.write("x\n")
        assert_equal pid, Process.waitpid(pid)
      end
    end
  end

  assert("Process.waitpid keeps mruby-process's errors") do
    skip "no child process on Windows" if windows
    run_in_task do
      assert_raise(SystemCallError) { Process.waitpid(-1) }
      assert_raise(TypeError) { Process.waitpid(-1, "0") }
    end
  end
  assert("Process.detach reaps the child in a thread and answers its status") do
    skip "no child process on Windows" if windows
    run_in_task do
      pid = Process.spawn("exit 3")
      waiter = Process.detach(pid)
      assert_true waiter.is_a?(Thread)
      assert_equal pid, waiter.pid
      assert_equal 3, waiter.value.exitstatus
    end
  end

  assert("Process.detach lets the other threads run while the child runs") do
    skip "no child process on Windows" if windows
    skip "no IO.pipe" unless has_pipe
    run_in_task do
      IO.pipe do |r, w|
        pid = Process.spawn("sh", "-c", "read x", in: r)
        waiter = Process.detach(pid)
        ticks = []
        t = Thread.new do
          3.times { ticks << 1; Thread.pass }
          w.write("x\n")
        end
        assert_true waiter.value.success?
        t.join
        assert_equal 3, ticks.size
      end
    end
  end

  assert("Process.detach of a pid that is no child answers nil") do
    skip "no child process on Windows" if windows
    skip "no Errno" unless Object.const_defined?(:Errno)
    run_in_task do
      pid = Process.spawn("exit 0")
      Process.waitpid(pid)
      assert_nil Process.detach(pid).value
    end
  end

  assert("Process.detach keeps the wait's own error") do
    # a pid wider than pid_t: an Integer only where mrb_int or bigint can
    # hold it (a 32-bit build without bigint answers a Float or raises)
    big = begin
      1 << 62
    rescue RangeError
      nil
    end
    skip "needs an Integer wider than pid_t" unless big.is_a?(Integer) && 0 < big
    reporting = Thread.report_on_exception
    Thread.report_on_exception = false
    begin
      assert_raise(RangeError) { Process.detach(big).value }
    ensure
      Thread.report_on_exception = reporting
    end
  end

  assert("Process.detach takes an Integer") do
    assert_raise(TypeError) { Process.detach("1") }
  end
end
