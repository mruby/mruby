# Process.fork where mruby-process is in the build: the child keeps only
# the forking thread, as CRuby's does. The parent reads what the child saw
# through a pipe, so these need mruby-io too.

if Object.const_defined?(:Process) && Process.respond_to?(:fork) &&
   Object.const_defined?(:IO) && IO.respond_to?(:pipe)
  windows = Object.const_defined?(:File) && !File::ALT_SEPARATOR.nil?

  # The child's answer, read from the pipe once it has exited
  def fork_answer
    r, w = IO.pipe
    pid = Process.fork do
      r.close
      w.write(yield.inspect)
      w.close
    end
    w.close
    out = r.read
    r.close
    Process.waitpid(pid)
    out
  end

  assert("Process.fork leaves only the forking thread in the child") do
    skip "no fork on Windows" if windows
    run_in_task do
      sleeper = Thread.new { sleep }
      q = Queue.new
      popper = Thread.new { q.pop }
      Thread.pass
      out = fork_answer do
        [Thread.list.size, sleeper.alive?, sleeper.status, popper.join(1).equal?(popper),
         Thread.current.equal?(Thread.main)]
      end
      assert_equal "[1, false, false, true, true]", out
      assert_true $?.success?
      # the parent's threads are untouched
      assert_true sleeper.alive?
      assert_equal "sleep", popper.status
      sleeper.kill
      popper.kill
    end
  end

  # The main thread waits in join here, so the child ends a main thread
  # that has a watchdog waiting on it; the watchdog must not run and end
  # the forking thread. The child gives any stray task its chance first.
  assert("Process.fork from a thread makes it the child's main thread") do
    skip "no fork on Windows" if windows
    run_in_task do
      out = nil
      t = Thread.new do
        out = fork_answer do
          Thread.pass
          sleep 0.02
          [Thread.current.equal?(Thread.main), Thread.list.size]
        end
      end
      t.join
      assert_equal "[true, 1]", out
    end
  end

  assert("Process.fork on the root context keeps only the main thread") do
    skip "no fork on Windows" if windows
    other = Thread.new { sleep }
    Thread.pass
    out = fork_answer { [Thread.list.size, other.alive?] }
    assert_equal "[1, false]", out
    other.kill
  end

  assert("Process.fork leaves a lock of a thread it left behind free in the child") do
    skip "no fork on Windows" if windows
    run_in_task do
      m = Mutex.new
      holder = Thread.new { m.synchronize { sleep } }
      Thread.pass
      assert_true m.locked?
      out = fork_answer { [m.locked?, m.try_lock, m.owned?, m.unlock.equal?(m), m.synchronize { 1 }] }
      assert_equal "[false, true, true, true, 1]", out
      # the parent's lock is untouched
      assert_true m.locked?
      assert_false m.try_lock
      holder.kill
    end
  end
end
