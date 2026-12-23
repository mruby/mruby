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

  # On the root context the main thread is a task that reads as running.
  # The child once ended it first, which handed the CPU to the next ready
  # thread before the forking one had ended that thread too. A stray
  # thread that runs in the child says so, and stops there.
  assert("Process.fork from a thread runs no other thread in the child") do
    skip "no fork on Windows" if windows
    r, w = IO.pipe
    stop = false
    owner = Process.pid
    Thread.main
    busy = Thread.new do
      until stop
        if Process.pid != owner
          w.syswrite("x")
          stop = true
        end
      end
    end
    Thread.pass
    3.times do
      t = Thread.new { Process.waitpid(Process.fork { }) }
      t.join
    end
    stop = true
    busy.join
    w.close
    assert_equal "", r.read
    r.close
  end

  # The program on the root context is the parent's main thread, which the
  # child of another thread does not have. What it waits for looks done in
  # the child, where the other threads have ended, but it goes no further.
  assert("Process.fork from a thread does not go on with the main program in the child") do
    skip "no fork on Windows" if windows
    parent = Process.pid
    main_waits = [
      ->(other, forker) { other.join },
      ->(other, forker) { sleep 0.01 },
      ->(other, forker) { Thread.pass while forker.alive? && Process.pid == parent }
    ]
    main_waits.each do |wait|
      r, w = IO.pipe
      status = nil
      other = Thread.new { sleep 0.1 }
      forker = Thread.new do
        pid = Process.fork { sleep 0.05; w.syswrite("child") }
        Process.waitpid(pid)
        status = $?.exitstatus
      end
      wait.call(other, forker)
      if Process.pid != parent
        w.syswrite("main program ")
        sleep          # the child ends with the forking thread
      end
      forker.join
      other.join
      w.close
      assert_equal "child", r.read
      assert_equal 0, status
      r.close
    end
  end

  # The child of a child: there the thread that made the second fork is the
  # main thread, not the one that made the first
  assert("Process.fork from a thread of a forked child ends the child with that thread") do
    skip "no fork on Windows" if windows
    parent = Process.pid
    r, w = IO.pipe
    outer = Thread.new do
      if pid = Process.fork
        Process.waitpid(pid)
      else
        inner = Thread.new do
          if pid = Process.fork
            Process.waitpid(pid)
            w.syswrite(" status #{$?.exitstatus}")
          else
            sleep 0.05
            w.syswrite("grandchild")
            exit 7 if Object.new.respond_to?(:exit, true)
          end
        end
        inner.join
      end
    end
    outer.join
    Process.__exit_child(nil) if Process.pid != parent
    w.close
    status = Object.new.respond_to?(:exit, true) ? 7 : 0
    assert_equal "grandchild status #{status}", r.read
    r.close
  end

  assert("Process.fork without a block in a thread runs the at_exit blocks of the child") do
    skip "no fork on Windows" if windows
    skip "no at_exit in this build" unless Object.new.respond_to?(:at_exit, true)
    parent = Process.pid
    r, w = IO.pipe
    status = nil
    forker = Thread.new do
      if pid = Process.fork
        Process.waitpid(pid)
        status = $?.exitstatus
      else
        at_exit { w.syswrite(" second"); exit 3 }
        at_exit { sleep 0.01; w.syswrite("first") }
      end
    end
    forker.join
    Process.__exit_child(nil) if Process.pid != parent
    w.close
    assert_equal "first second", r.read
    assert_equal 3, status
    r.close
  end

  # Without a block the forking thread goes on in the child, and the child
  # ends when that thread does
  assert("Process.fork without a block in a thread ends the child with the thread") do
    skip "no fork on Windows" if windows
    parent = Process.pid
    r, w = IO.pipe
    status = nil
    forker = Thread.new do
      if pid = Process.fork
        Process.waitpid(pid)
        status = $?.exitstatus
      else
        sleep 0.01
        w.syswrite("child")
      end
    end
    forker.join
    w.syswrite("main program ") if Process.pid != parent
    Process.__exit_child(nil) if Process.pid != parent
    w.close
    assert_equal "child", r.read
    assert_equal 0, status
    r.close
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
