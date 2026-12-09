# IO.select as a thread takes it, where mruby-io is in the build: the other
# threads run while it waits. The streams are pipes, which Windows' select
# does not take.

if Object.const_defined?(:IO) && IO.respond_to?(:select)
  windows = Object.const_defined?(:File) && !File::ALT_SEPARATOR.nil?

  assert("IO.select lets the other threads run while it waits") do
    skip "select takes no pipe on Windows" if windows
    skip "the timeout is a fraction of a second" unless Object.const_defined?(:Float)
    run_in_task do
      r, w = IO.pipe
      ticks = []
      t = Thread.new do
        5.times { ticks << 1; Thread.pass }
        w.write("x")
      end
      assert_equal [[r], [], []], IO.select([r])
      ran_meanwhile = ticks.size
      t.join
      assert_equal 5, ran_meanwhile
      assert_equal "x", r.read(1)
      assert_nil IO.select([r], nil, nil, 0.01)
      r.close
      w.close
    end
  end

  assert("IO.select answers when another thread makes a stream readable") do
    skip "select takes no pipe on Windows" if windows
    run_in_task do
      r, w = IO.pipe
      t = Thread.new { sleep_ms 20; w.write("x") }
      assert_equal [[r], [], []], IO.select([r], nil, nil, 1)
      t.join
      r.close
      w.close
    end
  end

  assert("IO.select with no timeout waits for the other thread's write") do
    skip "select takes no pipe on Windows" if windows
    run_in_task do
      r, w = IO.pipe
      t = Thread.new { sleep_ms 20; w.write("y") }
      assert_equal [[r], [], []], IO.select([r])
      assert_equal "y", r.read(1)
      t.join
      r.close
      w.close
    end
  end

  assert("IO.select answers at once when a stream is ready") do
    skip "select takes no pipe on Windows" if windows
    r, w = IO.pipe
    w.write("z")
    assert_equal [[r], [], []], IO.select([r], nil, nil, 0)
    assert_equal [[], [w], []], IO.select(nil, [w], nil, 0)
    r.close
    w.close
  end

  assert("IO.select keeps mruby-io's argument checks") do
    skip "select takes no pipe on Windows" if windows
    run_in_task do
      r, w = IO.pipe
      assert_raise(ArgumentError) { IO.select }
      assert_raise(TypeError) { IO.select([r], nil, nil, false) }
      assert_raise(TypeError) { IO.select([r], nil, nil, "1") }
      r.close
      w.close
    end
  end
end
