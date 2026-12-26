# ThreadGroup: Default, add, list, enclose, and Thread#group
#
# A thread here lives until the test sets `done`: one that slept for a fixed
# time could end before a slow machine got to the assertions about it.

assert("ThreadGroup::Default holds the threads, a finished one leaves it") do
  run_in_task do
    done = false
    assert_kind_of ThreadGroup, ThreadGroup::Default
    assert_same ThreadGroup::Default, Thread.current.group
    t = Thread.new { sleep 0.001 until done }
    assert_same ThreadGroup::Default, t.group
    assert_true ThreadGroup::Default.list.include?(t)
    done = true
    t.join
    assert_nil t.group
    assert_false ThreadGroup::Default.list.include?(t)
  end
end

assert("ThreadGroup#add moves a thread; a new thread joins its parent's group") do
  run_in_task do
    done = false
    g = ThreadGroup.new
    t = Thread.new { sleep 0.001 until done }
    assert_same g, g.add(t)
    assert_same g, t.group
    assert_equal [t], g.list
    assert_false ThreadGroup::Default.list.include?(t)
    g.add(Thread.current)
    t2 = Thread.new { sleep 0.001 until done }
    assert_same g, t2.group
    ThreadGroup::Default.add(Thread.current)
    assert_same ThreadGroup::Default, Thread.current.group
    done = true
    t.join
    t2.join
    assert_equal [], g.list
  end
end

assert("ThreadGroup#enclose refuses moves in and out") do
  run_in_task do
    done = false
    g = ThreadGroup.new
    t = Thread.new { sleep 0.001 until done }
    g.add(t)
    assert_false g.enclosed?
    assert_same g, g.enclose
    assert_true g.enclosed?
    other = Thread.new { sleep 0.001 until done }
    assert_raise(ThreadError) { g.add(other) }
    assert_raise(ThreadError) { ThreadGroup::Default.add(t) }
    assert_same ThreadGroup::Default, other.group
    done = true
    t.join
    other.join
  end
end
