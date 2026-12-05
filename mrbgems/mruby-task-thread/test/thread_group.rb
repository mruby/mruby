# ThreadGroup: Default, add, list, enclose, and Thread#group

assert("ThreadGroup::Default holds the threads, a finished one leaves it") do
  run_in_task do
    assert_kind_of ThreadGroup, ThreadGroup::Default
    assert_same ThreadGroup::Default, Thread.current.group
    t = Thread.new { sleep 0.05 }
    assert_same ThreadGroup::Default, t.group
    assert_true ThreadGroup::Default.list.include?(t)
    t.join
    assert_nil t.group
    assert_false ThreadGroup::Default.list.include?(t)
  end
end

assert("ThreadGroup#add moves a thread; a new thread joins its parent's group") do
  run_in_task do
    g = ThreadGroup.new
    t = Thread.new { sleep 0.05 }
    assert_same g, g.add(t)
    assert_same g, t.group
    assert_equal [t], g.list
    assert_false ThreadGroup::Default.list.include?(t)
    g.add(Thread.current)
    t2 = Thread.new { sleep 0.05 }
    assert_same g, t2.group
    ThreadGroup::Default.add(Thread.current)
    assert_same ThreadGroup::Default, Thread.current.group
    t.join
    t2.join
    assert_equal [], g.list
  end
end

assert("ThreadGroup#enclose refuses moves in and out") do
  run_in_task do
    g = ThreadGroup.new
    t = Thread.new { sleep 0.05 }
    g.add(t)
    assert_false g.enclosed?
    assert_same g, g.enclose
    assert_true g.enclosed?
    other = Thread.new { sleep 0.05 }
    assert_raise(ThreadError) { g.add(other) }
    assert_raise(ThreadError) { ThreadGroup::Default.add(t) }
    assert_same ThreadGroup::Default, other.group
    t.join
    other.join
  end
end
