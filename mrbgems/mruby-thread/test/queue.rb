# Queue: CRuby's surface over Task::Queue

def queue_fifo_until_closed
  q = Queue.new
  consumer = Thread.new { out = []; while (v = q.pop); out << v; end; out }
  3.times { |i| q << i; Thread.pass }
  q.close
  assert_equal [0, 1, 2], consumer.value
end

assert("Queue delivers in order until closed (root)") { queue_fifo_until_closed }
assert("Queue delivers in order until closed (task)") { run_in_task { queue_fifo_until_closed } }

def queue_non_block_and_timeout
  q = Queue.new
  a = begin; q.pop(true); rescue ThreadError => e; e.message; end
  b = q.pop(timeout: 0.01)
  z = q.pop(timeout: 0)
  q.close
  c = begin; q.pop(true); rescue ThreadError => e; e.message; end
  d = begin; q << 1; rescue ClosedQueueError => e; e.class; end
  assert_equal ["queue empty", nil, nil, "queue empty", ClosedQueueError, nil], [a, b, z, c, d, q.pop]
end

assert("Queue non_block, timeout and close (root)") { queue_non_block_and_timeout }
assert("Queue non_block, timeout and close (task)") { run_in_task { queue_non_block_and_timeout } }

assert("timeout with non_block is an ArgumentError") do
  assert_raise(ArgumentError) { Queue.new.pop(true, timeout: 1) }
end

def queue_num_waiting
  q = Thread::Queue.new
  t = Thread.new { q.pop }
  Thread.pass
  n = q.num_waiting
  q << :x
  assert_equal [1, :x, 0], [n, t.value, q.num_waiting]
end

assert("Queue num_waiting counts a blocked pop (root)") { queue_num_waiting }
assert("Queue num_waiting counts a blocked pop (task)") { run_in_task { queue_num_waiting } }

assert("Queue.new takes an enumerable, size, empty?, clear, aliases") do
  q = Queue.new([1, 2])
  assert_equal [2, 2, false], [q.size, q.length, q.empty?]
  assert_equal 1, q.shift(true)
  assert_equal 2, q.deq(true)
  q.enq(3)
  q.push(4)
  assert_same q, q.clear
  assert_true q.empty?
  assert_false q.closed?
  assert_same q, q.close
  assert_true q.closed?
end

assert("Queue cannot be frozen") do
  assert_raise(TypeError) { Queue.new.freeze }
end

assert("Thread::Queue is Queue") do
  assert_same Queue, Thread::Queue
end

# SizedQueue: room is a second queue of tokens, so a full push parks too

def sized_queue_push_blocks
  q = SizedQueue.new(1)
  q << 1
  full = begin; q.push(2, true); rescue ThreadError => e; e.message; end
  assert_nil q.push(3, timeout: 0.01)
  t = Thread.new { q << 2; :pushed }
  Thread.pass
  assert_equal 1, q.num_waiting
  first = q.pop
  assert_equal ["queue full", 1, :pushed, 2], [full, first, t.value, q.pop]
end

assert("SizedQueue push blocks when full (root)") { sized_queue_push_blocks }
assert("SizedQueue push blocks when full (task)") { run_in_task { sized_queue_push_blocks } }

assert("SizedQueue max, new(0), max= grow") do
  assert_raise(ArgumentError) { SizedQueue.new(0) }
  q = SizedQueue.new(1)
  assert_equal 1, q.max
  q << 1
  q.max = 2
  assert_equal 2, q.max
  q.push(2, true)
  assert_equal 2, q.size
  assert_raise(ThreadError) { q.push(3, true) }
end

def sized_queue_shrink
  q = SizedQueue.new(3)
  q << 1; q << 2; q << 3
  q.max = 1
  assert_equal 3, q.size
  t = Thread.new { q << 4; :in }
  Thread.pass
  assert_equal 1, q.pop
  Thread.pass
  assert_equal 2, q.pop
  Thread.pass
  assert_true t.alive?          # size 1 is not under max 1
  assert_equal 3, q.pop
  assert_equal :in, t.value
  assert_equal 4, q.pop
end

assert("SizedQueue max= below the size keeps the items and blocks pushes (root)") { sized_queue_shrink }
assert("SizedQueue max= below the size keeps the items and blocks pushes (task)") { run_in_task { sized_queue_shrink } }

def sized_queue_close_wakes_pushers
  q = SizedQueue.new(1)
  q << 1
  t = Thread.new { begin; q << 2; :no; rescue ClosedQueueError; :closed; end }
  Thread.pass
  q.close
  assert_equal :closed, t.value
  assert_equal 1, q.pop
  assert_nil q.pop
end

assert("closing a SizedQueue wakes a blocked pusher (root)") { sized_queue_close_wakes_pushers }
assert("closing a SizedQueue wakes a blocked pusher (task)") { run_in_task { sized_queue_close_wakes_pushers } }

assert("Thread::SizedQueue is SizedQueue") do
  assert_same SizedQueue, Thread::SizedQueue
  assert_same Queue, SizedQueue.superclass
end

assert("SizedQueue takes an Integer capacity") do
  assert_raise(TypeError) { SizedQueue.new(nil) }
  assert_raise(TypeError) { SizedQueue.new(2.5) } if Object.const_defined?(:Float)
  q = SizedQueue.new(1)
  assert_raise(TypeError) { q.max = "2" }
end

assert("SizedQueue#max= after close") do
  q = SizedQueue.new(1)
  q.close
  assert_nothing_raised { q.max = 3 }
  assert_equal 3, q.max
end
