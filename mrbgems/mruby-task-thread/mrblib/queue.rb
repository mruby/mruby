# Queue: CRuby's surface over a Task::Queue, which does the waiting. The
# differences are at the edges: what an empty non-blocking pop raises, what a
# closed queue does, and a wait made on the root context.
class Queue
  def initialize(items = nil)
    @q = Task::Queue.new
    @root_waiting = 0
    if items
      items = items.to_a
      i = 0
      n = items.size
      while i < n
        @q.push(items[i])
        i += 1
      end
    end
  end

  def push(obj)
    begin
      @q.push(obj)
    rescue Task::Error        # closed, by now or by a thread that ran in between
      raise ClosedQueueError, "queue closed"
    end
    self
  end
  alias << push
  alias enq push

  def pop(non_block = false, timeout: nil)
    q = @q
    if non_block
      raise ArgumentError, "can't set a timeout if non_block is enabled" if timeout
      # Task::Queue answers nil for a closed, empty queue; this raises
      raise ThreadError, "queue empty" if q.empty?
      begin
        return q.pop(true)
      rescue Task::Error
        raise ThreadError, "queue empty"
      end
    end
    return nil if q.empty? && q.closed?
    if Thread.__on_task?
      Thread.__pop(q, timeout ? Thread.__ms(timeout) : nil)
    else
      deadline = timeout ? Thread.__deadline(timeout) : nil
      @root_waiting += 1
      begin
        Thread.__wait_until(deadline) { !q.empty? || q.closed? }
      ensure
        @root_waiting -= 1
      end
      q.empty? ? nil : q.pop(true)
    end
  end
  alias shift pop
  alias deq pop

  def empty?
    @q.empty?
  end

  def size
    @q.size
  end
  alias length size

  def clear
    @q.clear
    self
  end

  def close
    @q.close
    self
  end

  def closed?
    @q.closed?
  end

  # tasks parked in pop (the Task::Queue counts them) plus a root-context waiter
  def num_waiting
    @q.num_waiting + @root_waiting
  end

  def freeze
    raise TypeError, "cannot freeze #{inspect}"
  end
end

class Thread
  Queue = ::Queue
end

# A SizedQueue has a second Task::Queue of room tokens, max of them to start:
# push takes one (and parks when none is free), pop gives one back. Lowering
# max below the size takes away the free tokens and owes the rest, as debt
# markers in a third queue that the next pops pay off instead of returning a
# token. Every move is one Task::Queue call, so a task switch between two
# statements cannot lose or double a token, and the moves that go together
# (a token and an item) run with raises held (Thread.__hold), so a
# Thread#raise or kill cannot come between them. Items travel in one-element
# arrays, so pop can tell an item from the nil of a timeout or a closed queue.
class SizedQueue < Queue
  attr_reader :max

  def initialize(max)
    SizedQueue.__check_max(max)
    super()
    @max = max
    @max_lock = Mutex.new
    @room = Task::Queue.new
    @debt = Task::Queue.new
    @root_pushing = 0
    i = 0
    while i < max
      @room.push(true)
      i += 1
    end
  end

  def self.__check_max(max)
    raise TypeError, "no implicit conversion of #{max.class} into Integer" unless max.is_a?(Integer)
    raise ArgumentError, "queue size must be positive" unless max > 0
  end

  # Two callers changing the capacity at once must not both compute their
  # change from the same old value, so the setter holds a lock
  def max=(max)
    SizedQueue.__check_max(max)
    @max_lock.synchronize do
      mode = Thread.__hold
      begin
        __set_max(max)
      ensure
        Thread.__restore(mode)
      end
    end
    max
  end

  def __set_max(max)
    delta = max - @max
    @max = max
    while delta > 0
      begin
        @debt.pop(true)        # a debt cancelled is a token no longer owed
      rescue Task::Error
        begin
          @room.push(true)
        rescue Task::Error     # closed: no push will want the room
          nil
        end
      end
      delta -= 1
    end
    while delta < 0
      begin
        @room.pop(true)        # a free token, taken away now
      rescue Task::Error
        @debt.push(true)       # or owed by the next pop
      end
      delta += 1
    end
    max
  end

  def push(obj, non_block = false, timeout: nil)
    raise ClosedQueueError, "queue closed" if closed?
    if non_block && timeout
      raise ArgumentError, "can't set a timeout if non_block is enabled"
    end
    mode = Thread.__hold
    begin
      if non_block
        begin
          @room.pop(true)
        rescue Task::Error
          raise ThreadError, "queue full"
        end
      else
        unless __take_room(timeout)
          raise ClosedQueueError, "queue closed" if closed?
          return nil           # the timeout passed
        end
      end
      super([obj])
    ensure
      Thread.__restore(mode)
    end
  end
  alias << push
  alias enq push

  # a token, waiting for one in the scheduler or by stepping it from the root
  def __take_room(timeout)
    room = @room
    if Thread.__on_task?
      Thread.__pop(room, timeout ? Thread.__ms(timeout) : nil)
    else
      deadline = timeout ? Thread.__deadline(timeout) : nil
      @root_pushing += 1
      begin
        Thread.__wait_until(deadline) { !room.empty? || room.closed? }
      ensure
        @root_pushing -= 1
      end
      room.empty? ? nil : room.pop(true)
    end
  end

  def pop(non_block = false, timeout: nil)
    mode = Thread.__hold
    begin
      cell = super
      __free_slot if cell
    ensure
      Thread.__restore(mode)
    end
    cell ? cell[0] : nil         # nil: the timeout passed, or closed and empty
  end
  alias shift pop
  alias deq pop

  # the slot an item left: pays a debt if one is owed, else a token comes back
  def __free_slot
    @debt.pop(true)
  rescue Task::Error
    begin
      @room.push(true)
    rescue Task::Error
      nil                        # closed: nothing will be pushed again
    end
  end

  # Removes the items present when the call starts: each slot freed can wake
  # a pusher, whose new item then stays.
  def clear
    mode = Thread.__hold
    begin
      n = @q.size
      while n > 0
        begin
          cell = @q.pop(true)
        rescue Task::Error
          break
        end
        break unless cell
        __free_slot
        n -= 1
      end
    ensure
      Thread.__restore(mode)
    end
    self
  end

  # closing wakes the pushers waiting for room as well
  def close
    super
    @room.close
    self
  end

  def num_waiting
    super + @room.num_waiting + @root_pushing
  end
end

class Thread
  SizedQueue = ::SizedQueue
end
