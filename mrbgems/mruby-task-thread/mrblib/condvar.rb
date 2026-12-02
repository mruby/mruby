# Each waiter parks on a Task::Queue of its own; signal pushes to the
# oldest live one, broadcast to all. A waiter is [queue, thread], so a
# waiter whose thread was killed and has not run its ensure yet, which
# would remove it, is passed over rather than given the signal.
class ConditionVariable
  def initialize
    @waiters = []
  end

  # Release the mutex, wait to be signalled (or for the timeout, in seconds),
  # take the mutex back. Raises are held but at the wait, so the waiter list
  # and the mutex are never left half changed, and held off while the mutex
  # is taken back, as in CRuby. Answers what Mutex#sleep does: the seconds
  # waited, or nil when the timeout ran out.
  def wait(mutex, timeout = nil)
    q = Task::Queue.new
    waiter = [q, Thread.current]
    start = Task.tick
    mode = Thread.__hold
    begin
      @waiters.push(waiter)
      begin
        mutex.unlock
      rescue ThreadError => e
        @waiters.delete(waiter)
        raise e
      end
      begin
        if Thread.__on_task?
          woken = Thread.__pop(q, timeout ? Thread.__ms(timeout) : nil)
        else
          deadline = timeout ? Thread.__deadline(timeout) : nil
          woken = Thread.__wait_until(deadline) { !q.empty? }
        end
      ensure
        @waiters.delete(waiter)
        Thread.__restore(Thread::INTERRUPT_MODES[:never])
        mutex.__acquire(Fiber.current)
      end
    ensure
      Thread.__restore(mode)
    end
    woken ? Thread.__seconds_since(start) : nil
  end

  def signal
    mode = Thread.__hold
    begin
      while (waiter = @waiters.shift)
        if waiter[1].__waiting?
          waiter[0].push(true)
          break
        end
      end
    ensure
      Thread.__restore(mode)
    end
    self
  end

  def broadcast
    mode = Thread.__hold
    begin
      while (waiter = @waiters.shift)
        waiter[0].push(true) if waiter[1].__waiting?
      end
    ensure
      Thread.__restore(mode)
    end
    self
  end
end

class Thread
  ConditionVariable = ::ConditionVariable
end
