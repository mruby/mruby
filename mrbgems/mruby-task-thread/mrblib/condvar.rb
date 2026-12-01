# Each waiter parks on a Task::Queue of its own; signal pushes to the
# oldest live one, broadcast to all. A waiter is [queue, thread], so a
# waiter whose thread was killed and has not run its ensure yet, which
# would remove it, is passed over rather than given the signal.
class ConditionVariable
  def initialize
    @waiters = []
  end

  # Release the mutex, wait to be signalled (or for the timeout, in seconds),
  # take the mutex back
  def wait(mutex, timeout = nil)
    q = Task::Queue.new
    waiter = [q, Thread.current]
    @waiters.push(waiter)
    begin
      mutex.unlock
    rescue ThreadError
      @waiters.delete(waiter)
      raise
    end
    begin
      if Thread.__on_task?
        Thread.__pop(q, timeout ? Thread.__ms(timeout) : nil)
      else
        deadline = timeout ? Thread.__deadline(timeout) : nil
        Thread.__wait_until(deadline) { !q.empty? }
      end
    ensure
      @waiters.delete(waiter)
      mutex.lock
    end
    self
  end

  def signal
    while (waiter = @waiters.shift)
      if waiter[1].__waiting?
        waiter[0].push(true)
        break
      end
    end
    self
  end

  def broadcast
    while (waiter = @waiters.shift)
      waiter[0].push(true) if waiter[1].__waiting?
    end
    self
  end
end

class Thread
  ConditionVariable = ::ConditionVariable
end
