# A Mutex is a one-token Task::Queue: lock takes the token and unlock puts
# it back, so a contended lock waits in the scheduler instead of spinning,
# and taking the token is one C call, atomic under preemption. As in CRuby
# the owner is a fiber, not a thread.
class Mutex
  def initialize
    @token = Task::Queue.new
    @token.push(true)
    @owner = nil
    @owner_thread = nil
  end

  def lock
    me = Fiber.current
    raise ThreadError, "deadlock; recursive locking" if @owner.equal?(me)
    unless __take
      # another fiber of this thread holds it, and only this thread could
      # resume that fiber
      if @owner_thread.equal?(Thread.current)
        raise ThreadError, "deadlock; lock already owned by another fiber belonging to the same thread"
      end
      if Thread.__on_task?
        Thread.__pop(@token)
      else
        Thread.__wait_until { __take }
      end
    end
    @owner = me
    @owner_thread = Thread.current
    self
  end

  # the token now, or not at all
  def __take
    @token.pop(true)
    true
  rescue Task::Error
    false
  end

  def try_lock
    return false if @owner
    return false unless __take
    @owner = Fiber.current
    @owner_thread = Thread.current
    true
  end

  def unlock
    raise ThreadError, "Attempt to unlock a mutex which is not locked" unless @owner
    unless @owner.equal?(Fiber.current)
      raise ThreadError, "Attempt to unlock a mutex which is locked by another thread/fiber"
    end
    @owner = nil
    @owner_thread = nil
    @token.push(true)
    self
  end

  def synchronize
    lock
    begin
      yield
    ensure
      unlock
    end
  end

  def locked?
    !@owner.nil?
  end

  def owned?
    @owner.equal?(Fiber.current)
  end

  # Release the lock, sleep, take it back
  def sleep(timeout = nil)
    unlock
    begin
      Thread.__sleep(timeout)
    ensure
      lock
    end
  end
end

class Thread
  Mutex = ::Mutex
end
