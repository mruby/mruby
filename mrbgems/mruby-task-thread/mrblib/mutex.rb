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
    mode = Thread.__hold
    begin
      __acquire(me)
    ensure
      Thread.__restore(mode)
    end
    self
  end

  # With raises held (Thread.__hold): take the token, waiting for it if need
  # be, and record the owner. A raise that reaches the wait leaves the token
  # where it was.
  def __acquire(me)
    unless __take || (__reclaim && __take)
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
  end

  # A thread that ended holding the lock left it locked: its ensure clauses
  # did not run, as those of a thread a fork left behind in the child do not.
  # The lock is nobody's then, as in CRuby.
  def __orphaned?
    t = @owner_thread
    !t.nil? && !t.alive?
  end

  # with raises held: give back the token of an owner that is gone
  def __reclaim
    return false unless __orphaned?
    __release
    true
  end

  # the token now, or not at all
  def __take
    @token.pop(true)
    true
  rescue Task::Error
    false
  end

  # with raises held: give the token back
  def __release
    @owner = nil
    @owner_thread = nil
    @token.push(true)
  end

  def try_lock
    return false if @owner && !__orphaned?
    mode = Thread.__hold
    begin
      __reclaim
      return false unless __take
      @owner = Fiber.current
      @owner_thread = Thread.current
    ensure
      Thread.__restore(mode)
    end
    true
  end

  def unlock
    raise ThreadError, "Attempt to unlock a mutex which is not locked" unless @owner
    unless @owner.equal?(Fiber.current)
      raise ThreadError, "Attempt to unlock a mutex which is locked by another thread/fiber"
    end
    mode = Thread.__hold
    begin
      __release
    ensure
      Thread.__restore(mode)
    end
    self
  end

  # The lock is taken and given back with raises held, and the block runs at
  # the caller's mode inside the clause that gives it back: a Thread#raise or
  # kill cannot come between taking the lock and the ensure.
  def synchronize
    me = Fiber.current
    raise ThreadError, "deadlock; recursive locking" if @owner.equal?(me)
    mode = Thread.__hold
    begin
      __acquire(me)
      begin
        r = Thread.__with_mode(mode) { yield }
      ensure
        __release if @owner.equal?(me)
      end
    ensure
      Thread.__restore(mode)
    end
    r
  end

  def locked?
    !@owner.nil? && !__orphaned?
  end

  def owned?
    @owner.equal?(Fiber.current)
  end

  # Release the lock, sleep, take it back. The lock is back whatever ends
  # the sleep: as in CRuby it is taken back with raises held off, so a
  # Thread#raise or kill made meanwhile arrives once it is. Answers the
  # seconds slept, or nil when the timeout ran out.
  def sleep(timeout = nil)
    start = Task.tick
    mode = Thread.__hold
    begin
      unlock
      begin
        woken = Thread.__sleep(timeout)
      ensure
        Thread.__restore(Thread::INTERRUPT_MODES[:never])
        __acquire(Fiber.current)
      end
    ensure
      Thread.__restore(mode)
    end
    woken ? Thread.__seconds_since(start) : nil
  end
end

class Thread
  Mutex = ::Mutex
end
