# A Monitor is a Mutex that its owner may take again: the owner is a fiber,
# as a Mutex's is, and a count says how many times it entered. The mutex is
# locked at the first enter and unlocked at the matching exit. As in CRuby,
# a condition wait gives up every level and takes them back afterwards.
#
# The owner and the count change together with the lock, so they change
# with raises held (Thread.__hold, the "on blocking" mode of
# Thread.handle_interrupt): a Thread#raise or kill reaches a thread inside
# enter, exit or a condition wait only where it waits, with nothing half
# changed. synchronize runs its block at the caller's mode inside the
# clause that leaves the monitor.
class Monitor
  def initialize
    @mon_mutex = Mutex.new
    @mon_owner = nil
    @mon_count = 0
  end

  # a copy is a monitor of its own, unlocked, as CRuby's allocator makes it
  def initialize_copy(other)
    super
    @mon_mutex = Mutex.new
    @mon_owner = nil
    @mon_count = 0
  end

  # the owner and the count must stay writable, or a frozen monitor would
  # lock its mutex and fail before recording the owner
  def freeze
    raise TypeError, "cannot freeze #{self}"
  end

  def enter
    me = Fiber.current
    mode = Thread.__hold
    begin
      __enter_held(me)
    ensure
      Thread.__restore(mode)
    end
    nil
  end

  # with raises held: lock the mutex unless me owns the monitor, count a level
  def __enter_held(me)
    unless @mon_owner.equal?(me)
      @mon_mutex.lock
      @mon_owner = me
      @mon_count = 0
    end
    @mon_count += 1
  end

  def try_enter
    me = Fiber.current
    mode = Thread.__hold
    begin
      unless @mon_owner.equal?(me)
        return false unless @mon_mutex.try_lock
        @mon_owner = me
        @mon_count = 0
      end
      @mon_count += 1
    ensure
      Thread.__restore(mode)
    end
    true
  end

  def exit
    mon_check_owner
    mode = Thread.__hold
    begin
      __exit_held
    ensure
      Thread.__restore(mode)
    end
    nil
  end

  # with raises held: count a level down, unlock the mutex at zero
  def __exit_held
    count = @mon_count - 1
    @mon_count = count
    if count == 0
      @mon_owner = nil
      @mon_mutex.unlock
    end
  end

  # The monitor is entered and left with raises held, and the block runs at
  # the caller's mode inside the ensure clause that leaves it: a Thread#raise
  # or kill cannot come between entering and that clause, and a break, a
  # return or a throw out of the block reaches it as well.
  def synchronize
    me = Fiber.current
    mode = Thread.__hold
    begin
      __enter_held(me)
      done = false
      begin
        r = Thread.__with_mode(mode) { yield }
        done = true
      ensure
        Thread.__hold          # a break or return skips __with_mode's own re-hold
        if @mon_owner.equal?(me)
          __exit_held
        elsif done
          # the block left the monitor itself: as CRuby, an error. After an
          # exception (or a raise that cut a condition wait as it took the
          # monitor back) the block's exception is the one to pass on.
          raise ThreadError, "current fiber not owner"
        end
      end
    ensure
      Thread.__restore(mode)
    end
    r
  end

  def mon_locked?
    @mon_mutex.locked?
  end

  def mon_owned?
    @mon_mutex.locked? && @mon_owner.equal?(Fiber.current)
  end

  def mon_check_owner
    raise ThreadError, "current fiber not owner" unless @mon_owner.equal?(Fiber.current)
    nil
  end

  def new_cond
    ConditionVariable.new(self)
  end

  # Give up every level of the lock while cond waits on the mutex, then take
  # them back. ConditionVariable#wait relocks the mutex in its own ensure
  # before this one runs, so the owner and the count it restores are true
  # even when the wait ends by an exception. A raise can also cut that relock
  # at its wait (CRuby relocks with interrupts off; mruby-task-thread does
  # not); then the mutex is not ours and the monitor is left to others.
  def wait_for_cond(cond, timeout)
    mode = Thread.__hold
    begin
      count = @mon_count
      @mon_owner = nil
      @mon_count = 0
      begin
        cond.wait(@mon_mutex, timeout) ? true : false
      ensure
        if @mon_mutex.owned?
          @mon_owner = Fiber.current
          @mon_count = count
        end
      end
    ensure
      Thread.__restore(mode)
    end
  end

  alias try_mon_enter try_enter
  alias mon_try_enter try_enter
  alias mon_enter enter
  alias mon_exit exit
  alias mon_synchronize synchronize

  # A condition variable bound to its monitor: every call checks that the
  # caller holds the monitor, and a wait releases all of it.
  class ConditionVariable
    def initialize(monitor)
      @monitor = monitor
      @cond = ::ConditionVariable.new
    end

    def wait(timeout = nil)
      monitor = @monitor
      monitor.mon_check_owner
      monitor.wait_for_cond(@cond, timeout)
    end

    # the caller's block decides when the wait is over
    def wait_while
      while yield
        wait
      end
    end

    def wait_until
      until yield
        wait
      end
    end

    def signal
      @monitor.mon_check_owner
      @cond.signal
    end

    def broadcast
      @monitor.mon_check_owner
      @cond.broadcast
    end
  end
end

class Thread
  Monitor = ::Monitor
end
