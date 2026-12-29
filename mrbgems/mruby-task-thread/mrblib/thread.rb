# Thread over mruby-task. A thread is a Task running the block; the program
# itself is the main thread, whether it runs as a task (as embedded runners
# do) or on the root context (bin/mruby, mrbtest). Threads take turns the
# way CRuby's do under its lock: one runs at a time, and the scheduler
# switches at sleep, at a blocking wait, at join and when a timeslice ends.
#
# Every wait has two paths. On a task it parks in the scheduler (Task#join,
# Task::Queue#pop). On the root context there is no task to park, so the
# wait steps the scheduler (Thread.__step) until its condition holds.
class Thread
  # The longest single wait handed to the scheduler: its millisecond
  # arithmetic is 32 bits wide, so a longer sleep is taken in pieces.
  SLEEP_SLICE_MS = 3_600_000

  # The raise modes of Thread.handle_interrupt, as mruby-task numbers them
  INTERRUPT_MODES = { immediate: 0, on_blocking: 1, never: 2 }.freeze

  @by_task = {}
  @finished = []
  @main = nil
  @main_on_task = false
  @child_main = nil             # in a child a thread forked, that thread
  @watchdog = nil
  @watchdog_main = nil
  @old_dogs = []
  @root_woken = false
  @root_raise = nil
  @root_mode = 0                # the raise mode of the root context, see Thread.__hold
  @report_on_exception = true
  @abort_on_exception = false

  class << self
    attr_accessor :report_on_exception, :abort_on_exception

    def __by_task
      @by_task
    end

    # Integer milliseconds for a wait the API takes in seconds
    def __ms(seconds)
      unless seconds.is_a?(Numeric)
        raise TypeError, "wrong argument type #{seconds.class} (expected Numeric)"
      end
      raise ArgumentError, "time interval must not be negative" if seconds < 0
      ms = seconds * 1000
      ms.is_a?(Integer) ? ms : ms.ceil
    end

    # A root-context deadline: when the wait began and how long it may last.
    # Task.tick is a 32-bit millisecond counter, so an elapsed time is taken
    # as a difference and a wrap (a negative difference) ends the wait rather
    # than leaving it open.
    def __deadline(seconds)
      [Task.tick, __ms(seconds)]
    end

    def __expired?(deadline)
      elapsed = Task.tick - deadline[0]
      elapsed < 0 || elapsed >= deadline[1]
    end

    # The RuntimeErrors mruby-task raises where a task cannot be parked:
    # under a C function, and inside a synchronous execution.
    def __unschedulable?(error)
      m = error.message
      m.include?("C function boundary") || m.include?("synchronous execution")
    end

    # Root context: one scheduler step (Thread.__step). The task it ran may
    # have forked, and this may be the child now.
    def __root_step
      ran = __step
      Thread.__end_with_child_main
      ran
    end

    # In a child, called by Thread.__fork (C) before any task switch: when a
    # thread forked, the program on the root context is not to go on here.
    # There is none when the main program is a task: what runs on the root
    # context then is the at_exit blocks of the child itself.
    def __note_child_main
      @child_main = current if __on_task? && (@child_main || !@main_on_task)
    end

    # Root context: nothing, but in a child that a thread forked. There the
    # program here is the parent's main thread, which the child does not
    # have, so it goes no further. It runs the forking thread, the child's
    # main thread, to its end, and the process ends with it. Any step may
    # fork again, and the child of that has another main thread.
    def __end_with_child_main
      return unless @child_main
      failure = nil
      until @child_main.__task_done?
        next if __step
        # as in __wait_until: a false step may have ended a task
        next if @child_main.__task_done? || __live_tasks?
        failure = ThreadError.new("No live threads left. Deadlock?")
        break
      end
      failure ||= @child_main.__failure
      @child_main = nil          # an at_exit block may wait
      __end_process(failure)
    end

    # Root context: step the scheduler until the block answers truthy, or
    # until the deadline (from __deadline) passes. With no deadline and no
    # task left that could change anything, the wait would never end.
    def __wait_until(deadline = nil)
      while true
        __check_root(1)
        v = yield
        return v if v
        return nil if deadline && __expired?(deadline)
        next if __root_step
        # Nothing ran, or a task ran and ended with nil (the scheduler answers
        # both the same): ask again before calling it a deadlock.
        v = yield
        return v if v
        if deadline.nil? && !__live_tasks?
          raise ThreadError, "No live threads left. Deadlock?"
        end
      end
    end

    # Sleep that lets other threads run and that Thread#wakeup ends early, as
    # CRuby's Thread.stop and Mutex#sleep are. On a task the thread parks on
    # its own wake queue (a push is the wakeup, with the timeout as the limit);
    # on the root context it steps the scheduler until woken or out of time.
    # No duration means until woken, or until nothing is left to run.
    # Answers true when woken, nil when the duration ran out.
    def __sleep(seconds = nil)
      __sleep_ms(seconds && __ms(seconds))
    end

    # __sleep for Integer milliseconds (nil: until woken), which a build
    # with no Float can spell
    def __sleep_ms(ms)
      if __on_task?
        th = current
        th.__sleep_on_queue(ms)
      else
        main = __main!
        @root_woken = false      # before the step: a wakeup made in it counts
        main.__sleeping = true   # so other threads see it as stopped
        begin
          __root_step            # sleep(0) gives way once, as it does on a task
          __wait_until(ms ? [Task.tick, ms] : nil) { @root_woken }
        ensure
          main.__sleeping = false
        end
      end
    end

    # the whole seconds since a Task.tick, rounded, as Kernel#sleep answers
    def __seconds_since(start)
      ms = Task.tick - start
      ms < 0 ? 0 : (ms + 500) / 1000
    end

    # Kernel#sleep: the seconds slept, rounded. Where the thread cannot give
    # the CPU away the sleep is mruby-task's own, which blocks. Its alias is
    # a private method of Kernel, which Thread has: call it with no receiver.
    def __kernel_sleep(args)
      if args.size > 1
        raise ArgumentError, "wrong number of arguments (given #{args.size}, expected 0..1)"
      end
      return __task_sleep(*args) unless __parkable?
      start = Task.tick
      __sleep(args[0])
      __seconds_since(start)
    end

    # Thread#raise on the main thread of a root-context program: the root
    # context is no task to raise in, and other threads only run while it
    # steps the scheduler, so it takes the exception between two steps. The
    # main thread raising itself takes it at once, unless its mode holds it.
    def __raise_root(exc)
      raise exc if @root_mode == 0 && !__on_task?
      @root_raise = exc
    end

    # Take a raise made to the root context, where its mode is at most
    # `limit`: 1 at a wait, 0 at Thread.pass
    def __check_root(limit)
      exc = @root_raise
      return unless exc && @root_mode <= limit
      @root_raise = nil
      raise exc
    end

    # The exception Kernel#raise would make of these arguments
    def __exception(args)
      exc, mesg = args
      if args.empty?
        RuntimeError.new("unhandled exception")
      elsif args.size == 1 && exc.is_a?(String)
        RuntimeError.new(exc)
      elsif !exc.respond_to?(:exception)
        raise TypeError, "exception class/object expected"
      else
        e = args.size == 1 ? exc.exception : exc.exception(mesg)
        raise TypeError, "exception object expected" unless e.is_a?(Exception)
        e
      end
    end

    # Thread#wakeup on the main thread of a root-context program
    def __wake_root
      @root_woken = true
    end

    # Task: a blocking pop, re-raising as ThreadError where the task cannot
    # be parked
    def __pop(queue, timeout_ms = nil)
      timeout_ms ? queue.pop(timeout_ms: timeout_ms) : queue.pop
    rescue RuntimeError => e
      raise e unless __unschedulable?(e)
      raise ThreadError, "cannot wait here (#{e.message})"
    end

    # A task not started by Thread.new (the program's own, or a raw Task)
    # answers to Thread.current all the same
    def __adopt(task)
      th = allocate
      th.__init(task)
      @by_task[task] = th
      th
    end

    # The main thread is the program's own task, adopted on first use. When
    # it was a task and that task ended, the next program in this VM is the
    # main thread now. The root context is not another program but what that
    # one left to run after it, its at_exit blocks: the same thread goes on.
    def __main!
      main = @main
      if main && __main_task_left? && main.__ended_task?
        @by_task.delete(main.__task)
        @main_on_task = false
        main.__go_on_at_root
        @by_task[main.__task] = main
        # the threads made so far end with the task, which its watchdog may
        # not have seen to yet; __kill_all passes over those made from here on
        __kill_all(main)
      elsif main.nil? || (@main_on_task && main.__ended_task?)
        @by_task.delete(main.__task) if main
        @main_on_task = __on_task?
        task = Task.current
        main = @main = (@by_task[task] || __adopt(task))
      end
      main
    end

    # On the root context, whether the main thread was last a task's and is
    # to go on here once that ended. In a child that a thread forked, the
    # program here is another one.
    def __main_task_left?
      @main_on_task && !@child_main && !__on_task?
    end

    # the main thread as recorded, without adopting one
    def __main
      @main
    end

    # whether the main thread runs as a task (else on the root context)
    def __main_on_task?
      @main_on_task
    end

    def __set_main(thread)
      prev = @main
      @main = thread
      @main_on_task = false
      dog = @watchdog
      __retire_dog(dog) if dog
      @watchdog = nil
      @watchdog_main = nil
      prev
    end

    # Threads that ended since the last sweep, whose tasks wait to be released
    def __finished
      @finished
    end

    # Release the tasks of the threads that ended; one that cannot be released
    # yet (its task still running its ensure, or a context where the scheduler
    # cannot be touched) waits for the next sweep.
    def __sweep
      __sweep_dogs
      pending = @finished
      unless pending.empty?
        @finished = []
        while (th = pending.shift)
          th.__done?
          @finished.push(th) if th.__task
        end
      end
      # adopted wrappers (a raw Task that asked for Thread.current) have no
      # ensure of their own to drop them once the task ended
      threads = @by_task.values
      i = 0
      n = threads.size
      while i < n
        th = threads[i]
        th.__done? unless th.__program || th.equal?(@main)
        i += 1
      end
    end

    # A main program that runs as a task keeps the scheduler alive until
    # every task ends, so the threads it leaves behind would keep it running
    # after it ended. A watchdog waits for the main task and ends the threads
    # that program made, as the process exit does where the program runs on
    # the root context. Each main program gets its own watchdog; a retired
    # one's task is released here.
    def __watch
      return unless @main_on_task
      main = @main
      dog = @watchdog
      if dog
        return if @watchdog_main.equal?(main) && dog.status != :DORMANT
        __retire_dog(dog)
      end
      main_task = main.__task
      @watchdog_main = main
      @watchdog = Task.new(name: "Thread watchdog", priority: 0) do
        Thread.__note_watchdog(main)
        main_task.join
        Thread.__kill_all(main)
      end
    end

    # The watchdog itself, first of all. It runs as soon as it is made, and
    # another thread may run next and fork before __watch has stored it. The
    # child must know of the watchdog then, to end it: the copy would take
    # the end of the main thread there for that of the program, and kill the
    # forking thread. One retired before it first ran has a successor there
    # already, for another main thread.
    def __note_watchdog(main)
      @watchdog = Task.current if @watchdog_main.equal?(main)
    end

    # A watchdog no longer current is closed once dormant; one still ending
    # its own program's threads waits in @old_dogs for a later sweep.
    def __retire_dog(dog)
      if dog.status == :DORMANT
        dog.close
      else
        @old_dogs.push(dog)
      end
    end

    def __sweep_dogs
      dogs = @old_dogs
      return if dogs.empty?
      @old_dogs = []
      while (dog = dogs.shift)
        if dog.status == :DORMANT
          dog.close
        else
          @old_dogs.push(dog)
        end
      end
    end

    # The tasks a child of fork must not run, which Thread.__fork (C)
    # suspends there: every thread's but the current one's, and the
    # watchdogs, as __after_fork_child ends them; not those that ended.
    # Thread.__fork asks for them just before the fork, under its C call,
    # where no other thread can run and make another.
    def __tasks_to_hold
      me = current
      tasks = [] #: Array[Task]
      threads = @by_task.values
      i = 0
      n = threads.size
      while i < n
        th = threads[i]
        __hold_task(tasks, th.__task) unless th.equal?(me)
        i += 1
      end
      dogs = @old_dogs
      i = 0
      n = dogs.size
      while i < n
        __hold_task(tasks, dogs[i])
        i += 1
      end
      dog = @watchdog
      __hold_task(tasks, dog) if dog
      tasks
    end

    def __hold_task(tasks, task)
      return unless task
      begin
        tasks.push(task) unless task.status == :DORMANT
      rescue ArgumentError
        # gone already
      end
    end

    # After fork(2), in the child: only the forking thread lives on, as in
    # CRuby. The other threads' tasks are the parent's, copied with the
    # process, and never run here: each ends now, without its ensure
    # clauses (the parent's thread runs those), and reads as killed. The
    # forking thread is the child's main thread.
    #
    # Ending a task wakes the tasks joined on it, and a woken task of a
    # higher priority would run before this method returns: the old main
    # thread's watchdog, which ends that program's threads, the forking
    # one among them. So every task is first taken out of its wait queue
    # (suspended), the watchdogs included, and only then ended; nothing is
    # left to wake. Inside a synchronous execution the scheduler is locked
    # and refuses both: the threads then only read as killed, and their
    # tasks stay until the process ends.
    def __after_fork_child
      me = current
      others = [] #: Array[Thread]
      threads = @by_task.values
      i = 0
      n = threads.size
      while i < n
        th = threads[i]
        others.push(th) unless th.equal?(me)
        i += 1
      end
      dogs = @old_dogs
      dog = @watchdog
      dogs.push(dog) if dog
      @old_dogs = []
      @watchdog = nil
      @watchdog_main = nil
      tasks = [] #: Array[Task]
      i = 0
      n = others.size
      while i < n
        task = others[i].__task
        tasks.push(task) if task
        i += 1
      end
      i = 0
      n = dogs.size
      while i < n
        tasks.push(dogs[i])
        i += 1
      end
      schedulable = true
      i = 0
      n = tasks.size
      while i < n
        task = tasks[i]
        begin
          task.suspend unless task.status == :DORMANT
        rescue ArgumentError
          # gone already
        rescue RuntimeError => e
          raise e unless __unschedulable?(e)
          schedulable = false
        end
        i += 1
      end
      if schedulable
        i = 0
        while i < n
          task = tasks[i]
          begin
            task.terminate unless task.status == :DORMANT
          rescue ArgumentError
          end
          i += 1
        end
        i = 0
        n = dogs.size
        while i < n
          __retire_dog(dogs[i])
          i += 1
        end
      end
      i = 0
      n = others.size
      while i < n
        others[i].__ended_in_child
        i += 1
      end
      unless me.equal?(@main)
        __set_main(me)
        @main_on_task = __on_task?
      end
      nil
    end

    # End the threads a main program made while its task ran. The watchdog
    # may get here late, when that program has gone on on the root context
    # and made others.
    def __kill_all(program)
      threads = @by_task.values
      i = 0
      n = threads.size
      while i < n
        th = threads[i]
        th.kill if th.__program.equal?(program) && !th.__made_at_root?
        i += 1
      end
    end

    def current
      __main!
      task = Task.current
      @by_task[task] || __adopt(task)
    end

    def main
      __main!
    end

    def start(*args, &block)
      new(*args, &block)
    end
    alias fork start

    def list
      __main!
      out = []
      threads = @by_task.values
      i = 0
      n = threads.size
      while i < n
        th = threads[i]
        out << th if th.alive?
        i += 1
      end
      out
    end

    # Give way: one scheduler step on the root context, a switch on a task.
    # Where the task cannot be switched, passing is a no-op.
    def pass
      begin
        Task.pass
      rescue RuntimeError
        nil
      end
      unless __on_task?
        Thread.__end_with_child_main
        __check_root(0)
      end
      nil
    end

    def stop
      __sleep
    end

    def exit
      current.kill
    end
    alias kill exit

    # The modes are CRuby's, for every class at once: the strictest the
    # hash names applies to every exception.
    def handle_interrupt(hash)
      Kernel.raise ArgumentError, "block is needed." unless block_given?
      unless hash.is_a?(Hash)
        Kernel.raise TypeError, "wrong argument type #{hash.class} (expected Hash)"
      end
      Kernel.raise ArgumentError, "unknown mask signature" if hash.empty?
      mode = 0
      hash.each_value do |v|
        m = INTERRUPT_MODES[v]
        Kernel.raise ArgumentError, "unknown mask signature" unless m
        mode = m if m > mode
      end
      held = __hold
      begin
        __with_mode(mode) { yield }
      ensure
        __restore(held)
      end
    end

    # Run the block at a raise mode, from a held one. A raise that comes once
    # the mode is set reaches the rescue clause, which holds raises again
    # before anything else can run: no jump lies between.
    def __with_mode(mode)
      begin
        __restore(mode)
        r = yield
        __hold
      rescue Exception => e
        __hold
        Kernel.raise e
      end
      r
    end

    def pending_interrupt?(*)
      __on_task? ? __task_raise_pending? : !@root_raise.nil?
    end
  end

  # Thread#raise below is the CRuby API, so the methods of this class raise
  # with Kernel.raise.
  def initialize(*args, &block)
    Kernel.raise ThreadError, "must be called with a block" unless block
    unless Thread.__schedulable?
      Kernel.raise ThreadError, "cannot start a thread inside a synchronous execution"
    end
    # a raise made meanwhile cannot leave a thread half recorded
    mode = Thread.__hold
    begin
      Thread.__sweep
      __init(nil)
      @group = Thread.current.group   # a new thread starts in its parent's group
      @owned = true
      @report_on_exception = Thread.report_on_exception
      @abort_on_exception = Thread.abort_on_exception
      # a new thread starts from a copy of the storage of the fiber that makes it
      storage = Fiber.current.storage
      th = self
      begin
        @task = Task.new { th.__run(args, block, storage) }
      rescue RuntimeError => e
        Kernel.raise e unless Thread.__unschedulable?(e)
        Kernel.raise ThreadError, "cannot start a thread here (#{e.message})"
      end
      # the main thread is adopted once a task could be made: a synchronous
      # execution's temporary task must not become it
      program = Thread.__main!
      @made_at_root = program.__at_root?   # first: __kill_all asks for both
      @program = program
      # the new task may have run and ended before this line (a timeslice tick)
      Thread.__by_task[@task] = self unless @done
      Thread.__watch
    ensure
      Thread.__restore(mode)
    end
  end

  def __init(task)
    @task = task
    @owned = false        # a Task this gem did not make is never closed by it
    @program = nil
    @at_root = false      # the main thread, moved there: __go_on_at_root
    @made_at_root = false # a thread that one made since
    @fiber = task ? Thread.__own_fiber : nil   # an adopted task is the current one
    @done_q = Task::Queue.new
    @wake_q = Task::Queue.new
    @sleeping = false
    @locals = {}
    @vars = {}
    @value = nil
    @exception = nil
    @done = false
    @killed = false
    @name = nil
    @priority = 0
    @group = nil        # ThreadGroup::Default until added to another (thread_group.rb)
  end

  def __task
    @task
  end

  # the main thread of the program that made this thread
  def __program
    @program
  end

  # The main thread, on the root context once its task has ended: alive
  # again, with its variables, and the locals of its own fiber
  def __go_on_at_root
    locals = @locals.delete(@fiber)
    @task = Task.current
    @fiber = Thread.__own_fiber
    @locals[@fiber] = locals if locals
    @at_root = true
    @sleeping = false     # a task terminated in its sleep leaves it set
    @done_q = Task::Queue.new
    @done = false
    @killed = false
    @exception = nil
  end

  def __at_root?
    @at_root
  end

  def __made_at_root?
    @made_at_root
  end

  # The block runs at the raise mode a new thread has, and the rest holds
  # raises back: the bookkeeping on either side is not cut in half. A raise
  # that comes before the first line ends the task before any of it, which
  # __done? makes up for.
  def __run(args, block, storage)
    Thread.__hold
    task = Task.current
    @task = task
    Thread.__by_task[task] = self
    fiber = Fiber.current
    fiber.storage = storage if storage
    Thread.__own_svars(block)
    # locals set on this thread before it ran belong to its own fiber
    @fiber = fiber
    pending = @locals.delete(:pending)
    @locals[fiber] = pending if pending
    # One rescue clause: a second one would be reached by a jump, where a
    # task can switch while raises are not yet held again.
    begin
      Thread.__restore(0)
      @value = block.call(*args)
      Thread.__hold
    rescue Exception => e
      Thread.__hold
      __ended_by(e)
    end
    @done = true
    @done_q.close
    Thread.__by_task.delete(task)
    Thread.__finished.push(self)
  end

  def __ended_by(e)
    if e.is_a?(Kill)
      @killed = true
    else
      @exception = e
      __report(e) if @report_on_exception
      if @abort_on_exception || Thread.abort_on_exception
        main = @program
        main.raise(e) if main && !main.equal?(self)
      end
    end
  end

  def __report(e)
    msg = "#{inspect} terminated with exception (report_on_exception is true):\n#{e.message} (#{e.class})"
    err = $stderr
    if err
      err.puts msg
    elsif respond_to?(:puts, true)
      puts msg
    end
  end

  # true once the task ended, or is gone (closed, or a synchronous
  # execution's temporary task the scheduler took back)
  def __ended_task?
    task = @task
    return true unless task
    task.status == :DORMANT
  rescue ArgumentError
    true
  end

  # Whether the thread has ended. The main thread whose task did goes on on
  # the root context (Thread.__main!), so for a caller there it has not.
  def __done?
    Thread.__main! if equal?(Thread.__main) && Thread.__main_task_left?
    __task_done?
  end

  def __task_done?
    task = @task
    return @done unless task
    unless @done
      # a Task can end without our ensure running (killed before its first
      # slice, or Task#terminate), or be gone altogether (a synchronous
      # execution's temporary task, taken back)
      ended = begin
        task.status == :DORMANT
      rescue ArgumentError
        @task = nil
        true
      end
      if ended
        mode = Thread.__hold
        begin
          # a task ended by a raise before __run began, or one that ran on
          # without our bookkeeping, holds its exception as its value
          unless @killed || @exception
            v = begin
              task.value
            rescue StandardError
              nil
            end
            @exception = v if v.is_a?(Exception) && !v.is_a?(Kill)
          end
          @done = true
          @done_q.close
          Thread.__by_task.delete(task)
        ensure
          Thread.__restore(mode)
        end
      end
    end
    __release if @done
    @done
  end

  # Free the ended task's context, once the task this gem made is dormant: a
  # thread seen done by another while its ensure still runs is not yet, and a
  # task cannot close itself. The next observer or sweep gets it then.
  def __release
    task = @task
    return unless task && @owned
    return unless task.status == :DORMANT
    mode = Thread.__hold
    begin
      @task = nil
      task.close
    ensure
      Thread.__restore(mode)
    end
  rescue RuntimeError
    # a synchronous execution cannot touch the scheduler; the next observer will
    nil
  end

  def join(limit = nil)
    unless __done?
      Kernel.raise ThreadError, "Target thread must not be current thread" if equal?(Thread.current)
      Kernel.raise ThreadError, "Target thread must not be main thread" if equal?(Thread.main)
      if Thread.__on_task?
        if limit
          __join_limited(Thread.__ms(limit))
          return nil unless __done?
        else
          # another joiner may have seen the end and released the task meanwhile
          task = @task
          if task
            begin
              task.join
            rescue RuntimeError => e
              Kernel.raise e unless Thread.__unschedulable?(e)
              Kernel.raise ThreadError, "cannot wait for a thread here (#{e.message})"
            end
          end
          __done?
        end
      else
        deadline = limit ? Thread.__deadline(limit) : nil
        return nil unless Thread.__wait_until(deadline) { __done? }
      end
    end
    Kernel.raise @exception if @exception
    self
  end

  # Task path of join(limit): a thread this gem made closes its completion
  # queue when it ends; an adopted task's end is only visible in its status,
  # so that one is looked at every few ticks until the limit.
  def __join_limited(ms)
    if @owned
      Thread.__pop(@done_q, ms)
    else
      while ms > 0 && !__done?
        slice = ms < 10 ? ms : 10
        Thread.__pop(@done_q, slice)
        ms -= slice
      end
    end
  end

  def value
    join
    @value
  end

  def alive?
    !__done?
  end

  def stop?
    !alive? || status == "sleep"
  end

  def status
    if __done?
      @exception && !@killed ? nil : false
    elsif equal?(Thread.current)
      "run"
    elsif @killed
      "aborting"
    elsif @sleeping
      "sleep"                 # on its wake queue (the root main thread has no task status to show it)
    else
      task = @task
      s = task ? task.status : :READY
      s == :WAITING || s == :SUSPENDED ? "sleep" : "run"
    end
  end

  # What kill raises in the thread, so that its ensure clauses run. It is
  # no StandardError: a plain rescue lets it pass.
  class Kill < Exception
  end

  # Ends the thread by raising Kill in it. Another thread dies when it next
  # runs, as in CRuby: join it to wait for that. A thread dying already is
  # not killed again, so its ensure clauses run once.
  def kill
    return self if @killed || __done?
    Kernel.raise ThreadError, "can't kill the main thread" if equal?(Thread.__main)
    if @task.equal?(Task.current)
      @killed = true
      Kernel.raise Kill.new("thread killed")    # at once, whatever the mode
    end
    mode = Thread.__hold
    begin
      __raise_in(Kill.new("thread killed"))
      @killed = true
    ensure
      Thread.__restore(mode)
    end
    self
  end
  alias terminate kill
  alias exit kill

  # The exception that ended this thread, nil when none did or it was killed
  def __failure
    @killed ? nil : @exception
  end

  # In a forked child, once Thread.__after_fork_child ended this thread's
  # task (the parent's copy, which never runs here): it reads as killed,
  # and a join returns
  def __ended_in_child
    @killed = true
    __done?
    nil
  end

  # set by Thread.__sleep around a root-context sleep, which has no task status
  def __sleeping=(flag)
    @sleeping = flag
  end

  # The task path of Thread.__sleep: park on this thread's wake queue, in
  # slices the scheduler's arithmetic can carry, until a push (wakeup) or the
  # end of the time. A wakeup made while the thread was not sleeping is not
  # kept, as in CRuby.
  def __sleep_on_queue(ms)
    q = @wake_q
    mode = Thread.__hold         # the flag and the wait go together
    begin
      q.pop(true)                # a token left from an earlier wakeup
    rescue Task::Error
      nil
    end
    @sleeping = true
    begin
      if ms
        Thread.pass if ms == 0   # sleep(0) gives way once, as in CRuby
        while ms > 0
          slice = ms < Thread::SLEEP_SLICE_MS ? ms : Thread::SLEEP_SLICE_MS
          return true if Thread.__pop(q, slice)
          ms -= slice
        end
        nil
      else
        Thread.__pop(q)
        true
      end
    ensure
      @sleeping = false
      Thread.__restore(mode)
    end
  end

  # Wake a thread in Thread.stop or Mutex#sleep, or in a sleep with no
  # duration
  def wakeup
    Kernel.raise ThreadError, "killed thread" if __done?
    if equal?(Thread.__main) && !Thread.__main_on_task?
      Thread.__wake_root
    elsif @sleeping
      @wake_q.push(true)
    else
      task = @task
      task.resume if task && task.status == :SUSPENDED
    end
    self
  end
  alias run wakeup

  # Raise an exception in the thread, where it stopped
  def raise(*args)
    return nil if @killed || __done?
    __raise_in(Thread.__exception(args))
    nil
  end

  # alive and not about to die: a signal given to it is not wasted
  def __waiting?
    !@killed && !__done?
  end

  def __raise_in(exc)
    task = @task
    if equal?(Thread.__main) && !Thread.__main_on_task?
      Thread.__raise_root(exc)
    else
      begin
        task.raise(exc)
      rescue RuntimeError => e
        Kernel.raise e unless Thread.__unschedulable?(e)
        Kernel.raise ThreadError, "cannot interrupt a thread here (#{e.message})"
      end
    end
  end

  # Fiber-local variables, as CRuby's Thread#[] are: each fiber of the thread
  # has its own. Read from another thread, they are the thread's own fiber's.
  # A read makes no entry, and a write drops the entries of fibers that have
  # ended, so the table does not keep every fiber that ever read a value.
  NO_LOCALS = {}.freeze

  def __locals_key
    equal?(Thread.current) ? Fiber.current : (@fiber || :pending)
  end

  def __locals
    @locals[__locals_key] || NO_LOCALS
  end

  def __locals!
    key = __locals_key   # first: it may move the entry of a fiber that ended
    locals = @locals
    fibers = locals.keys
    i = 0
    n = fibers.size
    while i < n
      f = fibers[i]
      locals.delete(f) if f.is_a?(Fiber) && !f.alive?
      i += 1
    end
    locals[key] ||= {}
  end

  def [](key)
    __locals[key.to_sym]
  end

  def []=(key, value)
    __locals![key.to_sym] = value
  end

  def key?(key)
    __locals.key?(key.to_sym)
  end

  def keys
    __locals.keys
  end

  def fetch(key, *default)
    if default.size > 1
      Kernel.raise ArgumentError, "wrong number of arguments (given #{default.size + 1}, expected 1..2)"
    end
    k = key.to_sym
    locals = __locals
    return locals[k] if locals.key?(k)
    return yield(key) if block_given?
    return default[0] unless default.empty?
    Kernel.raise KeyError.new("key not found: #{key.inspect}", receiver: self, key: key)
  end

  def thread_variable_get(key)
    @vars[key.to_sym]
  end

  def thread_variable_set(key, value)
    @vars[key.to_sym] = value
  end

  def thread_variable?(key)
    @vars.key?(key.to_sym)
  end

  def thread_variables
    @vars.keys
  end

  attr_accessor :report_on_exception, :abort_on_exception
  attr_writer :name

  def name
    @name || (equal?(Thread.main) ? "main" : nil)
  end

  # CRuby priorities run -3..3 with higher first; a task's run 0..255 with
  # lower first around a default of 128.
  def priority
    @priority
  end

  def priority=(value)
    value = -3 if value < -3
    value = 3 if value > 3
    @priority = value
    task = @task
    task.priority = 128 - value if task && !equal?(Thread.main)
    value
  end

  def backtrace(*)
    []
  end

  def backtrace_locations(*)
    []
  end

  def native_thread_id
    object_id
  end

  def inspect
    s = status
    "#<Thread:0x#{object_id.to_s(16)}#{@name ? "@#{@name}" : ""} #{s || "dead"}>"
  end
  alias to_s inspect
end
