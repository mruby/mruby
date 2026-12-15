# Process.waitpid, wait, waitpid2 and wait2 as a thread takes them, where
# mruby-process is in the build (and was initialized before this gem, as a
# gembox lists it). mruby-process waits in C, in waitpid(2): it holds every
# task until the child ends, so the other threads stop for as long as the
# child runs, and so do they for Kernel#system of mruby-process-spawn,
# which waits this way. These ask with WNOHANG and sleep a millisecond
# between the asks, so a wait is a chain of short task switches.
#
# mruby-process's own wait takes the call where the thread cannot give the
# CPU away (inside a block called from C), and where the flags hold WNOHANG
# or are no Integer: it answers or raises as it always did.
if Object.const_defined?(:Process) && Process.respond_to?(:waitpid)
  class << Process
    alias __task_waitpid waitpid
    alias __task_waitpid2 waitpid2

    def waitpid(pid = -1, flags = 0)
      unless Thread.__parkable? && flags.is_a?(Integer) && flags & Process::WNOHANG == 0
        return __task_waitpid(pid, flags)
      end
      while true
        done = __task_waitpid(pid, flags | Process::WNOHANG)
        return done if done
        Thread.__sleep_ms(1)
      end
    end
    alias wait waitpid

    def waitpid2(pid = -1, flags = 0)
      unless Thread.__parkable? && flags.is_a?(Integer) && flags & Process::WNOHANG == 0
        return __task_waitpid2(pid, flags)
      end
      while true
        done = __task_waitpid2(pid, flags | Process::WNOHANG)
        return done if done
        Thread.__sleep_ms(1)
      end
    end
    alias wait2 waitpid2
  end

  # Process.detach(pid): a thread that waits for the child, so the program
  # need not, and whose value is the child's Process::Status once it has
  # ended. CRuby answers a Process::Waiter, a Thread that knows its pid; so
  # does this. The wait is waitpid2 as a thread takes it, above, so the other
  # threads run while the child does. A pid that names no child, one already
  # reaped or never a child of this process, answers nil as CRuby's waiter
  # does; that case is known by its errno, so it needs mruby-errno, and a
  # build without it sees the wait's own error from the thread.
  class Process::Waiter < Thread
    attr_reader :pid

    def initialize(pid)
      @pid = pid
      super() do
        begin
          Process.waitpid2(pid)[1]
        rescue StandardError => e
          # Kernel.raise: a bare raise here is Thread#raise, self being the waiter
          Kernel.raise e unless Object.const_defined?(:Errno) && Errno.const_defined?(:ECHILD) && e.is_a?(Errno::ECHILD)
          nil
        end
      end
    end
  end

  class << Process
    def detach(pid)
      unless pid.is_a?(Integer)
        raise TypeError, "no implicit conversion of #{pid.class} into Integer"
      end
      Process::Waiter.new(pid)
    end
  end
end
