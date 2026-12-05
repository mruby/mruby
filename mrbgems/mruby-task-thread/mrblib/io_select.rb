# IO.select as a thread takes it, where mruby-io is in the build (and was
# initialized before this gem, as a gembox lists it). mruby-io's select
# blocks in C: with no timeout it holds every task until a descriptor is
# ready, so a server's accept loop starves the thread it just started for
# the last connection. This one asks with no timeout and sleeps a
# millisecond between the asks, so a wait is a chain of short task
# switches, with the deadline kept here.
#
# mruby-io's own select takes the call where the thread cannot give the
# CPU away (inside a block called from C), and where the timeout is no
# number of seconds the deadline can keep: not Numeric, negative, NaN, or
# beyond what Task.tick, a 32-bit millisecond counter, measures (about 24
# days). It raises for the invalid ones as it always did.
if Object.const_defined?(:IO) && IO.respond_to?(:select)
  class << IO
    alias __task_select select

    def select(read, write = nil, except = nil, timeout = nil)
      unless Thread.__parkable? &&
             (timeout.nil? || (timeout.is_a?(Numeric) && timeout >= 0 && timeout < 2_147_483))
        return __task_select(read, write, except, timeout)
      end
      deadline = timeout && Thread.__deadline(timeout)
      while true
        ready = __task_select(read, write, except, 0)
        return ready if ready && (!ready[0].empty? || !ready[1].empty? || !ready[2].empty?)
        return nil if deadline && Thread.__expired?(deadline)
        Thread.__sleep_ms(1)
      end
    end
  end
end
