# mruby-task-monitor

CRuby's `Monitor`, `Monitor::ConditionVariable` and `MonitorMixin` over the
`Mutex` and `ConditionVariable` of mruby-task-thread. A monitor is a mutex
owned by a fiber plus a count of how many times that fiber entered it: the
mutex is locked at the first `enter` and unlocked at the matching `exit`, so
a method holding the monitor may call another that takes it. A condition
wait gives up every level and takes them back when it returns.

Code written for CRuby's `monitor` library runs unchanged. The gem depends
on `mruby-task-thread`.

## Build

```ruby
MRuby::Build.new do |conf|
  conf.gem core: 'mruby-task'
  conf.gem core: 'mruby-task-thread'
  conf.gem core: 'mruby-task-monitor'
  conf.gem core: 'mruby-io'      # for the puts in the example below
end
```

## Example

```ruby
class Mailbox
  include MonitorMixin

  def initialize
    super
    @letters = []
    @arrived = new_cond
  end

  def put(letter)
    synchronize do
      @letters.push(letter)
      @arrived.signal
    end
  end

  def take
    synchronize do
      @arrived.wait_while { @letters.empty? }
      @letters.shift
    end
  end
end

box = Mailbox.new
reader = Thread.new { 3.times { puts "got #{box.take}" } }
%w[a b c].each { |l| box.put(l) }
reader.join
```

prints `got a`, `got b`, `got c`.

## How it works

`Monitor#enter` locks the `Mutex` when the calling fiber does not own the
monitor yet, then counts the level; `exit` counts it down and unlocks at
zero. `try_enter` does the same with `Mutex#try_lock`. A
`Monitor::ConditionVariable` made by `new_cond` checks on every call that the
caller owns the monitor; its `wait` hands the count to the monitor, waits on
a plain `ConditionVariable` with the mutex, and the monitor restores the
owner and the count once the mutex is held again.

The owner and the count change together with the lock, so they change with
raises held (`Thread.__hold`, the "on blocking" mode of
`Thread.handle_interrupt`), as the state of `Mutex` does in
mruby-task-thread: a `Thread#raise` or `kill` reaches a thread inside
`enter`, `exit` or a condition wait only where it waits, with nothing half
changed. `synchronize` runs its block at the caller's mode inside the clause
that leaves the monitor, so a killed thread leaves it.

`MonitorMixin` keeps a `Monitor` in the object and forwards the `mon_*`
methods to it. The monitor is made by the mixin's `initialize` (which
forwards every argument to the class's own), by `extend`, or by the first
`new_cond` of an object whose `initialize` never reached the mixin's.

## What differs from CRuby

| CRuby                                                                    | mruby-task-monitor                                                                                                                                                                                                                                             |
| ------------------------------------------------------------------------ | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| A condition wait takes the mutex back with interrupts off                | The relock is a wait like any other, so a `Thread#raise` or `kill` can cut it. The thread then gets the exception without the monitor: `synchronize` leaves nothing and passes the exception on, and an `exit` written after such a wait raises `ThreadError`. |
| `Monitor::ConditionVariable#wait(timeout)` returns false at the deadline | Returns true whatever ended the wait: `ConditionVariable#wait` of mruby-task-thread returns itself at the deadline too. `wait_while` and `wait_until` are unaffected.                                                                                          |
| A `Monitor` can be frozen                                                | `freeze` raises `TypeError`, as `Queue#freeze` does in mruby-task-thread: the owner and the count are instance variables and must stay writable.                                                                                                               |

Everything else is as CRuby 4.1, where `Monitor` lives at `Thread::Monitor`
and the owner is the fiber: the messages are `"current fiber not owner"` and
`"already initialized"`.

## Implementation

Everything is Ruby in `mrblib/`: `monitor.rb` holds `Monitor` and its
`ConditionVariable`, `monitor_mixin.rb` holds `MonitorMixin`. There is no C.
