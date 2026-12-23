# mruby-task-thread

CRuby's `Thread`, `Mutex`, `ConditionVariable`, `Queue` and `SizedQueue` over
mruby-task. A thread is a task running the block; the program itself is the
main thread. Threads take turns the way CRuby's do under its interpreter
lock: one runs at a time, and the scheduler switches at `sleep`, at a
blocking wait, at `join` and when a timeslice ends. Code written for CRuby's
thread API runs unchanged where the semantics below allow.

Lock owners are fibers, as in CRuby 3.0 and later, and a new thread starts
from a copy of the Fiber storage of the fiber that made it. The gem depends
on `mruby-task` and `mruby-fiber`.

## Build

```ruby
MRuby::Build.new do |conf|
  conf.gem core: 'mruby-task'
  conf.gem core: 'mruby-task-thread'
  conf.gem core: 'mruby-io'      # for the puts in the example below
end
```

## Example

```ruby
q = Queue.new
producer = Thread.new do
  3.times { |i| q << i }
  q.close
end
consumer = Thread.new do
  while (item = q.pop)
    puts item
  end
end
[producer, consumer].each(&:join)

m = Mutex.new
counter = 0
threads = 4.times.map do
  Thread.new { 100.times { m.synchronize { counter += 1 } } }
end
threads.each(&:join)
counter  # => 400
```

## How waits work

Every blocking call has two paths, chosen by where the caller runs.

- **On a task** (a program an embedded runner starts as a task, or any
  thread): the wait parks the task in the scheduler, with `Task#join` or a
  blocking `Task::Queue#pop`. Nothing polls.
- **On the root context** (`bin/mruby`, `mirb`, mrbtest): there is no task
  to park, so the wait steps the scheduler, running one ready task at a time
  and idling one tick when none is ready, until its condition holds. Threads
  therefore run while the main program waits on a thread, a lock, a
  condition or a queue, sleeps, or calls `Thread.pass` or `Thread.stop`.

`Kernel#sleep` is replaced by one that waits the same way, so the other
threads run while one sleeps and `Thread#wakeup` ends the sleep. With no
duration it lasts until a wakeup. Where the thread cannot give the CPU away
(inside a block called from C) it is the blocking sleep of mruby-task.

`IO.select` waits the same way where mruby-io is in the build (initialized
before this gem): it asks with no timeout and sleeps a tick between the asks,
so the other threads run while a server waits for a connection, and the
deadline is kept here. Inside a block called from C it is mruby-io's own
select, which blocks.

`Process.waitpid`, `wait`, `waitpid2` and `wait2` wait the same way where
mruby-process is in the build (initialized before this gem). They ask with
`Process::WNOHANG` and sleep a tick between the asks, so the other threads
run while one waits for a child. `Kernel#system` of mruby-process-spawn
waits through them too. Each ask sets `$?`, so `$?` is nil until the child
has ended. A wait with `Process::WNOHANG`, or inside a block called from C,
is mruby-process's own.

`Process.detach(pid)` is defined with them: a `Process::Waiter`, a `Thread`
that waits for the child through that `waitpid2` and whose value is its
`Process::Status`, so the child is reaped while the program goes on. A pid
that names no child answers nil where mruby-errno names `ECHILD`.

A `Mutex` is one token in a `Task::Queue`: `lock` takes it and `unlock`
gives it back, so a contended lock waits in the scheduler. A
`ConditionVariable` parks each waiter on a queue of its own. `Queue` wraps a
`Task::Queue`; `SizedQueue` adds a queue of room tokens that `push` takes and
`pop` returns, so a full push waits the same way.

The state these classes keep (a lock's owner and token, a room token and an
item, a condition's waiters) changes with raises held (`Thread.__hold`, the
"on blocking" mode of `Thread.handle_interrupt`): a `Thread#raise` or `kill`
reaches a thread inside them only at a wait, where nothing is half changed.
`Mutex#synchronize` runs its block at the caller's mode, inside the clause
that gives the lock back.

## What differs from CRuby

| CRuby                                                     | mruby-task-thread                                                                                                                                                                                                                                                                                                                                                                                                                                                                                              |
| --------------------------------------------------------- | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `Thread#kill` cannot be rescued                           | `kill` raises `Thread::Kill`, an `Exception` that is no `StandardError`, so `ensure` clauses run and a plain `rescue` lets it pass. `rescue Exception` catches it.                                                                                                                                                                                                                                                                                                                                             |
| A wait can be made anywhere                               | A wait inside a block called from C (`sort`, `each` of a C method, a callback) or inside a synchronous execution cannot park the task and raises `ThreadError` naming the reason.                                                                                                                                                                                                                                                                                                                              |
| `fatal: No live threads left. Deadlock?` ends the process | A wait with no limit on the root context raises `ThreadError` with that message when no task is ready and none awaits a tick (a sleep or a timed wait): whatever remains is parked on a queue, a lock, a join or `Thread.stop`, and only another task could wake it. A push made from C (a scheduler hook, an interrupt) is the one wakeup this test cannot see. A wait with a limit returns nil at the limit instead. A deadlock between tasks idles the scheduler, as mruby-task does.                       |
| `abort_on_exception` aborts the process                   | The exception is raised in the main thread, which takes it at its next wait.                                                                                                                                                                                                                                                                                                                                                                                                                                   |
| Threads are killed when the main thread ends              | The same, when the main program runs as a task: a watchdog task ends the remaining threads once the main task ends, and the next program run in the same VM becomes the main thread. On the root context the process ends with the script.                                                                                                                                                                                                                                                                     |
| `Thread#priority` runs -3..3                              | The same range, mapped onto the task's 0..255 around the default of 128.                                                                                                                                                                                                                                                                                                                                                                                                                                       |
| `fork` leaves only the calling thread in the child        | The same, where mruby-process is in the build: the other threads' tasks end at once in the child, without their ensure clauses, and the forking thread is the child's main thread: the child ends when it does, and a main program on the root context goes no further there once it waits. Without mruby-process a fork from elsewhere leaves every task in the child, and a fork made inside a synchronous execution (the scheduler locked) leaves the other threads' tasks too, though they read as killed. |
| `Thread#backtrace`                                        | `backtrace` and `backtrace_locations` return `[]`.                                                                                                                                                                                                                                                                                                                                                                                                                                                             |
| `Thread.handle_interrupt` sets a mode per exception class | One mode holds for every class: the strictest the hash names.                                                                                                                                                                                                                                                                                                                                                                                                                                                  |

A finished thread's task is released when the thread is next observed
(`join`, `value`, `status`, `alive?`, `kill`) or when the next `Thread.new`
sweeps the threads that ended since the last one.

## Implementation

Everything is Ruby in `mrblib/` except a few private helpers in
`src/thread.c`, such as `Thread.__on_task?`, which asks the scheduler whether
the caller runs on a task, and `Thread.__step`, one scheduler step from the
root context.
