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
  condition or a queue, or calls `Thread.pass` or `Thread.stop`. A plain
  `sleep` on the root context is a wall-clock sleep and runs nothing.

A `Mutex` is one token in a `Task::Queue`: `lock` takes it and `unlock`
gives it back, so a contended lock waits in the scheduler. A
`ConditionVariable` parks each waiter on a queue of its own. `Queue` wraps a
`Task::Queue`; `SizedQueue` adds a queue of room tokens that `push` takes and
`pop` returns, so a full push waits the same way.

## What differs from CRuby

| CRuby                                                        | mruby-task-thread                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          |
| ------------------------------------------------------------ | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `Thread#raise` injects an exception into another thread      | raises `NotImplementedError`: a task cannot have an exception injected. `Timeout`, which is built on it, has no equivalent here.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           |
| `Thread#kill` runs the thread's `ensure` clauses             | `Task#terminate` ends the task at once; `ensure` clauses do not run.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                       |
| A wait can be made anywhere                                  | A wait inside a block called from C (`sort`, `each` of a C method, a callback) or inside a synchronous execution cannot park the task and raises `ThreadError` naming the reason.                                                                                                                                                                                                                                                                                                                                                                                                                                          |
| `fatal: No live threads left. Deadlock?` ends the process    | A wait with no limit on the root context raises `ThreadError` with that message when no task is ready and none awaits a tick (a sleep or a timed wait): whatever remains is parked on a queue, a lock, a join or `Thread.stop`, and only another task could wake it. A push made from C (a scheduler hook, an interrupt) is the one wakeup this test cannot see, and a timed wait whose thread was killed keeps its tick on the books until it would have come, so the error can arrive that late. A wait with a limit returns nil at the limit instead. A deadlock between tasks idles the scheduler, as mruby-task does. |
| `abort_on_exception` aborts the process                      | The attribute is kept and reported; nothing is aborted. A thread's exception is re-raised by `join` and `value`.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                           |
| Threads keep running while the main thread sleeps            | On the root context only while it waits on a thread, lock, condition or queue, or passes. On a task, as in CRuby.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          |
| `Thread#wakeup` ends a `sleep` early                         | It ends `Thread.stop` and `Mutex#sleep` early, timed or not; a plain `Kernel#sleep` is mruby-task's and runs its full time.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                |
| Threads are killed when the main thread ends                 | The same, when the main program runs as a task: a watchdog task ends the remaining threads once the main task ends, and the next program run in the same VM becomes the main thread. On the root context the process ends with the script.                                                                                                                                                                                                                                                                                                                                                                                 |
| `Thread#priority` runs -3..3                                 | The same range, mapped onto the task's 0..255 around the default of 128.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                   |
| `ThreadGroup`, `Thread.handle_interrupt`, `Thread#backtrace` | No groups (`group` is nil); `handle_interrupt` runs its block; `backtrace` and `backtrace_locations` return `[]`.                                                                                                                                                                                                                                                                                                                                                                                                                                                                                                          |

A finished thread's task is released when the thread is next observed
(`join`, `value`, `status`, `alive?`, `kill`) or when the next `Thread.new`
sweeps the threads that ended since the last one.

## Implementation

Everything is Ruby in `mrblib/` except two private helpers in
`src/thread.c`: `Thread.__on_task?`, which asks the scheduler whether the
caller runs on a task, and `Thread.__step`, one scheduler step from the root
context.
