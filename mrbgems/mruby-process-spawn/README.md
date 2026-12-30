# mruby-process-spawn

`Process.spawn`, `Kernel#spawn` and `Kernel#system`, for a build that asks
for them, and the commands they take for `IO.popen`:

```ruby
conf.gem core: 'mruby-process-spawn'
```

It brings `mruby-process` with it, whose `Process.wait` reaps a spawned child
and whose `Process::Status` is what `system` leaves in `$?`.

```ruby
pid = spawn("make", "all", out: "build.log", err: [:child, :out])
Process.wait(pid)

system("git", "rev-parse", "HEAD", out: "rev", err: "/dev/null")  #=> true
system("exit 1")                                                   #=> false
system("no-such-command")                                          #=> nil
system("exit 1", exception: true)  # RuntimeError: Command failed with exit 1: exit 1
```

## The command

As in CRuby:

- A single String is a command line. It goes to `/bin/sh -c` when it has a
  shell metacharacter (``*?{}[]<>()~&|\$;'`"``, a newline or `#`), when its
  first word is an assignment, or when that word is a reserved word or a
  special builtin of the shell (`exit`, `export`, `if`, ...). Otherwise its
  words, parted by spaces and tabs, are run as a program and arguments, with
  no shell.
- A program and arguments are run with no shell, the program found through
  `PATH`. The program can be `[program, argv0]`.
- A Hash before the command changes the child's environment: a String name
  to a String value, or to nil to remove the name. With the option
  `unsetenv_others: true` the child gets those variables and no others.

`system` answers true when the child exits with status 0, false when it
fails, and nil when the program cannot be started at all. A command line the
shell runs always starts, the shell: a program the shell does not find makes
it exit with 127, and `system` answers false. With `exception: true` it raises
instead: `RuntimeError` for a failure and `SystemCallError` (an `Errno` class
with mruby-errno) for a program that cannot be started. `spawn` always raises
for a program that cannot be started.

`system` leaves the child's status in `$?`. A program that cannot be started
leaves a status of exit 127 there, as in CRuby, with a pid of 0, since no
child was there.

## IO.popen

In a build that names mruby-io, itself or through a gembox, and on a port that
has a spawn, `IO.popen` takes the same commands, with a program and its
arguments in an Array:

```ruby
IO.popen(["git", "log", "-1"]) { |io| io.read }
IO.popen({ "LANG" => "C" }, "date") { |io| io.read }
IO.popen(["make", "all"], err: [:child, :out]) { |io| io.read }
```

An Array always names a program, even with one element. It can begin with the
environment and end with a Hash of redirections, which are the ones below; the
mode is an argument of `IO.popen` or its `mode:`, not part of the Array. The
descriptors the returned IO is the other end of cannot be redirected. `"-"`
still forks, and takes no environment. A program that cannot be started raises
`SystemCallError`, where mruby-io alone runs every command line with the shell.

## Redirections

The options after the command redirect the child's descriptors. A key is
`:in`, `:out`, `:err`, an Integer descriptor, an IO, or an Array of these.
A value is

| value                                  | the child's descriptor is                   |
| -------------------------------------- | ------------------------------------------- |
| an IO, an Integer, `:in`/`:out`/`:err` | that descriptor of this process             |
| a String                               | the file, read for `:in`, written otherwise |
| `[path, mode]`, `[path, mode, perm]`   | the file, opened by the mode                |
| `[:child, fd]`                         | its own descriptor `fd`, after the others   |
| `:close`                               | closed                                      |

The mode is `"r"`, `"w"` or `"a"`, with an optional `"+"`; `[path]` reads.
`"w"` truncates the file and `"a"` appends to it; a String path is opened as
`"w"`, or as `"r"` when `:in` is among the descriptors its key names. A file is
created with the perm, 0644 when none is given. A path an Array key names is
opened once and shared, so `[:out, :err] => path` keeps both; an empty Array
key redirects nothing. Redirections to the child's own descriptors that form a
cycle, a descriptor named twice, and any other option, such as `chdir:`,
`pgroup:` or `umask:`, raise `ArgumentError`, as in CRuby.

## Limitations

- The redirections are done one after another, so two that trade the same
  descriptors (`out: 2, err: 1`) both end up on the first one's target.
- `PATH` is this process's, not the one the environment Hash gives the child.

## Ports

The POSIX port finds the program through `PATH` before the child starts, as
CRuby does, and starts the child with `posix_spawn(3)`: no fork of a large
heap, no exec after a fork in a process with threads, and the child starts
with no signal blocked. The Windows port declares no spawn yet, since
mruby-process has no wait there; `Process.spawn` raises
`NotImplementedError`.
