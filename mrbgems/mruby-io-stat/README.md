# mruby-io-stat

`File::Stat`, and the methods that make one, for a build that asks for
them:

```ruby
conf.gem core: 'mruby-io-stat'
```

| method                 | returns                                         |
| ---------------------- | ----------------------------------------------- |
| `File.stat(path)`      | the file's status, following a symbolic link    |
| `File.lstat(path)`     | a symbolic link's own status                    |
| `File#lstat`           | `File.lstat` of the path the file was opened by |
| `IO#stat`              | the status of the open file                     |
| `File::Stat.new(path)` | as `File.stat`                                  |

A `File::Stat` answers `dev`, `ino`, `mode`, `nlink`, `uid`, `gid`, `rdev`,
`size`, `blksize`, `blocks`, `atime`, `mtime`, `ctime`, `ftype`, `file?`,
`directory?`, `symlink?`, `pipe?`, `socket?`, `chardev?`, `blockdev?`,
`setuid?`, `setgid?`, `sticky?`, `size?`, `zero?`, `world_readable?`,
`world_writable?` and `inspect`, and compares by `mtime`.

`owned?`, `grpowned?`, `readable?`, `writable?` and `executable?` are there
when the mruby-io port declares `MRB_HAL_IO_HAS_OWNER`. The POSIX port does
and the Windows port does not.

The status comes from mruby-io's HAL (`mrb_hal_io_stat()`,
`mrb_hal_io_lstat()` and `mrb_hal_io_fstat()`), so a port of mruby-io
serves this gem without more work. `dev` and `ino` are never cut short:
past the range of `mrb_int` they are a bigint, or a `RangeError` in a build
without mruby-bigint. The times are kept to the microsecond where the port
reads it, and are whole seconds elsewhere, as with the Windows port and with
a POSIX libc built with `MRB_IO_NO_STAT_NSEC`. `birthtime`, `dev_major` and
the other `_major`/`_minor` readers, and the `_real?` predicates, are left
out.

The external `mruby-file-stat` gem (ksss/mruby-file-stat) defines
`File::Stat` too, so a build takes one or the other: this gem declares the
conflict, and the build stops when it finds both.
