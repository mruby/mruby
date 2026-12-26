# mruby-io

`IO` and `File` classes for mruby

## Installation

Add the line below to your build configuration.

```
  conf.gem core: 'mruby-io'
```

## Implemented methods

### IO

- <https://doc.ruby-lang.org/ja/1.9.3/class/IO.html>

| method                     | mruby-io | memo     |
| -------------------------- | -------- | -------- |
| IO.binread                 | o        |          |
| IO.binwrite                | o        |          |
| IO.copy_stream             |          |          |
| IO.new, IO.for_fd, IO.open | o        |          |
| IO.foreach                 |          |          |
| IO.pipe                    | o        |          |
| IO.popen                   | o        |          |
| IO.read                    | o        |          |
| IO.readlines               | o        |          |
| IO.select                  | o        |          |
| IO.sysopen                 | o        |          |
| IO.try_convert             |          |          |
| IO.write                   | o        |          |
| IO#<<                      |          |          |
| IO#advise                  |          |          |
| IO#autoclose=              | o        |          |
| IO#autoclose?              | o        |          |
| IO#binmode                 | o        |          |
| IO#binmode?                | o        |          |
| IO#bytes                   |          | obsolete |
| IO#chars                   |          | obsolete |
| IO#clone, IO#dup           | o        |          |
| IO#close                   | o        |          |
| IO#close_on_exec=          | o        |          |
| IO#close_on_exec?          | o        |          |
| IO#close_read              |          |          |
| IO#close_write             |          |          |
| IO#closed?                 | o        |          |
| IO#codepoints              |          | obsolete |
| IO#each_byte               | o        |          |
| IO#each_char               | o        |          |
| IO#each_codepoint          |          |          |
| IO#each_line               | o        |          |
| IO#eof, IO#eof?            | o        |          |
| IO#external_encoding       | o        |          |
| IO#fcntl                   |          |          |
| IO#fdatasync               |          |          |
| IO#fileno, IO#to_i         | o        |          |
| IO#flush                   | o        |          |
| IO#fsync                   |          |          |
| IO#getbyte                 | o        |          |
| IO#getc                    | o        |          |
| IO#gets                    | o        |          |
| IO#internal_encoding       | o        |          |
| IO#ioctl                   |          |          |
| IO#isatty, IO#tty?         | o        |          |
| IO#lineno                  |          |          |
| IO#lineno=                 |          |          |
| IO#lines                   |          | obsolete |
| IO#pid                     | o        |          |
| IO#pos, IO#tell            | o        |          |
| IO#pos=                    | o        |          |
| IO#print                   | o        |          |
| IO#printf                  | o        |          |
| IO#putc                    |          |          |
| IO#puts                    | o        |          |
| IO#read                    | o        |          |
| IO#read_nonblock           | o        |          |
| IO#readbyte                | o        |          |
| IO#readchar                | o        |          |
| IO#readline                | o        |          |
| IO#readlines               | o        |          |
| IO#readpartial             | o        |          |
| IO#ready?                  | o        | io/wait  |
| IO#reopen                  | o        |          |
| IO#rewind                  |          |          |
| IO#seek                    | o        |          |
| IO#set_encoding            | o        |          |
| IO#stat                    |          | io-stat  |
| IO#sync                    | o        |          |
| IO#sync=                   | o        |          |
| IO#sysread                 | o        |          |
| IO#sysseek                 | o        |          |
| IO#syswrite                | o        |          |
| IO#to_io                   | o        |          |
| IO#ungetbyte               | o        |          |
| IO#ungetc                  | o        |          |
| IO#wait_readable           | o        | io/wait  |
| IO#wait_writable           | o        | io/wait  |
| IO#write                   | o        |          |
| IO#write_nonblock          | o        |          |

`IO.copy_stream` is in the `mruby-io-copy-stream` gem.

### File

- <https://doc.ruby-lang.org/ja/1.9.3/class/File.html>

| method                      | mruby-io | memo     |
| --------------------------- | -------- | -------- |
| File.absolute_path          |          |          |
| File.atime                  | o        |          |
| File.basename               | o        |          |
| File.birthtime              | o        |          |
| File.blockdev?              |          | FileTest |
| File.chardev?               |          | FileTest |
| File.chmod                  | o        |          |
| File.chown                  | o        |          |
| File.ctime                  | o        |          |
| File.delete, File.unlink    | o        |          |
| File.directory?             | o        | FileTest |
| File.dirname                | o        |          |
| File.executable?            | o        | FileTest |
| File.executable_real?       |          | FileTest |
| File.exist?, exists?        | o        | FileTest |
| File.expand_path            | o        |          |
| File.extname                | o        |          |
| File.file?                  | o        | FileTest |
| File.fnmatch, File.fnmatch? | o        |          |
| File.ftype                  |          |          |
| File.grpowned?              |          | FileTest |
| File.identical?             |          | FileTest |
| File.join                   | o        |          |
| File.lchmod                 |          |          |
| File.lchown                 |          |          |
| File.link                   |          |          |
| File.lstat                  |          | io-stat  |
| File.mtime                  | o        |          |
| File.new, File.open         | o        |          |
| File.owned?                 |          | FileTest |
| File.path                   |          |          |
| File.pipe?                  | o        | FileTest |
| File.readable?              | o        | FileTest |
| File.readable_real?         |          | FileTest |
| File.readlink               | o        |          |
| File.realdirpath            |          |          |
| File.realpath               | o        |          |
| File.rename                 | o        |          |
| File.setgid?                |          | FileTest |
| File.setuid?                |          | FileTest |
| File.size                   | o        |          |
| File.size?                  | o        | FileTest |
| File.socket?                | o        | FileTest |
| File.split                  |          |          |
| File.stat                   |          | io-stat  |
| File.sticky?                |          | FileTest |
| File.symlink                |          |          |
| File.symlink?               | o        | FileTest |
| File.truncate               |          |          |
| File.umask                  | o        |          |
| File.utime                  | o        |          |
| File.world_readable?        |          |          |
| File.world_writable?        |          |          |
| File.writable?              | o        | FileTest |
| File.writable_real?         |          | FileTest |
| File.zero?                  | o        | FileTest |
| File#atime                  | o        |          |
| File#birthtime              | o        |          |
| File#chmod                  | o        |          |
| File#chown                  | o        |          |
| File#ctime                  | o        |          |
| File#flock                  | o        |          |
| File#lstat                  |          | io-stat  |
| File#mtime                  | o        |          |
| File#path                   | o        |          |
| File#size                   |          |          |
| File#truncate               |          |          |

The `mruby-io-ftype` gem adds `File.ftype`, and these predicates to both
`File` and `FileTest`: `blockdev?`, `chardev?`, `empty?`,
`executable_real?`, `grpowned?`, `identical?`, `owned?`, `readable_real?`,
`setgid?`, `setuid?`, `sticky?`, `world_readable?`, `world_writable?` and
`writable_real?`. A build pays for them only when it asks for that gem.

The `mruby-io-stat` gem adds `File::Stat`, with `File.stat`, `File.lstat`,
`File#lstat` and `IO#stat`, marked `io-stat` above.

For the `FileTest` predicates backed by `stat`, a trailing slash requires the
path to name a directory on POSIX-compatible platforms, and a trailing
backslash has the same effect on Windows. A regular file followed by either
applicable separator is reported as absent by `File.exist?` and as not a file
by `File.file?`.

## Encodings

mruby reads UTF-8 and binary only, so an encoding a mode names after its
`:` (`"r:UTF-8"`, `"rb:BOM|UTF-8"`, `"w:UTF-8:UTF-8"`), or the `encoding:` and
`external_encoding:` options give, is read for what mruby can do with it:
`BINARY` and `ASCII-8BIT` read binary strings, `BOM|` skips a UTF-8 byte
order mark at the start, and any other name reads as UTF-8. A named
encoding decides what a read answers, so `"rb:UTF-8"` reads UTF-8 strings.
`IO.read`, `IO.write`, `IO.readlines` and `File.foreach` hand these options
to the open.

`IO#set_encoding` changes what the reads of an open stream return.
`BINARY` and `ASCII-8BIT` make them return binary strings, and `UTF-8` and
`US-ASCII` make them return UTF-8 strings. `nil` names no encoding again. A
name that mruby does not read is ignored with a warning, as CRuby ignores a
name it does not know. mruby converts nothing on read, so the method ignores
the internal encoding and the keyword options. As in CRuby, the method does
not change the line ending translation of the descriptor (Windows), and
`BOM|` skips no byte order mark. Only an open does these.

`IO#external_encoding` returns `Encoding::BINARY` for a stream in binary
mode and `Encoding::UTF_8` for other streams. As in CRuby, it returns `nil`
for a stream that can be written and has no encoding named, such as
`$stdout`. `IO#internal_encoding` returns `nil`. Without mruby-encoding,
both methods return `nil`.

In CRuby, `IO#binmode?` and the external encoding are separate. In mruby,
binary mode is the encoding, so `IO#set_encoding("BINARY")` makes
`IO#binmode?` true, and `IO#set_encoding("UTF-8")` makes it false.

## Porting Note

If your (non Windows) platform does not support `getpwnam(3)` for some reason, define `MRB_IO_NO_PWNAM`.
See [mruby#5358](https://github.com/mruby/mruby/issues/5358).

## What the port declares

Whether a method exists is the port's to say, since the port is what a build
names and a `hal-io-<conf>` gem may stand in for the bundled ones. Each port
publishes an `io_hal_features.h` in its `include/`, which
`include/io_hal.h` reads before it declares anything. One macro there guards the prototype, the
port's implementation and the method definition, so a capability the port does
not declare has no method at all rather than one that fails, and
`respond_to?` answers false. A port that declares a capability it does not
implement fails to link.

| macro                          | methods                         | posix             | win |
| ------------------------------ | ------------------------------- | ----------------- | --- |
| `MRB_HAL_IO_HAS_SYMLINK`       | `File.symlink`, `File.readlink` | o                 |     |
| `MRB_HAL_IO_HAS_FLOCK`         | `File#flock`                    | o, not on Solaris | o   |
| `MRB_HAL_IO_HAS_STAT_FIFO`     | `FileTest.pipe?`                | o                 |     |
| `MRB_HAL_IO_HAS_STAT_SYMLINK`  | `FileTest.symlink?`             | o                 |     |
| `MRB_HAL_IO_HAS_STAT_SOCKET`   | `FileTest.socket?`              | o                 |     |
| `MRB_HAL_IO_HAS_STAT_INODE`    | `FileTest.identical?`           | o                 |     |
| `MRB_HAL_IO_HAS_OWNER`         | `FileTest.owned?`, `grpowned?`  | o                 |     |
| `MRB_HAL_IO_HAS_CHOWN`         | `File.chown`, `File#chown`      | o                 |     |
| `MRB_HAL_IO_HAS_SPAWN_PROCESS` | `IO.popen`                      | o, not on iOS     | o   |

`MRB_HAL_IO_HAS_OWNER` guards `mrb_hal_io_owner()`, which answers whether
the process owns a file by its user and by its group. `MRB_IO_ACCESS_REAL`
asks `mrb_hal_io_access()` by the real IDs rather than the effective ones,
for the `_real?` predicates; a port where the two are one ignores it. The
methods these two serve, and `FileTest.identical?`, are mruby-io-ftype's.
`MRB_IO_OWNER_SUPER` in its answer says the effective user is not bound by
permission bits (root), for `File::Stat#readable?` and the others of
mruby-io-stat; a port with no such user never sets it.

`MRB_HAL_IO_HAS_FCHMOD` guards `mrb_hal_io_fchmod()`. `File#chmod` is there
either way: a port without it, as win, changes the mode by the path the file was
opened with.

The `STAT` macros name no port function. They say which file kinds the
`st_mode` from `mrb_hal_io_stat()` can hold, and the predicate each guards
reads that kind through the `MRB_IO_S_IS*` macros of `io_hal.h`;
`MRB_HAL_IO_HAS_STAT_INODE` says that its `st_dev` and `st_ino` name a file.

`MRB_NO_IO_POPEN` is a build's veto: a configuration that defines it gets the
gem without `IO.popen` whatever the port could do, `io_hal.h` undefining
`MRB_HAL_IO_HAS_SPAWN_PROCESS` after the port has spoken. Either way `IO.popen`
raises `NotImplementedError` and `IO.respond_to?(:_popen)` answers false.

## License

Copyright (c) 2013 Internet Initiative Japan Inc.
Copyright (c) 2017 mruby developers

Permission is hereby granted, free of charge, to any person obtaining a
copy of this software and associated documentation files (the "Software"),
to deal in the Software without restriction, including without limitation
the rights to use, copy, modify, merge, publish, distribute, sublicense,
and/or sell copies of the Software, and to permit persons to whom the
Software is furnished to do so, subject to the following conditions:

The above copyright notice and this permission notice shall be included in
all copies or substantial portions of the Software.

THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER
DEALINGS IN THE SOFTWARE.
