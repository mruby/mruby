# mruby-stringio

`StringIO`, as CRuby's: a String read and written through IO's methods.

```ruby
io = StringIO.new
io.puts "Hello World"
io.string #=> "Hello World\n"

io = StringIO.new("one\ntwo\n")
io.gets   #=> "one\n"
io.read   #=> "two\n"
```

## Installation

Add the line below to your build configuration.

```ruby
  conf.gem core: 'mruby-stringio'
```

It is in no gembox: a build that wants it names it. `mruby-enumerator` comes
with it, for the enumerators `each_line`, `each_byte` and `each_char` answer
without a block, and `mruby-sprintf`, for `printf`. `mruby-io` is not needed; where it is absent this gem
defines `IO::SEEK_SET`, `IO::SEEK_CUR` and `IO::SEEK_END` for `seek`.

## Implemented methods

- `StringIO.new(string = "", mode = nil)` (modes as `File.open`'s: `r`, `w`, `a`, `+`, `b`, `t`, and an `:encoding` suffix, which a String has no use for), `StringIO.open(...) { |io| }`
- `string`, `string=`, `reopen`
- `read`, `read_nonblock`, `sysread`, `readbyte`, `readchar`, `readline`,
  `readlines`, `gets`, `getc`, `getbyte`, `ungetc`, `ungetbyte`
- `each_line` (also `each`), `each_byte`, `each_char`
- `write`, `write_nonblock`, `syswrite`, `<<`, `print`, `printf`, `puts`,
  `putc`
- `pos`, `pos=`, `tell`, `seek`, `rewind`, `eof?` (also `eof`), `lineno`,
  `lineno=`, `size` (also `length`), `truncate`
- `close`, `close_read`, `close_write`, `closed?`, `closed_read?`,
  `closed_write?`
- the IO surface a caller may touch: `binmode`, `set_encoding`,
  `external_encoding` (the String's, or what `set_encoding` was given, where
  `Encoding` exists), `internal_encoding` (nil), `fileno` (nil), `tty?` and
  `isatty` (false), `sync` (true), `sync=`, `fsync` (0), `flush`

A read answers binary Strings when the stream is in binary mode (`"rb"`,
`binmode`, `set_encoding("BINARY")`) or its String is binary, and `read` with
a length does unless it is given a buffer, which keeps its own encoding, as in
`IO#read`. A write leaves the encoding of the String
as it is.

## Origin

This gem began as [ksss/mruby-stringio](https://github.com/ksss/mruby-stringio)
by ksss, and is included here under its MIT license (see LICENSE) following
[#8032](https://github.com/mruby/mruby/issues/8032). The C part follows
CRuby's `ext/stringio/stringio.c`.
