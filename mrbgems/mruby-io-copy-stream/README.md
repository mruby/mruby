# mruby-io-copy-stream

`IO.copy_stream`, for a build that asks for it:

```ruby
conf.gem core: 'mruby-io-copy-stream'
```

```ruby
IO.copy_stream("from", "to")          #=> the number of bytes copied
IO.copy_stream("from", io, 100)       # 100 bytes at most
IO.copy_stream(file, io, 100, 2000)   # from offset 2000; file.pos stays
IO.copy_stream(io, "to", nil, 2000)   # from offset 2000 to the end
```

The source and the destination are each an IO, a path (a String or an object
with `to_path`), or any other object: a source that has `readpartial` or
`read`, a destination that has `write`. An offset needs an IO or a path as
the source.

The bytes go through a buffer of 16 KB; `sendfile(2)` and the like are not
used.
