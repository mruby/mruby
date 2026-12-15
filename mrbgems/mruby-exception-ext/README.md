# mruby-exception-ext

`Exception#detailed_message` and `Exception#full_message`, as CRuby's: the
message of an exception the way the interpreter prints an uncaught one.
Also `FrozenError#receiver`.

```ruby
e = ArgumentError.new("bad\nsecond line")
e.detailed_message                  # => "bad (ArgumentError)\nsecond line"
e.detailed_message(highlight: true) # the same in bold, the class name underlined

def m; raise "boom"; end
begin; m; rescue => e; end
e.full_message(highlight: false)
# => "-e:1:in m: boom (RuntimeError)\n\tfrom -e:2\n"
e.full_message(highlight: false, order: :bottom)
# => "Traceback (most recent call last):\n\t1: from -e:2\n-e:1:in m: boom (RuntimeError)\n"
```

`detailed_message(highlight: false, **)` puts the class name after the first
line of `message`. An empty message is "unhandled exception" for a
`RuntimeError` and the class name for any other class, and an anonymous
class adds no name. A subclass can override it; `full_message` calls it.
Other keywords pass through, for a subclass that takes them.

`full_message(highlight: false, order: :top)` is the first frame of the
backtrace with the detailed message, then a `\tfrom` line per frame;
`order: :bottom` lists the frames in reverse under a "Traceback" line and
puts the message last.

## FrozenError#receiver

`FrozenError#receiver` returns the frozen object the error was raised for,
and `FrozenError.new(message, receiver: obj)` makes an error that has one.
The core records the object on every `FrozenError` it raises; this gem adds
the reader and the keyword.

```ruby
begin
  "a".freeze << "b"
rescue FrozenError => e
  e.receiver   # => "a"
end
```

## Differences from CRuby

- `highlight` defaults to false. CRuby's `full_message` defaults to whether
  stderr is a terminal.
- An exception with no backtrace gives the message alone. CRuby puts the
  location of the `full_message` call before it.
- The frames are mruby's backtrace lines (`file:line:in method`).
- The highlighted message of an anonymous class closes its escape
  (`"\e[1mx\e[m"`); CRuby leaves it open.
