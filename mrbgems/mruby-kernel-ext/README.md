# mruby-kernel-ext

This mrbgem extends the `Kernel` module in mruby with additional useful methods.

## Methods

### `fail(*args)`

Raises a `RuntimeError`. This is an alias for `raise`.

Example:

```ruby
fail "Something went wrong"
# Raises RuntimeError: Something went wrong
```

### `caller(start=1, length=nil) -> array | nil`

### `caller(range) -> array | nil`

Returns the current execution stack (backtrace).

- If `start` is provided, it indicates the number of frames to skip.
- If `length` is provided, it limits the number of frames returned.
- If a `range` is provided, it specifies the portion of the stack to return.

Returns `nil` if `start` is greater than or equal to the number of frames in the stack.

Example:

```ruby
def foo
  bar
end

def bar
  puts caller(0) # Show all frames starting from the current one
  puts caller(1) # Skip one frame
end

foo
```

### `caller_locations(start=1, length=nil) -> array | nil`

### `caller_locations(range) -> array | nil`

Returns the current execution stack as `Thread::Backtrace::Location`
objects, one for each string `caller` returns for the same arguments.

A location has `path` (and `absolute_path`, the same), `lineno`, `label`
(and `base_label`, the same: the method name, as `caller` gives it) and
`to_s`, which is the string `caller` returns for it. `path` is `"(unknown)"`
and `lineno` is `0` when the code has no debug information.

Example:

```ruby
def foo
  loc = caller_locations(0, 1)[0]
  puts "#{loc.path}:#{loc.lineno} #{loc.label}"
end

foo
```

### `Thread.each_caller_location(start=1, length=nil) { |loc| ... } -> nil`

### `Thread.each_caller_location(range) { |loc| ... } -> nil`

Yields the locations `caller_locations` returns for the same arguments, one
at a time, making each as it is yielded, so a block that finds what it
looks for can `break` or `return` without the rest being made. Raises
`LocalJumpError` without a block.

Example:

```ruby
def outside_caller
  Thread.each_caller_location { |loc| return loc if loc.path != __FILE__ }
  nil
end
```

### `Exception#backtrace_locations -> array | nil`

Returns the backtrace of a raised exception as `Thread::Backtrace::Location`
objects. Returns `nil` before the exception is raised, and once its
backtrace has been replaced with strings by `set_backtrace`.

### `Exception#set_backtrace(array) -> array`

### `Exception#set_backtrace(nil) -> nil`

Sets the backtrace to an array of `Thread::Backtrace::Location` objects, as
`caller_locations` returns, besides an array of strings. The same goes for the
third argument of `raise`. An array that mixes the two raises `TypeError`.

### `__method__ -> symbol | nil`

Returns the name of the current method as a `Symbol`. If called outside of a method, it returns `nil`.

Example:

```ruby
class MyClass
  def my_method
    puts __method__
  end
end

MyClass.new.my_method
# Output: :my_method
```

### `__callee__ -> symbol | nil`

Returns the called name of the current method as a `Symbol`. If called outside of a method, it returns `nil`. This can be different from `__method__` when using aliases.

Example:

```ruby
class MyClass
  def original_method
    puts __callee__
  end

  alias aliased_method original_method
end

obj = MyClass.new
obj.original_method # Output: :original_method
obj.aliased_method  # Output: :aliased_method
```

### `Integer(arg, base=0) -> integer`

Converts `arg` to an `Integer`.

- Numeric types are converted directly (floating-point numbers are truncated).
- If `arg` is a `String`, `base` (0, or between 2 and 36) is used as the base for conversion.
  - If `base` is omitted or zero, radix indicators (`0`, `0b`, `0x`) in the string are honored.
- Strings must strictly conform to numeric representation, unlike `String#to_i`.
- Passing `nil` raises a `TypeError`.

Examples:

```ruby
Integer(123.999)    #=> 123
Integer("0x1a")     #=> 26
Integer("0930", 10) #=> 930
Integer("111", 2)   #=> 7
# Integer(nil)        #=> TypeError
# Integer("invalid")  #=> ArgumentError
```

### `Float(arg) -> float`

Converts `arg` to a `Float`.

- Numeric types are converted directly.
- Other types are converted using `arg.to_f`.
- Passing `nil` raises a `TypeError`.

Examples:

```ruby
Float(1)           #=> 1.0
Float(123.456)     #=> 123.456
Float("123.456")   #=> 123.456
# Float(nil)         #=> TypeError
# Float("invalid")   #=> ArgumentError
```

### `String(arg) -> string`

Converts `arg` to a `String` using its `to_s` method.

Examples:

```ruby
String(self)        #=> "main"
String(self.class)  #=> "Object"
String(123456)      #=> "123456"
String(:symbol)     #=> "symbol"
```

### `Array(arg) -> array`

Converts `arg` to an `Array`.

- If `arg` responds to `to_ary`, it calls `to_ary` to convert.
- If not, or if that gives `nil`, it does the same with `to_a`.
- Otherwise, it returns a new array containing `arg` as its single element.

A `TypeError` is raised if either method gives anything else.

Examples:

```ruby
Array(1..5)          #=> [1, 2, 3, 4, 5]
Array([1, 2, 3])     #=> [1, 2, 3]
Array("hello")       #=> ["hello"] # If String does not have to_a
Array({ a: 1, b: 2 }) #=> [[:a, 1], [:b, 2]] # If Hash has to_a
```

### `Hash(arg) -> hash`

Converts `arg` to a `Hash`.

- If `arg` is already a `Hash`, it is returned.
- If `arg` is `nil` or an empty `Array`, an empty `Hash` is returned.
- Otherwise, it raises a `TypeError`.

Examples:

```ruby
Hash({ key: :value }) #=> { key: :value }
Hash(nil)             #=> {}
Hash([])              #=> {}
# Hash([1, 2, 3])       #=> TypeError
```
