# mruby-range-ext

This gem extends the functionality of Ruby's `Range` class in mruby. It provides several new methods to make working with ranges more convenient and powerful.

## Methods

### `first` / `first(n)`

Returns the first object in the range, or an array of the first `n` elements.

**Example:**

```ruby
(10..20).first     #=> 10
(10..20).first(3)  #=> [10, 11, 12]
```

### `last` / `last(n)`

Returns the last object in the range, or an array of the last `n` elements. Note that with no arguments `last` will return the object that defines the end of the range even if `exclude_end?` is true.

**Example:**

```ruby
(10..20).last      #=> 20
(10...20).last     #=> 20
(10..20).last(3)   #=> [18, 19, 20]
(10...20).last(3)  #=> [17, 18, 19]
```

### `max`

Returns the maximum value in the range. Returns `nil` if the range is empty or excludes its end and the end is not an Integer. For non-numeric ranges or when a block is given, it delegates to `Enumerable#max`.

**Example:**

```ruby
(10..20).max      #=> 20
(10...20).max     #=> 19
('a'..'z').max    #=> "z"
```

### `min`

Returns the minimum value in the range. For non-numeric ranges or when a block is given, it delegates to `Enumerable#min`.

**Example:**

```ruby
(10..20).min      #=> 10
('a'..'z').min    #=> "a"
```

### `bsearch`

Finds a value in a range of numbers by binary search. The block returns `true` or `false` to find the least value it is `true` for, or a number to find any value it returns 0 for: positive for the values below, negative for those above. Returns `nil` if there is no such value. With no block, it returns an Enumerator (this needs `mruby-enumerator`). If either end is a Float, the values are Floats.

**Example:**

```ruby
(0..100).bsearch { |x| x * x >= 50 }    #=> 8
(0..).bsearch { |x| x * x >= 5000 }     #=> 71
(0..100).bsearch { |x| 42 <=> x }       #=> 42
(0.0..10.0).bsearch { |x| x * x >= 2 }  #=> 1.4142135623730951
```

### `overlap?(other_range)`

Returns `true` if `self` and `other_range` have at least one element in common.

**Example:**

```ruby
(1..5).overlap?(4..6) #=> true
(1..5).overlap?(7..9) #=> false
```

### `cover?(obj_or_range)`

Returns `true` if the given object or all elements of the given range are within `self`.

**Example:**

```ruby
("a".."z").cover?("c")    #=> true
("a".."z").cover?("5")    #=> false
("a".."z").cover?("cc")   #=> true # Note: This behavior might be surprising for strings.
(1..5).cover?(2..4)      #=> true
(1..5).cover?(2..7)      #=> false
```

### `size`

Returns the number of elements in the range. Both the begin and the end of the Range must be Numeric, otherwise `nil` is returned. For endless ranges with an Integer beginning, it returns `Infinity`.

**Example:**

```ruby
(10..20).size    #=> 11
('a'..'z').size  #=> nil
(1..).size       #=> Infinity
```

### `step(n = 1)` / `% n`

Iterates over the range and adds `n` to each element to get the next one. With no block, it returns an Enumerator (this needs `mruby-enumerator`).

- A negative `n` steps down a numeric range.
- A range that has a Float takes each element as `begin + i * n`, so that errors do not add up.
- A range of strings or symbols with an Integer `n` takes every `n`th element of `each`.

**Example:**

```ruby
(1..10).step(3).to_a        #=> [1, 4, 7, 10]
(1.0...2.0).step(0.5).to_a  #=> [1.0, 1.5]
(10..1).step(-3).to_a       #=> [10, 7, 4, 1]
("a".."e").step(2).to_a     #=> ["a", "c", "e"]
((1..10) % 3).to_a          #=> [1, 4, 7, 10]
```

## License

This gem is released under the MIT License.
