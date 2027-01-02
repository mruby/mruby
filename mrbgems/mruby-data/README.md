# mruby-data

The `mruby-data` mrbgem provides a way to define simple classes in mruby that act as data structures, similar to Ruby's `Struct` class. It allows you to bundle a number of attributes together and access them using accessor methods.

## Purpose

`mruby-data` is useful when you need to create lightweight objects that primarily serve to hold and provide access to a set of data attributes without the need to write a full class definition manually.

## Functionality

### Defining a Data Class

You can define a new data class using the `Data.define` class method. It accepts one or more symbols as arguments, which will become the attribute names for the instances of the generated class.

```ruby
# Defines a new class 'Point' with attributes :x and :y
Point = Data.define(:x, :y)

# Defines a new class 'Customer' with attributes :name, :address, and :zip
Customer = Data.define(:name, :address, :zip)
```

### Creating Instances

Once a data class is defined, you can create instances of it using the `new` method, providing values for each attribute in the order they were defined.

```ruby
# Create an instance of Point
point1 = Point.new(10, 20)

# Create an instance of Customer
customer1 = Customer.new("John Doe", "123 Main St", 12345)
```

Alternatively, you can pass keyword arguments (available if mruby is compiled with `MRB_KW_ARGS`):

```ruby
customer2 = Customer.new(name: "Jane Doe", address: "456 Oak Ave", zip: 67890)
```

A string names an attribute too, so a hash with string keys can be passed with `**`.

### Accessing Attributes

Instances of data classes have accessor methods for each defined attribute.

```ruby
puts point1.x      # Output: 10
puts point1.y      # Output: 20

puts customer1.name  # Output: "John Doe"
```

### Instance Methods

Instances of classes created by `Data.define` have several useful methods:

- **`members`**: Returns an array of symbols representing the names of the attributes.

  ```ruby
  p customer1.members  # Output: [:name, :address, :zip]
  ```

- **`== (other)`**: Returns `true` if `other` is an instance of the same data class and all attribute values are equal.

  ```ruby
  point2 = Point.new(10, 20)
  point3 = Point.new(0, 0)

  puts point1 == point2  # Output: true
  puts point1 == point3  # Output: false
  ```

- **`eql?(other)`**: Similar to `==`, checks if `other` is an instance of the same data class and all attribute values are `eql?`.

- **`hash`**: Returns an integer that is the same for two instances that are `eql?`, so that equal instances are the same key in a `Hash`.

- **`to_h`**: Converts the data instance into a hash where keys are the attribute symbols and values are their corresponding values.

  ```ruby
  p customer1.to_h
  # Output: {:name=>"John Doe", :address=>"123 Main St", :zip=>12345}
  ```

- **`deconstruct`**: Returns the values as an array, in member order. Called by the array patterns of `case/in`.

  ```ruby
  p customer1.deconstruct
  # Output: ["John Doe", "123 Main St", 12345]
  ```

- **`deconstruct_keys(keys)`**: Returns a hash of the members `keys` names, or of every member when `keys` is `nil`. A member is named by a symbol or a string; any other key raises `TypeError`. Called by the hash patterns of `case/in`.

  ```ruby
  p customer1.deconstruct_keys([:name])
  # Output: {name: "John Doe"}

  case customer1
  in {name: String => name, zip: Integer}
    p name  # Output: "John Doe"
  end
  ```

- **`with`**: Takes keyword arguments and returns a new instance with the members they name replaced; the remaining members keep their current values. With no arguments, returns the receiver itself.

  ```ruby
  point1 = Point.new(1, 2)
  p point1.with(y: 20)  # Output: #<data Point x=1, y=20>
  p point1              # Output: #<data Point x=1, y=2> (unchanged)
  ```

- **`to_s` / `inspect`**: Returns a string representation of the data instance.

  ```ruby
  puts customer1 # Output: #<data Customer name="John Doe", address="123 Main St", zip=12345>
  p customer1    # Output: #<data Customer name="John Doe", address="123 Main St", zip=12345>
  ```

## Custom Initialization

You can override `initialize` to validate or normalize attributes. As in CRuby,
it receives the members as keyword arguments and should pass them to `super`.
`new` accepts the same positional or keyword arguments and routes them to your
`initialize`. `with` calls it too, with the current values and the ones given.

```ruby
Measure = Data.define(:amount, :unit) do
  def initialize(amount:, unit: "USD")
    super(amount: amount, unit: unit.to_s)
  end
end

Measure.new(amount: 5)            #=> #<data Measure amount=5, unit="USD">
Measure.new(5, :EUR)              #=> #<data Measure amount=5, unit="EUR">
Measure.new(5).with(unit: :EUR)   #=> #<data Measure amount=5, unit="EUR">
```

## Freezing

By default, instances of data classes are frozen after initialization, meaning their attributes cannot be modified after creation.

```ruby
point = Point.new(1, 2)
# The following would raise an error as the object is frozen:
# point.x = 100
```

## Example Usage

```ruby
# Define a class for 2D vectors
Vector2D = Data.define(:x, :y)

# Create some vector instances
v1 = Vector2D.new(3, 4)
v2 = Vector2D.new(1, 5)

# Access attributes
puts "Vector v1: (#{v1.x}, #{v1.y})"
puts "Vector v2: (#{v2.x}, #{v2.y})"

# Use instance methods
puts "v1 members: #{v1.members}"
puts "v1 as hash: #{v1.to_h}"

# Comparison
v3 = Vector2D.new(3, 4)
puts "v1 == v2: #{v1 == v2}" # false
puts "v1 == v3: #{v1 == v3}" # true
```

This mrbgem simplifies the creation of simple value objects in mruby.

```

```
