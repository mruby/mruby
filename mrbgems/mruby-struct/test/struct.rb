##
# Struct ISO Test

assert('Struct', '15.2.18') do
  assert_equal Class, Struct.class
end

assert('Struct.new', '15.2.18.3.1') do
  c = Struct.new(:m1, :m2)
  assert_equal Struct, c.superclass
  assert_equal [:m1, :m2], c.members
end

assert('Struct.new with no arguments', '15.2.18.3.1') do
  c = Struct.new
  assert_equal Struct, c.superclass
  assert_equal [], c.members
  o = c.new
  assert_equal [], o.members
  assert_equal 0, o.size
end

assert('Struct#==', '15.2.18.4.1') do
  c = Struct.new(:m1, :m2)
  cc1 = c.new(1,2)
  cc2 = c.new(1,2)
  assert_true cc1 == cc2

  Struct.new(:m1, :m2) { def foo; end }
  assert_raise(NoMethodError) { Struct.new(:m1).new.foo }
end

assert('Struct#== and #eql? with a member that replaces the storage') do
  # A member's #== runs while both structs are being compared, and
  # initialize_copy() there moves the member storage out from under the walk.
  probe = Class.new do
    attr_accessor :victim, :donor
    def ==(_); @victim.replace_from(@donor); true; end
    alias eql? ==
  end
  k = Struct.new(*(0...24).map { |i| "m#{i}".to_sym }) do
    def replace_from(other); initialize_copy(other); end
  end
  donor = k.new(*(0...24).map { |i| 10_000 + i })

  [:==, :eql?].each do |op|
    p1 = probe.new
    left = k.new(p1, *(1...24).to_a)
    right = k.new(Object.new, *(1...24).to_a)
    p1.victim = left
    p1.donor = donor
    assert_false left.__send__(op, right)

    # and with the right operand replaced instead
    p2 = probe.new
    l2 = k.new(p2, *(1...24).to_a)
    r2 = k.new(Object.new, *(1...24).to_a)
    p2.victim = r2
    p2.donor = donor
    assert_false l2.__send__(op, r2)
  end
end

assert('Struct#hash') do
  c = Struct.new(:m1, :m2)
  assert_equal c.new(1, "a").hash, c.new(1, "a").hash
  assert_not_equal c.new(1, 2).hash, c.new(2, 1).hash
  assert_not_equal c.new(1, 2).hash, Struct.new(:m1, :m2).new(1, 2).hash

  points = {}
  20.times { |i| points[c.new(i, i)] = i }
  assert_equal 7, points[c.new(7, 7)]
  assert_nil points[c.new(7, 8)]

  s = c.new(1)
  s.m2 = s
  assert_true s.hash.is_a?(Integer)
end

assert('Struct#== and #eql? with recursive members') do
  c = Struct.new(:m0, :m1, :m2, :m3)
  a = c.new
  b = c.new
  d = c.new
  a.initialize(a, 2, 3, 4)
  b.initialize(b, 2, 3, 4)
  d.initialize(d, 9, 3, 4)
  [:==, :eql?].each do |op|
    assert_true a.__send__(op, a)
    assert_true a.__send__(op, b)
    assert_false a.__send__(op, d)
  end
end

assert('Struct#[]', '15.2.18.4.2') do
  c = Struct.new(:m1, :m2)
  cc = c.new(1,2)
  assert_equal 1, cc[:m1]
  assert_equal 2, cc["m2"]
  assert_equal 1, cc[0]
  assert_equal 2, cc[-1]
  assert_raise(TypeError) { cc[[]] }
  assert_raise(IndexError) { cc[2] }
  assert_raise(NameError) { cc['tama'] }
end

assert('Struct#[]=', '15.2.18.4.3') do
  c = Struct.new(:m1, :m2)
  cc = c.new(1,2)
  cc[:m1] = 3
  assert_equal 3, cc[:m1]
  cc["m2"] = 3
  assert_equal 3, cc["m2"]
  cc[0] = 4
  assert_equal 4, cc[0]
  cc[-1] = 5
  assert_equal 5, cc[-1]
  assert_raise(TypeError) { cc[[]] = 3 }
  assert_raise(IndexError) { cc[2] = 7 }
  assert_raise(NameError) { cc['pochi'] = 8 }
end

assert('Struct#each', '15.2.18.4.4') do
  c = Struct.new(:m1, :m2)
  cc = c.new(1,2)
  a = []
  cc.each{|x|
    a << x
  }
  assert_equal [1, 2], a
end

assert('Struct#each_pair', '15.2.18.4.5') do
  c = Struct.new(:m1, :m2)
  cc = c.new(1,2)
  a = []
  cc.each_pair{|k,v|
    a << [k,v]
  }
  assert_equal [[:m1, 1], [:m2, 2]], a
end

assert('Struct#each_pair passes the name and the value as one array') do
  s = Struct.new(:a, :b).new(1, 2)
  one = []
  s.each_pair { |pair| one << pair }
  assert_equal [[:a, 1], [:b, 2]], one
  two = []
  s.each_pair { |k, v| two << v << k }
  assert_equal [1, :a, 2, :b], two
  rest = []
  s.each_pair { |*args| rest << args }
  assert_equal [[[:a, 1]], [[:b, 2]]], rest
end

assert('Struct#members', '15.2.18.4.6') do
  c = Struct.new(:m1, :m2)
  assert_equal [:m1, :m2], c.new(1,2).members
end

assert('Struct#select', '15.2.18.4.7') do
  c = Struct.new(:m1, :m2)
  assert_equal([2]) { c.new(1,2).select{|v| v % 2 == 0} }
end

assert('large struct') do
  c = Struct.new(:m1, :m2, :m3, :m4, :m5, :m6, :m7, :m8, :m9, :m10, :m11, :m12, :m13)
  cc = c.new(1,2,3,4,5,6,7,8,9,10,11,12,13)
  assert_equal 1, cc.m1
  assert_equal 2, cc.m2
  assert_equal 3, cc.m3
  assert_equal 4, cc.m4
  assert_equal 5, cc.m5
  assert_equal 6, cc.m6
  assert_equal 7, cc.m7
  assert_equal 8, cc.m8
  assert_equal 9, cc.m9
  assert_equal 10, cc.m10
  assert_equal 13, cc.m13

  cc.m13 = 'test'
  assert_equal 'test', cc.m13

  assert_raise(NoMethodError) { cc.m14 }
end

assert('wrong struct arg count') do
  c = Struct.new(:m1)
  assert_raise ArgumentError do
    cc = c.new(1,2,3)
  end
end

assert('struct dup') do
  c = Struct.new(:m1, :m2, :m3, :m4, :m5)
  cc = c.new(1,2,3,4,5)
  assert_nothing_raised {
    assert_equal(cc, cc.dup)
  }
end

assert('struct inspect') do
  c = Struct.new(:m1, :m2, :m3, :m4, :m5, :recur)
  cc = c.new(1,2,3,4,5,nil)
  cc.recur = cc
  assert_equal "#<struct m1=1, m2=2, m3=3, m4=4, m5=5, recur=#<struct ...>>", cc.inspect
end

assert('Struct#length, Struct#size') do
  s = Struct.new(:f1, :f2).new(0, 1)
  assert_equal 2, s.size
  assert_equal 2, s.length
end

assert('Struct#to_a, Struct#values') do
  s = Struct.new(:mem1, :mem2).new('a', 'b')
  assert_equal ['a', 'b'], s.to_a
  assert_equal ['a', 'b'], s.values
end

assert('Struct#to_h') do
  s = Struct.new(:white, :red, :green).new('ruuko', 'yuzuki', 'hitoe')
  assert_equal({:white => 'ruuko', :red => 'yuzuki', :green => 'hitoe'}) { s.to_h }
end

assert('Struct#to_h with a block') do
  s = Struct.new(:white, :red).new('ruuko', 'yuzuki')
  assert_equal({'white' => 'ruuko', 'red' => 'yuzuki'}, s.to_h { |k, v| [k.to_s, v] })
  assert_equal({:white => 'ruuko', :red => 'yuzuki'}, s.to_h(&->(k, v) { [k, v] }))
  assert_equal :stopped, s.to_h { |k, v| break :stopped }
  assert_raise(TypeError)     { s.to_h { |k, v| k } }
  assert_raise(ArgumentError) { s.to_h { |k, v| [k, v, 1] } }
end

assert('Struct#values_at') do
  a = Struct.new(:blue, :purple).new('aki', 'io')
  assert_equal ['aki'], a.values_at(0)
  assert_equal ['io', 'aki'], a.values_at(1, 0)
  assert_raise(IndexError) { a.values_at 2 }
end

assert("Struct#dig") do
  a = Struct.new(:blue, :purple).new('aki', Struct.new(:red).new(1))
  assert_equal 'aki', a.dig(:blue)
  assert_equal 1, a.dig(:purple, :red)
  assert_equal 1, a.dig(1, 0)
  assert_equal 'aki', a.dig('blue')
  assert_equal 1, a.dig(-1, -1)
end

assert("Struct#dig with what names no member") do
  a = Struct.new(:blue, :purple).new('aki', Struct.new(:red).new(1))
  [:green, 'green', 'no such symbol yet', 2, -3].each do |key|
    assert_nil a.dig(key)
    assert_nil a.dig(key, 0)
    assert_nil a.dig(:purple, key)
  end
  assert_raise(TypeError) { a.dig(nil) }
  assert_raise(ArgumentError) { a.dig }
  assert_raise(TypeError) { a.dig(:blue, 0) }

  missing = Class.new do
    def respond_to_missing?(name, priv) = name == :dig
    def method_missing(name, *args) = args
  end
  assert_equal [0], Struct.new(:a).new(missing.new).dig(:a, 0)

  basic = Class.new(BasicObject) do
    def method_missing(name, *args) = name == :dig ? args : super
  end
  assert_equal [0], Struct.new(:a).new(basic.new).dig(:a, 0)

  proxy = Class.new do
    def method_missing(name, *args) = name == :dig ? args : super
  end
  assert_equal [0], Struct.new(:a).new(proxy.new).dig(:a, 0)
  other = Class.new do
    def method_missing(name, *args) = super
  end
  assert_raise(TypeError) { Struct.new(:a).new(other.new).dig(:a, 0) }
end

# TODO: suppress redefining Struct warning during test
# assert("Struct.new removes existing constant") do
#   begin
#     assert_not_equal Struct.new("Test", :a), Struct.new("Test", :a, :b)
#   ensure
#     Struct.remove_const :Test
#   end
# end

assert("Struct#initialize_copy requires struct to be the same type") do
  begin
    Struct.new("Test", :a)
    a = Struct::Test.new("a")
    Struct.__send__(:remove_const,:Test)
    Struct.new("Test", :a, :b)
    assert_raise(TypeError) do
      a.__send__(:initialize_copy, Struct::Test.new("a", "b"))
    end
  ensure
    Struct.__send__(:remove_const,:Test)
  end
end

assert("Struct.new does not allow array") do
  assert_raise(TypeError) do
    Struct.new("Test", [:a])
  end
end

assert("Struct.new does not allow invalid class name") do
  assert_raise(NameError) { Struct.new("Test-", :a) }
end

assert("Struct.new generates subclass of Struct") do
  begin
    original_struct = Struct
    Struct = String
    assert_equal original_struct, original_struct.new(:foo).superclass
  ensure
    Struct = original_struct
  end
end

assert 'Struct#freeze' do
  c = Struct.new(:m)

  o = c.new
  o.m = :test
  assert_equal :test, o.m

  o.freeze
  assert_raise(FrozenError) { o.m = :modify }
  assert_raise(FrozenError) { o[:m] = :modify }
  assert_equal :test, o.m
end

assert 'method visibility with Struct' do
  c = Struct.new(:r, :g, :b) do
    def good!
      "GOOD!"
    end

    private
    def bad!
      "BAD!"
    end
  end

  assert_equal "GOOD!" do
    c.new.good!
  end

  assert_raise NoMethodError do
    c.new.bad!
  end
end

assert "Struct initialize with keyword arguments" do
  c = Struct.new(:foo, :bar)

  o = c.new(foo: 1, bar: 2)
  assert_equal 1, o.foo
  assert_equal 2, o.bar

  o2 = c.new(bar: 1, foo: 2)
  assert_equal 2, o2.foo
  assert_equal 1, o2.bar

  o3 = c.new(foo: :test)
  assert_equal :test, o3.foo
  assert_equal nil, o3.bar

  o4 = c.new
  assert_equal nil, o4.foo
  assert_equal nil, o4.bar

  assert_raise_with_message_pattern(ArgumentError, "unknown keywords: roo, baq") do
    c.new(foo: 1, roo: nil, baq: :test)
  end
end

assert "Struct initialize takes a positional hash as a plain value" do
  c = Struct.new(:foo, :bar)

  o = c.new({foo: 1, bar: 2})
  assert_equal({foo: 1, bar: 2}, o.foo)
  assert_nil o.bar

  o2 = c.new({baz: 1})
  assert_equal({baz: 1}, o2.foo)

  o3 = c.new(1, bar: 2)
  assert_equal 1, o3.foo
  assert_equal({bar: 2}, o3.bar)

  h = {foo: 1}
  o4 = c.new(**h)
  assert_equal 1, o4.foo

  o5 = c[{foo: 1}]
  assert_equal({foo: 1}, o5.foo)
  assert_equal 1, c[foo: 1].foo
end

assert "Struct.new dispatches an overridden initialize" do
  c = Struct.new(:foo)
  sub = Class.new(c) do
    def initialize(x)
      super(x * 2)
    end
  end
  assert_equal 2, sub.new(1).foo

  kw = Class.new(c) do
    def initialize(**h)
      super(**h)
    end
  end
  assert_equal 3, kw.new(foo: 3).foo
end

assert "StructClass.[] dispatches an overridden initialize" do
  c = Class.new(Struct.new(:foo)) do
    def initialize(x)
      super(x * 2)
    end
  end
  assert_equal 4, c[2].foo

  kw = Class.new(Struct.new(:foo)) do
    def initialize(foo: 0)
      super(foo: foo + 1)
    end
  end
  assert_equal 8, kw[foo: 7].foo
end

assert "Struct.new forwards a block to an overridden initialize" do
  c = Class.new(Struct.new(:foo)) do
    def initialize(&blk)
      super(blk.call)
    end
  end
  assert_equal 42, c.new { 42 }.foo
end

assert "Struct.new passes a positional hash to an overridden initialize as one value" do
  c = Class.new(Struct.new(:foo)) do
    def initialize(h)
      super(h)
    end
  end
  assert_equal({a: 1}, c.new({a: 1}).foo)
end

assert "Struct.new with a splatted empty hash makes a blank struct" do
  c = Struct.new(:foo)
  assert_nil c.new(**{}).foo

  o = Class.new(c) do
    def initialize(*a)
      super(a.size)
    end
  end
  assert_equal 0, o.new(**{}).foo
end

assert "Struct.new keeps the direct path on a class whose subclass overrides initialize" do
  c = Struct.new(:foo)
  plain = Class.new(c)
  assert_equal 1, plain.new(1).foo
  doubled = Class.new(plain) do
    def initialize(x)
      super(x * 2)
    end
  end
  assert_equal 2, doubled.new(1).foo
  assert_equal 1, plain.new(1).foo
end

assert "overridden initialize forwards keywords through super under keyword_init" do
  c = Struct.new(:foo, :bar, keyword_init: true)
  sub = Class.new(c) do
    def initialize(**h)
      super(foo: h[:foo], bar: 2)
    end
  end
  s = sub.new(foo: 1)
  assert_equal 1, s.foo
  assert_equal 2, s.bar
end

assert "Struct initialize when :keyword_init is true" do
  c = Struct.new(:foo, :bar, keyword_init: true)

  o = c.new(foo: 1, bar: 2)
  assert_equal 1, o.foo
  assert_equal 2, o.bar

  o2 = c.new
  assert_equal nil, o2.foo
  assert_equal nil, o2.bar

  assert_raise_with_message(ArgumentError, "wrong number of arguments (given 2, expected 0)") do
    c.new(1, 2)
  end

  assert_raise_with_message(ArgumentError, "wrong number of arguments (given 1, expected 0)") do
    c.new(1)
  end

  assert_raise_with_message(ArgumentError, "wrong number of arguments (given 2, expected 0)") do
    c.new({foo: 1}, {bar: 2})
  end
end

assert "Struct initialize when :keyword_init is false" do
  c = Struct.new(:foo, :bar, keyword_init: false)

  o = c.new(1, 2)
  assert_equal 1, o.foo
  assert_equal 2, o.bar

  o2 = c.new(foo: 1, bar: 2)
  assert_equal({foo: 1, bar: 2}, o2.foo)
  assert_equal nil, o2.bar

  o3 = c.new
  assert_equal nil, o3.foo
  assert_equal nil, o3.bar
end

assert "Struct initialize when :keyword_init is non-boolean value (treat as true)" do
  c = Struct.new(:foo, :bar, keyword_init: 12)

  o = c.new(foo: 1, bar: 2)
  assert_equal 1, o.foo
  assert_equal 2, o.bar

  assert_raise_with_message(ArgumentError, "wrong number of arguments (given 2, expected 0)") do
    c.new(1, 2)
  end
end

assert "Struct.keyword_init?" do
  assert_true Struct.new(:foo, keyword_init: true).keyword_init?
  assert_false Struct.new(:foo, keyword_init: false).keyword_init?
  assert_nil Struct.new(:foo).keyword_init?
  assert_nil Struct.new(:foo, keyword_init: nil).keyword_init?
  assert_true Struct.new(:foo, keyword_init: 12).keyword_init?
  assert_false Struct.respond_to?(:keyword_init?)
  assert_false Struct.new(:foo).new(1).respond_to?(:keyword_init?)
end

assert "Struct subclass inherits :keyword_init" do
  c = Struct.new(:foo, :bar, keyword_init: true)
  sub = Class.new(c)

  assert_true sub.keyword_init?

  o = sub.new(foo: 1, bar: 2)
  assert_equal 1, o.foo
  assert_equal 2, o.bar

  assert_raise_with_message(ArgumentError, "wrong number of arguments (given 2, expected 0)") do
    sub.new(1, 2)
  end

  fsub = Class.new(Struct.new(:foo, keyword_init: false))
  assert_false fsub.keyword_init?
  assert_equal({foo: 1}, fsub.new(foo: 1).foo)

  assert_nil Class.new(Struct.new(:foo)).keyword_init?
end

assert "Struct#deconstruct" do
  c = Struct.new(:a, :b, :c)
  s = c.new(1, 2, 3)

  assert_equal [1, 2, 3], s.deconstruct
  assert_equal s.to_a, s.deconstruct

  # the answer is a fresh array; writing to it leaves the struct alone
  d = s.deconstruct
  d[0] = 9
  assert_equal 1, s.a

  assert_equal [nil, nil, nil], c.new.deconstruct
end

assert "Struct#deconstruct_keys" do
  c = Struct.new(:a, :b, :c)
  s = c.new(1, 2, 3)

  assert_equal({a: 1, b: 2, c: 3}, s.deconstruct_keys(nil))
  assert_equal s.to_h, s.deconstruct_keys(nil)
  assert_equal({}, s.deconstruct_keys([]))
  assert_equal({a: 1}, s.deconstruct_keys([:a]))
  assert_equal({c: 3, a: 1}, s.deconstruct_keys([:c, :a]))

  # a member can also be named by a string or by its position
  assert_equal({"a" => 1}, s.deconstruct_keys(["a"]))
  assert_equal({0 => 1, -1 => 3}, s.deconstruct_keys([0, -1]))

  # the hash ends at the first key naming no member
  assert_equal({a: 1}, s.deconstruct_keys([:a, :zz, :b]))
  assert_equal({}, s.deconstruct_keys([:zz]))
  assert_equal({}, s.deconstruct_keys(["zz"]))
  assert_equal({}, s.deconstruct_keys([3]))
  assert_equal({}, s.deconstruct_keys([-4]))

  # more keys than members: no pattern over them can match
  assert_equal({}, s.deconstruct_keys([:a, :b, :c, :a]))

  assert_raise(TypeError) { s.deconstruct_keys({a: 1}) }
  assert_raise_with_message(TypeError, "wrong argument type Symbol (expected Array or nil)") do
    s.deconstruct_keys(:a)
  end

  # a key of no member-naming type is refused, as Struct#[] refuses it
  assert_raise(TypeError) { s.deconstruct_keys([[]]) }
end

assert "Struct in a pattern" do
  c = Struct.new(:a, :b)
  s = c.new(1, 2)

  matched = case s
            in [1, x] then x
            end
  assert_equal 2, matched

  matched = case s
            in {b: 2, a: x} then x
            end
  assert_equal 1, matched

  matched = case s
            in {zz: 1} then :no
            in {a: 1} then :yes
            end
  assert_equal :yes, matched

  assert_equal :none, (case s
                       in [1] then :one
                       in {a: 2} then :two
                       else :none
                       end)
end

assert('Struct keeps its members out of reach of ObjectSpace') do
  # Struct#inspect walks the class's members while each value's inspect runs
  # Ruby, which could find them through ObjectSpace, replace them with a
  # longer array and run GC, leaving the walk reading the freed buffer.
  skip unless Object.const_defined?(:ObjectSpace)
  st = Struct.new(:m0, :m1, :m2, :m3, :m4, :m5, :m6, :m7)
  evil = Class.new do
    def inspect
      ObjectSpace.each_object(Array) do |a|
        a.replace(Array.new(40) { :zz }) if a.size == 8 && a[0] == :m0 && a[7] == :m7
      end
      GC.start
      "e"
    end
  end
  s = st.new(evil.new, 1, 2, 3, 4, 5, 6, 7)
  assert_equal "#<struct m0=e, m1=1, m2=2, m3=3, m4=4, m5=5, m6=6, m7=7>", s.inspect
  assert_equal [:m0, :m1, :m2, :m3, :m4, :m5, :m6, :m7], st.members
end

assert('Struct#inspect keeps the string it builds out of reach') do
  skip unless Object.const_defined?(:ObjectSpace)
  seen = []
  evil = Class.new do
    define_method(:inspect) do
      ObjectSpace.each_object(String) { |o| seen << o }
      "e"
    end
  end
  s = Struct.new(:a, :b).new(evil.new, 1).inspect
  assert_equal "#<struct a=e, b=1>", s
  assert_false seen.any? { |o| o.equal?(s) }
end

assert('Struct keyword init keeps its temporaries out of reach') do
  # An unknown key's #eql? could rewrite the keys being checked, so that a
  # second unknown keyword went unreported.
  skip unless Object.const_defined?(:ObjectSpace)
  st = Struct.new(:aa, :bb, keyword_init: true)
  evil = Class.new do
    def hash; 1; end
    def to_s; "evil"; end
    def eql?(o)
      unless @busy
        @busy = true
        ObjectSpace.each_object(Array) do |a|
          a[1] = :aa if a.size == 2 && a[0].equal?(self) && a[1] == :zz
        end
        @busy = false
      end
      equal?(o)
    end
  end
  e = assert_raise(ArgumentError) { st.new({evil.new => 1, zz: 2}) }
  assert_equal "unknown keywords: evil, zz", e.message
end

assert('Struct#deconstruct_keys reads the keys afresh') do
  # Storing a Rational key in the result runs its #eql?, which can empty the
  # keys array and run GC under the walk.
  skip unless Object.const_defined?(:Rational)
  st = Struct.new(:m0, :m1, :m2, :m3, :m4, :m5, :m6, :m7)
  keys = [:m0, 1r, 2r, 3r, 4r, 5r, 6r, 7r]
  $struct_dk_keys = keys
  Rational.class_eval do
    alias_method :__struct_dk_eql, :eql?
    def eql?(o)
      if $struct_dk_keys
        k = $struct_dk_keys
        $struct_dk_keys = nil
        k.clear
        GC.start
      end
      __struct_dk_eql(o)
    end
  end
  begin
    h = st.new(*0..7).deconstruct_keys(keys)
  ensure
    Rational.class_eval { alias_method :eql?, :__struct_dk_eql }
    $struct_dk_keys = nil
  end
  assert_equal({m0: 0, 1r => 1}, h)
end

assert("Struct: instance variables") do
  c = Struct.new(:a) { attr_accessor :tag }
  s = c.new(1)
  s.tag = "tag"
  d = s.dup
  GC.start
  assert_equal 1, s.a
  assert_equal "tag", s.tag
  assert_equal "tag", d.tag
end

assert("Struct#each, #each_pair and #select return an Enumerator without a block") do
  skip unless Object.const_defined?(:Enumerator)
  s = Struct.new(:a, :b).new(1, 2)
  assert_equal [1, 2], s.each.to_a
  assert_equal [[:a, 1], [:b, 2]], s.each_pair.to_a
  assert_equal [[:a, 1], [:b, 2]], s.each_pair.map { |pair| pair }
  assert_equal [2], s.select.each { |v| v > 1 }
end

assert('Struct#inspect overridden with super') do
  c = Struct.new(:a) { def inspect; "<#{super}>"; end }
  assert_equal "<#<struct a=1>>", c.new(1).inspect
end

assert('a Struct accessor takes a keyword as an argument') do
  s = Struct.new(:a).new(1)
  assert_raise(ArgumentError) { s.a(k: 1) }
  assert_equal({k: 1}, s.__send__(:a=, k: 1))
  assert_equal({k: 1}, s.a)
end

assert('Struct.new refuses the name of a writer') do
  [:a=, :A=, :_1=, :"@a=", :"@@a=", :"$a=", :"a?=", :"a!=", "\u00e9=".to_sym].each do |name|
    assert_raise_with_message(ArgumentError, "invalid struct member: #{name}") { Struct.new(:b, name) }
  end
  # not the name of one
  [:a?, :a!, :[]=, :"1a=", :"a==", :"a b=", :"a-="].each do |name|
    assert_equal [name], Struct.new(name).members
  end
end
