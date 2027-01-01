assert('Kernel#fail') do
  assert_raise(RuntimeError) { fail }
  begin
    fail RuntimeError, "message", ["line 1", "line 2"]
  rescue => e
    assert_equal RuntimeError, e.class
    assert_equal "message", e.message
    assert_equal ["line 1", "line 2"], e.backtrace
  end
end

assert('Kernel.caller, Kernel#caller') do
  skip "backtrace isn't available" if caller(0).empty?

  caller_lineno = __LINE__ + 3
  c = Class.new do
    def foo(*args)
      caller(*args)
    end

    def bar(*args)
      foo(*args)
    end

    def baz(*args)
      bar(*args)
    end
  end

  skip "backtrace isn't available" if (c.new.baz(0)[0].include?("unknown"))

  assert_equal "kernel.rb:#{caller_lineno}:in foo", c.new.baz(0)[0][-19..-1]
  assert_equal "bar", c.new.baz[0][-3..-1]
  assert_equal "foo", c.new.baz(0)[0][-3..-1]
  assert_equal "bar", c.new.baz(1)[0][-3..-1]
  assert_equal "baz", c.new.baz(2)[0][-3..-1]
  assert_equal ["foo", "bar"], c.new.baz(0, 2).map { |i| i[-3..-1] }
  assert_equal ["bar", "baz"], c.new.baz(1..2).map { |i| i[-3..-1] }
  assert_nil c.new.baz(10..20)
  assert_raise(ArgumentError) { c.new.baz(-1) }
  assert_raise(ArgumentError) { c.new.baz(-1, 1) }
  assert_raise(ArgumentError) { c.new.baz(1, -1) }
  assert_raise(TypeError) { c.new.baz(nil) }
  assert_raise(TypeError) { c.new.baz(nil, nil) }
  assert_raise(TypeError) { c.new.baz(1, "1") }
  # a nil length is no length
  assert_equal c.new.baz(1), c.new.baz(1, nil)
  assert_equal c.new.baz(1..2), c.new.baz(1..2, nil)
  assert_nil c.new.baz(10, nil)
end

assert('Kernel.caller_locations, Kernel#caller_locations') do
  skip "backtrace isn't available" if caller(0).empty?

  caller_lineno = __LINE__ + 3
  c = Class.new do
    def foo(*args)
      [caller_locations(*args), caller(*args)]
    end

    def bar(*args)
      foo(*args)
    end

    def baz(*args)
      bar(*args)
    end
  end

  skip "backtrace isn't available" if (c.new.baz(0)[1][0].include?("unknown"))

  locs, strs = c.new.baz(0)
  loc = locs[0]
  assert_kind_of Thread::Backtrace::Location, loc
  assert_equal "kernel.rb", loc.path[-9..-1]
  assert_equal loc.path, loc.absolute_path
  assert_equal caller_lineno, loc.lineno
  assert_equal "foo", loc.label
  assert_equal "foo", loc.base_label
  assert_equal strs[0], loc.to_s
  assert_equal strs[0].inspect, loc.inspect
  assert_equal strs, locs.map { |l| l.to_s }

  [[], [1], [2], [0, 2], [1..2], [1, 0], [1, nil], [1..2, nil]].each do |args|
    locs, strs = c.new.baz(*args)
    assert_equal strs, locs.map { |l| l.to_s }, "caller_locations(#{args.inspect[1..-2]})"
  end
  assert_nil c.new.baz(10..20)[0]
  assert_nil c.new.baz(1000)[0]
  assert_raise(ArgumentError) { c.new.baz(-1) }
  assert_raise(ArgumentError) { c.new.baz(1, -1) }
  assert_raise(TypeError) { c.new.baz(nil) }
  assert_raise(NoMethodError) { Thread::Backtrace::Location.new }
end

assert('Thread.each_caller_location') do
  skip "backtrace isn't available" if caller(0).empty?

  c = Class.new do
    # what each_caller_location yields and what caller_locations answers,
    # from the same method
    def foo(*args)
      each = []
      Thread.each_caller_location(*args) { |l| each << l.to_s }
      [each, (caller_locations(*args) || []).map { |l| l.to_s }]
    end

    def bar(*args)
      foo(*args)
    end

    def first_label(*args)
      Thread.each_caller_location(*args) { |l| return l.label }
      nil
    end

    def baz(*args)
      first_label(*args)
    end
  end

  skip "backtrace isn't available" if c.new.bar(0)[1][0].include?("unknown")

  [[], [0], [1], [2], [0, 2], [1..2], [1, 0], [1, nil], [10..20], [1000]].each do |args|
    each, locs = c.new.bar(*args)
    if args[0] == 0
      # foo itself, at the lines of the two calls
      assert_equal "in foo", each[0][-6..-1]
      each.shift
      locs.shift
    end
    assert_equal locs, each, "Thread.each_caller_location(#{args.inspect[1..-2]})"
  end
  assert_equal "baz", c.new.baz
  assert_equal "first_label", c.new.baz(0)
  assert_equal "baz", c.new.baz(1)
  assert_nil Thread.each_caller_location { |l| }
  assert_equal 42, Thread.each_caller_location(0) { |l| break 42 }
  assert_kind_of Thread::Backtrace::Location, Thread.each_caller_location(0) { |l| break l }
  if Thread.respond_to?(:method)
    assert_equal(-1, Thread.method(:each_caller_location).arity)
  end
  assert_raise(LocalJumpError) { Thread.each_caller_location }
  assert_raise(ArgumentError) { Thread.each_caller_location(-1) { } }
  assert_raise(ArgumentError) { Thread.each_caller_location(1, -1) { } }
end

assert('caller, caller_locations and Thread.each_caller_location with a length near mrb_int max') do
  skip "backtrace isn't available" if caller(0).empty?

  # start + length must not overflow on the way to clamping the length.
  # MRB_INT_MAX is built from a shift in a variable, as in the slice! test
  # of mruby-string-ext; [][v] tells an mrb_int from a big integer.
  max = nil
  [62, 30].each do |shift|
    begin
      v = (1 << shift) - 1 + (1 << shift)
      [][v]
      max = v
      break
    rescue RangeError, TypeError
    end
  end
  skip "no mrb_int max found" unless max

  all = caller_locations(1)
  assert_equal all.size, caller_locations(1, max).size
  assert_equal all.size, caller(1, max).size
  n = 0
  Thread.each_caller_location(1, max) { n += 1 }
  assert_equal all.size, n
end

assert('Thread.each_caller_location keeps the class of its locations') do
  skip "backtrace isn't available" if caller(0).empty?

  # The block removes the constant and keeps no location, so nothing but
  # the iterator holds the class when it makes the next one (under
  # MRB_GC_STRESS, a collection runs then).
  names = []
  begin
    Thread.each_caller_location(0, 2) do |l|
      if names.empty?
        names << nil
        Thread::Backtrace.__send__(:remove_const, :Location)
      else
        names << l.class.to_s
        Thread::Backtrace.const_set(:Location, l.class)
      end
    end
  ensure
    unless Thread::Backtrace.const_defined?(:Location)
      Thread::Backtrace.const_set(:Location, caller_locations(0, 1)[0].class)
    end
  end
  assert_equal "Thread::Backtrace::Location", names[1]
end

assert('Exception#backtrace_locations') do
  skip "backtrace isn't available" if caller(0).empty?

  assert_nil RuntimeError.new.backtrace_locations

  raise_lineno = __LINE__ + 1
  e = (raise "x" rescue $!)
  locs = e.backtrace_locations
  skip "backtrace isn't available" if locs.empty? || locs[0].to_s.include?("unknown")
  assert_kind_of Thread::Backtrace::Location, locs[0]
  assert_equal raise_lineno, locs[0].lineno
  assert_equal e.backtrace, locs.map { |l| l.to_s }

  # the locations stay once the backtrace is read
  assert_same e.backtrace, e.backtrace
  assert_equal e.backtrace, e.backtrace_locations.map { |l| l.to_s }

  # the array is the same one each time, as that of backtrace is
  assert_same locs, e.backtrace_locations
  loc = e.backtrace_locations.shift
  assert_not_same loc, e.backtrace_locations.first
  assert_equal e.backtrace.size - 1, e.backtrace_locations.size
  (raise e) rescue nil
  assert_same locs, e.backtrace_locations
  e.set_backtrace(["a"])
  assert_nil e.backtrace_locations
end

assert('Exception#set_backtrace with locations') do
  skip "backtrace isn't available" if caller(0).empty?

  locs = caller_locations(0)
  strs = locs.map { |l| l.to_s }
  e = RuntimeError.new("x")
  assert_same locs, e.set_backtrace(locs)
  assert_equal strs, e.backtrace
  assert_equal strs, e.backtrace_locations.map { |l| l.to_s }
  assert_same e.backtrace, e.backtrace
  assert_same e.backtrace_locations, e.backtrace_locations
  assert_not_same locs, e.backtrace_locations

  # raising it keeps them
  (raise e) rescue nil
  assert_equal strs, e.backtrace

  # a part of them, in another order
  e.set_backtrace([locs[-1], locs[0]])
  assert_equal [strs[-1], strs[0]], e.backtrace
  assert_equal [strs[-1], strs[0]], e.backtrace_locations.map { |l| l.to_s }

  # as the third argument of raise
  e = (raise ArgumentError, "x", locs rescue $!)
  assert_equal ArgumentError, e.class
  assert_equal strs, e.backtrace

  # in place of one that has been read
  e = (raise "x" rescue $!)
  e.backtrace
  e.backtrace_locations
  e.set_backtrace(locs)
  assert_equal strs, e.backtrace
  assert_equal strs, e.backtrace_locations.map { |l| l.to_s }
  e.set_backtrace(["a"])
  assert_equal ["a"], e.backtrace
  assert_nil e.backtrace_locations

  [[locs[0], "a"], ["a", locs[0]], locs[0], [1], [nil]].each do |bt|
    assert_raise(TypeError) { e.set_backtrace(bt) }
  end
  assert_equal ["a"], e.backtrace
  e.set_backtrace([])
  assert_equal [], e.backtrace
  assert_raise(FrozenError) { RuntimeError.new("x").freeze.set_backtrace(locs) }
end

assert('Exception#backtrace_locations once the backtrace is cleared') do
  skip "backtrace isn't available" if caller(0).empty?

  e = (raise "x" rescue $!)
  e.backtrace_locations
  e.set_backtrace(nil)
  assert_nil e.backtrace_locations
  def e.again; raise self; end
  e.again rescue nil
  assert_equal e.backtrace, e.backtrace_locations.map { |l| l.to_s }
end

assert('Kernel#__method__') do
  c = Class.new do
    def m1; __method__ end
    define_method(:m2) {__method__}
    alias m3 m1
    alias_method :m4, :m2
  end
  assert_equal(:m1, c.new.m1)
  assert_equal(:m2, c.new.m2)
  assert_equal(:m1, c.new.m3)
  assert_equal(:m2, c.new.m4)
end

# CRuby __callee__ always gives the calling method name
# mruby __callee__ gives the original method name for aliases
assert('Kernel#__callee__') do
  c = Class.new do
    def m1; __callee__ end
    define_method(:m2) {__callee__}
#    alias m3 m1
#    alias_method :m4, :m2
  end
  assert_equal(:m1, c.new.m1)
  assert_equal(:m2, c.new.m2)
#  assert_equal(:m3, c.new.m3)
#  assert_equal(:m4, c.new.m4)
end

assert('Kernel#Integer of a string that was cut short') do
  s = "0d10"
  s.delete_suffix!("d10")
  assert_equal 0, Integer(s, 10)
end

assert('Kernel#Integer') do
  assert_operator(26, :eql?, Integer("0x1a"))
  assert_operator(930, :eql?, Integer("0930", 10))
  assert_operator(7, :eql?, Integer("111", 2))
  assert_operator(0, :eql?, Integer("0"))
  assert_operator(0, :eql?, Integer("00000"))
  assert_operator(123, :eql?, Integer('1_2_3'))
  assert_operator(123, :eql?, Integer("\t\r\n\f\v 123 \t\r\n\f\v"))
  assert_raise(TypeError) { Integer(nil) }
  assert_raise(ArgumentError) { Integer('a') }
  assert_raise(ArgumentError) { Integer('4a5') }
  assert_raise(ArgumentError) { Integer('1_2__3') }
  assert_raise(ArgumentError) { Integer('68_') }
  assert_raise(ArgumentError) { Integer('68_ ') }
  assert_raise(ArgumentError) { Integer('_68') }
  assert_raise(ArgumentError) { Integer(' _68') }
  assert_raise(ArgumentError) { Integer('6 8') }
  assert_raise(ArgumentError) { Integer("15\0") }
  assert_raise(ArgumentError) { Integer("15.0") }
  # negative radix uses its absolute value; out-of-range must raise, and the
  # most-negative mrb_int must not overflow while being negated (#6948)
  assert_operator(7, :eql?, Integer("111", -2))
  assert_raise(ArgumentError) { Integer("z", -37) }
  assert_raise(ArgumentError) { Integer(:a, 16) }
  as_string = Object.new
  def as_string.to_str; "10"; end
  assert_equal 16, Integer(as_string, 16)
  skip unless Object.const_defined?(:Float)
  assert_operator(123, :eql?, Integer(123.999))
end

assert('Kernel#Integer without digits') do
  ["-", "- ", " + ", "-\n", "0x", "0x ", "-0b ", "+0o\t"].each do |str|
    assert_raise(ArgumentError, str.inspect) { Integer(str) }
    assert_nil(Integer(str, exception: false))
    assert_equal(0, str.to_i(0))
  end
  assert_raise(ArgumentError) { Integer("- ", 10) }
  assert_raise(ArgumentError) { Integer("0x ", 16) }
  assert_equal(0, Integer("-0 "))
  assert_equal(0, Integer("0x0 "))
  assert_raise(ArgumentError) { Float("0x ") } if Object.const_defined?(:Float)
end

assert('Kernel#Integer with a number too big for mrb_int') do
  begin
    big = 1 << 70
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_equal(big, Integer("1180591620717411303424"))
  assert_equal(-big, Integer("-1180591620717411303424"))
  assert_equal(big, Integer("1_180_591_620_717_411_303_424"))
  assert_equal(big, Integer(" 1180591620717411303424\n"))
  assert_equal(big, Integer("0x400000000000000000"))
  assert_equal(big, Integer("1180591620717411303424", 10))
  assert_raise(ArgumentError) { Integer("1180591620717411303424x") }
  assert_raise(ArgumentError) { Integer("1180591620717411303424_") }
  assert_raise(ArgumentError) { Integer("11805916207174113034__24") }
  assert_raise(ArgumentError) { Integer("1180591620717411303424 5") }
  # without the check, "__" still ends the number
  assert_equal(Integer("11805916207174113034"), "11805916207174113034__24".to_i)
  # a digit after the smallest 64-bit mrb_int
  min10 = -(1 << 63) * 10
  assert_equal(min10, Integer("-92233720368547758080"))
  assert_equal(min10, "-92233720368547758080".to_i)
  assert_equal(min10, "-9223372036854775808_0".to_i)
  assert_equal(-(1 << 63), Integer("-0x8000000000000000"))
end

assert('Kernel#Integer with the smallest mrb_int') do
  begin
    min = -(1 << 62) * 2
  rescue RangeError
    skip 'mrb_int narrower than 64 bits, and no mruby-bigint'
  end
  assert_equal(min, Integer("-9223372036854775808"))
  assert_equal(min, Integer("-9223372036854775808 "))
  assert_equal(min, "-9223372036854775808".to_i)
  assert_equal(min, "-9223372036854775808x".to_i)
  assert_raise(ArgumentError) { Integer("-9223372036854775808x") }
  assert_raise(ArgumentError) { Integer("-9223372036854775808_") }
end

assert('Kernel#Float with a sign before a hexadecimal prefix') do
  skip unless Object.const_defined?(:Float)
  assert_equal(-16.0, Float("-0x10"))
  assert_equal(31.0, Float(" +0X1f "))
  assert_equal("-0.0", Float("-0x0").to_s)
  ["-0x", "- 0x1", "--0x1", "0x-1", "-0x1g"].each do |str|
    assert_raise(ArgumentError, str) { Float(str) }
  end
end

assert('Kernel#Float names only the string it is given') do
  skip unless Object.const_defined?(:Float)
  # a long substring shares the bytes of the string it is taken from
  e = assert_raise(ArgumentError) { Float(("x" * 128 + "yz")[0, 128]) }
  assert_equal %[invalid string for float("#{"x" * 128}")], e.message
end

assert('Kernel#Float') do
  skip unless Object.const_defined?(:Float)
  assert_operator(1.0, :eql?, Float(1))
  assert_operator(123.456, :eql?, Float(123.456))
  assert_operator(123.456, :eql?, Float("123.456"))
  assert_operator(123.0, :eql?, Float('1_2_3'))
  assert_operator(12.34, :eql?, Float('1_2.3_4'))
  assert_operator(0.9, :eql?, Float('.9'))
  assert_operator(0.9, :eql?, Float(" \t\r\n\f\v.9 \t\r\n\f\v"))
  assert_operator(16.0, :eql?, Float("0x10"))
  assert_operator(0.0, :eql?, Float("0"))
  assert_operator(0.0, :eql?, Float("+0"))
  assert_equal("-0.0", Float("-0").to_s)
  assert_operator(0.0, :eql?, Float("00"))
  assert_operator(0.0, :eql?, Float(" 0 "))
  assert_operator(0.0, :eql?, Float("0_0"))
  assert_operator(0.0, :eql?, Float("0e5"))
  assert_raise(TypeError) { Float(nil) }
  assert_raise(ArgumentError) { Float("1. 5") }
  assert_raise(ArgumentError) { Float("1.5a") }
  assert_raise(ArgumentError) { Float("0a") }
  assert_raise(ArgumentError) { Float("0 0") }
  assert_raise(ArgumentError) { Float("1.5\0") }
  assert_raise(ArgumentError) { Float('a') }
  assert_raise(ArgumentError) { Float('4a5') }
  assert_raise(ArgumentError) { Float('1_2__3') }
  assert_raise(ArgumentError) { Float('68_') }
  assert_raise(ArgumentError) { Float('68._7') }
  assert_raise(ArgumentError) { Float('68.7_') }
  assert_raise(ArgumentError) { Float('68.7_ ') }
  assert_raise(ArgumentError) { Float('_68') }
  assert_raise(ArgumentError) { Float(' _68') }
  assert_raise(ArgumentError) { Float('1_2.3__4') }
end

assert('Kernel#Float with long digit strings', '#7846') do
  skip unless Object.const_defined?(:Float)
  assert_operator(1.0, :eql?, Float('0' * 80 + '1'))
  assert_operator(0.0, :eql?, Float('0' * 100))
  assert_operator(-5.0, :eql?, Float('-' + '0' * 100 + '5'))
  assert_operator(100000.0, :eql?, Float('1.' + '0' * 80 + 'e5'))
  assert_operator(1.0e-81, :eql?, Float('0.' + '0' * 80 + '1'))
  assert_operator(1.0e+101, :eql?, Float('1_' + '0' * 100 + '0'))
  assert_raise(ArgumentError) { Float('1_2__3' + '0' * 100) }
  assert_raise(ArgumentError) { Float('a' * 100) }
  assert_raise(ArgumentError) { Float('0' * 80 + '1 junk') }
end

assert('Kernel#Float on a shared substring', '#7846') do
  skip unless Object.const_defined?(:Float)
  s = '1' * 30 + '5' * 30
  t = s[0, 30]
  assert_operator(Float('1' * 30), :eql?, Float(t))
  u = ('9' * 40 + 'e5')[0, 40]
  assert_operator(Float('9' * 40), :eql?, Float(u))
  # Slices > RSTRING_EMBED_LEN_MAX (23) stay shared and non-NUL-terminated
  v = ('0' * 25 + '1.5' + '9' * 30)[0, 28]
  assert_operator(1.5, :eql?, Float(v))
  v2 = ('1.5' + '0' * 25 + '9' * 30)[0, 28]
  assert_operator(1.5, :eql?, Float(v2))
  assert_operator(1000.5, :eql?, Float('1_000.5'))
  assert_operator(1.0e10, :eql?, Float('1e1_0'))
  assert_raise(ArgumentError) { Float("1.5a\0") }
  assert_raise(ArgumentError) { Float(('1.5a' + 'x' * 25 + '9' * 30)[0, 28]) }
end

assert('Kernel#Float with a hexadecimal number too big for mrb_int') do
  skip unless Object.const_defined?(:Float)
  begin
    big = 1 << 64
  rescue RangeError
    skip 'requires mruby-bigint'
  end
  assert_equal(big.to_f, Float("0x10000000000000000"))
  assert_equal((big * big - 1).to_f, Float("0xffffffffffffffffffffffffffffffff"))
end

assert('Kernel#String') do
  assert_equal("main", String(self))
  assert_equal("Object", String(self.class))
  assert_equal("123456", String(123456))
end

assert('Kernel#Array') do
  assert_equal([1], Array(1))
  assert_equal([1, 2, 3, 4, 5], Array([1, 2, 3, 4, 5]))
  assert_equal([1, 2, 3, 4, 5], Array(1..5))
  assert_equal([[:a, 1], [:b, 2], [:c, 3]], Array({a:1, b:2, c:3}))
end

assert('Kernel#Array - to_ary comes before to_a') do
  both = Class.new { def to_ary = [:ary]; def to_a = [:a] }.new
  assert_equal [:ary], Array(both)
  only = Class.new { def to_ary = [:ary] }.new
  assert_equal [:ary], Array(only)

  # nil means that the object is not an array
  declines = Class.new { def to_ary = nil; def to_a = [:a] }.new
  assert_equal [:a], Array(declines)
  neither = Class.new { def to_ary = nil; def to_a = nil }.new
  assert_equal [neither], Array(neither)
end

assert('Kernel#Array - a conversion that gives something else') do
  bad = Class.new { def to_ary = 1; def to_a = [:a] }.new
  assert_raise(TypeError) { Array(bad) }
  bad = Class.new { def to_a = 1 }.new
  assert_raise(TypeError) { Array(bad) }
end

assert('Kernel#Hash') do
  assert_equal({}, Hash([]))
  assert_equal({}, Hash(nil))
  assert_equal({:key => :value}, Hash(key: :value))
  assert_raise(TypeError) { Hash([1, 2, 3]) }
end

assert('Kernel.<conversion> module functions') do
  assert_equal 3, Kernel.Integer("3")
  assert_equal "3", Kernel.String(3)
  assert_equal [1], Kernel.Array([1])
  assert_equal({}, Kernel.Hash(nil))
  assert_nil Kernel.__method__
  assert_raise(RuntimeError) { Kernel.fail "boom" }

  obj = Object.new
  assert_raise(NoMethodError) { obj.Integer("3") }
  assert_raise(NoMethodError) { obj.fail "boom" }
end

assert('Kernel#Integer with a Float that is not finite') do
  skip unless Object.const_defined?(:Float)
  assert_raise_with_message(FloatDomainError, "NaN") { Integer(Float::NAN) }
  assert_raise_with_message(FloatDomainError, "Infinity") { Integer(Float::INFINITY) }
  assert_raise_with_message(FloatDomainError, "-Infinity") { Integer(-Float::INFINITY) }
  assert_nil Integer(Float::NAN, exception: false)
end

assert('Kernel#Integer with exception: false') do
  assert_equal 12, Integer("12", exception: false)
  assert_nil Integer("x", exception: false)
  assert_nil Integer(nil, exception: false)
  assert_nil Integer("12", 2, exception: false)
  assert_equal 7, Integer("111", -2, exception: false)
  assert_equal 12, Integer("12", 0, exception: false)
  assert_equal 12, Integer("12", -1, exception: false)
  assert_equal 12, Integer("12", exception: true)
  assert_raise(ArgumentError) { Integer("x", exception: true) }
end

assert('Kernel#Integer with exception: false still raises on an illegal radix') do
  assert_raise(ArgumentError) { Integer("12", 1, exception: false) }
  assert_raise(ArgumentError) { Integer("12", 37, exception: false) }
  assert_raise(ArgumentError) { Integer("12", -37, exception: false) }
  # a radix given for a non-String is a conversion that fails
  assert_nil Integer(12, 1, exception: false)
  assert_nil Integer(12, 10, exception: false)
end

assert('Kernel#Float with exception: false') do
  skip unless Object.const_defined?(:Float)
  assert_equal 1.5, Float("1.5", exception: false)
  assert_nil Float("x", exception: false)
  assert_nil Float(nil, exception: false)
  assert_raise(ArgumentError) { Float("x") }
end

assert('Kernel#Float preserves Float identity from Numeric#to_f') do
  skip unless Object.const_defined?(:Float)
  cls = Class.new(Numeric) do
    def initialize(v); @v = v; end
    def to_f; @v; end
  end
  nan = Float::NAN
  obj = cls.new(nan)
  f = Float(obj)
  assert_true f.equal?(nan)
  assert_equal :found, { nan => :found }[f]
end
