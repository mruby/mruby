##
# Kernel ISO Test

assert('Kernel', '15.3.1') do
  assert_equal Module, Kernel.class
end

# Kernel.block_given? is not provided by mruby. '15.3.1.2.2'

# Kernel.eval is provided by the mruby-eval mrbgem. '15.3.1.2.3'

# Kernel.iterator? is not provided by mruby. '15.3.1.2.5'

# Kernel.lambda is not provided by mruby. '15.3.1.2.6'

# Kernel.loop is not provided by mruby. '15.3.1.2.8'

# Kernel.p test is skipped due to the side effect. '15.3.1.2.9'
#assert('Kernel.p', '15.3.1.2.9') do
#  assert_equal 1, Kernel.__send__(:p, 1)
#end

# Kernel.print is provided by the mruby-io mrbgem. '15.3.1.2.10'

# Kernel.puts is provided by the mruby-io mrbgem. '15.3.1.2.11'

assert('Kernel.raise', '15.3.1.2.12') do
  assert_raise RuntimeError do
    Kernel.raise
  end

  assert_raise RuntimeError do
    Kernel.raise RuntimeError.new
  end
end

assert('Kernel#__id__', '15.3.1.3.3') do
  assert_equal Integer, __id__.class
end

assert('Kernel#__send__', '15.3.1.3.4') do
  # test with block
  l = __send__(:lambda) do
    true
  end

  assert_true l.call
  assert_equal Proc, l.class
  # test with argument
  assert_true __send__(:respond_to?, :nil?)
  # test without argument and without block
  assert_equal String, __send__(:to_s).class

  args = [:respond_to?, :nil?]
  assert_true __send__(*args)
  assert_equal [:respond_to?, :nil?], args
end

assert('Kernel#block_given?', '15.3.1.3.6') do
  def bg_try(&b)
    if block_given?
      yield
    else
      "no block"
    end
  end

  assert_false block_given?
  assert_equal "no block", bg_try
  assert_equal "block" do
    bg_try { "block" }
  end
  assert_equal "block" do
    bg_try do
      "block"
    end
  end

  def bg_try_in_block
    -> { block_given? }[]
  end

  assert_false bg_try_in_block
  assert_true bg_try_in_block{}
end

assert('Kernel#class', '15.3.1.3.7') do
  assert_equal Module, Kernel.class
end

assert('Kernel#clone', '15.3.1.3.8') do
  class KernelCloneTest
    def initialize
      @v = 0
    end

    def get
      @v
    end

    def set(v)
      @v = v
    end
  end

  a = KernelCloneTest.new
  a.set(1)
  b = a.clone

  def a.test
  end
  a.set(2)
  c = a.clone

  immutables = [ 1, :foo, true, false, nil ]
  error_count = 0
  immutables.each do |i|
    begin
      i.clone
    rescue TypeError
      error_count += 1
    end
  end

  assert_equal 2, a.get
  assert_equal 1, b.get
  assert_equal 2, c.get
  assert_true a.respond_to?(:test)
  assert_false b.respond_to?(:test)
  assert_true c.respond_to?(:test)

  a.freeze
  d = a.clone
  assert_true d.frozen?
end

assert('Kernel#dup', '15.3.1.3.9') do
  class KernelDupTest
    def initialize
      @v = 0
    end

    def get
      @v
    end

    def set(v)
      @v = v
    end
  end

  a = KernelDupTest.new
  a.set(1)
  b = a.dup

  def a.test
  end
  a.set(2)
  c = a.dup

  assert_equal 2, a.get
  assert_equal 1, b.get
  assert_equal 2, c.get
  assert_true a.respond_to?(:test)
  assert_false b.respond_to?(:test)
  assert_false c.respond_to?(:test)
end

assert('Kernel#dup class') do
  assert_nothing_raised do
    Array.dup.new(200)
    Range.dup.new(2, 3)
    String.dup.new("a"*50)
  end
end

# Kernel#eval is provided by mruby-eval mrbgem '15.3.1.3.12'

assert('Kernel#extend', '15.3.1.3.13') do
  class Test4ExtendClass
  end

  module Test4ExtendModule
    def test_method; end
  end

  a = Test4ExtendClass.new
  a.extend(Test4ExtendModule)
  b = Test4ExtendClass.new

  assert_true a.respond_to?(:test_method)
  assert_false b.respond_to?(:test_method)

  assert_raise(FrozenError) { Object.new.freeze.extend(Test4ExtendModule) }
  assert_raise(FrozenError, TypeError) { :sym.extend(Test4ExtendModule) }
end

assert('Kernel#extend works on toplevel', '15.3.1.3.13') do
  module Test4ExtendModule
    def test_method; end
  end
  # This would crash...
  extend(Test4ExtendModule)

  assert_true respond_to?(:test_method)
end

assert('Kernel#freeze') do
  obj = Object.new
  assert_equal obj, obj.freeze
  assert_equal 0, 0.freeze
  assert_equal :a, :a.freeze
  assert_equal true, true.freeze
  assert_equal false, false.freeze
  assert_equal nil, nil.freeze
  skip unless Object.const_defined?(:Float)
  assert_equal 0.0, 0.0.freeze
end

assert('Kernel#frozen?') do
  assert_false "".frozen?
  assert_true "".freeze.frozen?
  assert_true 0.frozen?
  assert_true :a.frozen?
  assert_true true.frozen?
  assert_true false.frozen?
  assert_true nil.frozen?
  skip unless Object.const_defined?(:Float)
  assert_true 0.0.frozen?
end

assert('Kernel#hash', '15.3.1.3.15') do
  assert_equal hash, hash
end

assert('Kernel#inspect', '15.3.1.3.17') do
  s = inspect

  assert_equal String, s.class
  assert_equal "main", s
end

assert('Kernel#inspect of an object that holds itself') do
  c = Class.new do
    def initialize; @me = self; end
  end
  s = c.new.inspect
  assert_equal "#<", s[0, 2]
  assert_include s, " @me=#<"
  assert_not_include s, "-<"
  assert_equal " ...>>", s[-6, 6]
end

assert('Kernel#inspect leaves out an ivar Ruby cannot name') do
  # C extensions keep private state in ivars whose names have no '@'
  # (mrb_iv_set with a bare symbol); instance_variables already leaves them
  # out, and inspect must not print them either.
  o = Object.new
  o.__iv_set_hidden(:secret, "hidden")
  assert_not_include o.inspect, "secret"
  assert_equal o.to_s, o.inspect

  o.__iv_set_hidden(:@pub, 1)
  assert_include o.inspect, "@pub=1"
  assert_not_include o.inspect, "secret"
end

assert('Kernel#inspect survives a callback that grows the object mid-walk (GHSA-j6fq-xj4w-877x)') do
  # inspect calls each ivar value's own #inspect, which can run arbitrary
  # Ruby. Adding a new ivar to the object being inspected from in there
  # used to free its shaped storage (shaped_iv_set growing to a wider
  # block) out from under the walk still reading the old one.
  owner_class = Class.new do
    def initialize(mutator_class)
      @first = mutator_class.new(self)
      @second = "kept"
    end

    def grow
      @third = :grown
    end
  end
  mutator_class = Class.new do
    def initialize(owner)
      @owner = owner
    end

    def inspect
      @owner.grow
      "mutated"
    end
  end

  o = owner_class.new(mutator_class)
  s = o.inspect
  assert_include s, "@first=mutated"
  assert_include s, '@second="kept"'
end

assert('Kernel#inspect survives a callback that removes an ivar mid-walk (GHSA-j6fq-xj4w-877x)') do
  # remove_instance_variable de-shapes the object (shaped storage to a
  # plain table), freeing the same shaped block a growing callback frees;
  # the walk used to keep reading through it for the remaining keys.
  owner_class = Class.new do
    def initialize(remover_class)
      @a = remover_class.new(self)
      @b = "kept"
      @c = "also kept"
    end

    def drop_b
      remove_instance_variable(:@b)
    end
  end
  remover_class = Class.new do
    def initialize(owner)
      @owner = owner
    end

    def inspect
      @owner.drop_b
      "dropped"
    end
  end

  o = owner_class.new(remover_class)
  s = o.inspect
  assert_include s, "@a=dropped"
  assert_include s, '@c="also kept"'
end

assert('Kernel#is_a?', '15.3.1.3.24') do
  assert_true is_a?(Kernel)
  assert_false is_a?(Array)

  assert_raise TypeError do
    42.is_a?(42)
  end
end

assert('Kernel#iterator?', '15.3.1.3.25') do
  assert_false iterator?
end

assert('Kernel#kind_of?', '15.3.1.3.26') do
  assert_true kind_of?(Kernel)
  assert_false kind_of?(Array)
end

assert('Kernel#lambda', '15.3.1.3.27') do
  l = lambda do
    true
  end

  m = lambda(&l)

  assert_true l.call
  assert_equal Proc, l.class
  assert_true m.call
  assert_equal Proc, m.class
end

assert('Kernel#loop', '15.3.1.3.29') do
  i = 0

  loop do
    i += 1
    break if i == 100
  end

  assert_equal i, 100
end

assert('Kernel#method_missing', '15.3.1.3.30') do
  class MMTestClass
    def method_missing(sym)
      "A call to #{sym}"
    end
  end
  mm_test = MMTestClass.new
  assert_equal 'A call to no_method_named_this', mm_test.no_method_named_this

  class SuperMMTestClass < MMTestClass
    def no_super_method_named_this
      super
    end
  end
  super_mm_test = SuperMMTestClass.new
  assert_equal 'A call to no_super_method_named_this', super_mm_test.no_super_method_named_this

  class NoSuperMethodTestClass
    def no_super_method_named_this
      super
    end
  end
  no_super_test = NoSuperMethodTestClass.new
  msg = "no superclass method 'no_super_method_named_this' for NoSuperMethodTestClass"
  assert_raise_with_message(NoMethodError, msg) do
    no_super_test.no_super_method_named_this
  end

  a = String.new
  msg = "undefined method 'no_method_named_this' for String"
  assert_raise_with_message(NoMethodError, msg) do
    a.no_method_named_this
  end

  a = Object.new
  def a.method_missing(mid, *args, **opts, &blk)
    [mid, args, opts, blk&.call]
  end
  assert_equal [:foo, [], {}, nil], a.foo
  assert_equal [:foo, [1, 2], {}, nil], a.foo(1, 2)
  assert_equal [:foo, (1..15).to_a, {}, nil], a.foo(*(1..15).to_a)
  assert_equal [:foo, [], { k: 1 }, nil], a.foo(k: 1)
  assert_equal [:foo, [1], { k: 2 }, nil], a.foo(1, k: 2)
  assert_equal [:foo, [1, 2], {}, 3], a.foo(1, 2) { 3 }
  assert_equal [:foo, [1], { k: 2 }, 3], a.foo(1, k: 2) { 3 }
  assert_equal [:foo, [], { k: 1 }, 2], a.foo(k: 1) { 2 }
end

assert('Kernel#__send__ to method_missing') do
  a = Object.new
  def a.method_missing(mid, *args, **opts, &blk)
    [mid, args, opts, blk&.call]
  end
  assert_equal [:foo, [], {}, nil], a.__send__(:foo)
  assert_equal [:foo, [1, 2], {}, nil], a.__send__(:foo, 1, 2)
  assert_equal [:foo, [], { k: 1 }, nil], a.__send__(:foo, k: 1)
  assert_equal [:foo, [1], { k: 2 }, 3], a.__send__(:foo, 1, k: 2) { 3 }
  assert_equal [:foo, [{ k: 2 }], {}, nil], a.__send__(:foo, { k: 2 })
  assert_equal [:foo, [1], { k: 2 }, nil], a.__send__("foo", 1, k: 2)
  args = [:foo, *(1..15).to_a]
  assert_equal [:foo, (1..15).to_a, { k: 1 }, nil], a.__send__(*args, k: 1)
  assert_equal :foo, args[0]
end

assert('Kernel#__send__ as method_missing') do
  c = Class.new { alias method_missing __send__ }
  assert_raise(SystemStackError) { c.new.no_such_method }
  assert_raise(SystemStackError) { c.new.__send__(:no_such_method, 1, k: 2) }
  args = [:no_such_method, *(1..15).to_a]
  assert_raise(SystemStackError) { c.new.__send__(*args) }
  assert_equal "1", c.new.__send__(:to_s) && 1.__send__(:to_s)
end

assert('Kernel#nil?', '15.3.1.3.32') do
  assert_false nil?
end

assert('Kernel#object_id', '15.3.1.3.33') do
  a = ""
  b = ""
  assert_not_equal a.object_id, b.object_id

  assert_kind_of Numeric, object_id
  assert_kind_of Numeric, "".object_id
  assert_kind_of Numeric, true.object_id
  assert_kind_of Numeric, false.object_id
  assert_kind_of Numeric, nil.object_id
  assert_kind_of Numeric, :no.object_id
  assert_kind_of Numeric, 1.object_id
  assert_kind_of Numeric, 1.0.object_id
end

# Kernel#p test is skipped due to the side effect. '15.3.1.3.34'
#assert('Kernel#p', '15.3.1.3.34') do
#  assert_equal nil, p
#  assert_equal nil, p(p)
#  assert_equal [:a, :b], p(:a, :b)
#end

# Kernel#print is defined in mruby-io mrbgem. '15.3.1.3.35'

# Kernel#puts is defined in mruby-io mrbgem. '15.3.1.3.39'

assert('Kernel#raise', '15.3.1.3.40') do
  assert_raise RuntimeError do
    raise
  end

  assert_raise RuntimeError do
    raise RuntimeError.new
  end
end

assert('Kernel#raise with a backtrace') do
  # the third argument is the backtrace, an Array of Strings
  e = assert_raise(ArgumentError) { raise ArgumentError, "msg", ["a.rb:1:in m", "b.rb:2"] }
  assert_equal "msg", e.message
  assert_equal ["a.rb:1:in m", "b.rb:2"], e.backtrace

  # nil leaves the backtrace of the raise itself
  e = assert_raise(ArgumentError) { raise ArgumentError, "msg", nil }
  assert_false (e.backtrace || []).include?("a.rb:1:in m")

  assert_raise(TypeError) { raise ArgumentError, "msg", "a.rb:1" }
  assert_raise(TypeError) { raise ArgumentError, "msg", [1] }

  # cause: beside it
  cause = RuntimeError.new("first")
  e = assert_raise(ArgumentError) { raise ArgumentError, "msg", ["x:1"], cause: cause }
  assert_equal ["x:1"], e.backtrace
  assert_equal cause, e.cause
end

assert('instance variables on objects of a type without an iv slot') do
  # A String, Array, Range, Proc, ... holds instance variables in a side
  # table; nothing of that exists until one is set.
  str_class = Class.new(String) do
    attr_accessor :tag
    def initialize(s, tag = nil)
      super(s)
      @tag = tag
    end
  end
  s = str_class.new("abc", :t)
  assert_equal "abc", s
  assert_equal :t, s.tag
  s.tag = :u
  assert_equal :u, s.tag
  assert_equal :u, s.dup.tag                 # dup and clone copy the entry
  assert_equal :u, s.clone.tag
  assert_nil str_class.new("plain").tag

  ary_class = Class.new(Array) { attr_accessor :tag }
  a = ary_class.new
  a.tag = 1
  a << :x
  assert_equal [:x], a
  assert_equal 1, a.tag
  assert_equal 1, a.dup.tag

  pr = Proc.new { }
  def pr.tag=(v) @tag = v end
  def pr.tag; @tag; end
  pr.tag = "t" + "ag"
  GC.start
  assert_equal "tag", pr.tag

  # a Range is frozen, and has no side table entry to fall back on
  range_class = Class.new(Range) { attr_accessor :tag }
  assert_raise(ArgumentError) { range_class.new(1, 2).tag = 3 }
end

assert('instance variables on a frozen String are refused') do
  str_class = Class.new(String) { attr_accessor :tag }
  s = str_class.new("abc")
  s.tag = 1
  s.freeze
  assert_raise(FrozenError) { s.tag = 2 }
  assert_equal 1, s.tag
  assert_raise(FrozenError) { s.remove_instance_variable(:@tag) }
end

assert('remove_instance_variable on a String') do
  str_class = Class.new(String) do
    attr_accessor :tag
    def drop; remove_instance_variable(:@tag); end
  end
  s = str_class.new("abc")
  s.tag = :t
  assert_equal :t, s.drop
  assert_nil s.tag
  assert_raise(NameError) { s.drop }
end

assert('instance variables of a String survive GC and leave with it') do
  str_class = Class.new(String) { attr_accessor :tag }
  kept = []
  i = 0
  while i < 500
    s = str_class.new("s#{i}")
    s.tag = "tag#{i}"
    kept << s if i % 50 == 0
    i += 1
  end
  GC.start
  assert_equal "tag0", kept[0].tag
  assert_equal "tag450", kept[9].tag
  i = 0
  while i < 500
    s = str_class.new("t#{i}")
    s.tag = [i]
    i += 1
  end
  GC.start
  assert_equal "tag450", kept[9].tag
end

assert('a long chain of Strings through instance variables survives GC') do
  str_class = Class.new(String) { attr_accessor :nxt }
  head = nil
  i = 0
  # one collection is the test; MRB_GC_STRESS would run one per allocation
  GC.disable
  begin
    while i < 500000
      s = str_class.new("x")
      s.nxt = head
      head = s
      i += 1
    end
  ensure
    GC.enable
  end
  s = nil
  GC.start
  n = 0
  while head
    head = head.nxt
    n += 1
  end
  assert_equal 500000, n
end

assert('Kernel#remove_instance_variable', '15.3.1.3.41') do
  class Test4RemoveInstanceVar
    attr_reader :var
    def initialize
      @var = 99
    end
    def remove
      remove_instance_variable(:@var)
    end
  end

  tri = Test4RemoveInstanceVar.new
  assert_equal 99, tri.var
  assert_equal 99, tri.remove
  assert_equal nil, tri.var
  assert_raise(NameError) { tri.remove }
  assert_raise(NameError) { tri.remove_instance_variable(:var) }
  assert_raise(FrozenError) { tri.freeze.remove }
  assert_raise(FrozenError, NameError) { :a.remove_instance_variable(:@v) }
end

# Kernel#require is defined in mruby-require. '15.3.1.3.42'

assert('Kernel#respond_to?', '15.3.1.3.43') do
  class Test4RespondTo
    def valid_method; end

    def test_method; end
    undef test_method
  end

  assert_raise TypeError do
    Test4RespondTo.new.respond_to?(1)
  end

  assert_raise ArgumentError do
    Test4RespondTo.new.respond_to?
  end

  assert_raise ArgumentError do
    Test4RespondTo.new.respond_to? :a, true, :aa
  end

  assert_true respond_to?(:nil?)
  assert_true Test4RespondTo.new.respond_to?(:valid_method)
  assert_true Test4RespondTo.new.respond_to?('valid_method')
  assert_false Test4RespondTo.new.respond_to?(:test_method)
end

assert('Kernel#respond_to? with an unimplemented method') do
  obj = TestNotImplement.new

  assert_false obj.respond_to?(:gone)
  assert_false obj.respond_to?(:gone, true)
  assert_false TestNotImplement.respond_to?(:gone)
  assert_false TestNotImplement.method_defined?(:gone)

  # The method is defined all the same: calling it says why it is not there,
  # rather than reporting no such method.
  assert_raise(NotImplementedError) { obj.gone }
  assert_raise(NotImplementedError) { TestNotImplement.gone }
end

assert('Kernel#respond_to? skips respond_to_missing? for an unimplemented method') do
  cls = Class.new(TestNotImplement) do
    def respond_to_missing?(name, priv = false)
      true
    end
  end

  # A method that exists leaves respond_to_missing? nothing to answer.
  assert_false cls.new.respond_to?(:gone)
  assert_true cls.new.respond_to?(:no_such_method)

  # Hiding it changes nothing: what the build does not implement is answered
  # before visibility is weighed, at either visibility asked for.
  hidden = Class.new(TestNotImplement) do
    private :gone
    def respond_to_missing?(name, priv = false)
      true
    end
  end
  assert_false hidden.new.respond_to?(:gone)
  assert_false hidden.new.respond_to?(:gone, true)
end

class RespondToVisibility
  def pub; end
  private def priv; end
  protected def prot; end

  def later; end
  def again; end
  private :later, :again
  public :again

  alias_method :priv_alias, :priv

  def self.smeth; end
  class << self
    private def shidden; end
  end
end

class RespondToVisibilityChild < RespondToVisibility; end

module RespondToVisibilityModule
  def mpub; end
  private def mpriv; end
  protected def mprot; end
end

class RespondToVisibilityIncluder
  include RespondToVisibilityModule
end

module RespondToVisibilityPrepended
  private def ppriv; end
end

class RespondToVisibilityPrepender
  prepend RespondToVisibilityPrepended
end

assert('Kernel#respond_to? weighs how the method may be called') do
  obj = RespondToVisibility.new

  assert_true  obj.respond_to?(:pub)
  assert_true  obj.respond_to?(:pub, true)

  # A method a call with a receiver cannot reach is not one the object
  # responds to, unless the second parameter asks for it.
  assert_false obj.respond_to?(:priv)
  assert_true  obj.respond_to?(:priv, true)
  assert_false obj.respond_to?(:prot)
  assert_true  obj.respond_to?(:prot, true)

  # the visibility a name carries is what counts, however it got there,
  # and it is the one it carries now
  assert_false obj.respond_to?(:later)
  assert_true  obj.respond_to?(:later, true)
  assert_true  obj.respond_to?(:again)
  assert_false obj.respond_to?(:priv_alias)
  assert_true  obj.respond_to?(:priv_alias, true)

  # a singleton method is public where the surrounding scope said nothing,
  # and private where its own class body said so
  assert_true  RespondToVisibility.respond_to?(:smeth)
  assert_false RespondToVisibility.respond_to?(:shidden)
  assert_true  RespondToVisibility.respond_to?(:shidden, true)

  # the answer comes from wherever the method is found
  child = RespondToVisibilityChild.new
  assert_false child.respond_to?(:priv)
  assert_true  child.respond_to?(:priv, true)

  includer = RespondToVisibilityIncluder.new
  assert_true  includer.respond_to?(:mpub)
  assert_false includer.respond_to?(:mpriv)
  assert_true  includer.respond_to?(:mpriv, true)
  assert_false includer.respond_to?(:mprot)
  assert_true  includer.respond_to?(:mprot, true)

  prepender = RespondToVisibilityPrepender.new
  assert_false prepender.respond_to?(:ppriv)
  assert_true  prepender.respond_to?(:ppriv, true)

  # the private methods mruby itself defines answer the same way
  assert_false obj.respond_to?(:initialize)
  assert_true  obj.respond_to?(:initialize, true)
  assert_false obj.respond_to?(:method_missing)
  assert_false obj.respond_to?(:respond_to_missing?)
end

class RespondToHidden
  private def hidden; end

  def asked; @asked; end

  def respond_to_missing?(name, include_private = false)
    @asked = [name, include_private]
    name == :hidden
  end
end

class RespondToRefused < RespondToHidden
  def respond_to_missing?(name, include_private = false)
    @asked = [name, include_private]
    false
  end
end

assert('Kernel#respond_to? leaves a method out of reach to respond_to_missing?') do
  obj = RespondToHidden.new
  assert_true obj.respond_to?(:hidden)
  assert_equal [:hidden, false], obj.asked

  # the second parameter is handed over as it was given
  refused = RespondToRefused.new
  assert_false refused.respond_to?(:hidden)
  assert_equal [:hidden, false], refused.asked

  # a method the second parameter reaches is answered without asking
  reached = RespondToRefused.new
  assert_true reached.respond_to?(:hidden, true)
  assert_nil reached.asked
end

class RespondToMissingUndefined
  def pub; end
  private def priv; end
  undef_method :respond_to_missing?
end

class RespondToMissingClaims
  def respond_to_missing?(name, include_private = false)
    true
  end
end

class RespondToMissingStopped < RespondToMissingClaims
  undef_method :respond_to_missing?
end

assert('Kernel#respond_to? answers false where respond_to_missing? is undefined') do
  obj = RespondToMissingUndefined.new
  # a name with no method behind it is false at either visibility asked for,
  # rather than an error about `respond_to_missing?` itself
  assert_false obj.respond_to?(:no_such_method)
  assert_false obj.respond_to?(:no_such_method, true)

  # the methods that are there answer as before
  assert_true obj.respond_to?(:pub)
  assert_false obj.respond_to?(:priv)
  assert_true obj.respond_to?(:priv, true)

  # the undefinition stops the lookup, so a superclass that would have
  # claimed the name is not asked either
  assert_true RespondToMissingClaims.new.respond_to?(:no_such_method)
  assert_false RespondToMissingStopped.new.respond_to?(:no_such_method)
end

assert('an unimplemented method can be overridden, aliased and undefined') do
  overridden = Class.new(TestNotImplement) do
    def gone
      :here
    end
  end
  assert_true overridden.new.respond_to?(:gone)
  assert_equal :here, overridden.new.gone

  aliased = Class.new(TestNotImplement) do
    alias_method :also_gone, :gone
  end
  assert_false aliased.new.respond_to?(:also_gone)
  assert_raise(NotImplementedError) { aliased.new.also_gone }

  undefined = Class.new(TestNotImplement) do
    undef_method :gone
  end
  assert_false undefined.new.respond_to?(:gone)
  assert_raise(NoMethodError) { undefined.new.gone }
end

assert('an unimplemented method reports itself by name') do
  assert_raise_with_message(NotImplementedError,
                            'gone() function is unimplemented on this machine') do
    TestNotImplement.new.gone
  end
end

assert('mrb_notimplement() raises where there is no method name to report') do
  # The name comes from the frame the call is made on, and a call that does not
  # come from a method has none. Ruby cannot build such a frame; TestNotImplement
  # makes the call from its own init function and records what came back.
  assert_true TestNotImplement::NAMELESS_RAISED
  assert_kind_of NotImplementedError, TestNotImplement::NAMELESS_RESULT
  assert_equal 'function is unimplemented on this machine',
               TestNotImplement::NAMELESS_RESULT.message
end

assert('Kernel#to_s', '15.3.1.3.46') do
  assert_equal to_s.class, String
end

module KernelToSTestLongName
  class Middle
    class Inner; end
  end
end

assert('Kernel#to_s with a class inside the class') do
  s = KernelToSTestLongName::Middle.new.to_s
  assert_equal '#<KernelToSTestLongName::Middle:0x', s[0, 34]
  s = KernelToSTestLongName::Middle::Inner.new.to_s
  assert_equal '#<KernelToSTestLongName::Middle::Inner:0x', s[0, 41]
end

assert('Kernel#!=') do
  str1 = "hello"
  str2 = str1
  str3 = "world"

  assert_false (str1[1] != 'e')
  assert_true (str1 != str3)
  assert_false (str2 != str1)
end

# operator "!~" is defined in ISO Ruby 11.4.4.
assert('Kernel#!~') do
  x = "x"
  def x.=~(other)
    other == "x"
  end
  assert_false x !~ "x"
  assert_true  x !~ "z"

  y = "y"
  def y.=~(other)
    other == "y"
  end
  def y.!~(other)
    other == "not y"
  end
  assert_false y !~ "y"
  assert_false y !~ "z"
  assert_true  y !~ "not y"

  # the answer is a truth value read off what `=~` returned, not that value
  z = "z"
  def z.=~(other)
    other == "z" ? 0 : nil
  end
  assert_false z !~ "z"
  assert_true  z !~ "not z"

  # an exception raised by `=~` is the answer to `!~`
  e = "e"
  def e.=~(other)
    raise ArgumentError, "no match for you"
  end
  assert_raise(ArgumentError) { e !~ "e" }

  # `=~` may ask another object the same question while answering
  class Test4NotMatchPeer
    def =~(other)
      other == "b"
    end
  end
  class Test4NotMatch
    def =~(other)
      Test4NotMatchPeer.new !~ other
    end
  end
  assert_true  Test4NotMatch.new !~ "b"
  assert_false Test4NotMatch.new !~ "c"
end

assert('Kernel#respond_to_missing?') do
  class Test4RespondToMissing
    def respond_to_missing?(method_name, include_private = false)
      method_name == :a_method
    end
  end

  assert_true Test4RespondToMissing.new.respond_to?(:a_method)
  assert_false Test4RespondToMissing.new.respond_to?(:no_method)
end

assert('stack extend') do
  def recurse(count, stop)
    return count if count > stop
    recurse(count+1, stop)
  end

  assert_equal 6, recurse(0, 5)
end

assert('Kernel module functions') do
  # the qualified form reaches the module function
  assert_raise(ArgumentError) { Kernel.raise ArgumentError }
  assert_false Kernel.block_given?
  assert_false Kernel.iterator?

  # while the instance-side copies stay private
  obj = Object.new
  assert_raise(NoMethodError) { obj.raise ArgumentError }
  assert_raise(NoMethodError) { obj.block_given? }
  assert_raise(NoMethodError) { obj.loop }

  # and unrelated modules do not gain them
  assert_raise(NoMethodError) { Comparable.raise ArgumentError }
end

assert('an instance variable read on true, false or nil') do
  # under word boxing with a 2-bit tag, false, true and undef carry no tag
  # bit and were taken for object pointers
  assert_nil true.instance_eval { @a }
  assert_nil false.instance_eval { @a }
  assert_nil nil.instance_eval { @a }
end

assert('Kernel#dup and #clone call initialize_dup and initialize_clone') do
  c = Class.new do
    attr_reader :log
    def initialize_copy(o); @log = [:copy]; super; end
    def initialize_dup(o); super; @log += [:dup]; end
    def initialize_clone(o); super; @log += [:clone]; end
  end
  assert_equal [:copy, :dup], c.new.dup.log
  assert_equal [:copy, :clone], c.new.clone.log
  assert_raise(NoMethodError) { c.new.initialize_dup(c.new) }
end

assert('Module#dup calls initialize_dup, not initialize_clone') do
  c = Class.new(Module) do
    attr_reader :log
    def initialize_dup(o); super; @log = :dup; end
    def initialize_clone(o); super; @log = :clone; end
  end
  assert_equal :dup, c.new.dup.log
  assert_equal :clone, c.new.clone.log
end

assert('Module#dup does not call a hook that is a singleton method') do
  [Module.new, Class.new].each do |m|
    class << m
      attr_reader :log
      def initialize_copy(o); super; @log = :copy; end
      def initialize_dup(o); super; @log = :dup; end
      def initialize_clone(o); super; @log = :clone; end
    end
    assert_nil m.dup.log
    assert_equal :clone, m.clone.log
  end
end

assert('Module#initialize_copy does not modify a frozen module') do
  o = Module.new
  def o.foo; end
  m = Module.new.freeze
  assert_raise(FrozenError) { m.__send__(:initialize_copy, o) }
  assert_false m.respond_to?(:foo)
  assert_same m, m.__send__(:initialize_copy, m)
end

assert('a copied singleton class is attached to the copy') do
  [[Module.new, :dup], [Module.new, :clone], [Class.new, :dup], [Object.new, :clone]].each do |o, m|
    def o.singleton_method_added(_); $singleton_method_added_to = self; end
    copy = o.__send__(m)
    def copy.foo; end
    assert_same copy, $singleton_method_added_to
  end
ensure
  $singleton_method_added_to = nil
end

assert('initialize_dup and initialize_clone may freeze the copy') do
  [Object.new, Module.new].each do |o|
    class << o
      def initialize_clone(o); super; freeze; end
    end
    assert_true o.clone.frozen?
  end
  c = Class.new(Module) do
    def initialize_dup(o); super; freeze; end
  end
  assert_true c.new.dup.frozen?
  assert_false Module.new.freeze.dup.frozen?
  assert_true Module.new.freeze.clone.frozen?
end

assert('Kernel#clone with freeze:') do
  o = Object.new
  def o.x; 1; end
  f = o.clone(freeze: true)
  assert_true f.frozen?
  assert_equal 1, f.x
  assert_false o.frozen?
  assert_true f.clone(freeze: nil).frozen?
  assert_false o.clone(freeze: nil).frozen?
  assert_false f.clone(freeze: false).frozen?
  assert_equal 1, f.clone(freeze: false).x
  # the singleton class of the copy is as frozen as the copy
  assert_raise(FrozenError) { def f.y; end }
  g = f.clone
  assert_raise(FrozenError) { def g.y; end }
  g = f.clone(freeze: false)
  def g.y; 2; end
  assert_equal 2, g.y

  a = [1].freeze.clone(freeze: false)
  a << 2
  assert_equal [1, 2], a
  assert_false "a".freeze.clone(freeze: false).frozen?
  assert_true a.clone(freeze: true).frozen?
  assert_true Class.new.clone(freeze: true).frozen?
  assert_false Module.new.freeze.clone(freeze: false).frozen?

  [1, :a, nil, true].each do |v|
    assert_same v, v.clone(freeze: true)
    assert_raise(ArgumentError) { v.clone(freeze: false) }
  end
  assert_raise(ArgumentError) { o.clone(freeze: 1) }
  assert_raise(ArgumentError) { o.clone(frozen: true) }
  assert_raise(ArgumentError) { o.clone(true) }
  assert_raise(ArgumentError) { o.dup(freeze: true) }
end

assert('Kernel#clone passes freeze: to initialize_clone') do
  c = Class.new do
    attr_reader :log
    def initialize_copy(o); @copied = true; end
    def initialize_clone(o, **kw)
      super
      @log = [kw, @copied]
    end
  end
  assert_equal [{}, true], c.new.clone.log
  assert_equal [{}, true], c.new.clone(freeze: nil).log
  assert_equal [{freeze: true}, true], c.new.clone(freeze: true).log
  assert_equal [{freeze: false}, true], c.new.freeze.clone(freeze: false).log

  d = Class.new { def initialize_clone(o); super; end }
  assert_false d.new.clone.frozen?
  assert_raise(ArgumentError) { d.new.clone(freeze: true) }
  # a method in C that takes no keywords
  e = Class.new { alias_method :initialize_clone, :initialize_copy }
  assert_raise(ArgumentError) { e.new.clone(freeze: true) }
end

assert('Kernel#inspect with instance_variables_to_inspect') do
  c = Class.new do
    def initialize(names); @names = names; @a = 1; @b = 2; end
    private
    def instance_variables_to_inspect; @names; end
  end
  vars = ->(names) { s = c.new(names).inspect; (i = s.index(' ')) ? s[i..] : '' }
  assert_equal ' @a=1>', vars[[:@a]]
  assert_equal ' @a=1, @b=2>', vars[[:@b, :@none, :@a]]
  assert_equal '', vars[[]]
  assert_equal '', vars[['@a']]
  assert_include vars[nil], '@names=nil'
  assert_raise(TypeError) { vars[:@a] }

  o = Object.new
  assert_nil o.__send__(:instance_variables_to_inspect)
  assert_raise(NoMethodError) { o.instance_variables_to_inspect }
end

assert('Kernel#inspect overridden with super') do
  c = Class.new do
    attr_writer :a
    def inspect; "<1 #{super}>"; end
  end
  d = Class.new(c) do
    def inspect; "<2 #{super}>"; end
  end
  o = d.new
  o.a = 1
  assert_equal "<2 <1 #<", o.inspect[0, 8]
  assert_include o.inspect, "@a=1>"

  o.a = o
  assert_include o.inspect, "@a=<2 <1 #<"
  assert_include o.inspect, " ...>"
end

assert('Kernel#inspect called through an alias by its override') do
  c = Class.new do
    def initialize; @a = 1; end
    alias old_inspect inspect
    def inspect; "<#{old_inspect}>"; end
  end
  assert_include c.new.inspect, "@a=1>"
end

assert('Kernel#<=> overridden with super') do
  c = Class.new { def <=>(other); super; end }
  o = c.new
  assert_equal 0, o <=> o
  assert_nil o <=> c.new
end

assert('Kernel#<=> with nil from a == that another <=> asks') do
  c = Class.new do
    def ==(other); other.nil? || (self <=> nil) == 0; end
  end
  assert_equal 0, c.new <=> Object.new
end
