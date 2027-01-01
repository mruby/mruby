class Base
  def foo() :base end
end

class Derived < Base
  def foo() :derived end
end

class Interpreter
  attr_accessor :ret

  def do_a() @ret += "there, "; end
  def do_d() @ret += "Hello ";  end
  def do_e() @ret += "!\n";     end
  def do_v() @ret += "Dave";    end
  Dispatcher = {
    "a" => instance_method(:do_a),
    "d" => instance_method(:do_d),
    "e" => instance_method(:do_e),
    "v" => instance_method(:do_v)
  }
  def interpret(string)
    @ret = ""
    string.split("").each {|b| Dispatcher[b].bind(self).call }
  end
end

assert 'demo' do
  interpreter = Interpreter.new
  interpreter.interpret('dave')
  assert_equal "Hello there, Dave!\n", interpreter.ret
end

assert 'Method#arity and #parameters of an accessor' do
  readers_and_writers = ->(o, *names) do
    names.each do |name|
      m = o.method(name)
      assert_equal [0, []], [m.arity, m.parameters]
      assert_equal 0, m.unbind.arity
      next unless o.respond_to?("#{name}=")
      m = o.method("#{name}=")
      assert_equal [1, [[:req]]], [m.arity, m.parameters]
      assert_equal 1, m.unbind.arity
      assert_equal 5, m.call(5)
      assert_equal 5, o.__send__(name)
      assert_raise(ArgumentError) { m.call }
      assert_raise(ArgumentError) { m.call(1, 2) }
    end
  end

  # a method of its own in C
  assert_equal [1, [[:req]]], [1.method(:+).arity, 1.method(:+).parameters]

  c = Class.new do
    attr_accessor :a
    alias b a
    alias b= a=
  end
  readers_and_writers.(c.new, :a, :b)
  if Object.const_defined?(:Struct)
    readers_and_writers.(Struct.new(:a, :b).new(1, 2), :a, :b)
  end
  if Object.const_defined?(:Data)
    readers_and_writers.(Data.define(:a, :b, :c, :d, :e).new(1, 2, 3, 4, 5), :a, :e)
  end
end

assert 'Method#arity' do
  Class.new {
    attr_accessor :done
    def initialize; @done = false; end
    def m0() end
    def m1(a) end
    def m2(a, b) end
    def mo1(a = nil, &b) end
    def mo2(a, b = nil) end
    def mo3(*a) end
    def mo4(a, *b, &c) end
    def mo5(a, *b, c) end
    def mo6(a, *b, c, &d) end
    def mo7(a, b = nil, *c, d, &e) end
    def ma1((a), &b) nil && a end
    def mk1(a, k: nil) end
    def mk2(a, k:) end
    def mk3(a, **k) end
    def mk4(*a, k:) end
    def mk5(k: 1) end
    def mk6(a, b = 1, k:, j: 2) end

    def run
      assert_equal(0, method(:m0).arity)
      assert_equal(1, method(:m1).arity)
      assert_equal(2, method(:m2).arity)
      assert_equal(-1, method(:mo1).arity)
      assert_equal(-2, method(:mo2).arity)
      assert_equal(-1, method(:mo3).arity)
      assert_equal(-2, method(:mo4).arity)
      assert_equal(-3, method(:mo5).arity)
      assert_equal(-3, method(:mo6).arity)
      assert_equal(-3, method(:mo7).arity)
      assert_equal(1, method(:ma1).arity)
      assert_equal(-2, method(:mk1).arity)
      assert_equal(2, method(:mk2).arity)
      assert_equal(-2, method(:mk3).arity)
      assert_equal(-2, method(:mk4).arity)
      assert_equal(-1, method(:mk5).arity)
      assert_equal(-3, method(:mk6).arity)

      assert_equal(-2, method(:__send__).arity)
      assert_equal(-1, method(:nothing).arity)
    end

    def respond_to_missing?(m, b)
      m == :nothing
    end
  }.new.run
end

assert 'Method and UnboundMethod should not be have a `new` method' do
  assert_raise(NoMethodError){ Method.new }
  assert_raise(NoMethodError){ UnboundMethod.new }
end

assert 'instance' do
  assert_kind_of Method, 1.method(:+)
  assert_kind_of UnboundMethod, Integer.instance_method(:+)
end

assert 'Method#hash and UnboundMethod#hash agree with eql?' do
  m1 = 1.method(:+)
  m2 = 1.method(:+)
  assert_true m1.eql?(m2)
  assert_equal m1.hash, m2.hash
  assert_equal :found, {m1 => :found}[m2]

  u1 = Integer.instance_method(:+)
  u2 = Integer.instance_method(:+)
  assert_true u1.eql?(u2)
  assert_equal u1.hash, u2.hash
  assert_equal :found, {u1 => :found}[u2]
end

assert 'Method#call' do
  assert_equal 3, 1.method(:+).call(2)
  assert_equal "ab", "a".method(:+)["b"]
  klass = Class.new {
    def foo; 42; end
  }
  klass2 = Class.new(klass) {
    def foo; super; end
  }
  assert_equal 42, klass2.new.method(:foo).call

  i = Class.new {
    def bar
      yield 3
    end
  }.new
  assert_raise(LocalJumpError) { i.method(:bar).call }
  assert_equal 3, i.method(:bar).call { |i| i }

  assert_raise(ArgumentError) { nil.method(:__id__).call nil, 1 }
  assert_raise(ArgumentError) { nil.method(:__id__).call nil, opts: 1 }
end

assert 'Method#call for regression' do
  obj = BasicObject.new
  assert_equal String, Kernel.instance_method(:inspect).bind(obj).call().class, "https://github.com/ksss/mruby-method/issues/4"
end

assert 'Method#call with undefined method' do
  c = Class.new {
    attr_accessor :m, :argv
    def respond_to_missing?(m, b)
      m == :foo
    end

    def method_missing(m, *argv)
      @m = m
      @argv = argv
      super
    end
  }
  cc = c.new
  assert_raise(NameError) { cc.method(:nothing) }
  assert_kind_of Method, cc.method(:foo)
  assert_raise(NoMethodError) { cc.method(:foo).call(:arg1, :arg2) }
  assert_equal :foo, cc.m
  assert_equal [:arg1, :arg2], cc.argv

  cc = c.new
  m = cc.method(:foo)
  c.class_eval do
    def foo
      :ng
    end
  end
  assert_raise(NoMethodError) { m.call(:arg1, :arg2) }
end

assert 'Method#call with undefined method -- only kwargs' do
  c = Class.new {
    attr_accessor :m, :argv, :kwargs
    def respond_to_missing?(m, b)
      m == :foo
    end

    def method_missing(m, *argv, **kwargs)
      @m = m
      @argv = argv
      @kwargs = kwargs
      super
    end
  }
  cc = c.new
  assert_kind_of Method, cc.method(:foo)

  # Calling cc.method(:foo) works
  assert_raise(NoMethodError) { cc.method(:foo).call(kwarg1: :val1, kwarg2: :val2) }
  assert_equal :foo, cc.m
  assert_equal [], cc.argv
  assert_equal({ kwarg1: :val1, kwarg2: :val2 }, cc.kwargs)

  # calling cc.foo fails
  assert_raise(NoMethodError) { cc.foo(kwarg1: :val1, kwarg2: :val2) }
  assert_equal :foo, cc.m
  assert_equal [], cc.argv
  assert_equal({ kwarg1: :val1, kwarg2: :val2 }, cc.kwargs)
end

assert 'Method#source_location' do
  skip if proc{}.source_location.nil?

  filename = __FILE__
  klass = Class.new

  lineno = __LINE__ + 1
  klass.define_method(:find_me_if_you_can) {}
  assert_equal [filename, lineno], klass.new.method(:find_me_if_you_can).source_location

  lineno = __LINE__ + 1
  class <<klass; define_method(:s_find_me_if_you_can) {}; end
  assert_equal [filename, lineno], klass.method(:s_find_me_if_you_can).source_location

  klass = Class.new { def respond_to_missing?(m, b); m == :nothing; end }
  assert_nil klass.new.method(:nothing).source_location
end

assert 'UnboundMethod#source_location' do
  skip if proc{}.source_location.nil?

  filename = __FILE__
  klass = Class.new {
    def respond_to_missing?(m, b)
      m == :nothing
    end
  }

  lineno = __LINE__ + 1
  klass.define_method(:find_me_if_you_can) {}
  assert_equal [filename, lineno], klass.instance_method(:find_me_if_you_can).source_location
  assert_nil klass.new.method(:nothing).unbind.source_location
end

assert 'Method#parameters' do
  klass = Class.new {
    def foo(a, b=nil, *c) end
    def respond_to_missing?(m, b)
      m == :missing
    end
  }
  assert_equal [[:req, :a], [:opt, :b], [:rest, :c]], klass.new.method(:foo).parameters
  assert_equal [[:rest]], klass.new.method(:missing).parameters
end

assert 'UnboundMethod#parameters' do
  klass = Class.new {
    def foo(a, b=nil, *c) end
    def respond_to_missing?(m, b)
      m == :nothing
    end
  }
  assert_equal [[:req, :a], [:opt, :b], [:rest, :c]], klass.instance_method(:foo).parameters
  assert_equal [[:rest]], klass.new.method(:nothing).unbind.parameters
end

assert 'Method#to_proc' do
  m = 3.method(:+)
  assert_kind_of Proc, m.to_proc
  assert_equal 7, m.call(4)

  o = Object.new
  def o.foo(a, b=nil, *c)
    [a, b, c]
  end
  assert_equal [:bar, nil, []], o.method(:foo).to_proc.call(:bar)
  assert_equal o.method(:foo).arity, o.method(:foo).to_proc.arity

  def o.bar
    yield 39
  end
  assert_equal 42, o.bar(&3.method(:+))

  def o.baz(x, y, z, *w, u:, v:, **opts, &blk)
    { x:, y:, z:, w:, u:, v:, opts:, blk: }
  end
  blk = -> { }
  values = { x: 1, y: 2, z: 3, w: [4, 5, 6], u: 7, v: 8, opts: { s: 9, t: 10 }, blk: blk }
  assert_equal values, o.method(:baz).to_proc.call(1, 2, 3, 4, 5, 6, u: 7, v: 8, s: 9, t: 10, &blk)
  assert_equal values, o.method(:baz).to_proc.call(1, 2, 3, 4, 5, 6, **{ u: 7, v: 8, s: 9, t: 10 }, &blk)
  assert_equal values, o.method(:baz).to_proc.call(*[1, 2, 3, 4, 5, 6], u: 7, v: 8, s: 9, t: 10, &blk)
  assert_equal values, o.method(:baz).to_proc.call(*[1, 2, 3, 4, 5, 6], **{ u: 7, v: 8, s: 9, t: 10 }, &blk)

  assert_raise(ArgumentError) { nil.method(:__id__).to_proc.call nil, 1 }
  assert_raise(ArgumentError) { nil.method(:__id__).to_proc.call nil, opts: 1 }
end

assert 'Method#to_proc answers arity and parameters as the method' do
  o = Object.new
  def o.none; end
  def o.one(a) a end
  def o.two(a, b) [a, b] end
  def o.opt(a, b=1) end
  def o.rest(*a) end
  def o.keyreq(a, k:) end
  def o.key(a, k: 1, &b) end
  def o.take(&b) b end

  [:none, :one, :two, :opt, :rest, :keyreq, :key].each do |name|
    m = o.method(name)
    assert_equal m.arity, m.to_proc.arity, name.to_s
    assert_equal m.parameters, m.to_proc.parameters, name.to_s
    assert_equal m.arity, o.take(&m).arity, name.to_s
  end
  assert_equal [0, 1, 2, -2, -1, 2, -2], [:none, :one, :two, :opt, :rest, :keyreq, :key].map {|name| o.method(name).to_proc.arity }
  assert_equal 1, 3.method(:+).to_proc.arity

  # a copy, and a method made from the proc
  pr = o.method(:two).to_proc
  assert_equal 2, pr.dup.arity
  assert_equal 2, pr.clone.arity
  c = Class.new { define_method(:two, &pr) }
  assert_equal 2, c.new.method(:two).arity
  assert_equal o.method(:two).parameters, c.new.method(:two).parameters
  assert_equal 2, c.new.method(:two).to_proc.arity

  assert_equal [1, 2], pr.curry[1][2]

  # a method that respond_to_missing? answers for takes anything
  def o.respond_to_missing?(name, priv) name == :nothing end
  assert_equal(-1, o.method(:nothing).to_proc.arity)

  # other procs answer for themselves
  assert_equal 2, proc {|x, y| }.arity
  assert_equal [[:req, :x]], lambda {|x| }.parameters
end

assert 'Method#to_proc replaced' do
  m = 3.method(:+)
  original = m.to_proc
  Method.class_eval do
    alias_method :__test_to_proc, :to_proc
    def to_proc; lambda {|x, y, z| } end
  end
  begin
    # the lambda of the replacement answers for itself, the one made before
    # for the method
    assert_equal 3, m.to_proc.arity
    assert_equal [[:req, :x], [:req, :y], [:req, :z]], m.to_proc.parameters
    assert_equal 1, original.arity
  ensure
    Method.class_eval do
      alias_method :to_proc, :__test_to_proc
      remove_method :__test_to_proc
    end
  end
  assert_equal 1, m.to_proc.arity
end

assert 'to_s' do
  o = Object.new
  def o.foo; end
  m = o.method(:foo)
  assert_match("#<UnboundMethod: #{ class << o; self; end.inspect }#foo*>", m.unbind.inspect)

  c = Class.new
  c.class_eval { def foo; end; }
  m = c.new.method(:foo)
  assert_match("#<Method: #{ c.inspect }#foo*>", m.inspect)
  m = c.instance_method(:foo)
  assert_match("#<UnboundMethod: #{ c.inspect }#foo*>", m.inspect)

  # one made private in a subclass is no alias
  m = Class.new(c) { private :foo }.instance_method(:foo)
  assert_not_include(m.inspect, "foo(foo)")
end

assert 'owner' do
  c = Class.new do
    def foo; end
    def self.bar; end
  end
  m = Module.new do
    def baz; end
  end
  c.include(m)
  c2 = Class.new(c)

  assert_equal(c, c.instance_method(:foo).owner)
  assert_equal(c, c2.instance_method(:foo).owner)

  assert_equal(c, c.new.method(:foo).owner)
  assert_equal(c, c2.new.method(:foo).owner)
  assert_equal((class <<c; self; end), c2.method(:bar).owner)
end

assert 'owner missing' do
  c = Class.new do
    def respond_to_missing?(name, bool)
      name == :foo
    end
  end
  c2 = Class.new(c)
  assert_equal(c, c.new.method(:foo).owner)
  assert_equal(c2, c2.new.method(:foo).owner)
end

assert 'receiver name owner' do
  o = Object.new
  def o.foo; end
  m = o.method(:foo)
  assert_equal(o, m.receiver)
  assert_equal(:foo, m.name)
  assert_equal(class << o; self; end, m.owner)
  assert_equal(:foo, m.unbind.name)
  assert_equal(class << o; self; end, m.unbind.owner)
end

assert 'Method#unbind' do
  assert_equal(:derived, Derived.new.foo)
  um = Derived.new.method(:foo).unbind
  assert_kind_of(UnboundMethod, um)
  Derived.class_eval do
    def foo() :changed end
  end
  assert_equal(:changed, Derived.new.foo)
  assert_equal(:changed, Derived.new.foo{})
  assert_equal(:derived, um.bind(Derived.new).call)
  assert_raise(TypeError) do
    um.bind(Base.new)
  end

  # TODO:
  #  Block passed method not handled correctly with workaround.
  #  See comment near `mrb_funcall_with_block` for detail.
  # assert_equal(:derived, um.bind(Derived.new).call{})
end

assert 'Kernel#method' do
  c1 = Class.new {
    def foo; :foo; end
  }
  o = c1.new
  assert_kind_of Method, o.method(:foo)
  assert_kind_of Method, o.method('foo')
  assert_raise(TypeError) { o.method(nil) }
  assert_raise(NameError) { o.method('bar') }
  assert_raise(NameError) { o.method(:bar) }
end

assert "Module#instance_method" do
  assert_kind_of UnboundMethod, Object.instance_method(:object_id)
  assert_raise(NameError) { Object.instance_method(:nothing) }
  c = Class.new {
    def respond_to_missing?(m, b)
      false
    end
  }
  assert_raise(NameError) { c.instance_method(:nothing) }
end

assert 'Kernel#singleton_method' do
  c1 = Class.new {
    def foo; :foo; end
  }
  o = c1.new
  def o.bar; :bar; end
  assert_kind_of Method, o.method(:foo)
  assert_raise(NameError) { o.singleton_method(:foo) }
  assert_kind_of Method, o.singleton_method(:bar)
  assert_raise(TypeError) { o.singleton_method(nil) }
  m = assert_nothing_raised(NameError) { break o.singleton_method(:bar) }
  assert_equal(:bar, m.call)

  # a module of the class makes no singleton method, one of the object does
  c1.include(Module.new { def inc; :inc; end })
  assert_equal :inc, o.inc
  assert_raise(NameError) { o.singleton_method(:inc) }
  assert_raise(NameError) { c1.new.singleton_method(:inc) }
  assert_raise(NameError) { o.singleton_method(:then) }
  o.extend(Module.new { def ext; :ext; end })
  assert_equal :ext, o.singleton_method(:ext).call
end

assert 'Method#super_method' do
  o = Derived.new
  m = o.method(:foo).super_method
  assert_equal(Base, m.owner)
  assert_true(o.equal? m.receiver)
  assert_equal(:foo, m.name)
  assert_nil(m.super_method)

  c = Class.new {
    def foo; end
  }
  o = c.new
  o.extend Module.new {
    def foo; end
  }
  assert_equal c, o.method(:foo).super_method.owner
  assert_equal :foo, o.method(:foo).super_method.name
  assert_equal o, o.method(:foo).super_method.receiver
end

assert 'Method#==' do
  o = Object.new
  class << o
    def foo; end
  end
  assert_not_equal(o.method(:foo), nil)
  m = o.method(:foo)
  def m.foo; end
  # TODO: assert_not_equal(o.method(:foo), m)
  assert_equal(o.method(:foo), o.method(:foo))
  # TODO: assert_false(o.method(:foo).eql? m)
  assert_true(o.method(:foo).eql? o.method(:foo))

  assert_false(0.method(:+) == 1.method(:+))
  assert_false(0.method(:+) == 0.method(:-))
  a = 0.method(:+)
  assert_true(a.method(:==) == a.method(:eql?))
end

assert "Method#initialize_copy" do
  c = Class.new {
    def foo
    end
  }.new
  m1 = c.method(:foo)
  m2 = m1.clone
  assert_equal(m1, m2)
end

assert 'Method#===' do
  c = Class.new do
    def even(x) = x % 2 == 0
    def two(a, b) = [a, b]
  end
  even = c.new.method(:even)
  assert_true even === 2
  assert_false even === 3
  assert_equal :even, (case 4 when even then :even else :odd end)
  assert_equal [2, 4], [1, 2, 3, 4].grep(even)
  assert_raise(ArgumentError) { c.new.method(:two) === 1 }
end

assert 'Method#curry' do
  c = Class.new do
    def two(a, b) = [a, b]
    def opt(a, b = :b, *c) = [a, b, c]
    def none() = :none
  end
  two = c.new.method(:two)
  assert_equal [1, 2], two.curry[1][2]
  assert_equal [1, 2], two.curry[1, 2]
  assert_equal [1, 2], two.curry(2)[1][2]
  assert_true two.curry[1].lambda?
  assert_raise(ArgumentError) { two.curry(1) }
  assert_raise(ArgumentError) { two.curry(3) }
  assert_raise(ArgumentError) { two.curry[1, 2, 3] }

  opt = c.new.method(:opt)
  assert_equal [1, :b, []], opt.curry[1]
  assert_equal [1, 2, [3]], opt.curry(3)[1][2][3]
  assert_equal :none, c.new.method(:none).curry[]

  c.class_eval do
    def key(k: 1) = k
    def blk(a, b) = yield(a, b)
  end
  key = c.new.method(:key)
  assert_equal 1, key.curry[]
  assert_kind_of Proc, key.curry(1)
  assert_raise(ArgumentError) { key.curry(2) }
  # as in CRuby, keywords arrive as a Hash
  assert_raise(ArgumentError) { key.curry(1)[k: 2] }
  assert_equal [1, 2], two.curry(nil)[1][2]
  assert_raise(ArgumentError) { two.curry(-3) }
  assert_equal 12, c.new.method(:blk).curry[3][4] {|x, y| x * y }
end

assert "Method#<< and Method#>>" do
  obj = Object.new
  class << obj
    def mul2(n); n * 2; end
    def add3(n); n + 3; end
  end

  f = obj.method(:mul2)
  g = obj.method(:add3)

  m1 = f << g
  assert_kind_of Proc, m1
  assert_equal 16, m1.call(5)

  m2 = f >> g
  assert_kind_of Proc, m2
  assert_equal 13, m2.call(5)
end

assert 'UnboundMethod#arity' do
  c = Class.new {
    def foo(a, b)
    end

    def respond_to_missing?(m, b)
      m == :nothing
    end
  }
  assert_equal 2, c.instance_method(:foo).arity
  assert_equal(-1, c.new.method(:nothing).unbind.arity)
end

assert 'UnboundMethod#==' do
  assert_false(Integer.instance_method(:+) == Integer.instance_method(:-))
  assert_true(Integer.instance_method(:+) == Integer.instance_method(:+))
  assert_true(UnboundMethod.instance_method(:==) == UnboundMethod.instance_method(:eql?))
  skip unless Object.const_defined?(:Float)
  assert_false(Integer.instance_method(:+) == Float.instance_method(:+))
end

assert 'UnboundMethod#super_method' do
  m = Derived.instance_method(:foo)
  m = m.super_method
  assert_equal(Base.instance_method(:foo), m)
  assert_nil(m.super_method)

  m = Object.instance_method(:object_id)
  assert_nil(m.super_method)
end

assert 'Method of a class or module that has been prepended to' do
  base = Class.new { def foo; [:base]; end }
  empty = Module.new
  c = Class.new(base) {
    prepend empty
    def foo; [:c] + super; end
    def bar; end
  }
  o = c.new
  assert_equal [:c, :base], o.method(:foo).call
  assert_equal [:c, :base], o.method(:foo).unbind.bind(o).call
  assert_equal [:c, :base], c.instance_method(:foo).bind_call(o)
  assert_equal base, o.method(:foo).super_method.owner
  assert_nil o.method(:bar).super_method
  assert_nil c.instance_method(:bar).super_method

  m = Module.new {
    prepend empty
    def foo; [:m] + super; end
  }
  o = Class.new(base) { include m }.new
  assert_equal [:m, :base], o.method(:foo).call
  assert_equal base, o.method(:foo).super_method.owner
end

assert 'Method#super_method that is in a module' do
  m = Module.new { def foo; [:m] + super; end }
  base = Class.new { def foo; [:base]; end }
  c1 = Class.new(base) {
    include m
    def foo; [:c1] + super; end
  }
  # the module is among the ancestors twice
  c2 = Class.new(c1) {
    prepend m
    def foo; [:c2] + super; end
  }
  o = c2.new
  meth = o.method(:foo)
  owners, results = [], []
  while meth
    owners << meth.owner
    results << meth.call
    meth = meth.super_method
  end
  assert_equal [m, c2, c1, m, base], owners
  assert_equal [[:m, :c2, :c1, :m, :base], [:c2, :c1, :m, :base], [:c1, :m, :base], [:m, :base], [:base]], results
end

assert 'Method#super_method with a module that one class has twice' do
  b = Class.new { def foo; [:b]; end }
  a = Module.new { def foo; [:a] + super; end }
  m = Module.new { prepend a }
  d = Class.new(b) {
    include a
    prepend m
    def foo; [:d] + super; end
  }
  o = d.new
  owners = [a, d, a, b]
  results = [[:a, :d, :a, :b], [:d, :a, :b], [:a, :b], [:b]]

  meth, umeth = o.method(:foo), d.instance_method(:foo)
  4.times do |i|
    assert_equal [owners[i], results[i]], [meth.owner, meth.call]
    assert_equal [owners[i], results[i]], [umeth.owner, umeth.bind_call(o)]
    assert_equal results[i], umeth.bind(o).call
    assert_equal results[i], meth.unbind.bind(o).call
    assert_equal results[i], meth.dup.call
    meth, umeth = meth.super_method, umeth.super_method
  end
  assert_nil meth
  assert_nil umeth
end

assert 'Method of a module bound to an object of an unrelated class' do
  root = Class.new { def foo; [:root]; end }
  left = Class.new(root) { def foo; [:left] + super; end }
  right = Class.new(root) { def foo; [:right] + super; end }
  m = Module.new { def foo; [:m] + super; end }
  source = Class.new(left) {
    include m
    def foo; [:source] + super; end
  }
  o = Class.new(right) { include m }.new

  meth = source.new.method(:foo).super_method
  assert_equal [:m, :left, :root], meth.call
  assert_equal [:m, :right, :root], meth.unbind.bind(o).call
  assert_equal right, meth.unbind.bind(o).super_method.owner
  assert_equal [:m, :right, :root], source.instance_method(:foo).super_method.bind_call(o)
  assert_equal [:m, :right, :root], Class.new(left) { include m }.instance_method(:foo).bind_call(o)
end

assert 'UnboundMethod#bind' do
  m = Module.new{ def meth() :meth end }.instance_method(:meth)
  assert_raise(ArgumentError) { m.bind }
  assert_kind_of Method, m.bind(1)
  assert_kind_of Method, m.bind(:sym)
  assert_kind_of Method, m.bind(Object.new)
  assert_equal(:meth, m.bind(1).call)
  assert_equal(:meth, m.bind(:sym).call)
  assert_equal(:meth, m.bind(Object.new).call)
  sc = nil
  Class.new {
    sc = class << self
      def foo
      end
      self
    end
  }
  assert_raise(TypeError) { sc.instance_method(:foo).bind([]) }
  assert_raise(TypeError) { Array.instance_method(:each).bind(1) }
  assert_kind_of Method, Object.instance_method(:object_id).bind(Object.new)
end

assert 'UnboundMethod#bind_call' do
  m = Array.instance_method(:size)
  assert_equal(:size, m.name)
  assert_equal(0, m.bind_call([]))
  assert_equal(1, m.bind_call([1]))
  assert_equal(2, m.bind_call([1,2]))

  o = Object.new
  def m(x, y, z, *w, u:, v:, **opts, &blk)
    { x:, y:, z:, w:, u:, v:, opts:, blk: }
  end
  m = o.method(:m).unbind
  blk = -> { }
  values = { x: 1, y: 2, z: 3, w: [4, 5, 6], u: 7, v: 8, opts: { s: 9, t: 10 }, blk: blk }
  assert_equal values, m.bind_call(o, 1, 2, 3, 4, 5, 6, u: 7, v: 8, s: 9, t: 10, &blk)
  assert_equal values, m.bind_call(o, 1, 2, 3, 4, 5, 6, **{ u: 7, v: 8, s: 9, t: 10 }, &blk)
  assert_equal values, m.bind_call(o, *[1, 2, 3, 4, 5, 6], u: 7, v: 8, s: 9, t: 10, &blk)
  assert_equal values, m.bind_call(o, *[1, 2, 3, 4, 5, 6], **{ u: 7, v: 8, s: 9, t: 10 }, &blk)
  assert_raise(ArgumentError) { m.bind_call }

  assert_raise(ArgumentError) { BasicObject.instance_method(:__id__).bind_call nil, 1 }
  assert_raise(ArgumentError) { BasicObject.instance_method(:__id__).bind_call nil, opts: 1 }
end

assert 'Method#original_name and UnboundMethod#original_name' do
  a = Class.new {
    def orig; end
    alias_method :once, :orig
    alias_method :twice, :once
  }
  b = Class.new(a) {
    alias_method :inherited, :twice
    define_method(:copied, a.instance_method(:once))
    define_method(:defined) {}
  }

  assert_equal :orig, a.instance_method(:orig).original_name
  assert_equal :orig, a.instance_method(:once).original_name
  assert_equal :once, a.instance_method(:once).name
  assert_equal :orig, a.instance_method(:twice).original_name
  assert_equal :orig, b.instance_method(:inherited).original_name
  assert_equal :orig, b.instance_method(:copied).original_name
  assert_equal :defined, b.instance_method(:defined).original_name

  assert_equal :orig, b.new.method(:inherited).original_name
  assert_equal :orig, b.new.method(:inherited).unbind.original_name
  assert_equal :orig, a.instance_method(:once).bind(a.new).original_name

  # a method written in C, and one only respond_to_missing? knows
  assert_equal :upcase, 'a'.method(:upcase).original_name
  c = Class.new { def respond_to_missing?(*) = true }
  assert_equal :nothing, c.new.method(:nothing).original_name
end

assert 'Method#parameters and #arity on aliased methods' do
  # Regression: an alias proc carries the original method's name in body.mid
  # (not an irep), with `upper` pointing at the original proc. Both
  # mrb_proc_parameters (mruby-proc-ext) and mrb_proc_arity (core src/proc.c)
  # used to fall into their irep branch for alias procs and dereference body.mid
  # as an mrb_irep* -> SEGV / misaligned read. Both must resolve through `upper`.
  #
  # The literals below match CRuby for these positional/optional/rest/block
  # signatures (where mruby and CRuby agree), so this is independent ground
  # truth, not merely "alias == original".
  c = Class.new {
    def f0; end
    def f1(a); end
    def fopt(a, b = 1); end
    def frest(a, *b); end
    def fblk(a, &b); end
    def fmix(a, b = 1, *c, &d); end
    alias_method :a0,    :f0
    alias_method :a1,    :f1
    alias_method :aopt,  :fopt
    alias_method :arest, :frest
    alias_method :ablk,  :fblk
    alias_method :amix,  :fmix
  }
  cases = [
    # name,   parameters,                                            arity
    [:a0,    [],                                                       0],
    [:a1,    [[:req, :a]],                                             1],
    [:aopt,  [[:req, :a], [:opt, :b]],                                -2],
    [:arest, [[:req, :a], [:rest, :b]],                               -2],
    [:ablk,  [[:req, :a], [:block, :b]],                               1],
    [:amix,  [[:req, :a], [:opt, :b], [:rest, :c], [:block, :d]],     -2],
  ]
  cases.each do |name, params, arity|
    u = c.instance_method(name)
    assert_equal params, u.parameters
    assert_equal arity,  u.arity
    # the bound Method goes through the same proc paths and must agree
    b = c.new.method(name)
    assert_equal params, b.parameters
    assert_equal arity,  b.arity
  end
  # alias must equal the original it points at (parameters and arity)
  { a0: :f0, a1: :f1, aopt: :fopt, arest: :frest, ablk: :fblk, amix: :fmix }.each do |al, orig|
    assert_equal c.instance_method(orig).parameters, c.instance_method(al).parameters
    assert_equal c.instance_method(orig).arity,      c.instance_method(al).arity
  end

  # Alias-of-an-alias collapses to one proc at creation; must still resolve.
  chain = Class.new {
    def orig(x, y) end
    alias_method :a1, :orig
    alias_method :a2, :a1
  }
  assert_equal [[:req, :x], [:req, :y]], chain.instance_method(:a2).parameters
  assert_equal 2, chain.instance_method(:a2).arity

  # Aliasing a C method does NOT create an alias proc (it reuses the original
  # cfunc method), so it must behave exactly like the original and never crash.
  c2 = Class.new(String) { alias_method :up2, :upcase }
  assert_equal String.instance_method(:upcase).parameters,
               c2.instance_method(:up2).parameters
  assert_equal String.instance_method(:upcase).arity,
               c2.instance_method(:up2).arity
end

assert 'Method/UnboundMethod on C-defined (native) methods' do
  # C methods have no irep: arity/parameters come from the packed argument spec
  # (caspec) and source_location is always nil. This exercises the
  # MRB_PROC_CFUNC_P branches of mrb_proc_arity / mrb_proc_parameters and the
  # cfunc path of method_search_vm -- none of which the suite covered before.

  # source_location is nil for genuinely C-defined methods (not mrblib ones).
  assert_nil "x".method(:upcase).source_location
  assert_nil 1.method(:+).source_location
  assert_nil [].method(:push).source_location
  assert_nil String.instance_method(:upcase).source_location

  # arity: documented values for these core C methods.
  assert_equal 0,  "x".method(:length).arity   # no args
  assert_equal 1,  1.method(:+).arity          # one required
  assert_equal(-1, [].method(:push).arity)     # variadic (rest)
  assert_equal(-1, [].method(:first).arity)    # optional

  # parameters: always an Array of Arrays, never crashes; a no-arg C method
  # gives []. C-method parameter *kinds* are an approximation (names are absent,
  # and required args surface as :opt for non-strict procs), so we assert the
  # stable shape rather than pinning exact kind labels -- except :rest, which is
  # meaningful: a variadic C method must expose a rest parameter.
  assert_equal [], "x".method(:length).parameters
  [1.method(:+), [].method(:push), {}.method(:[]), [].method(:first)].each do |m|
    ps = m.parameters
    assert_true ps.is_a?(Array)
    ps.each { |p| assert_true p.is_a?(Array) }
  end
  assert_true [].method(:push).parameters.any? { |entry| entry[0] == :rest }

  # identity / metadata on a C method.
  m = "abc".method(:upcase)
  assert_equal String,  m.owner
  assert_equal :upcase, m.name
  assert_equal "abc",   m.receiver
  assert_equal "#<Method: String#upcase>", m.to_s
  assert_equal "#<UnboundMethod: String#upcase>", String.instance_method(:upcase).to_s

  # behaviour: the C function actually runs via call / [] / bind / bind_call /
  # unbind+rebind.
  assert_equal 5,  2.method(:+).call(3)
  assert_equal 5,  2.method(:+)[3]
  assert_equal 5,  Integer.instance_method(:+).bind_call(2, 3)
  assert_equal 5,  Integer.instance_method(:+).bind(2).call(3)
  assert_equal 11, 5.method(:+).unbind.bind(10).call(1)

  # eql?: equal only when bound to the SAME receiver object and same definition.
  s = "cat"
  assert_true  s.method(:upcase) == s.method(:upcase)
  assert_false s.method(:upcase) == "cat".method(:upcase)  # distinct receivers
  assert_false s.method(:upcase) == s.method(:downcase)

  # super_method resolves across C methods (Integer#to_s -> BasicObject#to_s).
  sm = 5.method(:to_s).super_method
  assert_false sm.nil?
  assert_equal :to_s, sm.name

  # binding a C UnboundMethod to an incompatible receiver still raises cleanly.
  assert_raise(TypeError) { String.instance_method(:upcase).bind(42) }
end

assert 'Method#inspect keeps the string it builds out of reach' do
  # A singleton method's receiver answers to_s while the string is built.
  skip unless Object.const_defined?(:ObjectSpace)
  seen = $method_inspect_seen = []
  o = Object.new
  def o.to_s
    ObjectSpace.each_object(String) { |s| $method_inspect_seen << s }
    "obj"
  end
  def o.foo; end
  s = o.method(:foo).inspect
  $method_inspect_seen = nil
  assert_equal "#<Method: obj.foo", s[0, 17]
  assert_false seen.any? { |x| x.equal?(s) }
end

assert('Module#public_instance_method') do
  c = Class.new do
    def pub; :pub; end
    def priv; :priv; end
    private :priv
    def prot; :prot; end
    protected :prot
  end
  assert_equal :pub, c.public_instance_method(:pub).bind(c.new).call
  assert_raise(NameError) { c.public_instance_method(:priv) }
  assert_raise(NameError) { c.public_instance_method(:prot) }
  assert_raise(NameError) { c.public_instance_method(:missing) }
end

assert('Kernel#public_method') do
  c = Class.new do
    def pub; :pub; end
    def priv; :priv; end
    private :priv
    def prot; :prot; end
    protected :prot
  end
  o = c.new
  def o.sing; :sing; end
  assert_equal :pub, o.public_method(:pub).call
  assert_equal :sing, o.public_method(:sing).call
  assert_equal "1", 1.public_method(:to_s).call
  e = assert_raise(NameError) { o.public_method(:priv) }
  assert_equal :priv, e.name
  assert_raise(NameError) { o.public_method(:prot) }
  e = assert_raise(NameError) { o.public_method(:missing) }
  assert_equal :missing, e.name
  e = assert_raise(NameError) { o.method(:missing) }
  assert_equal :missing, e.name
  assert_raise(NameError) { public_method(:puts) }
end

assert('Kernel#public_method with respond_to_missing?') do
  c = Class.new do
    def respond_to_missing?(name, include_private)
      name == :shown || (name == :hidden && include_private)
    end
    def method_missing(name, *args)
      name
    end
  end
  o = c.new
  assert_equal :shown, o.public_method(:shown).call
  # a method respond_to_missing? answers for only with include_private
  e = assert_raise(NameError) { o.public_method(:hidden) }
  assert_equal :hidden, e.name
  assert_equal :hidden, o.method(:hidden).call

  # the hook is asked once: false for public_method, true for method
  c = Class.new do
    attr_reader :calls
    def respond_to_missing?(name, include_private)
      (@calls ||= []) << include_private
      name == :shown
    end
    def method_missing(name, *args)
      name
    end
  end
  o = c.new
  o.public_method(:shown)
  assert_equal [false], o.calls
  o = c.new
  o.method(:shown)
  assert_equal [true], o.calls
end

assert('Module#define_method with a Method or UnboundMethod') do
  a = Class.new do
    def orig(x) x * 2 end
    define_method(:copy, instance_method(:orig))
    def orig(x) x * 3 end
  end
  assert_equal 4, a.new.copy(2)   # the body it was taken with
  assert_equal 6, a.new.orig(2)

  b = Class.new(a) do
    define_method(:inherited_copy, a.instance_method(:orig))
    define_method(:bound_copy, a.new.method(:orig))
  end
  assert_equal 6, b.new.inherited_copy(2)
  assert_equal 6, b.new.bound_copy(2)

  m = Module.new do
    def from_module; :from_module; end
  end
  c = Class.new do
    define_method(:any_class, m.instance_method(:from_module))
  end
  assert_equal :from_module, c.new.any_class

  e = Class.new
  assert_raise(TypeError) { e.define_method(:push, Array.instance_method(:push)) }
  assert_raise(TypeError) { e.define_method(:orig, a.new.method(:orig)) }
  assert_false e.method_defined?(:push)
  o = Object.new
  def o.single; :single; end
  assert_raise(TypeError) { e.define_method(:single, o.method(:single)) }
  (class << o; self; end).define_method(:single2, o.method(:single))
  assert_equal :single, o.single2

  assert_raise(TypeError) { Class.new { define_method(:x, 1) } }

  # a method an alias stands for
  f = Class.new do
    def orig(x) x * 2 end
    alias_method :renamed, :orig
    define_method(:from_alias, instance_method(:renamed))
    define_method(:from_bound_alias, new.method(:renamed))
  end
  assert_equal 8, f.new.from_alias(4)
  assert_equal 10, f.new.from_bound_alias(5)

  # and a super in it goes on from the class it is defined in
  g = Class.new { def m; "G"; end }
  h = Class.new(g) { def m; "H" + super; end }
  k = Class.new(h) { alias_method :m2, :m; define_method(:m3, instance_method(:m2)) }
  assert_equal "HHG", k.new.m3
end

assert('Kernel#define_singleton_method with a Method or UnboundMethod') do
  skip "no Kernel#define_singleton_method" unless Object.new.respond_to?(:define_singleton_method)
  a = Class.new do
    def self.new(*) :custom end
  end
  b = Class.new(a)
  assert_equal :custom, b.new
  assert_equal :new, b.define_singleton_method(:new, Class.instance_method(:new))
  assert_kind_of b, b.new
  assert_equal :custom, a.new

  o = Object.new
  def o.single; :single; end
  o.define_singleton_method(:single2, o.method(:single))
  assert_equal :single, o.single2

  k = Class.new { def hi; :hi; end }
  k.new.define_singleton_method(:hello, k.instance_method(:hi))
  assert_raise(TypeError) { Object.new.define_singleton_method(:hello, k.instance_method(:hi)) }

  # a class method named define_method is not what defines it
  k = Class.new do
    def self.define_method(*) :taken end
    def hi; :hi; end
  end
  o = k.new
  assert_equal :hello, o.define_singleton_method(:hello, k.instance_method(:hi))
  assert_equal :hi, o.hello
end

assert('Module#define_method with a Method takes the scope visibility') do
  a = Class.new do
    def orig; :orig; end
    private
    define_method(:priv, instance_method(:orig))
    public
    define_method(:pub, instance_method(:orig))
  end
  assert_false a.new.respond_to?(:priv)
  assert_true a.new.respond_to?(:pub)
  assert_raise(NoMethodError) { a.new.priv }
  assert_equal :orig, a.new.pub
  assert_equal :orig, a.new.__send__(:priv)
end

assert('Module#define_method with a Method and method_added') do
  $define_method_added = []
  a = Class.new do
    def self.method_added(name) $define_method_added << name end
    def orig; :orig; end
    define_method(:copy, instance_method(:orig))
  end
  assert_equal [:orig, :copy], $define_method_added
  $define_method_added = nil
  assert_equal :orig, a.new.copy
end

assert('Module#define_method with a Proc still works through mruby-method') do
  a = Class.new do
    define_method(:one) { 1 }
    define_method(:two, proc { 2 })
    private
    define_method(:three) { 3 }
  end
  assert_equal 1, a.new.one
  assert_equal 2, a.new.two
  assert_false a.new.respond_to?(:three)
  assert_raise(ArgumentError) { Class.new { define_method(:x) } }
end

assert('UnboundMethod#bind_call of a module method goes on from where it was taken') do
  # [Bug #22505]
  m = Module.new { def m; [:m, *super]; end }
  c = Class.new { prepend m; def m; [:c]; end }
  sc = Class.new(c) { prepend m; def m; [:sc, *super]; end }
  assert_equal [:m, :c], c.instance_method(:m).bind_call(sc.new)
  assert_equal [:m, :c], c.instance_method(:m).bind(sc.new).call
  assert_equal [:m, :sc, :m, :c], sc.instance_method(:m).bind_call(sc.new)
  assert_equal [:m, :sc, :m, :c], m.instance_method(:m).bind_call(sc.new)

  n = Module.new { def n; [:n, *super]; end }
  d = Class.new { def n; [:d]; end }
  e = Class.new(d) { include n }
  assert_equal [:n, :d], e.instance_method(:n).bind_call(e.new)
  assert_equal [:n, :d], n.instance_method(:n).bind_call(e.new)
end

assert('Kernel#clone with freeze: and an initialize_clone defined from a method in C') do
  c = Class.new do
    define_method(:initialize_clone, instance_method(:initialize_copy))
  end
  assert_kind_of c, c.new.clone
  assert_raise(ArgumentError) { c.new.clone(freeze: true) }
end

assert 'Method#=== called from C runs the method behind an alias' do
  # `when *[m]` calls `m === obj` from C, where the body gets a frame of its
  # own. As in the arity test above, the alias proc has no irep to run there.
  a = Class.new {
    attr_reader :seen
    def orig(x) (@seen ||= []) << [:a, x]; x == 5 end
  }
  b = Class.new(a) {
    def orig(x) (@seen ||= []) << [:b, x]; super end
    alias_method :again, :orig
  }

  obj = b.new
  m = obj.method(:again)
  assert_equal :matched, (case 5 when *[m] then :matched end)
  assert_nil (case 4 when *[m] then :matched end)
  # super goes by the name and the class of the method the alias stands for
  assert_equal [[:b, 5], [:a, 5], [:b, 4], [:a, 4]], obj.seen
end
