assert('Kernel#send', '15.3.1.3.44') do
  # test with block
  l = send(:lambda) do
    true
  end

  assert_true l.call
  assert_equal l.class, Proc
  # test with argument
  assert_true send(:respond_to?, :nil?)
  # test without argument and without block
  assert_equal send(:to_s).class, String
end

assert('Kernel#instance_variable_defined?', '15.3.1.3.20') do
  o = Object.new
  o.instance_variable_set(:@a, 1)

  assert_true o.instance_variable_defined?("@a")
  assert_false o.instance_variable_defined?("@b")
  assert_true o.instance_variable_defined?("@a"[0,2])
  assert_true o.instance_variable_defined?("@abc"[0,2])
  assert_raise(NameError) { o.instance_variable_defined?("@0") }
end

assert('Kernel#instance_variable_get', '15.3.1.3.21') do
  o = Class.new { attr_accessor :foo, :bar }.new
  o.foo = "one"
  o.bar = 2
  assert_equal("one", o.instance_variable_get(:@foo))
  assert_equal(2, o.instance_variable_get("@bar"))
  assert_equal(nil, o.instance_variable_get(:@baz))
  %w[foo @1].each do |n|
    assert_raise(NameError) { o.instance_variable_get(n) }
  end
end

assert('Kernel#instance_variable_set', '15.3.1.3.22') do
  o = Class.new { attr_reader :foo, :_bar }.new
  assert_equal("one", o.instance_variable_set(:@foo, "one"))
  assert_equal("one", o.foo)
  assert_equal(2, o.instance_variable_set("@_bar", 2))
  assert_equal(2, o._bar)
  %w[@6 @% @@a @ a].each do |n|
    assert_raise(NameError) { o.instance_variable_set(n, 1) }
  end
  assert_raise(FrozenError) { o.freeze.instance_variable_set(:@a, 2) }
  assert_raise(FrozenError, ArgumentError) { nil.instance_variable_set(:@a, 2) }
  # a type without an iv slot keeps them in a side table
  s = "abc"
  assert_equal 1, s.instance_variable_set(:@a, 1)
  assert_equal 1, s.instance_variable_get(:@a)
  assert_true s.instance_variable_defined?(:@a)
  assert_equal [:@a], s.instance_variables
  assert_equal [], "bare".instance_variables
  assert_equal [], [].instance_variables
  assert_equal [], (1..2).instance_variables
  a = []
  a.instance_variable_set(:@b, 2)
  assert_equal [:@b], a.instance_variables
  assert_equal [:@b], a.dup.instance_variables
  assert_equal 2, a.remove_instance_variable(:@b)
  assert_equal [], a.instance_variables
  assert_raise(FrozenError) { "frozen".freeze.instance_variable_set(:@a, 2) }
  assert_raise(FrozenError, ArgumentError) { 1.instance_variable_set(:@a, 2) }
  assert_raise(FrozenError, ArgumentError) { :sym.instance_variable_set(:@a, 2) }
  [true, false].each do |v|
    assert_raise(FrozenError, ArgumentError) { v.instance_variable_set(:@a, 2) }
    assert_nil v.instance_variable_get(:@a)
    assert_false v.instance_variable_defined?(:@a)
    assert_equal [], v.instance_variables
  end
end

assert('Kernel#instance_variables', '15.3.1.3.23') do
  o = Object.new
  o.instance_eval do
    @a = 11
    @b = 12
  end
  ivars = o.instance_variables

  assert_equal Array, ivars.class
  assert_equal(2, ivars.size)
  assert_true ivars.include?(:@a)
  assert_true ivars.include?(:@b)
end

assert('Kernel#methods', '15.3.1.3.31') do
  assert_equal Array, methods.class
  assert_equal [:foo], Class.new{def self.foo; end}.methods(false)
  assert_equal [], Class.new{}.methods(false)
end

assert('Kernel#private_methods', '15.3.1.3.36') do
  assert_equal Array, private_methods.class
  c = Class.new do
    private def foo
    end
  end
  assert_equal [:foo], c.new.private_methods(false)
end

assert('Kernel#protected_methods', '15.3.1.3.37') do
  assert_equal Array, protected_methods.class
  c = Class.new do
    protected def foo
    end
  end
  assert_equal [:foo], c.new.protected_methods(false)
end

assert('Kernel#public_methods', '15.3.1.3.38') do
  assert_equal Array, public_methods.class
  c = Class.new do
    def foo
    end
  end
  assert_equal [:foo], c.new.public_methods(false)
end

assert('Kernel#public_methods and #private_methods take the nearest definition') do
  a = Class.new do
    private def foo; end
    def bar; end
  end
  b = Class.new(a) do
    public def foo; end
    private def bar; end
  end
  o = b.new
  assert_include o.public_methods, :foo
  assert_not_include o.private_methods, :foo
  assert_include o.private_methods, :bar
  assert_not_include o.public_methods, :bar
  assert_not_include o.methods, :bar
end

assert('Kernel#singleton_methods', '15.3.1.3.45') do
  assert_equal singleton_methods.class, Array
end

assert('Kernel#global_variables', '15.3.1.3.14') do
  variables1 = global_variables
  assert_equal Array, variables1.class
  assert_not_include(variables1, :$kernel_global_variables_test)

  $kernel_global_variables_test = nil
  variables2 = global_variables
  assert_include(variables2, :$kernel_global_variables_test)
  assert_equal(1, variables2.size - variables1.size)
end

# Kernel.global_variables is not provided by mruby. '15.3.1.2.4'

assert('Kernel#local_variables', '15.3.1.3.28') do
  assert_equal Array, local_variables.class

  def local_var_list
    a = "hello"
    local_variables
  end

  assert_equal [:a], local_var_list

  # A `define_method` block keeps the closure it was made with, so the locals
  # it closes over are among its own; the `def` above it ends the walk.
  def local_var_dm_maker(kl)
    b = 2
    kl.send(:define_method, :dm_list) { local_variables.sort }
  end

  k = Class.new
  local_var_dm_maker(k)
  assert_equal [:b, :kl], k.new.dm_list

  # a pattern nested in a destructured parameter adds no name of its own
  def local_var_nested((((a, b)), c), d) local_variables end
  assert_equal [:a, :b, :c, :d], local_var_nested([[[1, 2]], 3], 4).sort
  def local_var_nested_blk
    Proc.new { |((x, y)), z| local_variables }.call([[1, 2]], 3)
  end
  assert_equal [:x, :y, :z], local_var_nested_blk.sort
end

# Kernel.local_variables is not provided by mruby. '15.3.1.2.7'

assert('Kernel#define_singleton_method') do
  o = Object.new
  ret = o.define_singleton_method(:test_method) do
    :singleton_method_ok
  end
  assert_equal :test_method, ret
  assert_equal :singleton_method_ok, o.test_method
  assert_raise(TypeError) { 2.define_singleton_method(:f){} }
  assert_raise(FrozenError) { [].freeze.define_singleton_method(:f){} }

  # a Proc body
  o = Object.new
  assert_equal :by_proc, o.define_singleton_method(:by_proc, Proc.new { :proc_ok })
  assert_equal :proc_ok, o.by_proc
  assert_raise(TypeError) { o.define_singleton_method(:f, 1) }
  assert_raise(ArgumentError) { o.define_singleton_method(:f) }

  # a class method named define_method is not what defines it
  k = Class.new { def self.define_method(*) :taken end }
  o = k.new
  assert_equal :by_block, o.define_singleton_method(:by_block) { :block_ok }
  assert_equal :block_ok, o.by_block
end

assert('Kernel#singleton_class') do
  o1 = Object.new
  assert_same(o1.singleton_class, class << o1; self end)

  o2 = Object.new
  sc2 = class << o2; self end
  assert_same(o2.singleton_class, sc2)

  o3 = Object.new
  sc3 = o3.singleton_class
  o3.freeze
  assert_predicate(sc3, :frozen?)

  assert_predicate(Object.new.freeze.singleton_class, :frozen?)
end

def labeled_module(name, &block)
  Module.new do
    (class <<self; self end).class_eval do
      define_method(:to_s) { name }
      alias_method :inspect, :to_s
    end
    class_eval(&block) if block
  end
end

def labeled_class(name, supklass = Object, &block)
  Class.new(supklass) do
    (class <<self; self end).class_eval do
      define_method(:to_s) { name }
      alias_method :inspect, :to_s
    end
    class_eval(&block) if block
  end
end

assert('Module#class_variable_defined?', '15.2.2.4.16') do
  class Test4ClassVariableDefined
    @@cv = 99
  end

  assert_true Test4ClassVariableDefined.class_variable_defined?(:@@cv)
  assert_false Test4ClassVariableDefined.class_variable_defined?(:@@noexisting)
  assert_raise(NameError) { Test4ClassVariableDefined.class_variable_defined?("@@2") }

  # shared empty iv_tbl (include)
  m = Module.new
  c = Class.new{include m}
  m.class_variable_set(:@@cv2, 2)
  assert_true c.class_variable_defined?(:@@cv2)

  # shared empty iv_tbl (prepend)
  m = Module.new
  c = Class.new{prepend m}
  m.class_variable_set(:@@cv2, 2)
  assert_true c.class_variable_defined?(:@@cv2)
end

assert('Module#class_variable_get', '15.2.2.4.17') do
  class Test4ClassVariableGet
    @@cv = 99
  end

  assert_equal 99, Test4ClassVariableGet.class_variable_get(:@@cv)
  assert_raise(NameError) { Test4ClassVariableGet.class_variable_get(:@@a) }
  %w[@@a? @@! @a a].each do |n|
    assert_raise(NameError) { Test4ClassVariableGet.class_variable_get(n) }
  end

  # shared empty iv_tbl (include)
  m = Module.new
  class Test4ClassVariableGet end
  Test4ClassVariableGet.include m
  m.class_variable_set(:@@cv2, 2)
  assert_equal 2, Test4ClassVariableGet.class_variable_get(:@@cv2)
  class Test4ClassVariableGet
    assert_equal 2, @@cv2
  end

  # shared empty iv_tbl (prepend)
  m = Module.new
  class Test4ClassVariableGet end
  Test4ClassVariableGet.prepend m
  m.class_variable_set(:@@cv2, 2)
  assert_equal 2, Test4ClassVariableGet.class_variable_get(:@@cv2)
  class Test4ClassVariableGet
    assert_equal 2, @@cv2
  end
end

assert('Module#class_variable_set', '15.2.2.4.18') do
  class Test4ClassVariableSet
    @@foo = 100
    def foo
      @@foo
    end
  end
  assert_equal 99, Test4ClassVariableSet.class_variable_set(:@@cv, 99)
  assert_equal 101, Test4ClassVariableSet.class_variable_set(:@@foo, 101)
  assert_true Test4ClassVariableSet.class_variables.include? :@@cv
  assert_equal 99, Test4ClassVariableSet.class_variable_get(:@@cv)
  assert_equal 101, Test4ClassVariableSet.new.foo
  %w[@@ @@1 @@x= @x @ x 1].each do |n|
    assert_raise(NameError) { Test4ClassVariableSet.class_variable_set(n, 1) }
  end

  m = Module.new.freeze
  assert_raise(FrozenError) { m.class_variable_set(:@@cv, 1) }

  parent = Class.new{ class_variable_set(:@@a, nil) }.freeze
  child = Class.new(parent)
  assert_raise(FrozenError) { child.class_variable_set(:@@a, 1) }
end

assert('Module#class_variables with a prepended module') do
  mod = Module.new
  klass = Class.new do
    prepend mod
  end
  klass.class_variable_set(:@@value, 1)
  assert_equal [:@@value], klass.class_variables
end

assert('Module#class_variables', '15.2.2.4.19') do
  class Test4ClassVariables1
    @@var1 = 1
  end
  class Test4ClassVariables2 < Test4ClassVariables1
    @@var2 = 2
  end

  assert_equal [:@@var1], Test4ClassVariables1.class_variables
  assert_equal [:@@var2, :@@var1], Test4ClassVariables2.class_variables

  # shared empty iv_tbl (include)
  m = Module.new
  c = Class.new{include m}
  m.class_variable_set(:@@var3, 3)
  assert_equal [:@@var3], c.class_variables

  # shared empty iv_tbl (prepend)
  m = Module.new
  c = Class.new{prepend m}
  m.class_variable_set(:@@var3, 3)
  assert_equal [:@@var3], c.class_variables
end

assert('Module#const_source_location') do
  module TestCSL
    C = 1
  end
  # mruby keeps no location for a constant: a defined one answers [], as
  # CRuby does for a constant defined in C; an undefined one nil
  assert_equal [], TestCSL.const_source_location(:C)
  assert_equal [], TestCSL.const_source_location("C")
  assert_equal [], Object.const_source_location("TestCSL::C")
  assert_equal [], Object.const_source_location(:String)
  assert_equal [], TestCSL.const_source_location(:String)
  assert_nil TestCSL.const_source_location(:String, false)
  assert_nil TestCSL.const_source_location(:Nope)
  assert_nil Object.const_source_location("TestCSL::Nope")
  assert_raise(NameError) { Object.const_source_location("") }
  assert_raise(NameError) { Object.const_source_location(:lower) }

  # the lookup is the core one, not a const_defined? the module redefines
  module TestCSLOverride
    D = 1
    def self.const_defined?(*) = false
  end
  assert_equal [], TestCSLOverride.const_source_location(:D)
  assert_nil TestCSLOverride.const_source_location(:Nope)
end

assert('Module#constants', '15.2.2.4.24') do
  $n = []
  module TestA
    C = 1
  end
  class TestB
    include TestA
    C2 = 1
    $n = constants.sort
  end

  assert_equal [ :C ], TestA.constants
  assert_equal [ :C, :C2 ], $n

  # shared empty iv_tbl (include)
  m = Module.new
  TestC = Class.new{include m}
  m::C3 = 1
  assert_equal [ :C3 ], TestC.constants

  # shared empty iv_tbl (prepend)
  m = Module.new
  TestC = Class.new{prepend m}
  m::C3 = 1
  assert_equal [ :C3 ], TestC.constants
end

assert('Module#included_modules', '15.2.2.4.30') do
  module Test4includedModules
  end
  module Test4includedModules2
    include Test4includedModules
  end
  r = Test4includedModules2.included_modules

  assert_equal Array, r.class
  assert_true r.include?(Test4includedModules)
end

assert('Module#instance_methods', '15.2.2.4.33') do
  module Test4InstanceMethodsA
    def method1() end
  end
  class Test4InstanceMethodsB
    def method2() end
  end
  class Test4InstanceMethodsC < Test4InstanceMethodsB
    def method3() end
  end

  r = Test4InstanceMethodsC.instance_methods(true)

  assert_equal [:method1], Test4InstanceMethodsA.instance_methods
  assert_equal [:method2], Test4InstanceMethodsB.instance_methods(false)
  assert_equal [:method3], Test4InstanceMethodsC.instance_methods(false)
  assert_equal Array, r.class
  assert_true r.include?(:method3)
  assert_true r.include?(:method2)
end

assert('Module#public_instance_methods and #private_instance_methods take the nearest definition') do
  a = Class.new do
    private def foo; end
    def bar; end
  end
  b = Class.new(a) do
    public def foo; end
    private def bar; end
  end
  assert_include b.public_instance_methods, :foo
  assert_not_include b.private_instance_methods, :foo
  assert_include b.private_instance_methods, :bar
  assert_not_include b.public_instance_methods, :bar
  assert_not_include b.instance_methods, :bar
end

assert('Module#instance_methods lists a method that is unimplemented here') do
  # `respond_to?` answers false for it, but it is a defined method and the
  # listing says so; see "Kernel#respond_to? with an unimplemented method".
  assert_true TestNotImplement.instance_methods(false).include?(:gone)
  assert_false TestNotImplement.new.respond_to?(:gone)
end

assert 'Module#prepend #instance_methods(false)' do
  bug6660 = '[ruby-dev:45863]'
  assert_equal([:m1], Class.new{ prepend Module.new; def m1; end }.instance_methods(false), bug6660)
  assert_equal([:m1], Class.new(Class.new{def m2;end}){ prepend Module.new; def m1; end }.instance_methods(false), bug6660)
end

assert('Module#public_method_defined?, #private_method_defined?, #protected_method_defined?') do
  mod = Module.new do
    def mpub; end
    private def mpriv; end
    protected def mprot; end
  end
  cls = Class.new do
    include mod
    def pub; end
    private def priv; end
    protected def prot; end
  end
  sub = Class.new(cls)

  # each answers for exactly one visibility
  assert_true  cls.public_method_defined?(:pub)
  assert_false cls.public_method_defined?(:priv)
  assert_false cls.public_method_defined?(:prot)
  assert_false cls.private_method_defined?(:pub)
  assert_true  cls.private_method_defined?(:priv)
  assert_false cls.private_method_defined?(:prot)
  assert_false cls.protected_method_defined?(:pub)
  assert_false cls.protected_method_defined?(:priv)
  assert_true  cls.protected_method_defined?(:prot)

  # wherever the method is found
  assert_true  sub.public_method_defined?(:mpub)
  assert_true  sub.private_method_defined?(:mpriv)
  assert_true  sub.protected_method_defined?(:mprot)
  assert_true  cls.private_method_defined?("initialize")

  # or only where the module defines it itself
  assert_false sub.public_method_defined?(:pub, false)
  assert_false sub.private_method_defined?(:priv, false)
  assert_false sub.protected_method_defined?(:prot, false)
  assert_true  cls.protected_method_defined?(:prot, false)

  # a visibility changed in a subclass makes the method the subclass's own
  hidden = Class.new(cls) { private :pub }
  assert_true  hidden.private_method_defined?(:pub, false)
  assert_false cls.private_method_defined?(:pub)

  # a name with no method behind it, or with the method undefined
  assert_false cls.public_method_defined?(:no_such_method)
  assert_false cls.private_method_defined?(:no_such_method)
  assert_false cls.protected_method_defined?(:no_such_method)
  gone = Class.new(cls) { undef_method :pub }
  assert_false gone.public_method_defined?(:pub)
  assert_false gone.private_method_defined?(:pub)
  assert_false gone.protected_method_defined?(:pub)
  assert_false TestNotImplement.public_method_defined?(:gone)

  # the name has to be a Symbol or a String, and inherit is the only other
  # argument
  assert_raise(TypeError) { cls.public_method_defined?(1) }
  assert_raise(TypeError) { cls.private_method_defined?(nil) }
  assert_raise(TypeError) { cls.protected_method_defined?([]) }
  assert_raise(ArgumentError) { cls.public_method_defined?(:pub, false, false) }
end

assert('Module#remove_class_variable', '15.2.2.4.39') do
  class Test4RemoveClassVariable
    @@cv = 99
  end

  assert_equal 99, Test4RemoveClassVariable.remove_class_variable(:@@cv)
  assert_false Test4RemoveClassVariable.class_variables.include? :@@cv
  assert_raise(NameError) do
    Test4RemoveClassVariable.remove_class_variable(:@@cv)
  end
  assert_raise(NameError) do
    Test4RemoveClassVariable.remove_class_variable(:@v)
  end
  assert_raise(FrozenError) do
    Test4RemoveClassVariable.freeze.remove_class_variable(:@@cv)
  end
end

assert('Module#remove_method', '15.2.2.4.41') do
  module Test4RemoveMethod
    class Parent
      def hello
      end
    end

    class Child < Parent
      def hello
      end
    end
  end

  klass = Test4RemoveMethod::Child
  assert_same klass, klass.class_eval{ remove_method :hello }
  assert_true klass.instance_methods.include? :hello
  assert_false klass.instance_methods(false).include? :hello
  assert_raise(FrozenError) { klass.freeze.remove_method :m }
end

assert('Module.nesting', '15.2.2.2.2') do
  module Test4ModuleNesting
    module Test4ModuleNesting2
      assert_equal [Test4ModuleNesting2, Test4ModuleNesting],
                   Module.nesting
    end
  end
  module Test4ModuleNesting::Test4ModuleNesting2
    assert_equal [Test4ModuleNesting::Test4ModuleNesting2], Module.nesting
  end
end

assert('Moduler#prepend + #instance_methods') do
  bug6655 = '[ruby-core:45915]'
  assert_equal(Object.instance_methods, Class.new {prepend Module.new}.instance_methods, bug6655)
end

assert 'Module#prepend + #singleton_methods' do
  o = Object.new
  o.singleton_class.class_eval {prepend Module.new}
  assert_equal([], o.singleton_methods)
end

assert('Module#remove_method of an undefined method') do
  parent = Class.new { def foo; :parent; end }
  child = Class.new(parent) {
    def foo; :child; end
    undef_method :foo
  }
  assert_raise(NameError) { child.class_eval { remove_method :foo } }
  assert_raise(NoMethodError) { child.new.foo }

  # the same for a method of a builtin class
  str = Class.new(String) { undef_method :upcase }
  assert_raise(NameError) { str.class_eval { remove_method :upcase } }
  assert_raise(NoMethodError) { str.new("a").upcase }

  # a method that is defined again can be removed
  child.class_eval { def foo; :again; end }
  child.class_eval { remove_method :foo }
  assert_equal :parent, child.new.foo
end

assert 'Module#prepend + #remove_method' do
  c = Class.new do
    prepend Module.new { def foo; end }
  end
  assert_raise(NameError) do
    c.class_eval do
      remove_method(:foo)
    end
  end
  c.class_eval do
    def foo; end
  end
  removed = nil
  c.singleton_class.class_eval do
    define_method(:method_removed) {|id| removed = id}
  end
  assert_nothing_raised('[Bug #7843]') do
    c.class_eval do
      remove_method(:foo)
    end
  end
  assert_equal(:foo, removed)
end

assert 'Module#prepend + #included_modules' do
  bug8025 = '[ruby-core:53158] [Bug #8025]'
  mixin = labeled_module("mixin")
  c = labeled_module("c") {prepend mixin}
  im = c.included_modules
  assert_not_include(im, c, bug8025)
  assert_include(im, mixin, bug8025)
  c1 = labeled_class("c1") {prepend mixin}
  c2 = labeled_class("c2", c1)
  im = c2.included_modules
  assert_not_include(im, c1, bug8025)
  assert_not_include(im, c2, bug8025)
  assert_include(im, mixin, bug8025)
end

assert("remove_method doesn't segfault if the passed in argument isn't a symbol") do
  klass = Class.new
  assert_raise(TypeError) { klass.remove_method nil }
  assert_raise(TypeError) { klass.remove_method 123 }
  assert_raise(TypeError) { klass.remove_method 1.23 }
  assert_raise(NameError) { klass.remove_method "hello" }
  assert_raise(TypeError) { klass.remove_method Class.new }
end

assert('alias_method and remove_method') do
  begin
    Integer.alias_method :to_s_, :to_s
    Integer.remove_method :to_s

    assert_nothing_raised do
      # segfaults if mrb_cptr is used
      1.to_s
    end
  ensure
    Integer.alias_method :to_s, :to_s_
    Integer.remove_method :to_s_
  end
end

assert('Object#public_send visibility') do
  klass = Class.new do
    def pub
      :pub
    end
    private
    def priv
      :priv
    end
    protected
    def prot
      :prot
    end
  end
  obj = klass.new

  assert_equal :pub, obj.public_send(:pub)
  assert_raise(NoMethodError) { obj.public_send(:priv) }
  assert_raise(NoMethodError) { obj.public_send(:prot) }

  # send ignores visibility
  assert_equal :priv, obj.send(:priv)
  assert_equal :prot, obj.send(:prot)

  # public_send falls back to method_missing for undefined methods
  mm = Class.new do
    private
    def method_missing(name, *args)
      [name, args]
    end
  end.new
  assert_equal [:nope, [1]], mm.public_send(:nope, 1)
end

assert('Object#public_send gives method_missing what visibility rejects') do
  c = Class.new do
    def method_missing(name, *args, **opts, &blk)
      [name, args, opts, blk ? blk.call : nil]
    end
    protected def prot; end
    private def priv(*a); :priv; end
  end
  o = c.new
  assert_equal [:priv, [1], {a: 2}, 3], o.public_send(:priv, 1, a: 2) { 3 }
  assert_equal [:priv, (1..20).to_a, {}, nil], o.public_send(:priv, *(1..20))
  assert_equal [:prot, [], {}, nil], o.public_send('prot')
  assert_equal :priv, o.send(:priv)

  c.undef_method(:method_missing)
  assert_raise(NoMethodError) { o.public_send(:priv) }
  assert_raise(NoMethodError) { o.public_send(:prot) }
  assert_raise(NoMethodError) { o.priv }

  c = Class.new do
    private def priv; :priv; end
    alias_method :method_missing, :__send__
  end
  assert_equal :priv, c.new.priv
  assert_equal :priv, c.new.public_send(:priv)
end

assert('Kernel#send and #public_send to method_missing pass keywords') do
  mm = Class.new do
    def method_missing(name, *args, **opts, &blk)
      [name, args, opts, blk&.call]
    end
  end.new
  assert_equal [:nope, [1], { k: 2 }, nil], mm.send(:nope, 1, k: 2)
  assert_equal [:nope, [1], { k: 2 }, 3], mm.send(:nope, 1, k: 2) { 3 }
  assert_equal [:nope, [], { k: 2 }, nil], mm.public_send(:nope, k: 2)
  assert_equal [:nope, [{ k: 2 }], {}, nil], mm.send(:nope, { k: 2 })
end

assert('Module#remove_method on a module prepended to Integer restores the builtin operator') do
  # A module prepended to `Integer` changes what `-` resolves to without
  # touching the method table of `Integer` itself, and `OP_SUB` honors that on
  # the same terms as a redefinition on `Integer`: the operator resolves to
  # something other than the builtin, so the opcode sends it. Removing the
  # method again leaves the module in place but resolves `-` back to the
  # builtin, which the opcode answers itself once more.
  m = Module.new { def -(other) [:prepended, self, other] end }
  Integer.prepend(m)
  begin
    a = 7
    diff = a - 2
  ensure
    m.class_eval { remove_method :- }
  end
  assert_equal [:prepended, 7, 2], diff
  a = 7
  assert_equal 5, a - 2
end

assert('Module.nesting from a method with a receiver', '15.2.2.2.2') do
  # `def self.name` does not open a scope of its own: the nesting it answers
  # with is the one around it, without the singleton class it was installed
  # in. `class << self` does open one.
  class Test4NestingInSdef
    def self.plain; Module.nesting; end
    class << self
      def in_sclass; Module.nesting; end
    end
  end
  assert_equal([Test4NestingInSdef], Test4NestingInSdef.plain)
  assert_equal([Test4NestingInSdef.singleton_class, Test4NestingInSdef],
               Test4NestingInSdef.in_sclass)
end

assert('Module#define_method - the visibility it takes from the scope') do
  c = Class.new do
    private
    define_method(:priv) {}
    protected
    define_method(:prot) {}
    public
    define_method(:pub) {}
    def self.make; define_method(:from_cm) {}; end
  end
  c.make
  assert_equal [:priv], c.private_instance_methods(false)
  assert_equal [:prot], c.protected_instance_methods(false)
  assert_equal [:from_cm, :pub], c.public_instance_methods(false).sort

  # the body of a `class << self` is a body too, and a `def self.x` there
  # is public whatever it says
  s = Class.new do
    class << self
      private
      define_method(:sm) {}
      def sd; end
      def self.sx; end
    end
  end
  assert_equal [], s.singleton_methods(false)
  assert_equal [:sd, :sm], s.singleton_class.private_instance_methods(false).sort
  assert_equal [:sx], s.singleton_class.singleton_methods(false)

  # module_function scope: the instance method is private, the module one public
  mod = Module.new do
    module_function
    define_method(:mf) {}
  end
  assert_equal [:mf], mod.private_instance_methods(false)
  assert_equal [:mf], mod.singleton_methods(false)
end

assert('Module#attr_* - the visibility they take from the scope') do
  c = Class.new do
    private
    attr_reader :r
    attr_accessor :a
    protected
    attr_writer :w
    public
    attr_reader :p
    def self.make; attr_reader :from_cm; end
  end
  c.make
  assert_equal [:a, :a=, :r], c.private_instance_methods(false).sort
  assert_equal [:w=], c.protected_instance_methods(false)
  assert_equal [:from_cm, :p], c.public_instance_methods(false).sort

  # the body of a `class << self` is a body too
  s = Class.new do
    class << self
      private
      attr_reader :sr
    end
  end
  assert_equal [], s.singleton_methods(false)
  assert_equal [:sr], s.singleton_class.private_instance_methods(false)

  # module_function scope: private, with no module method copy
  mod = Module.new do
    module_function
    attr_reader :mf
  end
  assert_equal [:mf], mod.private_instance_methods(false)
  assert_equal [], mod.singleton_methods(false)
end

assert('Module#define_method - where a def in the block lands') do
  # A `define_method` block keeps the scope it was written in, its cref
  # along with its locals, so a `def` in it adds to that scope's class and
  # not to the class the block was installed in.
  class Test4DmDefTarget
    def self.install; define_method(:go) { def m; :from_dm; end }; end
  end
  Test4DmDefTarget.install
  Test4DmDefTarget.new.go
  assert_equal(:from_dm, Test4DmDefTarget.new.m)

  class Test4DmDefWritten
    def self.body; ::Proc.new { def m; :from_written; end }; end
  end
  class Test4DmDefInstalled; end
  Test4DmDefInstalled.send(:define_method, :go, Test4DmDefWritten.body)
  Test4DmDefInstalled.new.go
  assert_equal(:from_written, Test4DmDefWritten.new.m)
  assert_raise(NoMethodError) { Test4DmDefInstalled.new.m }
end

assert('Module.nesting from a block given a class to run under') do
  # `class_eval` names where a `def` in the block goes; the nesting the block
  # answers with is still the one it was written in.
  class Test4NestingRecv; end
  module Test4NestingLex
    def self.go; Test4NestingRecv.class_eval { Module.nesting }; end
  end
  assert_equal([Test4NestingLex], Test4NestingLex.go)
end

assert('Module.nesting and Module.constants from a method written in a block given a class') do
  # The class the block was given is where a `def` in the method adds; the
  # nesting and the constants the method sees are those of the scope the
  # block was written in, from the method body and from a block in it.
  class Test4GivenNestingRecv
    KR = :recv
  end
  module Test4GivenNestingLex
    KL = :lex
    def self.make
      Class.new(Test4GivenNestingRecv) do
        def nesting; Module.nesting; end
        def nested_nesting; [1].map { Module.nesting }[0]; end
        def consts; Module.constants; end
      end
    end
  end
  o = Test4GivenNestingLex.make.new
  assert_equal([Test4GivenNestingLex], o.nesting)
  assert_equal([Test4GivenNestingLex], o.nested_nesting)
  assert_true o.consts.include?(:KL)
  assert_false o.consts.include?(:KR)
end
