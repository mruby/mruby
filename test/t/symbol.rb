##
# Symbol ISO Test

assert('Symbol') do
  assert_equal :"a", :a
  assert_equal :"a#{1}", :a1
  assert_equal :'a', :a
  assert_equal :'a#{1}', :"a\#{1}"
end

assert('Symbol', '15.2.11') do
  assert_equal Class, Symbol.class
end

assert('Symbol#===', '15.2.11.3.1') do
  assert_true :abc === :abc
  assert_false :abc === :cba
end

assert('Symbol#== redefined on Symbol itself reaches the redefinition') do
  # `OP_EQ` answers `:a == x` from the identity of its two operands whenever
  # the receiver is a Symbol, which it may only do while `Symbol#==` is still
  # the builtin it stands in for; `mrb->bop_redefined` records the moment it
  # is replaced, so a redefinition installed on `Symbol` is honored as in
  # CRuby. The results are read before the operator is put back because the
  # assertions themselves compare symbols.
  Symbol.class_eval do
    alias_method :__eq_before_test, :==
    def ==(other) [:eq, self, other] end
  end
  begin
    a = :abc
    same = a == :abc
    different = a == :xyz
    string = a == 'abc'
    index = [:abc, :xyz].index(:xyz)    # `mrb_equal()` asks the redefinition
  ensure
    Symbol.class_eval do
      alias_method :==, :__eq_before_test
      remove_method :__eq_before_test if respond_to?(:remove_method, true)
    end
  end
  assert_equal [:eq, :abc, :abc], same
  assert_equal [:eq, :abc, :xyz], different
  assert_equal [:eq, :abc, 'abc'], string
  assert_equal 0, index
  assert_true :abc == :abc
  assert_false :abc == :xyz
  assert_false :abc == 'abc'
end

assert('Symbol#to_s', '15.2.11.3.3') do
  assert_equal  'abc', :abc.to_s
end

assert('Symbol#to_sym', '15.2.11.3.4') do
  assert_equal :abc, :abc.to_sym
end

assert('Symbol#inspect') do
  %w[a A _a a1 a? A? a! A! a= A= @a @@a $a $1 $-w $_ + -@ ! != | & [] []= <=> ===].each do |name|
    assert_equal ":#{name}", name.to_sym.inspect
  end

  # these do not read back without the quotes
  ["", "9a", "a b", "a?=", "a!=", "a==", "@", "@1", "@a=", "$", "$-", "$a?", "&&", "||", "="].each do |name|
    assert_equal ":\"#{name}\"", name.to_sym.inspect
  end
  assert_equal ':"a\x00"', "a\0".to_sym.inspect
  assert_equal ':"$~\x00"', "$~\0".to_sym.inspect
  assert_equal ':"+\x00a"', "+\0a".to_sym.inspect
end

assert('Symbol#inspect with characters outside ASCII') do
  skip unless "\u3042".size == 1
  ["\u3042", "a\u3042", "\u30421", "\u3042?", "\u3042=", "@\u3042", "$\u3042"].each do |name|
    assert_equal ":#{name}", name.to_sym.inspect
  end
  assert_equal ":\"\u3042 \"", "\u3042 ".to_sym.inspect
  assert_equal ':"\xE3"', "\xE3".to_sym.inspect
end

assert('Symbol#to_proc') do
  assert_equal 5, :abs.to_proc[-5]
end

assert('Symbol#to_proc calls public methods only') do
  c = Class.new do
    def pub(*a, **k, &b); [a, k, b&.call]; end
    def prot_of(o); [o].map(&:prot); end
    protected def prot; end
    private def priv(*); end
  end
  o = c.new
  assert_equal [[1], {a: 2}, 3], :pub.to_proc.call(o, 1, a: 2) { 3 }
  assert_raise(NoMethodError) { [o].map(&:priv) }
  assert_raise(NoMethodError) { [o].map(&:prot) }
  assert_raise(NoMethodError) { o.prot_of(c.new) }
  assert_raise(NoMethodError) { [o, 1].inject(:priv) }
  assert_equal 6, [1, 2, 3].inject(:+)
  e = assert_raise(NoMethodError) { :priv.to_proc.call(o, 1, 2) }
  assert_equal [1, 2], e.args
  e = assert_raise(NoMethodError) { :priv.to_proc.call(o, 1, a: 2) }
  assert_equal [1, {a: 2}], e.args

  c.define_method(:method_missing) { |name, *args| [name, args] }
  assert_equal [[:priv, []]], [o].map(&:priv)
  assert_equal [:priv, [1]], [o, 1].inject(:priv)
end

assert('Symbol name round-trips across the inline-packing boundary (issue #6940)') do
  # Names up to 4 bytes are packed inline; longer names use a BER length
  # prefix in the pool. A strict-aliasing bug once dropped the last byte and
  # prepended the prefix for lengths >= 5 (e.g. "source" -> "\x06sourc").
  %w[a ab abc abcd abcde source abcdefghij abcdefghijklmnopqrs].each do |s|
    assert_equal s, s.to_sym.to_s
    assert_equal s.length, s.to_sym.to_s.length
  end

  # the report's concrete failure: attr_reader derives the ivar name as
  # "@" + symbol_name, so a corrupted name raised NameError on "@sour".
  cls = Class.new do
    attr_reader :source
    def initialize; @source = 42; end
  end
  assert_equal 42, cls.new.source
end

assert('Symbol, empty name') do
  # Compiling the same empty symbol twice makes the second one collide with
  # the first in the compiler's constant pool, which compares the colliding
  # entries byte by byte. An empty name carries no bytes to compare.
  assert_equal "", :"".to_s
  assert_equal :"", :"".to_sym
  assert_equal 0, :"".to_s.length
  assert_true :"".is_a?(Symbol)
end

assert('Symbol#to_s and Symbol#name outlive symbol GC') do
  stress
  # Symbol GC frees the name buffer of a dynamic symbol. A returned string
  # longer than the embedded limit used to share that buffer instead of
  # copying it, so every later read of the string was a use after free.
  name = "gc-target-symbol-" + "a" * 24
  str = name.to_sym.to_s
  frozen = name.to_sym.name

  # Reach the dynamic symbol limit so a sweep runs, then hand the freed
  # blocks to something else.
  6000.times { |i| "gc-filler-symbol-name-#{i}".to_sym }
  GC.start
  reuse = []
  3000.times { |i| reuse << "z" * 60 + i.to_s }

  assert_equal name, str
  assert_equal name, frozen
end

assert('Symbol, a table of thousands of symbols') do
  # Past MRB_SYMBOL_LINEAR_THRESHOLD the names go through the hash table;
  # this crosses that point and several growths of the table.
  # 1000 keeps under a small MRB_SYMBOL_MAX: these stay referenced, so
  # symbol GC cannot make room for them
  syms = []
  1000.times { |i| syms << "table-symbol-#{i}".to_sym }
  1000.times do |i|
    name = "table-symbol-#{i}"
    assert_true syms[i].equal?(name.to_sym)
    assert_equal name, syms[i].to_s
  end
  seen = {}
  syms.each { |s| seen[s] = true }
  assert_equal 1000, seen.size
  assert_true :"table-symbol-0".equal?(syms[0])
end

assert('Symbol, lookups after symbol GC rebuilds the table') do
  kept = []
  100.times { |i| kept << "kept-symbol-#{i}".to_sym }
  # past the dynamic symbol limit a sweep frees the unreferenced ones and
  # rebuilds the table from the survivors
  6000.times { |i| "swept-symbol-#{i}".to_sym }
  GC.start
  100.times do |i|
    assert_true kept[i].equal?("kept-symbol-#{i}".to_sym)
    assert_equal "kept-symbol-#{i}", kept[i].to_s
  end
  again = "swept-symbol-1".to_sym
  assert_equal "swept-symbol-1", again.to_s
  assert_true again.equal?("swept-symbol-1".to_sym)
end

assert('Symbol, new names take the place of those the symbol GC freed') do
  stress
  kept = []
  100.times { |i| kept << "reuse-kept-#{i}".to_sym }
  5000.times { |i| "reuse-swept-#{i}".to_sym }
  skip 'no symbol GC in this build' if GC.stat[:dynamic_symbol_count] > 5000
  before = GC.stat[:symbol_count]
  9000.times { |i| "reuse-more-#{i}".to_sym }
  # most of the 9000 are gone, and so is their room in the table
  assert_operator GC.stat[:symbol_count] - before, :<, 5000

  100.times do |i|
    assert_equal "reuse-kept-#{i}", kept[i].to_s
    assert_true kept[i].equal?("reuse-kept-#{i}".to_sym)
  end
end

assert('Module#attr_accessor with a String, while the symbol table fills up') do
  stress
  bad = []
  4.times do |padding|
    padding.times { |i| "attr-padding-#{i}".to_sym }
    # three names each, so that one of these passes has the symbol GC between them
    1500.times do |i|
      name = "attr_from_a_string_#{padding}_#{i}"
      c = Class.new
      names = c.__send__(:attr_accessor, name)
      made = [name, name + "="]
      bad << name unless names.map { |n| n.to_s } == made &&
                         made.all? { |n| c.method_defined?(n) }
    end
  end
  assert_equal [], bad
end

assert('Module#attr_writer with a String, while the symbol table fills up') do
  stress
  bad = []
  4.times do |padding|
    padding.times { |i| "writer-padding-#{i}".to_sym }
    # the name of the instance variable is to survive the symbol GC as well
    1500.times do |i|
      name = "attr_writer_from_a_string_#{padding}_#{i}"
      c = Class.new
      names = c.__send__(:attr_writer, name)
      o = c.new
      o.__send__(name + "=", i)
      c.__send__(:attr_reader, name)
      bad << name unless names.map { |n| n.to_s } == [name + "="] &&
                         o.__send__(name) == i
    end
  end
  assert_equal [], bad
end
