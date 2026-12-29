##
# Loading a source file that cannot be read

assert('mrb_load_file_cxt reports a stream it cannot read') do
  skip 'no stdio' unless respond_to?(:load_file_exc)

  # A directory opens for reading on POSIX and then fails every read with
  # EISDIR.  The reader answered NULL for that and set no exception, so
  # mrb_load_exec() returned an undefined value and the caller could not tell
  # the failure from an empty file: `mirb DIR`, `mrdb DIR` and `mrb -r DIR`
  # each ran nothing, said nothing and exited 0.  '.' is a directory wherever
  # the suite runs.
  exc = load_file_exc('.')
  skip 'fopen() refuses a directory' if exc.nil?

  assert_kind_of ScriptError, exc
  # `to_s`, not `message`: on a tree without the fix `exc` is false, and this
  # has to report a failed assertion rather than raise on the way there.
  assert_include exc.to_s, '.'
end

assert('an empty source file is not a read failure') do
  skip 'no stdio' unless respond_to?(:load_file_exc)

  # The counterpart the guard must not catch: end of input with no error.
  # `/dev/null` reads as an empty program, which is legal and silent.
  exc = load_file_exc('/dev/null')
  skip 'no /dev/null' if exc.nil?

  assert_false exc
end

##
# A float literal in bytecode, run where there is no Float

assert('a float pool entry loads where Float is missing, and runs only if reached') do
  # The literal becomes the float pool entry the helper makes; it is a
  # string here so that this file compiles under every build.
  src = '$__float_pool ? 1234567890123 : :skipped'
  $__float_pool = false
  r = __float_pool_roundtrip(src)
  skip 'no integer pool entry in this build' if r.nil?
  same, value = r
  # read back and dumped again, the entry comes out as it went in
  assert_true same
  # what does not reach the literal runs to the end
  assert_equal :skipped, value

  $__float_pool = true
  if Object.const_defined?(:Float)
    assert_equal "1.5", __float_pool_roundtrip(src)[1].to_s
  else
    assert_raise(NotImplementedError) { __float_pool_roundtrip(src) }
  end
end

##
# Compiler contexts that outlive each other

assert('a parser state freed first leaves a younger one intact') do
  # Everything Prism allocates for a parse comes from an arena that belongs
  # to the parse's compiler context.  The arena that was current was the
  # one given back, on the assumption that contexts are freed in the reverse
  # order of their making; a caller that keeps two parser states and frees
  # the older one first then had the younger one's tree, constant pool and
  # options freed under it, and generating code from it read freed memory.
  assert_equal 7, __parsers_outlive_each_other('1 + 2', 'x = 3; x + 4')
end

assert('mrb_load_string from a C method leaves the method its frame') do
  # The loaded code runs in a frame of its own above the C method that
  # called the loader. It started at the method's register 0 instead, so the
  # code's self and locals took the place of the method's receiver and
  # arguments: the method read them back changed, and the GC no longer saw
  # the values they had held.
  recv = Object.new
  arg = "a" * 3
  kept = recv.__load_string_keeping_frame('a = 1; b = :b; c = "c"; [a, b, c]', arg, 7, :s)
  assert_same recv, kept[0]
  assert_same arg, kept[1]
  assert_equal ["aaa", 7, :s], kept[1, 3]
end

##
# Instruction decoding

assert('mrb_decode_insn keeps all 24 bits of the OP_ENTER operand') do
  # The required-argument count sits at bit 18 of the aspec, above what a
  # 16-bit operand holds.
  assert_equal 1 << 18, __enter_operand { |a| a }
  assert_equal 2 << 18, __enter_operand { |a, b| a }
end

assert('mrb_decode_insn points at the next instruction') do
  # LOADI_1 (2 bytes), MOVE (3), LOADI16 (4), ADD (2), RETURN (2), STOP (1)
  assert_equal [6, 0], __insn_walk("a = 1; a + 300")
  # a symbol index above 255 takes an OP_EXT2 prefix
  _, ext = __insn_walk((0..300).map { |i| "x.m#{i}" }.join(";"))
  assert_true ext > 0
end

assert('local variable names read back while the symbol table fills') do
  # read_section_lv() interns the names first and fills irep->lv after; a
  # symbol GC in between must not take the names interned before it
  src = (0...200).map { |i| "lv_#{i}_x = #{i}\n" }.join
  names = __lv_at_symbol_limit(src, 100)
  skip 'no symbol GC in this build' if names.nil?
  assert_equal (0...200).map { |i| "LV_#{i}_x" }, names
end

assert('a compile context keeps its local variable names past a symbol GC') do
  # the names the context carries to the next compile are held by nothing
  # else once the proc that had them is gone
  r = __ccontext_locals_after_symbol_gc("cxt_kept_local_name = 1", "defined?(cxt_kept_local_name)")
  skip 'no symbol GC in this build' if r == :nogc
  assert_equal "local-variable", r
end

assert('mrc_load_string_cxt_hook calls the hook once, between parse and code generation') do
  skip "this build has no mrc_load_string_cxt_hook test helper" unless respond_to?(:__load_with_ast_hook, true)
  assert_equal [1, true, true], __load_with_ast_hook("a = 1; a + 2", true)
  # a hook that answers false stops the load
  assert_equal [1, true, false], __load_with_ast_hook("a = 1; a + 2", false)
  # a source with a syntax error is reported without calling the hook
  assert_equal [0, false, false], __load_with_ast_hook("def (", true)
end

assert('a redefined `nil?` as a condition is called under MRC_CALL_NIL_P only') do
  # Compiled here, by the compiler `__call_nil_p?` answers for: in a cross
  # build this file itself is compiled by the `mrbc` of another build.
  __load_string_keeping_frame(<<'RUBY')
c = Class.new do
  attr_reader :calls
  def nil?; @calls = (@calls || 0) + 1; true; end
  def bare; nil? ? :called : :not_called; end
end
o = c.new
r = []
r << (if o.nil? then :called else :not_called end)
r << (unless o.nil? then :not_called else :called end)
r << (o.nil? ? :called : :not_called)
r << o.bare
# an empty then-part, and a condition with no value
e = :called
if o.nil? then else e = :not_called end
r << e
$nil_p_conditions = [r, o.calls, (nil.nil? ? :yes : :no), (1.nil? ? :yes : :no), o.nil?]
RUBY
  results, calls, on_nil, on_one, value = $nil_p_conditions
  $nil_p_conditions = nil

  assert_equal [__call_nil_p? ? :called : :not_called] * 5, results
  assert_equal __call_nil_p? ? 5 : nil, calls
  assert_equal :yes, on_nil
  assert_equal :no, on_one
  # used as a value it is a call in every build
  assert_true value
end

assert('multiple assignment calls to_ary under MRB_USE_TO_ARY only') do
  # Compiled here, by the compiler `__use_to_ary?` answers for: in a cross
  # build this file itself is compiled by the `mrbc` of another build.
  __load_string_keeping_frame(<<'RUBY')
c = Class.new do
  attr_reader :calls
  def initialize(*a); @a = a; end
  def to_ary; @calls = (@calls || 0) + 1; @a; end
end
on = __use_to_ary?
o = c.new(1, 2, 3)

a, b = o
assert_equal(on ? [1, 2] : [o, nil], [a, b])
a, *b = o
assert_equal(on ? [1, [2, 3]] : [o, []], [a, b])
*a, b = o
assert_equal(on ? [[1, 2], 3] : [[], o], [a, b])
a, = o
assert_equal(on ? 1 : o, a)
a, (b, d) = 0, o
assert_equal(on ? [0, 1, 2] : [0, o, nil], [a, b, d])
for a, b in [o] do end
assert_equal(on ? [1, 2] : [o, nil], [a, b])
[[0, o]].each { |x, (y, z)| a = [x, y, z] }
assert_equal(on ? [0, 1, 2] : [0, o, nil], a)
[o].each { |(x, y)| a = [x, y] }
assert_equal(on ? [1, 2] : [o, nil], a)

# asked once, and the value of the assignment is still the object
o = c.new(1, 2, 3)
v = (a, *b, d = o)
assert_same o, v
assert_equal(on ? 1 : nil, o.calls)
assert_equal(on ? [1, [2], 3] : [o, [], nil], [a, b, d])

# an array is not asked, nor is what a splat makes
s = Class.new(Array) { def to_ary; [9, 9]; end }.new([1, 2])
a, b = s
assert_equal [1, 2], [a, b]
a, b = *o
assert_equal [o, nil], [a, b]

# an object with no methods to ask
q = Class.new(BasicObject).new
a, b = q
assert_true q.__id__ == a.__id__
assert_nil b
RUBY
end

assert('literal and symbol deduplication past the index threshold') do
  # A scope with more distinct literals and symbols than the codegen
  # deduplication index threshold: every repeat must still resolve to the
  # first occurrence, and distinct values must not alias each other.
  # Capability probes must not themselves load an unsupported literal:
  # wide integers need a 64-bit build or bigint, and 10**30 raises
  # RangeError without bigint instead of returning a non-Integer.
  wide_int = begin
    (1 << 31).is_a?(Integer)
  rescue RangeError
    false
  end
  bigint = begin
    (10**30).is_a?(Integer)
  rescue RangeError
    false
  end
  float = Object.const_defined?(:Float)
  int_base = wide_int ? 3000000 * 1000 : 1000000
  n = 300
  lines = ["$dedup_result = [[], [], [], [], []]"]
  n.times do |i|
    lines << "$dedup_result[0] << \"str_#{i}\"\n"
    lines << "$dedup_result[1] << #{int_base + i}\n"
    lines << "$dedup_result[2] << #{i}.5\n" if float
    lines << "$dedup_result[3] << :sym_#{i}\n"
  end
  # repeats, in reverse order, plus boundary values
  i = n - 1
  while i >= 0
    lines << "$dedup_result[0] << \"str_#{i}\"\n"
    lines << "$dedup_result[1] << #{int_base + i}\n"
    lines << "$dedup_result[2] << #{i}.5\n" if float
    lines << "$dedup_result[3] << :sym_#{i}\n"
    i -= 1
  end
  if float
    lines << "$dedup_result[4] = [\"\", \"\", 0.0, -0.0, 0.0, -0.0]\n"
  else
    lines << "$dedup_result[4] = [\"\", \"\"]\n"
  end
  if bigint
    n.times do |i|
      lines << "$dedup_result[4] << 123456789012345678901234567890#{i}\n"
      lines << "$dedup_result[4] << -123456789012345678901234567890#{i}\n"
    end
    lines << "$dedup_result[4] << 1234567890123456789012345678900\n"
    lines << "$dedup_result[4] << -1234567890123456789012345678900\n"
  end
  __load_string_keeping_frame(lines.join("\n"))
  strs, ints, floats, syms, misc = $dedup_result
  $dedup_result = nil

  expected = [[], [], [], []]
  n.times do |i|
    expected[0] << "str_#{i}"
    expected[1] << int_base + i
    expected[2] << i + 0.5 if float
    expected[3] << :"sym_#{i}"
  end
  i = n - 1
  while i >= 0
    expected[0] << "str_#{i}"
    expected[1] << int_base + i
    expected[2] << i + 0.5 if float
    expected[3] << :"sym_#{i}"
    i -= 1
  end
  assert_equal expected[0], strs
  assert_equal expected[1], ints
  assert_equal expected[2], floats
  assert_equal expected[3], syms
  if float
    assert_equal ["", "", 0.0, -0.0, 0.0, -0.0], misc[0, 6]
    # 0.0 and -0.0 are distinct pool entries
    assert_equal "0.0", misc[2].to_s
    assert_equal "-0.0", misc[3].to_s
    assert_equal "0.0", misc[4].to_s
    assert_equal "-0.0", misc[5].to_s
  else
    assert_equal ["", ""], misc[0, 2]
  end
  if bigint
    offset = float ? 6 : 2
    expected_bigints = []
    n.times do |i|
      digits = i < 10 ? 1 : (i < 100 ? 2 : 3)
      value = 123456789012345678901234567890 * (10**digits) + i
      expected_bigints << value
      expected_bigints << -value
    end
    assert_equal expected_bigints, misc[offset, n * 2]
    assert_equal 1234567890123456789012345678900, misc[offset]
    assert_equal(-1234567890123456789012345678900, misc[offset + 1])
    assert_equal misc[offset], misc[-2]
    assert_equal misc[offset + 1], misc[-1]
  end
end
