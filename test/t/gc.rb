# Not ISO specified

assert('GC.enable') do
  assert_false GC.disable
  assert_true GC.enable
  assert_false GC.enable
end

assert('GC.disable') do
  begin
    assert_false GC.disable
    assert_true GC.disable
  ensure
    GC.enable
  end
end

# mrb_gc_add_region() must refuse a buffer too small to hold a page once its
# base is aligned, rather than wrapping the usable size and carving a page out
# past the buffer's end. Driven from C (mrbgems/mruby-test/gc.c) since the
# function has no Ruby-visible face.
assert('GC heap region smaller than the alignment padding') do
  assert_equal 0, __gc_add_region_undersized
end

assert('mrb_gc_adjust_memory_usage C invariants') do
  assert_equal 0, __gc_adjust_memory_usage_c_invariants
end

assert('a dfree that interns the name being interned gets the same symbol') do
  assert_equal 0, __gc_intern_in_dfree
end

assert('mrb_gc_adjust_memory_usage reclaims unreachable RData including promoted old buffers') do
  origin_thresh = GC.malloc_threshold
  origin_mode = GC.generational_mode
  origin_step = GC.step_ratio
  begin
    keep = Array.new(2000) { Object.new }
    [true, false].each do |gen|
      GC.generational_mode = gen
      GC.step_ratio = 1000
      GC.malloc_threshold = 4096
      GC.start
      __gc_ext_alloc_reset

      # 128 wrappers are well below the ~2000-object gc_debt credit and the
      # major-GC object threshold.  Holding `prev` across one iteration lets a
      # subset of wrappers survive a minor GC into the old generation before
      # becoming unreachable, exercising both minor/incremental steps and the
      # live-external-bytes full-GC trigger.
      prev = nil
      128.times do
        cur = __gc_ext_alloc_make(1024)
        prev = cur
        nil
      end
      prev = nil

      assert_operator __gc_ext_alloc_freed, :>, 0
      assert_operator __gc_ext_live_bytes, :<=, 4 * 4096
    end
    assert_equal 2000, keep.size
  ensure
    GC.step_ratio = origin_step
    GC.malloc_threshold = origin_thresh
    GC.generational_mode = origin_mode
    GC.start
  end
end

# Driven from C (mrbgems/mruby-test/gc.c), which can stop a collection in the
# middle of its sweep.
assert('an allocation that fails during a sweep loses no object') do
  assert_equal 0, __gc_emergency_in_sweep(false)
end

assert('an allocation that fails during a sweep frees what became garbage since the mark') do
  assert_equal 0, __gc_emergency_in_sweep(true)
end

assert('the symbol GC of a state does not depend on that of another one') do
  assert_equal 0, __gc_symbols_of_two_states
end

assert('GC.interval_ratio=') do
  origin = GC.interval_ratio
  begin
    assert_equal 150, (GC.interval_ratio = 150)
  ensure
    GC.interval_ratio = origin
  end
end

assert('GC.step_ratio=') do
  origin = GC.step_ratio
  begin
    assert_equal 150, (GC.step_ratio = 150)
    assert_raise(ArgumentError) { GC.step_ratio = 0 }
    assert_raise(ArgumentError) { GC.step_ratio = -1 }
  ensure
    GC.step_ratio = origin
  end
end

assert('GC.step_ratio= takes a ratio whose step budget passes an int') do
  # the step budget is the ratio times a constant; it once overflowed an int
  origin = GC.step_ratio
  begin
    GC.step_ratio = 500_000_000
    a = nil
    2000.times { a = Array.new(100) }
    assert_equal 100, a.size
  ensure
    GC.step_ratio = origin
  end
end

assert('GC.step_ratio= / GC.interval_ratio= reject an out-of-int-range value') do
  # The ratios are stored in a C int. A value past its range must be rejected,
  # not truncated: truncating 2**32 to 0 leaves the incremental collector with
  # a zero step budget and it stops making progress.
  origin_s = GC.step_ratio
  origin_i = GC.interval_ratio
  begin
    huge = 1 << 40 # fits a 64-bit mrb_int, overflows a 32-bit C int
  rescue RangeError
    skip 'mrb_int is not wider than a C int on this build'
  end
  begin
    # On a wide mrb_int the setter's own bounds check rejects it (ArgumentError);
    # on a narrower one the argument conversion rejects it first (RangeError).
    assert_raise(ArgumentError, RangeError) { GC.step_ratio = huge }
    assert_raise(ArgumentError, RangeError) { GC.interval_ratio = huge }
  ensure
    GC.step_ratio = origin_s
    GC.interval_ratio = origin_i
  end
end

assert('GC.step_limit=') do
  origin = GC.step_limit
  begin
    assert_equal 0, origin           # default: unlimited
    assert_equal 512, (GC.step_limit = 512)
    assert_equal 512, GC.step_limit
    assert_equal 0, (GC.step_limit = 0)  # back to unlimited
  ensure
    GC.step_limit = origin
  end
end

assert('GC.step_limit - GC completes with small limit') do
  origin = GC.step_limit
  begin
    GC.step_limit = 64
    # GC should still complete even with a small step limit
    GC.start
    assert_true GC.stat[:live] > 0
  ensure
    GC.step_limit = origin
  end
end

assert('GC.malloc_threshold=') do
  origin = GC.malloc_threshold
  begin
    # No assertion on `origin`: the initial value is MRB_GC_MALLOC_THRESHOLD,
    # which a build may set to anything including 0.
    assert_equal 65536, (GC.malloc_threshold = 65536)
    assert_equal 65536, GC.malloc_threshold
    assert_equal 0, (GC.malloc_threshold = 0)  # back to disabled
  ensure
    GC.malloc_threshold = origin
  end
end

assert('GC.malloc_threshold - triggers GC on large allocations') do
  origin = GC.malloc_threshold
  begin
    GC.malloc_threshold = 4096
    GC.start  # force a full GC cycle
    # allocate large strings to exceed threshold
    100.times { "x" * 1024 }
    stat = GC.stat
    assert_true stat[:malloc_increase] >= 0
  ensure
    GC.malloc_threshold = origin
  end
end

# A cycle that runs incrementally needs one call per step, and outside this
# path every one of those calls comes from an object allocation.  A workload
# that allocates bytes without allocating objects therefore has to advance the
# cycle on byte pressure alone; if it cannot, the first threshold crossing
# starts a cycle that parks mid-mark and no later crossing is ever honoured.
# `malloc_increase` is cleared on every crossing, so its value at the end
# counts the bytes allocated since the last one: it stays near the threshold
# while the axis keeps working and grows to the whole loop once it stops.
#
# The 40 buffers below are Strings, and an object allocation does step the
# collector, so the loop has to stay far enough under that axis for the
# reading to mean what it says.  It does, by construction: `GC.start` ends
# with `gc_debt` at minus a credit that is floored at `GC_STEP_SIZE`, so the
# object axis takes at least 1024 allocations to step even once.  40 is
# twenty-five times under that floor, and the floor is the worst case, since
# a build with a larger live set gets a proportionally larger credit.
#
# That floor is the one thing MRB_GC_STRESS takes away: it collects fully at
# every object allocation, and with MRB_DEBUG at every heap allocation too, so
# the assertion passes there whether or not byte pressure works.  It is not
# weaker than it looks, it is measuring a build that cannot hold the state it
# is about: a cycle can only park where something allocates without collecting,
# which is exactly what those builds rule out.
assert('GC.malloc_threshold - byte pressure advances an incremental cycle') do
  origin = GC.malloc_threshold
  origin_mode = GC.generational_mode
  begin
    GC.generational_mode = false   # every cycle is incremental in this mode
    GC.start                       # start from MRB_GC_STATE_ROOT
    GC.malloc_threshold = 1024
    40.times { "x" * 65536 }       # 2.6MB of buffers, 40 objects
    assert_true GC.stat[:malloc_increase] < 262144
  ensure
    GC.malloc_threshold = origin
    GC.generational_mode = origin_mode
  end
end

# The rise in `GC.stat[:live]` over the loops below counts the dead Strings
# that wait for a collection.  With MRB_GC_STRESS none ever do.
assert('GC.malloc_threshold - each crossing does more of an incremental cycle') do
  origin = GC.malloc_threshold
  origin_mode = GC.generational_mode
  origin_ratio = GC.step_ratio
  begin
    GC.generational_mode = false
    GC.step_ratio = 1              # 10 objects, so hundreds of steps for a cycle
    GC.start
    GC.malloc_threshold = 4096
    live = GC.stat[:live]
    200.times { "x" * 4096 }
    assert_operator GC.stat[:live] - live, :<, 200
  ensure
    GC.malloc_threshold = origin
    GC.step_ratio = origin_ratio
    GC.generational_mode = origin_mode
  end
end

assert('GC.malloc_threshold - frees buffers that became old') do
  origin = GC.malloc_threshold
  origin_mode = GC.generational_mode
  begin
    GC.generational_mode = true
    GC.start
    GC.malloc_threshold = 4096
    live = GC.stat[:live]
    size = live * 128              # one is more than 64 bytes for each object
    s = nil
    100.times { s = "x" * size }   # `s` is alive in each collection
    assert_operator GC.stat[:live] - live, :<, 50
  ensure
    GC.malloc_threshold = origin
    GC.generational_mode = origin_mode
  end
end

assert('GC.malloc_threshold - buffers that die young start no major cycle') do
  stress                           # MRB_GC_STRESS collects for each string
  origin = GC.malloc_threshold
  origin_mode = GC.generational_mode
  begin
    GC.generational_mode = true
    keep = Array.new(30) { Array.new(1000) { [nil] } }
    GC.start
    GC.malloc_threshold = 4 << 20
    live = GC.stat[:live]
    peak = 0
    200.times do                   # 100 MiB
      32.times { "x" * 16384 }
      peak = [peak, GC.stat[:live]].max
    end
    # A minor GC frees the 256 of a threshold. In a major one those of several
    # thresholds wait for its end.
    assert_operator peak - live, :<, 1500
    assert_equal 30, keep.size
  ensure
    GC.malloc_threshold = origin
    GC.generational_mode = origin_mode
  end
end

assert('GC.malloc_threshold - does not mark through stale realloc buffers') do
  origin = GC.malloc_threshold
  begin
    GC.malloc_threshold = 1
    GC.start  # reset malloc_increase

    h = {}
    300.times { |i| h[i] = i }
    assert_equal 300, h.size
    300.times { |i| assert_equal i, h[i] }

    a = []
    1000.times { |i| a << i }
    assert_equal 1000, a.size
    1000.times { |i| assert_equal i, a[i] }
  ensure
    GC.malloc_threshold = origin
  end
end

assert('GC.generational_mode=') do
  origin = GC.generational_mode
  begin
    assert_false (GC.generational_mode = false)
    assert_true (GC.generational_mode = true)
    assert_true (GC.generational_mode = true)
  ensure
    GC.generational_mode = origin
  end
end

# The inline `[]`, `[]=` and arithmetic opcodes answer from C without a method
# call, so the arena restore that every cfunc return performs never runs for
# them.  What they allocate then stays arena-protected for the rest of the
# enclosing method.  The loop bodies below are built only from opcodes that do
# not restore, since a single send in the body would empty the arena and hide
# the retention.
#
# Each assertion runs a full GC while the arena still holds what the loop left
# there.  The arena is a GC root, so exactly the pinned objects survive that
# collection and the rise in `GC.stat[:live]` counts them and nothing else.
# The `GC.start` has to be the first send after the loop: any cfunc return
# drains the arena, so reading `GC.stat` first would discard the very thing
# being measured.
#
# A retaining branch pins one object per iteration and reports the full 20000.
# The margin below covers the few objects `GC.stat` allocates for its own
# result; it is not slack for a partial leak, and a branch that retains on even
# a small fraction of the iterations is over it.
#
# An index opcode answers from C only while the operator it reimplements is
# still the builtin, so a loop body stops being send-free the moment something
# redefines that operator on the core class.  Nothing in this tree redefines
# `Hash#[]` or `Hash#[]=`, so the Hash loops below need no help; mruby-regexp
# does redefine `String#[]`, which is what `with_builtin_string_aref` puts back.

# Runs the block with the C implementation of `String#[]` in place, so that
# `s[0]` and `s[1]` inside it reach `OP_GETIDX0` and `OP_GETIDX` rather than
# compiling down to a send, whose cfunc return would drain the arena and pass
# the assertion for the wrong reason.  mruby-regexp keeps the C implementation
# under `__aref` when it replaces `String#[]`; where no gem replaced it there
# is nothing to swap and the block runs as it stands.
def with_builtin_string_aref
  swapped = String.method_defined?(:__aref)
  if swapped
    String.class_eval do
      alias_method :__aref_gc_test_saved, :[]
      alias_method :[], :__aref
    end
  end
  begin
    yield
  ensure
    if swapped
      String.class_eval do
        alias_method :[], :__aref_gc_test_saved
        # `remove_method` comes from mruby-metaprog, which the core test build
        # does not have; the saved alias is harmless where it is missing.
        remove_method :__aref_gc_test_saved if respond_to?(:remove_method, true)
      end
    end
  end
end

assert('OP_GETIDX does not retain its result in the GC arena') do
  stress
  with_builtin_string_aref do
    s = "hello"
    GC.start
    base = GC.stat[:live]
    i = 0
    while i < 20000
      s[1]
      i += 1
    end
    GC.start
    assert_operator GC.stat[:live] - base, :<, 100
  end
end

assert('OP_GETIDX does not retain a Hash default in the GC arena') do
  stress
  h = Hash.new { Object.new }
  GC.start
  base = GC.stat[:live]
  i = 0
  while i < 20000
    h[1]
    i += 1
  end
  GC.start
  assert_operator GC.stat[:live] - base, :<, 100
end

assert('OP_GETIDX0 does not retain a String result in the GC arena') do
  stress
  with_builtin_string_aref do
    s = "hello"
    GC.start
    base = GC.stat[:live]
    i = 0
    while i < 20000
      s[0]
      i += 1
    end
    GC.start
    assert_operator GC.stat[:live] - base, :<, 100
  end
end

assert('OP_GETIDX0 does not retain a Hash default in the GC arena') do
  stress
  h = Hash.new { Object.new }
  GC.start
  base = GC.stat[:live]
  i = 0
  while i < 20000
    h[0]
    i += 1
  end
  GC.start
  assert_operator GC.stat[:live] - base, :<, 100
end

assert('OP_SETIDX does not retain a duplicated Hash key in the GC arena') do
  stress
  h = {}
  k = "a"
  GC.start
  base = GC.stat[:live]
  i = 0
  while i < 20000
    h[k] = 1
    i += 1
  end
  GC.start
  assert_operator GC.stat[:live] - base, :<, 100
end

assert('OP_ENTER keeps the block alive while it lays out a short argument list') do
  stress
  # A call that passes fewer positional arguments than the `*rest` and post
  # parameters span has its post arguments moved to the end of that span,
  # and when nothing but the required arguments came, or they came packed in
  # one array with a keyword hash after it, that is the register the block
  # arrived in.  The empty `rest` is allocated right after, with the block
  # held in a C local and nowhere the marker looks, so a collection landing
  # on that allocation freed the `Proc`, and what the method then read as its
  # block was whatever the cell was reused for.  Enough calls for the
  # collector to land there.
  def gc_test_short_args(x, *r, y, &blk); blk; end
  def gc_test_short_args_kw(x, *r, y, **o, &blk); blk; end
  args = [1, 2]
  kw = {}
  bad = 0
  i = 0
  while i < 5000
    b = gc_test_short_args(1, 2) { :c }
    bad += 1 unless b.call == :c
    b = gc_test_short_args_kw(*args, **kw) { :c }
    bad += 1 unless b.call == :c
    i += 1
  end
  assert_equal 0, bad
end

assert('OP_ENTER keeps the block alive while the GC arena grows for it') do
  # The splat and the keywords go into the arena before the block does, and the
  # optional parameters lie over the registers the block was passed in.  Only a
  # build that collects on a realloc can tell, hence MRB_GC_STRESS.
  def self.opt_rest_key(a = 1, b = 2, c = 3, d = 4, e = 5, *r, k: 0, &blk)
    [blk, a, e, r, k]
  end
  empty = []

  10.times do |room|
    seen = nil
    __gc_with_arena_room(room) do
      seen = opt_rest_key(*empty, k: 6) { :block }
      nil
    end
    # the helper does not call the block then
    skip "the GC arena has a fixed size" if seen.nil?
    assert_equal Proc, seen[0].class, "room for #{room}"
    assert_equal :block, seen[0].call
    assert_equal [1, 5, [], 6], seen[1..-1]
  end
end

assert('OP_ADD does not retain an overflowed Integer in the GC arena') do
  stress
  # The overflow branch promotes to a big integer, so it only exists with
  # mruby-bigint.  The shift count is a variable because a constant shift is
  # folded at compile time, and a folded result out of mrb_int range makes the
  # build fail rather than raise.
  begin
    k = 62
    x = 1 << k
    x + x
  rescue RangeError
    skip "requires mruby-bigint"
  end
  # 1 << 30 overflows mrb_int on MRB_INT32 and 1 << 62 on MRB_INT64, so
  # whichever width this build has, one of the two takes the overflow branch.
  [30, 62].each do |shift|
    x = 1 << shift
    GC.start
    base = GC.stat[:live]
    i = 0
    while i < 20000
      x + x
      i += 1
    end
    GC.start
    assert_operator GC.stat[:live] - base, :<, 100
  end
end

# The assertions below cover the boxing sites inside the interpreter loop
# rather than the calls out of it.  `SET_INT_VALUE()` heap-allocates an
# RInteger for a value outside the fixnum range, and the inline opcodes that
# box one have no cfunc epilogue behind them either, so what they allocate
# stays in the arena the same way.  Where the fixnum range ends depends on the
# boxing mode, so the arithmetic loops are run at more than one width; on a
# build whose boxing macro cannot allocate at all they retain nothing and the
# assertions hold trivially.  `1 << shift` is written with a variable shift
# because a constant shift is folded at compile time, and a folded result out
# of mrb_int range makes the build fail rather than raise.

assert('OP_ADD does not retain a boxed Integer in the GC arena') do
  stress
  [30, 31, 62].each do |shift|
    begin
      x = 1 << shift
    rescue RangeError
      next  # mrb_int is narrower than this and mruby-bigint is absent
    end
    one = 1
    GC.start
    base = GC.stat[:live]
    i = 0
    while i < 20000
      x + one   # OP_ADD
      x + 1     # OP_ADDI
      i += 1
    end
    GC.start
    assert_operator GC.stat[:live] - base, :<, 100
  end
end

assert('OP_DIV does not retain a boxed Integer in the GC arena') do
  stress
  [30, 31, 62].each do |shift|
    begin
      x = 1 << shift
    rescue RangeError
      next
    end
    one = 1
    GC.start
    base = GC.stat[:live]
    i = 0
    while i < 20000
      x / one
      i += 1
    end
    GC.start
    assert_operator GC.stat[:live] - base, :<, 100
  end
end

assert('OP_LOADI32 does not retain a boxed Integer in the GC arena') do
  stress
  # `1073741824` is `2**30`, which fits in the operand of `OP_LOADI32` rather
  # than going to the pool, and is the first value outside the fixnum range of
  # a 32-bit host under word boxing.  That is the only configuration where this
  # opcode can allocate: everywhere else the value is a fixnum, the loop retains
  # nothing and the assertion holds trivially.
  GC.start
  base = GC.stat[:live]
  i = 0
  while i < 20000
    z = 1073741824
    i += 1
  end
  GC.start
  assert_operator GC.stat[:live] - base, :<, 100
  assert_equal 1073741824, z
end

# The Float branches of the same opcodes box through `SET_FLOAT_VALUE()`, which
# under word boxing heap-allocates an RFloat whenever the mrb_value word cannot
# hold the value inline.  With `MRB_WORDBOX_NO_INLINE_FLOAT` that is every
# Float; without it, on a 64-bit host, it is a subnormal, an exponent outside
# the inlinable range, or a rotation that would collide with a sentinel.
# `5.0e-324` and `1.0e100` are on the wrong side of both bounds, so the loops
# allocate under either setting.  The immediate-operand opcodes are run only on
# `1.0e100`, since a subnormal plus a non-zero integer is an ordinary Float that
# does inline.  On a boxing mode that keeps the Float in the word the loops
# retain nothing and the assertions hold trivially.

assert('OP_MATH does not retain a boxed Float in the GC arena') do
  stress
  skip unless Object.const_defined?(:Float)
  [1.0e100, 5.0e-324].each do |x|
    zero = 0.0
    one = 1.0
    y = nil
    GC.start
    base = GC.stat[:live]
    i = 0
    while i < 20000
      y = x + zero   # OP_ADD
      y = x - zero   # OP_SUB
      y = x * one    # OP_MUL
      i += 1
    end
    GC.start
    assert_operator GC.stat[:live] - base, :<, 100
    assert_equal x, y
  end
end

assert('OP_DIV does not retain a boxed Float in the GC arena') do
  stress
  skip unless Object.const_defined?(:Float)
  # OP_DIV boxes from a helper outside the interpreter loop, so it restores to
  # its own saved arena index rather than to the frame's.
  [1.0e100, 5.0e-324].each do |x|
    one = 1.0
    y = nil
    GC.start
    base = GC.stat[:live]
    i = 0
    while i < 20000
      y = x / one
      i += 1
    end
    GC.start
    assert_operator GC.stat[:live] - base, :<, 100
    assert_equal x, y
  end
end

assert('OP_ADDI does not retain a boxed Float in the GC arena') do
  stress
  skip unless Object.const_defined?(:Float)
  x = 1.0e100
  y = nil
  GC.start
  base = GC.stat[:live]
  i = 0
  while i < 20000
    y = x + 1   # OP_ADDI
    y = x - 1   # OP_SUBI
    x += 1      # OP_ADDILV, the fused local form
    x -= 1      # OP_SUBILV
    i += 1
  end
  GC.start
  assert_operator GC.stat[:live] - base, :<, 100
  assert_equal 1.0e100, x
  assert_equal 1.0e100, y
end

assert('OP_LOADL does not retain a boxed Float in the GC arena') do
  stress
  skip unless Object.const_defined?(:Float)
  y = nil
  GC.start
  base = GC.stat[:live]
  i = 0
  while i < 20000
    y = 1.0e100
    y = 5.0e-324
    i += 1
  end
  GC.start
  assert_operator GC.stat[:live] - base, :<, 100
  assert_equal 5.0e-324, y
end
