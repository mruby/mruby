# frozen_string_literal: true
##
# frozen_string_literal magic comment

def fsl_lit; "fsl literal"; end
def fsl_lit_again; "fsl literal"; end
def fsl_interp(x); "fsl #{x}"; end

assert('frozen_string_literal: a literal is frozen') do
  assert_true "abc".frozen?
end

assert('frozen_string_literal: one site yields one object') do
  assert_true fsl_lit.equal?(fsl_lit)
end

assert('frozen_string_literal: same content at two sites is one object') do
  assert_true fsl_lit.equal?(fsl_lit_again)
end

assert('frozen_string_literal: the literal survives GC') do
  a = fsl_lit
  GC.start
  assert_true a.equal?(fsl_lit)
  assert_true a.equal?(fsl_lit_again)
end

assert('frozen_string_literal: %w elements are frozen') do
  a = %w[fsl_w1 fsl_w2]
  assert_true a[0].frozen?
  assert_true a[1].frozen?
end

assert('frozen_string_literal: mutation raises FrozenError') do
  assert_raise(FrozenError) { "abc".replace("d") }
end

assert('frozen_string_literal: dup is mutable') do
  assert_equal "d", "abc".dup.replace("d")
end

assert('frozen_string_literal: interpolation is mutable and fresh') do
  s = fsl_interp(1)
  assert_false s.frozen?
  assert_false s.equal?(fsl_interp(1))
  assert_equal "fsl changed", s.replace("fsl changed")
end

assert('frozen_string_literal: interpolated symbol with one part') do
  assert_equal :abc, :"abc"
end

def fsl_adjacent; "fsl " "adjacent"; end
def fsl_heredoc
  <<~EOS
    fsl heredoc
    two lines
  EOS
end

assert('frozen_string_literal: adjacent literals are one frozen object') do
  assert_true fsl_adjacent.frozen?
  assert_equal "fsl adjacent", fsl_adjacent
  assert_true fsl_adjacent.equal?(fsl_adjacent)
end

assert('frozen_string_literal: a plain heredoc is frozen') do
  assert_true fsl_heredoc.frozen?
  assert_equal "fsl heredoc\ntwo lines\n", fsl_heredoc
  assert_true fsl_heredoc.equal?(fsl_heredoc)
end

assert('frozen_string_literal: a heredoc with interpolation is mutable') do
  x = 1
  s = <<~EOS
    fsl #{x}
  EOS
  assert_false s.frozen?
  assert_equal "changed", s.replace("changed")
end

assert('frozen_string_literal: __FILE__ is frozen') do
  assert_true __FILE__.frozen?
end

assert('frozen_string_literal: a freed irep leaves the site cache') do
  skip "needs mruby-compiler" unless Mrbtest.respond_to?(:fstr_load)
  src = "# frozen_string_literal: true\n'fsl from a freed irep'"
  before = Mrbtest.fstr_sites
  Mrbtest.fstr_load(src)
  assert_equal before + 1, Mrbtest.fstr_sites
  GC.start
  assert_equal before, Mrbtest.fstr_sites
end

assert('frozen_string_literal: a literal concatenation over 64 KB still compiles') do
  skip "needs mruby-compiler" unless Mrbtest.respond_to?(:fstr_load)
  part = "'" + "x" * 40000 + "'"
  src = "# frozen_string_literal: true\n" + part + " " + part
  s = Mrbtest.fstr_load(src)
  assert_equal 80000, s.size
  assert_true s.frozen?
end

assert('frozen_string_literal: an unreferenced literal content is collected') do
  skip "needs mruby-compiler" unless Mrbtest.respond_to?(:fstr_load)
  src = "# frozen_string_literal: true\n'fsl collected content'"
  GC.start; GC.start  # contents orphaned by earlier tests leave the index
  before = Mrbtest.fstr_contents
  Mrbtest.fstr_load(src)
  assert_equal before + 1, Mrbtest.fstr_contents
  GC.start
  GC.start
  assert_equal before, Mrbtest.fstr_contents
end

assert('frozen_string_literal: orphaned contents are pruned from a small index') do
  skip "needs mruby-compiler" unless Mrbtest.respond_to?(:fstr_orphans_left)
  assert_equal 0, Mrbtest.fstr_orphans_left
end
