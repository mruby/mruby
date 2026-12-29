##
# Proc(Ext) Test

def enable_debug_info?
  return @enable_debug_info unless @enable_debug_info == nil
  begin
    raise
  rescue => e
    @enable_debug_info = !e.backtrace.empty?
    if @enable_debug_info && e.backtrace[0].include?("(unknown)")
      @enable_debug_info = false
    end
    return @enable_debug_info
  end
end

assert('Proc#source_location') do
  skip unless enable_debug_info?
  file, line = Proc.new{}.source_location
  assert_equal __FILE__, file
  assert_equal __LINE__ - 2, line
end

assert('Proc#inspect') do
  ins = Proc.new{}.inspect
  if enable_debug_info?
    metas = %w(\\ * ? [ ] { })
    file = __FILE__.split("").map{|c| metas.include?(c) ? "\\#{c}" : c}.join
    line = __LINE__ - 4
  else
    file = line = "-"
  end
  assert_match "#<Proc:0x* #{file}:#{line}>", ins
end

assert('Proc#lambda?') do
  assert_true lambda{}.lambda?
  assert_true !Proc.new{}.lambda?
end

assert('Proc#===') do
  proc = Proc.new {|a| a * 2}
  assert_equal 20, (proc === 10)

  proc = Proc.new {|a, k: 1, &b| [a, k, b && b.call]}
  assert_equal [10, 2, 3], proc.===(10, k: 2) { 3 }
  assert_equal 4, lambda {|k:| k}.===(k: 4)
end

assert('Proc#yield') do
  proc = Proc.new {|a| a * 2}
  assert_equal 20, proc.yield(10)

  proc = Proc.new {|a, k: 1, &b| [a, k, b && b.call]}
  assert_equal [10, 2, 3], proc.yield(10, k: 2) { 3 }
  assert_equal 4, lambda {|k:| k}.yield(k: 4)
end

assert('Proc#curry') do
  b = proc {|x, y, z| (x||0) + (y||0) + (z||0) }
  assert_equal 6, b.curry[1][2][3]
  assert_equal 6, b.curry[1, 2][3, 4]
  assert_equal 6, b.curry(5)[1][2][3][4][5]
  assert_equal 6, b.curry(5)[1, 2][3, 4][5]
  assert_equal 1, b.curry(1)[1]

  b = lambda {|x, y, z| (x||0) + (y||0) + (z||0) }
  assert_equal 6, b.curry[1][2][3]
  assert_raise(ArgumentError) { b.curry[1, 2][3, 4] }
  assert_raise(ArgumentError) { b.curry(5) }
  assert_raise(ArgumentError) { b.curry(1) }

  assert_false(proc{}.curry.lambda?)
  assert_true(lambda{}.curry.lambda?)

  # #2855: lambda with optional param: curry must validate against max arity
  l = lambda {|a, b=nil|}
  assert_raise(ArgumentError) { l.curry(3) }   # over max
  assert_kind_of Proc, l.curry(2)              # within range
  assert_kind_of Proc, l.curry(1)              # at min
  assert_kind_of Proc, lambda {|a, *b|}.curry(99) # rest -> unbounded

  # all keywords together count as one more argument
  assert_kind_of Proc, lambda {|k: 1|}.curry(1)
  assert_raise(ArgumentError) { lambda {|k: 1, l: 2|}.curry(2) }
  assert_kind_of Proc, lambda {|a, **k|}.curry(2)
  assert_raise(ArgumentError) { lambda {|a, **k|}.curry(3) }

  # nil is as good as no arity, and a negative one is not that of the lambda
  assert_equal 7, lambda {|a| a }.curry(nil)[7]
  assert_raise(ArgumentError) { lambda {|a| a }.curry(-2) }
  assert_raise(ArgumentError) { lambda {|*a| a }.curry(-2) }

  # the block of the call that completes the arguments is passed on
  l = lambda {|a, b, &c| c.call(a, b) }
  assert_equal 12, l.curry[3][4] {|x, y| x * y }
  assert_equal 12, l.curry[3] {|x, y| 0 }[4] {|x, y| x * y }
end

assert('Proc#parameters') do
  assert_equal([], Proc.new {}.parameters)
  assert_equal([], Proc.new {||}.parameters)
  assert_equal([[:opt, :a]], Proc.new {|a|}.parameters)
  assert_equal([[:req, :a]], lambda {|a|}.parameters)
  assert_equal([[:opt, :a]], lambda {|a=nil|}.parameters)
  assert_equal([[:req, :a]], ->(a){}.parameters)
  assert_equal([[:rest, :*]], lambda { |*| }.parameters)
  assert_equal([[:rest, :a]], Proc.new {|*a|}.parameters)
  assert_equal([[:opt, :x], [:opt, :y], [:rest, :other]], Proc.new{|x,y=42,*other|}.parameters)
  assert_equal([[:opt, :a], [:opt, :b], [:opt, :c], [:opt, :d], [:rest, :e], [:opt, :f], [:opt, :g], [:block, :h]], Proc.new {|a,b,c=:c,d=:d,*e,f,g,&h|}.parameters)
  assert_equal([[:req, :a], [:req, :b], [:opt, :c], [:opt, :d], [:rest, :e], [:req, :f], [:req, :g], [:block, :h]], lambda {|a,b,c=:c,d=:d,*e,f,g,&h|}.parameters)
  # the keyword dictionary is there for keywords without ** too
  assert_equal([[:req, :a], [:key, :k]], ->(a, k: 1){}.parameters)
  assert_equal([[:req, :a], [:key, :k], [:block, :b]], ->(a, k: 1, &b){}.parameters)
  assert_equal([[:key, :k], [:keyrest, :o], [:block, :b]], ->(k: 1, **o, &b){}.parameters)
  assert_equal([[:keyrest, :o]], ->(**o){}.parameters)
  assert_equal([[:rest, :*], [:keyrest, :**], [:block, :&]], ->(*, **, &){}.parameters)
  assert_equal([[:noblock]], ->(&nil){}.parameters)
  assert_equal([[:req, :a], [:key, :k], [:noblock]], ->(a, k: 1, &nil){}.parameters)
  assert_equal([[:req, :x], [:nokey]], ->(x, **nil){}.parameters)
  assert_equal([[:nokey], [:noblock]], ->(**nil, &nil){}.parameters)
end

assert('Proc#parameters with required keywords') do
  assert_equal([[:keyreq, :k]], ->(k:){}.parameters)
  assert_equal([[:keyreq, :k]], proc{|k:|}.parameters)
  # the required ones first, each group in the order it was written
  assert_equal([[:req, :a], [:keyreq, :x], [:keyreq, :z], [:key, :w], [:key, :y], [:keyrest, :o], [:block, :b]],
               ->(a, w: 1, x:, y: a ? 2 : 3, z:, **o, &b){}.parameters)
  # the defaults of the positional parameters come before the keywords
  assert_equal([[:opt, :a], [:opt, :b], [:keyreq, :k], [:key, :l]],
               ->(a = 1, b = [a].map {|v| v }, l: {a: 1}, k:){}.parameters)
end

assert('&nil gets no name from the code around it') do
  # the offset of `&` was read as the name, any symbol or none the compiler
  # had, which aborted it
  x = 1
  assert_equal([[:noblock]], ->(&nil){}.parameters)
end

assert('Proc#to_proc') do
  proc = Proc.new {}
  assert_equal proc, proc.to_proc
end

assert('Kernel#proc') do
  assert_true !proc{|a|}.lambda?

  assert_raise LocalJumpError do
    proc{ break }.call
  end
end

assert "Proc#<< and Proc#>>" do
  add3 = ->(n) { n + 3 }
  mul2 = ->(n) { n * 2 }

  f1 = mul2 << add3
  assert_kind_of Proc, f1
  assert_equal 16, f1.call(5)

  f2 = mul2 >> add3
  assert_kind_of Proc, f2
  assert_equal 13, f2.call(5)
end

assert('mrb_proc_new_cfunc_with_env') do
  ProcExtTest.mrb_proc_new_cfunc_with_env(:test)
  ProcExtTest.mrb_proc_new_cfunc_with_env(:mruby)

  t = ProcExtTest.new

  assert_equal :test, t.test
  assert_equal :mruby, t.mruby
end

assert('mrb_cfunc_env_get') do
  ProcExtTest.mrb_cfunc_env_get :get_int, [0, 1, 2]

  t = ProcExtTest.new

  assert_raise(TypeError) { t.cfunc_without_env }

  assert_raise(IndexError) { t.get_int(-1) }
  assert_raise(IndexError) { t.get_int(3) }

  assert_equal 1, t.get_int(1)
end

assert('Proc#call on a cfunc proc, from the VM and from C') do
  pr = ProcExtTest.cfunc_proc_with_env(:env)

  assert_equal [:env, 1, 2], pr.call(1, 2)
  assert_equal [:env, 1, 2], ProcExtTest.funcall_call(pr, 1, 2)
  assert_equal [:env], ProcExtTest.funcall_call(pr)
  assert_equal [[:env, 3]], [3].map(&pr)

  # the default proc of a Hash: hash.c calls it with mrb_funcall
  h = Hash.new(&pr)
  assert_equal [:env, h, :missing], h[:missing]
end

assert('a cfunc proc that raises, through Proc#call from C') do
  pr = ProcExtTest.cfunc_proc_raising

  assert_raise(ArgumentError) { pr.call }
  assert_raise(ArgumentError) { ProcExtTest.funcall_call(pr) }
  assert_raise(ArgumentError) { Hash.new(&pr)[:missing] }
end

assert('mrb_ci_given_argc() keeps the count OP_ENTER rewrites') do
  t = ProcExtTest
  def t.yield_args(*a) = yield(*a)
  def t.yield_kw = yield(1, k: 2)
  b2 = proc { |a, b| t.given_argc }
  assert_equal 1, t.yield_args(1, &b2)
  assert_equal 2, t.yield_args(1, nil, &b2)
  assert_equal 1, t.yield_args([1, 2], &b2)
  assert_equal 0, t.yield_args(&b2)
  assert_equal 3, t.yield_args(1, 2, 3, &b2)
  assert_equal 20, t.yield_args(*(1..20).to_a, &b2)
  assert_equal 2, t.yield_kw(&b2)
  assert_equal 2, t.yield_args(1, 2) { t.given_argc }
  assert_equal 1, t.yield_args(1) { |*r| t.given_argc }
  assert_equal 1, ->(a) { t.given_argc }.call(1)
  assert_equal 2, ->(a, b = 0) { t.given_argc }.call(1, 2)
end

assert('case/in - a lambda literal') do
  # The literal parsed, and then failed to match whatever it was given.
  assert_equal :one, (case 1; in ->(x) { x == 1 } then :one; else :other; end)
  assert_equal :other, (case 2; in ->(x) { x == 1 } then :one; else :other; end)
  assert_equal [1, 2], (case [1, 2]; in [->(x) { x == 1 } => a, b] then [a, b]; else :other; end)
end
