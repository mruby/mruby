require 'tempfile'
require 'open3'
require 'tmpdir'

MRUBY_BIN = "mruby"

def assert_mruby(exp_out, exp_err, exp_success, args)
  out, err, stat = Open3.capture3( *(cmd_list(MRUBY_BIN) + args))
  assert "assert_mruby" do
    assert_operator(exp_out, :===, out, "standard output")
    assert_operator(exp_err, :===, err, "standard error")
    assert_equal(exp_success, stat.success?, "exit success?")
  end
end

assert('regression for #1564') do
  # Prism reports the column at the start of the offending token and may
  # emit more than one diagnostic, so match a located syntax error at the
  # start of stderr rather than an exact column or a single line.
  assert_mruby("", /\A-e:1:\d+: syntax error,/, false, %w[-e <<])
  assert_mruby("", /\A-e:1:\d+: syntax error,/, false, %w[-e <<-])
end

assert('a construct the generator refuses is named on standard error') do
  # The generator writes its own message; the diagnostic list it also fills is
  # read by `mrbc`, not here.
  assert_mruby("", "-e:1: END not supported\n", false, ['-e', 'END { }'])
end

assert('OP_CALL on a receiver that is not a Proc is refused') do
  # OP_CALL reads ci->stack[0] as an RProc*. No compiled program contains the
  # instruction (the only iseq holding one is call_iseq in src/proc.c, entered
  # where a proc has just been put in place), so a forged image is the only way
  # to hand it something else: an immediate, whose bits become a misaligned
  # pointer, or a heap object, whose own contents are used as one.
  #
  # The opcode numbers are their position in include/mruby/ops.h. The image
  # built from them is run once as a whole below, which is what would notice
  # if a renumbering left these behind.
  op_loadi_0, op_string, op_call, op_stop = 6, 92, 53, 118

  image = lambda do |iseq, pool|
    body = [1, 4, 0, 0].pack('nnnn') + [iseq.length].pack('N') + iseq +
           [pool.length].pack('n') + pool.join + [0].pack('n')
    rec = [4 + body.length].pack('N') + body
    irep = 'IREP' + [8 + 4 + rec.length].pack('N') + '0400' + rec
    fin = "END\0" + [8].pack('N')
    total = 8 + 4 + 8 + irep.length + fin.length
    'RITE' + '0400' + [total].pack('N') + "MRB\0" + '0000' + irep + fin
  end

  str = 'AAAAAAAA'
  forged = {
    'Integer' => image.call([op_loadi_0, 0, op_call, op_stop].pack('C*'), []),
    'String'  => image.call([op_string, 0, 0, op_call, op_stop].pack('C*'),
                            [[0].pack('C') + [str.length].pack('n') + str + "\0"]),
  }
  forged.each do |type, bytes|
    file = Tempfile.new('call.mrb')
    File.binwrite(file.path, bytes)
    o, s = Open3.capture2e(*(cmd_list(MRUBY_BIN) + ['-b', file.path]))
    assert_false s.success?, o
    assert_include o, "wrong type #{type} (expected Proc)"
  end

  # A proc still answers where one was really put.
  script, bin = Tempfile.new('call.rb'), Tempfile.new('call2.mrb')
  File.write script.path, 'p Proc.new { 41 + 1 }.call'
  assert_run('mrbc', '--remove-lv', '-o', bin.path, script.path)
  o, s = Open3.capture2e(*(cmd_list(MRUBY_BIN) + ['-b', bin.path]))
  assert_true s.success?, o
  assert_equal '42', o.strip
end

assert('an irep record claiming more locals than registers is refused') do
  # The VM sizes a frame's registers by nregs and reaches for locals within
  # it, so a record with nlocals > nregs describes a frame that cannot exist:
  # OP_ENTER cleared nlocals slots of an nregs-sized stack and wrote past it.
  # The compiler never emits such a record, so the loader states the invariant.
  script, bin = Tempfile.new('test.rb'), Tempfile.new('test.mrb')
  File.write script.path, "def m(a); a; end\nm(1)\n"
  # --remove-lv: the LVAR section names nlocals-1 symbols, so leaving it in
  # would have the record refused for that instead of for what is tested here.
  assert_run('mrbc', '--remove-lv', '-o', bin.path, script.path)
  image = File.binread(bin.path)

  # The record of the method body is the one after the top-level record.
  irep = image.index('IREP')
  first = irep + 12
  second = first + image[first, 4].unpack1('N')
  nlocals, nregs = image[second + 4, 4].unpack('nn')
  assert_true nlocals <= nregs, "compiler emitted nlocals=#{nlocals} nregs=#{nregs}"

  forged = image.dup
  forged[second + 4, 2] = [nregs + 1].pack('n')
  forged_file = Tempfile.new('forged.mrb')
  File.binwrite(forged_file.path, forged)
  o, s = Open3.capture2e(*(cmd_list(MRUBY_BIN) + ['-b', forged_file.path]))
  assert_false s.success?, o
  assert_include o, 'irep load error'

  # The image it was forged from still runs.
  o, s = Open3.capture2e(*(cmd_list(MRUBY_BIN) + ['-b', bin.path]))
  assert_true s.success?, o
end

assert('regression for #1572') do
  script, bin = Tempfile.new('test.rb'), Tempfile.new('test.mrb')
  File.write script.path, 'p "ok"'
  assert_run('mrbc', '-g', '-o', bin.path, script.path)
  o, = Open3.capture2(*(cmd_list(MRUBY_BIN) + [bin.path]))
  assert_equal '"ok"', o.strip
end

assert '$0 value' do
  script, bin = Tempfile.new('test.rb'), Tempfile.new('test.mrb')

  # .rb script
  script.write "p $0\n"
  script.flush
  o, = Open3.capture2(*(cmd_list(MRUBY_BIN) + [script.path]))
  assert_equal "\"#{script.path}\"", o.chomp

  # .mrb file
  assert_run('mrbc', '-o', bin.path, script.path)
  o, = Open3.capture2(*(cmd_list(MRUBY_BIN) + [bin.path]))
  assert_equal "\"#{bin.path}\"", o.chomp

  # one liner
  o, = Open3.capture2(*(cmd_list(MRUBY_BIN) + ['-e', 'p $0']))
  assert_equal '"-e"', o.chomp
end

assert 'ARGV value' do
  assert_mruby(%{["ab", "cde"]\n}, "", true, %w[-e p(ARGV) ab cde])
  assert_mruby("[]\n", "", true, %w[-e p(ARGV)])
end

assert '__END__', '8.6' do
  script = Tempfile.new('test.rb')

  script.write <<EOS
p 'test'
  __END__ = 'fin'
p __END__
__END__
p 'legend'
EOS
  script.flush
  o, = Open3.capture2(*(cmd_list(MRUBY_BIN) + [script.path]))
  assert_equal "\"test\"\n\"fin\"\n", o
end

assert('garbage collecting built-in classes') do
  script = Tempfile.new('test.rb')

  script.write <<RUBY
NilClass = nil
GC.start
Array.dup
print nil.class.to_s
RUBY
  script.flush
  o, status = Open3.capture2(*(cmd_list(MRUBY_BIN) + [script.path]))
  assert_equal "NilClass", o
  assert_equal 0, status.exitstatus
end

assert('mruby -c option') do
  assert_mruby("Syntax OK\n", "", true, ["-c", "-e", "p 1"])
  # Column is Prism's (start of the token); just require a located error.
  assert_mruby("", /\A-e:1:\d+: syntax error,/, false, ["-c", "-e", "p 1; 1."])
end

assert('mruby -d option') do
  assert_mruby("false\n", "", true, ["-e", "p $DEBUG"])
  assert_mruby("true\n", "", true, ["-dep $DEBUG"])
end

assert('mruby -e option (no code specified)') do
  assert_mruby("", /\A.*: No code specified for -e\n\z/, false, %w[-e])
end

assert('mruby -h option') do
  assert_mruby(/\AUsage: #{Regexp.escape cmd_bin(MRUBY_BIN)} .*/m, "", true, %w[-h])
end

assert('mruby -r option') do
  lib = Tempfile.new('lib.rb')
  lib.write <<EOS
class Hoge
  def hoge
    :hoge
  end
end
EOS
  lib.flush

  script = Tempfile.new('test.rb')
  script.write <<EOS
print Hoge.new.hoge
EOS
  script.flush
  o, status = Open3.capture2(*(cmd_list(MRUBY_BIN) + ['-r', lib.path, script.path]))
  assert_equal 'hoge', o
  assert_equal 0, status.exitstatus

  o, status = Open3.capture2(*(cmd_list(MRUBY_BIN) +
                               ['-r', lib.path, '-r', script.path, '-e', 'print Hoge.class']))
  assert_equal 'hogeClass', o
  assert_equal 0, status.exitstatus
end

assert('mruby -r option gives each chunk its own special-variable scope') do
  # per-scope $~ comes with mruby-regexp; probe the binary rather than
  # skip forever on a fixed gem list
  probe, = Open3.capture2(*(cmd_list(MRUBY_BIN) + %w[-e print(Object.const_defined?(:Regexp))]))
  skip unless probe == "true"

  lib = Tempfile.new('lib.rb')
  lib.write <<EOS
"fromlib" =~ /fromlib/
$pr = -> { $~ && $~[0] }
EOS
  lib.flush

  script = Tempfile.new('test.rb')
  script.write <<EOS
p [$~ && $~[0], $pr.call]
"inmain" =~ /inmain/
p [$~ && $~[0], $pr.call]
EOS
  script.flush
  # the main program starts with $~ unset, as a file `ruby -r` loads does,
  # while a proc the library left behind keeps reading its own scope, in
  # both directions
  assert_mruby(%{[nil, "fromlib"]\n["inmain", "fromlib"]\n}, "", true, ['-r', lib.path, script.path])
end

assert('mruby -r option (no library specified)') do
  assert_mruby("", /\A.*: No library specified for -r\n\z/, false, %w[-r])
end

assert('mruby -r option (file not found)') do
  assert_mruby("", /\A.*: Cannot open library file: .*\n\z/, false, %w[-r _no_exists_])
end

assert('mruby -v option') do
  ver_re = '\Amruby \d+\.\d+\.\d+.* \(\d+-\d+-\d+\)\n'
  assert_mruby(/#{ver_re}\z/, "", true, %w[-v])
  # Verbose output is the irep disassembly followed by the program output.
  # Debug builds print prism's AST dump first; PRISM_BUILD_MINIMAL stubs the
  # pretty printer out, so elsewhere the irep is all there is.
  assert_mruby(/#{ver_re}.*irep .*:end\n\z/m, "", true, %w[-v -e p(:end)])
end

assert('mruby --verbose option') do
  assert_mruby(/\A(@ ProgramNode\b.*\n\n)?irep .*:end\n\z/m, "", true, %w[--verbose -e p(:end)])
end

assert('mruby --') do
  assert_mruby(%{["-x", "1"]\n}, "", true, %w[-e p(ARGV) -- -x 1])
end

assert('mruby invalid short option') do
  assert_mruby("", /\A.*: invalid option -1 .*\n\z/, false, %w[-1])
end

assert('mruby invalid long option') do
  assert_mruby("", /\A.*: invalid option --longopt .*\n\z/, false, %w[--longopt])
end

assert('unhandled exception') do
  assert_mruby("", /\bEXCEPTION\b.*\n\z/, false, %w[-e raise("EXCEPTION")])
end

assert('program file not found') do
  assert_mruby("", /\A.*: Cannot open program file: .*\n\z/, false, %w[_no_exists_])
end

assert('codegen error') do
  code = "def f(#{(1..100).map{|n| "a#{n}"} * ","}); end"
  assert_mruby("", /\A.*\n\z/, false, ["-e", code])
end

assert('top level local variables are in file scope') do
  arb, amrb = Tempfile.new('a.rb'), Tempfile.new('a.mrb')
  brb, bmrb = Tempfile.new('b.rb'), Tempfile.new('b.mrb')
  crb, cmrb = Tempfile.new('c.rb'), Tempfile.new('c.mrb')
  drb, dmrb = Tempfile.new('d.rb'), Tempfile.new('d.mrb')

  File.write arb.path, 'a = 1'
  assert_run('mrbc', '-g', '-o', amrb.path, arb.path)
  File.write brb.path, 'p a'
  assert_run('mrbc', '-g', '-o', bmrb.path, brb.path)
  assert_mruby("", /:1: undefined method 'a' .*\(NoMethodError\)\n\z/, false, ["-r", arb.path, brb.path])
  assert_mruby("", /:1: undefined method 'a' .*\(NoMethodError\)\n\z/, false, ["-b", "-r", amrb.path, bmrb.path])

  File.write crb.path, 'a, b, c = 1, 2, 3; A = -> { b = -2; [a, b, c] }'
  assert_run('mrbc', '-g', '-o', cmrb.path, crb.path)
  File.write drb.path, 'a, b = 5, 6; p A.call; p a, b'
  assert_run('mrbc', '-g', '-o', dmrb.path, drb.path)
  assert_mruby("[1, -2, 3]\n5\n6\n", "", true, ["-r", crb.path, drb.path])
  assert_mruby("[1, -2, 3]\n5\n6\n", "", true, ["-b", "-r", cmrb.path, dmrb.path])
end

assert('String#split still works when mruby-regexp is loaded') do
  # Only meaningful when mruby-regexp is built in; skip otherwise.
  _, _, stat = Open3.capture3(*(cmd_list(MRUBY_BIN) + ["-e", "Regexp"]))
  skip "mruby-regexp not loaded" unless stat.success?

  # The regexp-aware override in mruby-regexp used to replace the C-defined
  # String#split, leaving its `return super if ...` fast paths with no method
  # to delegate to (NoMethodError).  Now the override delegates via
  # `__split`, an alias of the original C method made in gem init before the
  # override takes the name.
  assert_mruby(%Q(["a", "b", "c"]\n), "", true,
               ["-e", 'p "a,b,c".split(",")'])
  assert_mruby(%Q(["abc", "abc", "abc"]\n), "", true,
               ["-e", 'p "abc abc abc".split'])
  assert_mruby(%Q(["hello", "world"]\n), "", true,
               ["-e", 'p "hello world".split(/\s+/)'])
end

assert('a directory as the program file is refused') do
  # Only POSIX systems open a directory for reading; Windows refuses it at
  # fopen() and reports that instead.
  skip 'fopen() refuses a directory' if target_win?
  # A directory opens for reading and then fails every read, and the loader
  # answers nil for that without raising, so without a check it ran as an
  # empty program: no output, no diagnostic, exit 0.
  Dir.mktmpdir do |dir|
    assert_mruby("", /Cannot read program file/, false, [dir])
  end
end

assert('a directory as a library file is refused') do
  skip 'fopen() refuses a directory' if target_win?
  # -r took the same swallowed read, and went on to run the program.
  Dir.mktmpdir do |dir|
    assert_mruby("", /Cannot read library file/, false, ["-r", dir, "-e", "puts 1"])
  end
end

assert('symbol GC keeps a symbol its bytecode has not loaded yet') do
  # The symbol GC took its roots from live objects only, so a symbol whose
  # single holder was bytecode that had not run yet was freed under the
  # instruction about to load it: the method answered a symbol with no name,
  # and joining an array of such symbols dereferenced the undefined value
  # mrb_sym_str() answers for one.  Compiled here rather than in mrbtest
  # because an embedded irep interns its symbols statically, and the sweep
  # passes those over.
  #
  # MRB_SYMBOL_MAX defaults to 4096, and names short enough to pack into the
  # symbol itself spend no entry, so the filler names have to be long.
  script = Tempfile.new('symbol_gc.rb')
  script.write <<~'SRC'
    def probe
      :mruby_symbol_gc_probe
    end
    def probe_ary
      %I[mruby_symbol_gc_a mruby_symbol_gc_b]
    end
    i = 0
    while i < 5000
      "symbol_gc_probe_name_#{i}".to_sym
      i += 1
    end
    p probe
    p probe_ary
    p(probe_ary * ",")
  SRC
  script.flush
  out, _err, stat = Open3.capture3(*(cmd_list(MRUBY_BIN) + [script.path]))
  assert_true stat.success?, "mruby exited #{stat.exitstatus.inspect}"
  assert_equal <<~'EXP', out
    :mruby_symbol_gc_probe
    [:mruby_symbol_gc_a, :mruby_symbol_gc_b]
    "mruby_symbol_gc_a,mruby_symbol_gc_b"
  EXP
end

assert('a -r library that does not load is fatal') do
  # The library's exception was left on the state and nowhere else, and the
  # program's first successful run overwrote it, so the failure vanished: a
  # syntax error printed its diagnostic and carried on, a library that raised
  # said nothing at all, and both exited 0 with the program's output.  `ruby
  # -r` exits 1 for each of these.
  lib = Tempfile.new(['lib', '.rb'])

  File.write(lib.path, "def f(\n")
  assert_mruby("", /syntax error/, false, ["-r", lib.path, "-e", "puts 1"])

  File.write(lib.path, "raise 'lib boom'\n")
  assert_mruby("", /lib boom/, false, ["-r", lib.path, "-e", "puts 1"])

  # An .mrb library takes the irep loader instead, which has always raised
  # for this; only the check that reads the exception was missing.
  bin = Tempfile.new(['lib', '.mrb'])
  File.write(bin.path, "not an irep\n")
  assert_mruby("", /irep load error/, false, ["-r", bin.path, "-e", "puts 1"])
end

assert('a -r library that loads still runs the program') do
  lib = Tempfile.new(['lib', '.rb'])
  File.write(lib.path, "def libfn; 42; end\n")
  assert_mruby("42\n", "", true, ["-r", lib.path, "-e", "puts libfn"])
end

assert('a C call keeps its receiver while it falls to method_missing') do
  # The sort block's answer is held by nothing but the call that asks it
  # `> 0`; the call allocated for method_missing before it put the receiver
  # on the stack, and the GC freed it there. A fresh process keeps the heap
  # in the state that shows it.
  script = Tempfile.new(['sortmm', '.rb'])
  File.write(script.path, <<~'RUBY')
    cmp = Class.new do
      def initialize(v) = @v = v
      def method_missing(m, *a)
        Array.new(50) { "pad" * 4 }
        m == :> ? @v > 0 : @v < 0
      end
      def respond_to_missing?(*) = true
    end
    a = (1..300).map { |i| (i * 7919) % 1000 }
    5.times { raise "misordered" unless a.sort == a.sort { |x, y| cmp.new(x <=> y) } }
    puts "ok"
  RUBY
  assert_mruby("ok\n", "", true, [script.path])
end

assert('the loader refuses instructions that reach outside their irep') do
  # The compiler never writes such bytes, so the loader checks each
  # instruction against its irep: a register past nregs, an opcode the VM
  # does not have, a send whose arguments run past the frame.
  script, bin = Tempfile.new('test.rb'), Tempfile.new('test.mrb')
  File.write script.path, "a = 1\np a\n"
  assert_run('mrbc', '--remove-lv', '-o', bin.path, script.path)
  image = File.binread(bin.path)
  o, s = Open3.capture2e(*(cmd_list(MRUBY_BIN) + ['-b', bin.path]))
  assert_true s.success?, o
  assert_equal "1\n", o

  # LOADI_1 R1; MOVE R3 R1; SSEND R2 :p n=1
  code = image.index("\x07\x01\x01\x03\x01\x2f\x02\x00\x01".b)
  assert_not_nil code, "compiler output changed"
  forge = lambda do |off, byte|
    forged = image.dup
    forged.setbyte(code + off, byte)
    File.binwrite(bin.path, forged)
    o, s = Open3.capture2e(*(cmd_list(MRUBY_BIN) + ['-b', bin.path]))
    assert_false s.success?, o
    assert_include o, "irep load error"
  end
  forge.(1, 200)    # LOADI_1 R200
  forge.(0, 0xff)   # no such opcode
  forge.(8, 14)     # SSEND with 14 arguments in a frame of 5 registers
end

assert('a long chain of operators, calls or elsif compiles') do
  # Each link is nested in the one after it, and an `elsif` in the clause
  # before it.  The nesting is limited, but these are not deep to a reader.
  script = Tempfile.new('test.rb')
  n = 1000
  File.write script.path, <<~RUBY
    a = 1; f = nil
    p #{(['a'] * n).join(' + ')}
    p (#{(1..n).map { |i| "'#{i % 10}'" }.join(" +\n")}).size
    p a#{'.succ' * n}
    p a#{'&.succ' * n}
    p f&.x#{'.nil?.!' * n}
    p a#{'.then { |x| x + 1 }' * n}
    p((#{(['a'] * n).join(' && ')} && :and))
    p((#{(['f'] * n).join(' || ')} || :or))
    p((#{(['f && a'] * n).join(' || ')}))
    def find(x)
      if x == 0 then :v0
      #{(1...n).map { |i| "elsif x == #{i} then :v#{i}" }.join("\n")}
      end
    end
    p find(0), find(500), find(#{n - 1}), find(-1)
    if a == 0
    #{"elsif a == 0 # nothing to do\n" * n}
    else p :else
    end
  RUBY
  out = "1000\n1000\n1001\n1001\ntrue\n1001\n:and\n:or\nnil\n:v0\n:v500\n:v999\nnil\n:else\n"
  assert_mruby(out, "", true, [script.path])
end

assert('a forward jump compiles after 32KB of bytecode') do
  # A jump whose destination is not known yet starts a chain of jumps that
  # codegen patches once it reaches the destination. The start of a chain was
  # written as a jump to address 0, so every chain begun past the first 32KB
  # of a method failed with "too big jump offset", however short the jump.
  script = Tempfile.new('test.rb')
  src = +"x = 1; y = nil; n = 0\n"
  src << "n += 1\n" * 20000
  src << <<~'RUBY'
    r = []
    r << :if if x
    r << (x && :and)
    r << (y || :or)
    r << (raise('e') rescue :rescue)
    r << (case x; in 0 | 1 then :alt; else :none; end)
    i = 0
    while true
      i += 1
      break if i > 2
    end
    r << i
    p n, r
  RUBY
  File.write script.path, src
  assert_mruby("20000\n[:if, :and, :or, :rescue, :alt, 3]\n", "", true, [script.path])
end

assert('a forward jump compiles over 32KB of bytecode') do
  # The operand of a jump has 16 bits, so a long one goes by others on its way
  script = Tempfile.new('test.rb')
  list = (0...15000).to_a.join(',')
  File.write script.path, <<~RUBY
    def memo = (@memo ||= [#{list}])
    p memo.size, memo.size
    h = {}
    h[:a] ||= [#{list}]
    h[:a] &&= [#{list}, 0]
    p h[:a].size
    def opt(a = [#{list}], b = [#{list}], c: [#{list}]) = [a, b, c].map(&:size)
    p opt, opt([1]), opt([1], [2], c: [])
    p ->(a = [#{list}], b: [#{list}], c:) {}.arity
    def str(s)
      case s
      #{(0...3000).map { |i| "when 's#{i}', /\\Ax#{i}\\z/ then 'v#{i}'" }.join("\n")}
      else :none
      end
    end
    p str('s0'), str('x0'), str('x1500'), str('s2999'), str('')
    def pat(x)
      case x
      #{(0...3000).map { |i| "in [#{i}, 0 | 1 => y] then [:v#{i}, y]" }.join("\n")}
      else :none
      end
    end
    p pat([0, 0]), pat([1500, 1]), pat([2999, 0]), pat([2999, 2])
    def body(x, r)
      begin
        return r if x == :return
        raise 'e' if x == :raise
        [#{list}]
        r << :body
      rescue
        [#{list}]
        r << :rescue
      else
        [#{list}]
        r << :else
      ensure
        [#{list}]
        r << :ensure
      end
      r
    end
    p body(:return, []), body(:raise, []), body(nil, [])
  RUBY
  out = <<~OUT
    15000
    15000
    15001
    [15000, 15000, 15000]
    [1, 15000, 15000]
    [1, 1, 0]
    -2
    "v0"
    "v0"
    "v1500"
    "v2999"
    :none
    [:v0, 0]
    [:v1500, 1]
    [:v2999, 0]
    :none
    [:ensure]
    [:rescue, :ensure]
    [:body, :else, :ensure]
  OUT
  assert_mruby(out, "", true, [script.path])
end
