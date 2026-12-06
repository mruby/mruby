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

assert('OP_ENTER ASPEC exceeding nregs is refused') do
  # vm_op_enter writes to register indices derived from the ASPEC field:
  # the block register sits at m1+o+r+m2+kd+1. When a crafted binary sets
  # nregs too small for the ASPEC layout, those writes land past the frame
  # boundary on the VM stack.
  script, bin = Tempfile.new('aspec.rb'), Tempfile.new('aspec.mrb')
  File.write script.path, "def m(a,b,c,d,e,f,g,h,i,j, k=nil); a; end\nm(1,2,3,4,5,6,7,8,9,10)\n"
  assert_run('mrbc', '--remove-lv', '-o', bin.path, script.path)
  image = File.binread(bin.path)

  # Find the method irep (second record) and shrink its nregs so the
  # ASPEC layout (m1=10, o=1, blk_pos=12) exceeds the frame.
  irep = image.index('IREP')
  first = irep + 12
  second = first + image[first, 4].unpack1('N')
  nlocals, nregs = image[second + 4, 4].unpack('nn')
  assert_true nregs >= 13, "compiler emitted nregs=#{nregs}, expected >= 13"

  # Set both nlocals and nregs to 2 so the nlocals<=nregs check passes
  # and the ASPEC check is what rejects the binary.
  forged = image.dup
  forged[second + 4, 4] = [2, 2].pack('nn')  # nlocals = 2, nregs = 2
  forged_file = Tempfile.new('aspec_forged.mrb')
  File.binwrite(forged_file.path, forged)
  o, s = Open3.capture2e(*(cmd_list(MRUBY_BIN) + ['-b', forged_file.path]))
  assert_false s.success?, o
  assert_include o, 'irep load error'

  # The original image still runs.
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
