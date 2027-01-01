##
# IO Test

MRubyIOTestUtil.io_test_setup
$cr, $cmd = MRubyIOTestUtil.win? ? [1, "cmd /c "] : [0, ""]
$cat = MRubyIOTestUtil.win? ? 'findstr "^"' : 'cat'

def assert_io_open(meth)
  assert "assert_io_open" do
    fd = IO.sysopen($mrbtest_io_rfname)
    assert_equal Integer, fd.class
    io1 = IO.__send__(meth, fd)
    begin
      assert_equal IO, io1.class
      assert_equal $mrbtest_io_msg, io1.read
    ensure
      io1.close
    end

    if meth == :open
      io2 = IO.__send__(meth, IO.sysopen($mrbtest_io_rfname))do |io|
        if meth == :open
          assert_equal $mrbtest_io_msg, io.read
        else
          flunk "IO.#{meth} does not take block"
        end
      end
    end

    # 1023 and 500 are both descriptors nothing has opened, either side of the
    # 512 that _getmaxstdio() answers on Windows. The number used to decide
    # which way the check went there: above it the descriptor was refused, and
    # below it the CRT was asked about a descriptor it did not have, which ends
    # the process unless the invalid parameter handler is taken over first.
    assert_raise(Errno::EBADF) { IO.__send__(meth, 1023) }
    assert_raise(Errno::EBADF) { IO.__send__(meth, 500) }
    assert_raise(Errno::EBADF) { IO.__send__(meth, 1 << 26) }
  end
end

assert('IO.class', '15.2.20') do
  assert_equal(Class, IO.class)
end

assert('IO.superclass', '15.2.20.2') do
  assert_equal(Object, IO.superclass)
end

assert('IO.ancestors', '15.2.20.3') do
  assert_include(IO.ancestors, Enumerable)
end

assert('IO.open', '15.2.20.4.1') do
  assert_io_open(:open)
end

assert('IO.open passes keywords on to new') do
  IO.open(IO.sysopen($mrbtest_io_rfname), mode: "r", binmode: true) do |io|
    assert_true io.binmode?
    assert_equal $mrbtest_io_msg, io.read
  end
  File.open($mrbtest_io_wfname, "w", binmode: true) { |f| assert_true f.binmode? }
end

assert('IO#binmode and IO#binmode?') do
  io = IO.open(IO.sysopen($mrbtest_io_rfname), "r")
  assert_false io.binmode?
  assert_same io, io.binmode
  assert_true io.binmode?
  assert_true io.dup.binmode?
  assert_equal $mrbtest_io_msg, io.read
  io.close
  assert_raise(IOError) { io.binmode }
  assert_raise(IOError) { io.binmode? }

  io = IO.open(IO.sysopen($mrbtest_io_rfname), "rb")
  assert_true io.binmode?
  io.close
  io = IO.new(IO.sysopen($mrbtest_io_rfname), "r", binmode: true)
  assert_true io.binmode?
  io.close
  io = IO.new(IO.sysopen($mrbtest_io_rfname), File::RDONLY | File::BINARY)
  assert_true io.binmode?
  io.close
  File.open($mrbtest_io_rfname, "rb") { |f| assert_true f.binmode? }
  File.open($mrbtest_io_rfname) { |f| assert_false f.binmode? }
end

assert('IO#binmode reads line endings as they are') do
  File.open($mrbtest_io_wfname, "wb") { |f| f.write "a\r\nb" }
  File.open($mrbtest_io_wfname, "r") { |f| f.binmode; assert_equal "a\r\nb", f.read }
  IO.open(IO.sysopen($mrbtest_io_wfname), "r", binmode: true) { |f| assert_equal "a\r\nb", f.read }
  File.open($mrbtest_io_wfname, "w") {}  # other tests expect it empty
end

assert('the streams of IO.pipe start out of binary mode') do
  r, w = IO.pipe
  assert_false r.binmode?
  assert_false w.binmode?
  r.close
  w.close
end

assert('IO#external_encoding and IO#internal_encoding') do
  # nil from both without mruby-encoding
  enc = Object.const_defined?(:Encoding)
  utf8 = enc ? Encoding::UTF_8 : nil
  binary = enc ? Encoding::BINARY : nil
  File.open($mrbtest_io_rfname) do |f|
    assert_equal utf8, f.external_encoding
    assert_nil f.internal_encoding
  end
  File.open($mrbtest_io_rfname, "rb") { |f| assert_equal binary, f.external_encoding }
  File.open($mrbtest_io_rfname, "rb:UTF-8") { |f| assert_equal utf8, f.external_encoding }
  # a stream that can be written and names no encoding: nil, as in CRuby
  File.open($mrbtest_io_wfname, "w") { |f| assert_nil f.external_encoding }
  File.open($mrbtest_io_wfname, "r+") { |f| assert_nil f.external_encoding }
  File.open($mrbtest_io_wfname, "w:UTF-8") { |f| assert_equal utf8, f.external_encoding }
  File.open($mrbtest_io_wfname, "w") { |f| f.binmode; assert_equal binary, f.external_encoding }
  r, w = IO.pipe
  assert_equal utf8, r.external_encoding
  assert_nil w.external_encoding
  r.close
  w.close
  # a closed stream answers too, as in CRuby
  f = File.open($mrbtest_io_rfname)
  f.close
  assert_equal utf8, f.external_encoding
  assert_nil f.internal_encoding
end

assert('IO#set_encoding') do
  enc = Object.const_defined?(:Encoding)
  File.open($mrbtest_io_rfname) do |f|
    assert_same f, f.set_encoding("BINARY")
    assert_true f.binmode?
    assert_equal Encoding::BINARY, f.external_encoding if enc
    # out of binary mode again, as the mode "rb:UTF-8" leaves it
    f.set_encoding("UTF-8")
    assert_false f.binmode?
    # the internal encoding and the options are ignored
    f.set_encoding("ASCII-8BIT:UTF-8")
    assert_true f.binmode?
    assert_nil f.internal_encoding
    f.set_encoding("utf-8", "UTF-8", invalid: :replace)
    assert_false f.binmode?
    f.set_encoding("BOM|UTF-8")
    assert_false f.binmode?
    f.set_encoding("US-ASCII")
    assert_false f.binmode?
    # a name mruby does not read is ignored, with a warning
    f.set_encoding("BINARY")
    f.set_encoding("EUC-JP")
    assert_true f.binmode?
    f.set_encoding(nil)
    assert_false f.binmode?
    assert_raise(TypeError) { f.set_encoding(1) }
    f.set_encoding("BINARY")
    s = f.read
    assert_equal $mrbtest_io_msg, s
    assert_equal Encoding::BINARY, s.encoding if enc
  end
  File.open($mrbtest_io_wfname, "w") do |f|
    f.set_encoding("UTF-8")
    assert_equal Encoding::UTF_8, f.external_encoding if enc
    f.set_encoding(nil)
    assert_nil f.external_encoding
  end
  # as in CRuby, "BOM|" skips no byte order mark here: only an open does
  File.open($mrbtest_io_wfname, "wb") { |f| f.write "\xEF\xBB\xBFA" }
  File.open($mrbtest_io_wfname) do |f|
    f.set_encoding("BOM|UTF-8")
    assert_equal 4, f.read.bytesize
  end
  File.open($mrbtest_io_wfname, "r:BOM|UTF-8") { |f| assert_equal "A", f.read }
  File.open($mrbtest_io_wfname, "w") {}  # other tests expect it empty
  f = File.open($mrbtest_io_rfname)
  f.close
  assert_raise(IOError) { f.set_encoding("UTF-8") }
end

assert('IO reads return byte strings in binary mode and by length') do
  skip unless "\u3042".length == 1   # a UTF-8 build tells the two apart
  data = "a\u00e9\nb\u00e9\n"           # each \u00e9 is two bytes
  File.open($mrbtest_io_wfname, "wb") { |f| f.write data }
  begin
    # binary mode: every read counts bytes
    File.open($mrbtest_io_wfname, "rb") do |f|
      assert_equal 8, f.read.length
    end
    File.open($mrbtest_io_wfname, "rb") do |f|
      assert_equal 4, f.gets.length
      assert_equal "b", f.getc
      assert_equal [0xC3], f.getc.bytes   # one byte, not the character
      assert_equal [0xA9], f.getc.bytes
      assert_equal ["\n"], f.readlines
    end
    File.open($mrbtest_io_wfname, "r") do |f|
      f.binmode
      assert_equal 4, f.readline.length
    end
    # text mode: lines and characters are characters, but a read by length,
    # sysread and pread count bytes
    File.open($mrbtest_io_wfname, "r") do |f|
      assert_equal 3, f.gets.length
      assert_equal "b", f.getc
      assert_equal "\u00e9", f.getc
    end
    File.open($mrbtest_io_wfname, "r") do |f|
      assert_equal 6, f.read.length
    end
    File.open($mrbtest_io_wfname, "r") do |f|
      s = f.read(3)
      assert_equal 3, s.length
      assert_equal [0x61, 0xC3, 0xA9], s.bytes
    end
    File.open($mrbtest_io_wfname, "r") do |f|
      assert_equal 3, f.sysread(3).length if f.respond_to?(:sysread)
    end
    File.open($mrbtest_io_wfname, "r") do |f|
      assert_equal 2, f.pread(2, 1).length if f.respond_to?(:pread)
    end
    # a buffer handed in keeps its own encoding
    File.open($mrbtest_io_wfname, "rb") do |f|
      buf = "\u3042".dup
      f.read(3, buf)
      assert_equal 2, buf.length    # "a\u00e9", still UTF-8
    end
    File.open($mrbtest_io_wfname, "r") do |f|
      buf = "\u3042".dup
      f.sysread(3, buf)
      assert_equal 2, buf.length
    end if File.method_defined?(:sysread)
    File.open($mrbtest_io_wfname, "r") do |f|
      buf = "\u3042".dup
      f.pread(3, 0, buf)
      assert_equal 2, buf.length
    end if File.method_defined?(:pread)
    assert_equal 8, File.binread($mrbtest_io_wfname).length
    assert_equal 6, File.read($mrbtest_io_wfname).length
  ensure
    File.open($mrbtest_io_wfname, "w") {}  # other tests expect it empty
  end
end

assert('IO.new with autoclose: false') do
  io = IO.open(IO.sysopen($mrbtest_io_rfname), "r")
  dup = IO.new(io.fileno, "r", autoclose: false)
  assert_false dup.autoclose?
  dup.close
  assert_equal $mrbtest_io_msg, io.read
  io.close
  assert_true IO.new(IO.sysopen($mrbtest_io_rfname), "r", {}).autoclose?

  # the keywords without a positional mode
  io = IO.open(IO.sysopen($mrbtest_io_rfname), "r")
  dup = IO.new(io.fileno, autoclose: false)
  assert_false dup.autoclose?
  dup.close
  io.close
  io = IO.new(IO.sysopen($mrbtest_io_wfname, "w"), mode: "w")
  assert_equal 2, io.write("ok")
  io.close
  File.open($mrbtest_io_wfname, "w") {}  # other tests expect it empty
end

assert('IO#close', '15.2.20.5.1') do
  io = IO.new(IO.sysopen($mrbtest_io_rfname))
  assert_nil io.close
end

assert('IO#close on a closed stream') do
  io = IO.new(IO.sysopen($mrbtest_io_rfname))
  io.close
  assert_nil io.close
  assert_true io.closed?
end

assert('IO#closed?', '15.2.20.5.2') do
  io = IO.new(IO.sysopen($mrbtest_io_rfname))
  assert_false io.closed?
  io.close
  assert_true io.closed?
end

#assert('IO#each', '15.2.20.5.3') do
#assert('IO#each_byte', '15.2.20.5.4') do
#assert('IO#each_line', '15.2.20.5.5') do

assert('IO#eof?', '15.2.20.5.6') do
  io = IO.new(IO.sysopen($mrbtest_io_wfname, 'w'), 'w')
  assert_raise(IOError) do
    io.eof?
  end
  io.close

  # empty file
  io = IO.open(IO.sysopen($mrbtest_io_wfname, 'w'), 'w')
  io.close
  io = IO.open(IO.sysopen($mrbtest_io_wfname, 'r'), 'r')
  assert_true io.eof?
  io.close

  # nonempty file
  io = IO.new(IO.sysopen($mrbtest_io_rfname))
  assert_false io.eof?
  io.readchar
  assert_false io.eof?
  io.read
  assert_true io.eof?
  io.close
end

assert('IO#eof? is answered again after a put-back byte') do
  # Bytes put back after the end are there to be read.
  io = IO.open(IO.sysopen($mrbtest_io_rfname))
  begin
    io.read
    assert_true io.eof?
    io.ungetc("z")
    assert_false io.eof?
    assert_equal "z", io.getc
    assert_true io.eof?
  ensure
    io.close
  end
end

assert('IO#eof? is answered again after the file grows') do
  # Bytes that reach a file after a reader has seen the end of it are there
  # to be read.
  skip "wine reads no further than where this handle saw the end" if MRubyIOTestUtil.wine?

  dir = MRubyIOTestUtil.mkdtemp("mruby-io-test.XXXXXX")
  path = "#{dir}/growing"
  begin
    File.open(path, "w") { |f| f.write "one\n" }
    io = File.open(path)
    begin
      assert_equal "one\n", io.gets
      assert_nil io.gets
      assert_true io.eof?
      File.open(path, "a") { |f| f.write "two\n" }
      assert_false io.eof?
      assert_equal "two\n", io.gets
      assert_nil io.gets
    ensure
      io.close
    end
  ensure
    File.delete(path) rescue nil
    MRubyIOTestUtil.rmdir dir
  end
end

assert('IO#flush', '15.2.20.5.7') do
  # Note: mruby-io does not have any buffer to be flushed now.
  io = IO.new(IO.sysopen($mrbtest_io_wfname))
  assert_equal io, io.flush
  io.close
  assert_raise(IOError) do
    io.flush
  end
end

assert('IO#getc', '15.2.20.5.8') do
  io = IO.new(IO.sysopen($mrbtest_io_rfname))
  $mrbtest_io_msg.split("").each { |ch|
    assert_equal ch, io.getc
  }
  assert_equal nil, io.getc
  io.close
end

assert('IO#getbyte') do
  io = IO.new(IO.sysopen($mrbtest_io_rfname))
  $mrbtest_io_msg.split("").each do |ch|
    assert_equal ch.getbyte(0), io.getbyte
  end
  assert_equal nil, io.getbyte
  io.close
end

#assert('IO#gets', '15.2.20.5.9') do
#assert('IO#initialize_copy', '15.2.20.5.10') do
#assert('IO#print', '15.2.20.5.11') do
#assert('IO#putc', '15.2.20.5.12') do
#assert('IO#puts', '15.2.20.5.13') do

assert('IO#puts adds a newline where there is none') do
  # around the lengths where the way it is written changes
  [0, 1, 255, 256, 65535, 65536].each do |n|
    line = "a" * n + "\n"
    File.open($mrbtest_io_wfname, "wb") { |f| f.puts "a" * n, line }
    assert_true File.open($mrbtest_io_wfname, "rb") { |f| f.read } == line * 2, n.to_s
  end
end

assert('IO#puts with an element that replaces the array') do
  # #to_s runs while the array is being walked, and replacing it with a shorter
  # one moves the buffer out from under the traversal.
  elem = Class.new do
    def initialize(a); @a = a; end
    def to_s; @a.replace(Array.new(64, 0)); "x"; end
  end
  a = []
  400.times { a << elem.new(a) }
  io = IO.new(IO.sysopen($mrbtest_io_wfname, 'w'), 'w')
  io.puts a
  io.close
  assert_equal 64, a.size
  # The first element replaced the array, so the remaining 63 come from the
  # replacement. CRuby stops at the new length the same way.
  assert_equal "x\n" + "0\n" * 63, File.read($mrbtest_io_wfname)
end

assert('IO#puts keeps a nested array its element drops') do
  # The element's #to_s drops the inner array from the outer one and runs GC
  # while puts is still walking the inner one, which nothing else holds.
  elem = Class.new do
    attr_accessor :outer
    def to_s
      @outer[0] = nil
      GC.start
      $io_puts_keep = Array.new(2000) { ["r"] * 4 }
      "d"
    end
  end
  e = elem.new
  e.outer = [[e, "a", "b"] + ["c"] * 30]
  io = IO.new(IO.sysopen($mrbtest_io_wfname, 'w'), 'w')
  io.puts e.outer
  io.close
  $io_puts_keep = nil
  assert_equal "d\na\nb\n" + "c\n" * 30, File.read($mrbtest_io_wfname)
end

assert('IO writers do not write to a descriptor #to_s closed') do
  # #to_s closes the stream and opens another file, which is handed the number
  # the close freed. The write has to find the stream closed, not land there.
  elem = Class.new do
    attr_reader :other
    def initialize(io, path); @io = io; @path = path; end
    def to_s
      @io.close
      @other = File.open(@path, "w")
      "leak"
    end
  end
  dir = MRubyIOTestUtil.mkdtemp("mruby-io-test.XXXXXX")
  path = "#{dir}/other"
  begin
    [[:write, false], [:print, false], [:<<, false], [:putc, false],
     [:puts, false], [:puts, true]].each do |m, nest|
      io = IO.new(IO.sysopen($mrbtest_io_wfname, 'w'), 'w')
      e = elem.new(io, path)
      label = "IO##{m}#{nest ? ' with an array' : ''}"
      assert_raise(IOError, label) { io.__send__(m, nest ? [e] : e) }
      e.other.close
      assert_equal "", File.read(path), label
    end
  ensure
    File.delete(path) rescue nil
    MRubyIOTestUtil.rmdir dir
  end
end

assert('IO#read', '15.2.20.5.14') do
  IO.open(IO.sysopen($mrbtest_io_rfname)) do |io|
    assert_raise(ArgumentError) { io.read(-5) }
    assert_raise(TypeError) { io.read("str") }

    len = $mrbtest_io_msg.length
    assert_equal '', io.read(0)
    assert_equal 'mruby', io.read(5)
    assert_equal $mrbtest_io_msg[5,len], io.read(len)

    assert_equal "", io.read
    assert_nil io.read(1)
  end

  IO.open(IO.sysopen($mrbtest_io_rfname)) do |io|
    assert_equal $mrbtest_io_msg, io.read
  end
end

assert('IO.pipe carries what is written to it') do
  # The test named `IO.pipe` below stops at `FileTest.pipe?`, which Windows
  # has no answer for, so the one thing a pipe is for goes unasserted on the
  # platform that has only just been given one.
  IO.pipe do |r, w|
    w.write "hello"
    w.close
    assert_equal "hello", r.read
  end
end

assert "IO#read(n) with n > IO::BUF_SIZE" do
  buf_size = 4096  # copied from io.c
  n = buf_size+1
  dir = MRubyIOTestUtil.mkdtemp("mruby-io-test.XXXXXX")
  path = "#{dir}/bufsize"
  begin
    File.open(path, "w") { |f| f.write('a'*n) }
    File.open(path, "r") { |f| assert_equal 'a'*n, f.read(n) }
  ensure
    File.delete(path) rescue nil
    MRubyIOTestUtil.rmdir dir
  end
end

assert "IO#read(n, buf)" do
  IO.open(IO.sysopen($mrbtest_io_rfname)) do |io|
    buf = "12345"
    assert_same buf, io.read(0, buf)
    assert_equal "", buf

    buf = "12345"
    assert_same buf, io.read(5, buf)
    assert_equal "mruby", buf

    buf = "12345"
    assert_same buf, io.read(nil, buf)
    assert_equal " io test\n", buf

    buf = "12345"
    assert_nil io.read(99, buf)
    assert_equal "", buf

    buf = "12345"
    assert_same buf, io.read(0, buf)
    assert_equal "", buf
  end
end

assert('IO#read with nil for a buffer') do
  IO.open(IO.sysopen($mrbtest_io_rfname)) do |io|
    assert_equal $mrbtest_io_msg[0, 5], io.read(5, nil)
    assert_equal '', io.read(0, nil)
    assert_equal $mrbtest_io_msg[5..-1], io.read(nil, nil)
    assert_nil io.read(5, nil)
  end
end

assert('IO#readchar', '15.2.20.5.15') do
  # almost same as IO#getc
  IO.open(IO.sysopen($mrbtest_io_rfname)) do |io|
    $mrbtest_io_msg.split("").each { |ch|
      assert_equal ch, io.readchar
    }
    assert_raise(EOFError) do
      io.readchar
    end
  end
end

assert('IO#gets, #readline, #readlines and #each with chomp') do
  path = "#{$mrbtest_io_wfname}.chomp"
  File.open(path, "wb") { |f| f.write "a\nb\r\n\nc\r" }
  begin
    # a "\r" with no "\n" after it is no part of a separator
    lines = ["a", "b", "", "c\r"]
    File.open(path, "rb") do |f|
      assert_equal lines, Array.new(4) { f.gets(chomp: true) }
      assert_nil f.gets(chomp: true)
    end
    File.open(path, "rb") do |f|
      assert_equal "a\n", f.gets(chomp: false)
      assert_equal "b", f.readline(chomp: true)
      assert_equal ["", "c\r"], f.readlines(chomp: true)
      assert_raise(EOFError) { f.readline(chomp: true) }
    end
    File.open(path, "rb") do |f|
      got = []
      assert_same f, f.each(chomp: true) { |line| got << line }
      assert_equal lines, got
    end
    if Object.const_defined?(:Enumerator)
      File.open(path, "rb") { |f| assert_equal lines, f.each_line(chomp: true).to_a }
    end
    got = []
    File.foreach(path, chomp: true, mode: "rb") { |line| got << line }
    assert_equal lines, got
    assert_equal lines, IO.readlines(path, chomp: true, mode: "rb")

    # a #gets that takes no option is not handed one unasked
    klass = Class.new(File) { def gets(sep="\n"); super(sep); end }
    got = []
    klass.foreach(path, mode: "rb") { |line| got << line }
    assert_equal ["a\n", "b\r\n", "\n", "c\r"], got

    # with a separator, only that is taken off
    File.open(path, "wb") { |f| f.write "aXYb\r\nXYc" }
    File.open(path, "rb") do |f|
      assert_equal ["a", "b\r\n", "c"], f.readlines("XY", chomp: true)
    end
    File.open(path, "rb") do |f|
      assert_equal "aXYb\r\nXYc", f.gets(nil, chomp: true)
    end
    # and only when the limit leaves room for the whole of it
    File.open(path, "rb") do |f|
      assert_equal "aX", f.gets("XY", 2, chomp: true)
      assert_equal "Yb", f.gets("\n", 2, chomp: true)
      assert_equal "", f.gets("\n", 2, chomp: true)
    end
    File.open(path, "rb") { |f| assert_equal "a", f.gets("XY", 3, chomp: true) }

    # the "\r" and the "\n" on two sides of a buffer boundary (4096 in io.c)
    File.open(path, "wb") { |f| f.write "#{"x" * 4095}\r\ny" }
    File.open(path, "rb") do |f|
      assert_equal "x" * 4095, f.gets(chomp: true)
      assert_equal "y", f.gets(chomp: true)
    end
  ensure
    File.delete(path)
  end
end

assert('IO#gets, #readlines and #each with an empty separator') do
  path = "#{$mrbtest_io_wfname}.paragraph"
  begin
    # any number of empty lines part two paragraphs, over a buffer boundary too
    File.open(path, "wb") { |f| f.write "\n\na\nb\n\n\n\nc\n#{"\n" * 5000}d" }
    File.open(path, "rb") do |f|
      assert_equal "a\nb\n\n", f.gets("")
      assert_equal "c", f.gets("", chomp: true)
      assert_equal "d", f.read
    end
    File.open(path, "rb") { |f| assert_equal ["a\nb\n\n", "c\n\n", "d"], f.readlines("") }
    # "\n\n" itself is a separator as any other
    File.open(path, "wb") { |f| f.write "a\n\n\n\nb" }
    File.open(path, "rb") { |f| assert_equal ["a\n\n", "\n\n", "b"], f.readlines("\n\n") }
  ensure
    File.delete(path)
  end
end

assert('IO#readlines and #each with a limit of 0') do
  File.open($mrbtest_io_rfname) do |f|
    assert_equal "", f.gets(0)
    assert_raise(ArgumentError) { f.readlines(0) }
    assert_raise(ArgumentError) { f.readlines("\n", 0) }
    assert_raise(ArgumentError) { f.each(0) { break } }
    assert_raise(ArgumentError) { f.each("\n", 0) { break } }
  end
end

assert('IO#readlines with many lines') do
  # used to overflow the arena under MRB_GC_FIXED_ARENA
  path = "#{$mrbtest_io_wfname}.lines"
  File.open(path, "wb") { |f| f.write "x\n" * 200 }
  begin
    assert_equal 200, File.open(path) { |f| f.readlines.size }
  ensure
    File.delete(path)
  end
end

assert('IO.readlines') do
  path = "#{$mrbtest_io_wfname}.readlines"
  File.write(path, "a\nbXc\n\nd")
  begin
    assert_equal ["a\n", "bXc\n", "\n", "d"], IO.readlines(path)
    assert_equal ["a\n", "bXc\n", "\n", "d"], File.readlines(path)
    assert_equal ["a", "bXc", "", "d"], IO.readlines(path, chomp: true)
    assert_equal ["a\nbX", "c\n\nd"], IO.readlines(path, "X")
    assert_equal ["a\nb", "c\n\nd"], IO.readlines(path, "X", chomp: true)
    assert_raise(Errno::ENOENT) { IO.readlines("#{path}.none") }
  ensure
    File.delete(path)
  end
end

#assert('IO#readline', '15.2.20.5.16') do
#assert('IO#readlines', '15.2.20.5.17') do

assert('IO#sync', '15.2.20.5.18') do
  io = IO.new(IO.sysopen($mrbtest_io_rfname))
  s = io.sync
  assert_true(s == true || s == false)
  io.close
  assert_raise(IOError) do
    io.sync
  end
end

assert('IO#sync=', '15.2.20.5.19') do
  io = IO.new(IO.sysopen($mrbtest_io_rfname))
  io.sync = true
  assert_true io.sync
  io.sync = false
  assert_false io.sync
  io.close
  assert_raise(IOError) do
    io.sync = true
  end
end

assert('IO#write', '15.2.20.5.20') do
  io = IO.open(IO.sysopen($mrbtest_io_wfname, "w"), "w")
  assert_equal 1, io.write("a")
  io.close

  io = IO.open(IO.sysopen($mrbtest_io_wfname, "r+"), "r+")
  assert_equal 7, io.write("abcdefg")
  io.rewind
  assert_equal "ab", io.read(2)
  assert_equal 3, io.write("123")
  io.rewind
  assert_equal "ab123fg", io.read
  io.close
end

assert('IO#<<') do
  io = IO.open(IO.sysopen($mrbtest_io_wfname, "w"), "w")
  io << "a" << "b"
  assert_equal 2, io.pos
  io.close
end

assert('IO#initialize_copy of a frozen IO') do
  File.open($mrbtest_io_rfname) do |source|
    File.open($mrbtest_io_rfname) do |io|
      io.freeze
      assert_raise(FrozenError) { io.__send__(:initialize_copy, source) }
    end
  end
end

assert('changing a frozen IO') do
  calls = [
    ->(io) { io.sync = true },
    ->(io) { io.binmode },
    ->(io) { io.autoclose = false },
    ->(io) { io.sysseek(0) },
    ->(io) { io.seek(0) },
    ->(io) { io.rewind },
  ]
  # not implemented on Windows
  calls << ->(io) { io.close_on_exec = true } if IO.method_defined?(:close_on_exec=)
  calls.each do |call|
    File.open($mrbtest_io_rfname) do |io|
      io.freeze
      assert_raise(FrozenError) { call.call(io) }
    end
  end
end

assert('IO#sysread accepts an explicit nil buffer') do
  io = IO.new(IO.sysopen($mrbtest_io_rfname))
  begin
    assert_equal $mrbtest_io_msg[0, 2], io.sysread(2, nil)
  ensure
    io.close
  end
end

assert('IO#dup for readable') do
  io = IO.new(IO.sysopen($mrbtest_io_rfname))
  dup = io.dup
  assert_true io != dup
  assert_true io.fileno != dup.fileno
  begin
    assert_true dup.close_on_exec?
  rescue NotImplementedError
  end
  assert_equal 'm', dup.sysread(1)
  assert_equal 'r', io.sysread(1)
  assert_equal 'u', dup.sysread(1)
  assert_equal 'b', io.sysread(1)
  assert_equal 'y', dup.sysread(1)
  dup.close
  assert_false io.closed?
  io.close
end

assert('IO#dup for writable') do
  io = IO.open(IO.sysopen($mrbtest_io_wfname, 'w+'), 'w+')
  dup = io.dup
  io.syswrite "mruby"
  assert_equal 5, dup.sysseek(0, IO::SEEK_CUR)
  io.sysseek 0, IO::SEEK_SET
  assert_equal 0, dup.sysseek(0, IO::SEEK_CUR)
  assert_equal "mruby", dup.sysread(5)
  dup.close
  io.close
end

assert('IO.for_fd') do
  assert_io_open(:for_fd)
end

assert('IO.new') do
  assert_io_open(:new)
end

assert('IO gc check') do
  assert_nothing_raised { 100.times { IO.new(0) } }
end

assert('IO.sysopen("./nonexistent")') do
  assert_raise Errno::ENOENT do
    fd = IO.sysopen "./nonexistent"
    IO._sysclose fd
  end
end

assert('IO.sysopen with a nil permission') do
  fd = IO.sysopen $mrbtest_io_rfname, "r", nil
  io = IO.new(fd)
  assert_equal $mrbtest_io_msg, io.read
  io.close

  File.open($mrbtest_io_wfname, "w", nil) { |f| f.write "abc" }
  assert_equal "abc", File.read($mrbtest_io_wfname)
  assert_raise(TypeError) { IO.sysopen $mrbtest_io_rfname, "r", "0644" }
end

assert('IO.sysopen, IO#sysread') do
  fd = IO.sysopen $mrbtest_io_rfname
  io = IO.new(fd)
  str1 = "     "
  str2 = io.sysread(5, str1)
  assert_equal $mrbtest_io_msg[0,5], str1
  assert_equal $mrbtest_io_msg[0,5], str2
  assert_raise EOFError do
    io.sysread(10000)
    io.sysread(10000)
  end

  assert_raise RuntimeError do
    io.sysread(5, "abcde".freeze)
  end

  io.close
  assert_equal "", io.sysread(0)
  assert_raise(IOError) { io.sysread(1) }
  assert_raise(ArgumentError) { io.sysread(-1) }
  io.closed?

  fd = IO.sysopen $mrbtest_io_wfname, "w"
  io = IO.new(fd, "w")
  assert_raise(IOError) { io.sysread(1) }
  io.close
end

assert('IO#sysread into a shared buffer') do
  # `sysread` resizes the buffer to the requested length and then reads into
  # it from offset 0, and it is one of the callers of that resize which does
  # not prepare the buffer for modification itself. Were the resize to leave
  # the buffer shared, the read would write over bytes another string still
  # holds. `BasicSocket#recv` resizes the same way and is not covered here.
  fd = IO.sysopen $mrbtest_io_rfname
  io = IO.new(fd)
  begin
    a = "a" * 100 + "z" * 100
    a.bytesplice(100, 100, "")  # shorten it, to leave spare capacity behind
    buf = a.dup                 # shares that buffer, and ends where `a` ends
    io.sysread(150, buf)        # a different length, so the buffer grows first
    assert_equal $mrbtest_io_msg, buf
    assert_equal "a" * 100, a
  ensure
    io.close
  end
end

assert('IO#sysread, IO#pread leave a buffer alone where the stream cannot be read') do
  # The buffer is grown to the length asked for before the read, and growing
  # a string does not clear the bytes it adds: they are whatever the heap
  # left there. Where the stream cannot be read nothing writes over them, so
  # the buffer has to be left as it was.
  fd = IO.sysopen $mrbtest_io_rfname
  io = IO.new(fd)
  io.close
  buf = "ab"
  assert_raise(IOError) { io.sysread(64, buf) }
  assert_equal "ab", buf
  if MRubyIOTestUtil::MRB_USE_IO_PREAD_PWRITE
    assert_raise(IOError) { io.pread(64, 0, buf) }
    assert_equal "ab", buf
  end
end

assert('IO.sysopen, IO#syswrite') do
  fd = IO.sysopen $mrbtest_io_wfname, "w"
  io = IO.new(fd, "w")
  str = "abcdefg"
  len = io.syswrite(str)
  assert_equal str.size, len
  io.close

  io = IO.new(IO.sysopen($mrbtest_io_rfname), "r")
  assert_raise(IOError) { io.syswrite("a") }
  io.close
end

assert('IO#ungetc') do
  io = IO.new(IO.sysopen($mrbtest_io_rfname))
  assert_equal 'm', io.getc
  assert_nothing_raised{io.ungetc("M")}
  assert_equal 'M', io.getc
  io.close
end

assert('IO#ungetc after grow and partial read') do
  # ungetc grows the buffer past MRB_IO_BUF_SIZE, a partial read advances
  # start, then a second ungetc must not read past the reallocated block (#6964)
  IO.pipe do |r, w|
    r.ungetc("A" * 32767)
    assert_equal("A" * 20000, r.read(20000))
    r.ungetc("B")
    assert_equal("BAAAA", r.read(5))
  end
end

assert('IO#ungetbyte') do
  io = IO.new(IO.sysopen($mrbtest_io_rfname))
  assert_equal 'm', io.getc
  assert_nil io.ungetbyte(0x4d)
  assert_equal 'M', io.getc
  assert_nil io.ungetbyte(-0xbf)
  assert_equal 'A', io.getc
  assert_nil io.ungetbyte("B")
  assert_equal 'B', io.getc

  # nil pushes nothing back, and an object that is neither an Integer nor
  # a String is refused rather than read as an Integer
  assert_nil io.ungetbyte(nil)
  assert_raise(TypeError) { io.ungetbyte([0x41]) }
  assert_raise(TypeError) { io.ungetbyte(:A) }
  assert_raise(TypeError) { io.ungetbyte(Object.new) }
  assert_equal 'r', io.getc
  io.close
end

assert('IO#isatty') do
  unless MRubyIOTestUtil.win?
    begin
      f = File.open("/dev/tty")
    rescue SystemCallError => e
      skip e.message
    else
      assert_true f.isatty
    ensure
      f&.close
    end
  end
  begin
    f = File.open($mrbtest_io_rfname)
    assert_false f.isatty
  ensure
    f&.close
  end
end

assert('IO#pos=, IO#seek') do
  fd = IO.sysopen $mrbtest_io_rfname
  io = IO.new(fd)
  def io._buf
    @buf
  end
  assert_equal 'm', io.getc
  assert_equal 1, io.pos
  assert_equal 0, io.seek(0)
  assert_equal 0, io.pos
  io.close
end

assert('IO#seek from the current position') do
  # $mrbtest_io_msg is "mruby io test\n", and reading a byte of it buffers
  # the rest. A relative seek counts from the byte the caller is at, not from
  # the end of what the buffer read ahead.
  io = IO.open(IO.sysopen($mrbtest_io_rfname))
  begin
    assert_equal 'm', io.getc
    assert_equal 1, io.pos
    assert_equal 1, io.seek(0, IO::SEEK_CUR)
    assert_equal 1, io.pos
    assert_equal 'r', io.getc
    assert_equal 5, io.seek(3, IO::SEEK_CUR)
    assert_equal ' io test', io.read(8)
    assert_equal 2, io.seek(-11, IO::SEEK_CUR)
    assert_equal 'u', io.getc
  ensure
    io.close
  end
end

assert('IO#rewind') do
  fd = IO.sysopen $mrbtest_io_rfname
  io = IO.new(fd)
  assert_equal 'm', io.getc
  assert_equal 1, io.pos
  assert_equal 0, io.rewind
  assert_equal 0, io.pos
  io.close
end

assert('IO#gets') do
  fd = IO.sysopen $mrbtest_io_rfname
  io = IO.new(fd)

  # gets without arguments
  assert_equal $mrbtest_io_msg, io.gets, "gets without arguments"
  assert_equal nil, io.gets, "gets returns nil, when EOF"

  # gets with limit
  io.pos = 0
  assert_equal $mrbtest_io_msg[0, 5], io.gets(5), "gets with limit"
  if Object.const_defined?(:Float)
    io.pos = 0
    assert_equal $mrbtest_io_msg[0, 5], io.gets(5.0), "gets with a Float limit"
  end

  # gets with rs
  io.pos = 0
  assert_equal $mrbtest_io_msg[0, 6], io.gets(' '), "gets with rs"
  assert_equal $mrbtest_io_msg[6, 3], io.gets(' '), "gets with rs(2)"

  # gets with rs, limit
  io.pos = 0
  assert_equal $mrbtest_io_msg[0, 5], io.gets(' ', 5), "gets with rs, limit"

  # gets with nil, the rest of the file
  io.pos = 0
  assert_equal $mrbtest_io_msg[0, 3], io.gets(3)
  assert_equal $mrbtest_io_msg[3..], io.gets(nil), "gets with nil"
  assert_equal nil, io.gets(nil), "gets with nil returns nil, when EOF"
  io.pos = 0
  assert_equal $mrbtest_io_msg[0, 4], io.gets(nil, 4), "gets with nil, limit"
  io.close
  assert_equal true, io.closed?, "close success"

  # reading many-lines file.
  fd = IO.sysopen $mrbtest_io_wfname, "w"
  io = IO.new(fd, "w")
  io.write "0123456789" * 2 + "\na"
  assert_equal 22 + $cr, io.pos
  io.close
  assert_equal true, io.closed?

  fd = IO.sysopen $mrbtest_io_wfname
  io = IO.new(fd)
  line = io.gets

  # gets first line
  assert_equal "0123456789" * 2 + "\n", line, "gets first line"
  assert_equal 21, line.size
  assert_equal 21 + $cr, io.pos

  # gets second line
  assert_equal "a", io.gets, "gets second line"

  # gets third line
  assert_equal nil, io.gets, "gets third line; returns nil"

  io.close
end

assert('IO#gets(nil) on a file of many lines') do
  fd = IO.sysopen $mrbtest_io_wfname, "w"
  io = IO.new(fd, "w")
  io.write "a\nb\n\nc"
  io.close

  io = IO.new(IO.sysopen($mrbtest_io_wfname))
  assert_equal "a\n", io.gets
  assert_equal "b\n\nc", io.gets(nil)
  assert_equal nil, io.gets(nil)
  io.close

  io = IO.new(IO.sysopen($mrbtest_io_wfname))
  assert_equal ["a\nb\n\nc"], io.readlines(nil)
  io.close
end

assert('IO#gets(limit) stops at a newline') do
  fd = IO.sysopen $mrbtest_io_wfname, "w"
  io = IO.new(fd, "w")
  io.write "hello\nworld\n"
  io.close

  io = IO.new(IO.sysopen($mrbtest_io_wfname))
  assert_equal "hel", io.gets(3)
  assert_equal "lo\n", io.gets(10)
  assert_equal "world\n", io.gets(10)
  assert_equal nil, io.gets(10)
  io.close

  io = IO.new(IO.sysopen($mrbtest_io_wfname))
  assert_equal ["hello", "\n", "world", "\n"], io.readlines(5)
  io.close
end

assert('IO#gets with a limit of nil or 0') do
  IO.open(IO.sysopen($mrbtest_io_wfname, "w"), "w") { |io| io.write "hello\nworld\n" }

  io = IO.new(IO.sysopen($mrbtest_io_wfname))
  assert_equal "hello\n", io.gets("\n", nil)
  assert_equal "", io.gets(0)
  assert_equal "world\n", io.gets(nil, nil)
  assert_equal "", io.gets(0)
  assert_equal nil, io.gets("\n", nil)
  assert_raise(TypeError) { io.gets(3, nil) }
  io.close
end

assert('IO#gets(limit) does not cut a character') do
  skip unless __ENCODING__ == "UTF-8"
  IO.open(IO.sysopen($mrbtest_io_wfname, "w"), "w") { |io| io.write "a\u3042\u{1f600}b\n\u00e9" }

  io = IO.new(IO.sysopen($mrbtest_io_wfname))
  assert_equal "a\u3042", io.gets(2)
  assert_equal "\u{1f600}", io.gets(1)
  assert_equal "b\n", io.gets(5)
  assert_equal "", io.gets("\u00e9", 1, chomp: true)
  assert_equal nil, io.gets(1)
  io.close

  io = IO.new(IO.sysopen($mrbtest_io_wfname, "rb"), "rb")
  assert_equal 2, io.gets(2).bytesize   # binary mode reads bytes
  io.close

  # a character across the end of the buffer, and one that the file cuts off
  IO.open(IO.sysopen($mrbtest_io_wfname, "w"), "w") { |io| io.write "x" * 4095 + "\u3042\xe3\x81" }
  io = IO.new(IO.sysopen($mrbtest_io_wfname))
  assert_equal "x" * 4095 + "\u3042", io.gets(4096)
  assert_equal 1, io.gets(1).bytesize
  io.close

  # a separator that is a part of a character is not chomped off the whole
  IO.open(IO.sysopen($mrbtest_io_wfname, "w"), "w") { |io| io.write "\u3042Z" }
  io = IO.new(IO.sysopen($mrbtest_io_wfname))
  assert_equal "\u3042", io.gets("\xe3\x81", 1, chomp: true)
  io.close
end

assert('IO#gets(limit) does not wait for more after an invalid byte') do
  skip unless __ENCODING__ == "UTF-8"
  begin
    r, w = IO.pipe
  rescue NotImplementedError => e
    skip e.message
  end
  # the pipe stays open, so waiting for another byte would never end
  w.syswrite "\xff"
  assert_equal 1, r.gets(1).bytesize
  w.syswrite "\xe3a"
  assert_equal 1, r.gets(1).bytesize
  assert_equal "a", r.gets(1)
  r.close
  w.close
end

assert('IO#gets - paragraph mode') do
  fd = IO.sysopen $mrbtest_io_wfname, "w"
  io = IO.new(fd, "w")
  io.write "0" * 10 + "\n"
  io.write "1" * 10 + "\n\n"
  io.write "2" * 10 + "\n"
  assert_equal 34 + $cr * 4, io.pos
  io.close

  fd = IO.sysopen $mrbtest_io_wfname
  io = IO.new(fd)
  para1 = "#{'0' * 10}\n#{'1' * 10}\n\n"
  text1 = io.gets("")
  assert_equal para1, text1
  para2 = "#{'2' * 10}\n"
  text2 = io.gets("")
  assert_equal para2, text2
  io.close
end

assert('IO#gets - separator across a buffer boundary') do
  buf_size = 4096  # copied from io.c
  dir = MRubyIOTestUtil.mkdtemp("mruby-io-test.XXXXXX")
  path = "#{dir}/straddle"
  begin
    # Each separator starts on the last byte one fill can reach and ends in
    # what the next one reads.
    ["ab", "\n\n"].each do |sep|
      head = "x" * (buf_size - 1)
      File.open(path, "wb") { |f| f.write "#{head}#{sep}yy#{sep}" }
      File.open(path, "rb") do |f|
        assert_equal "#{head}#{sep}", f.gets(sep)
        assert_equal "yy#{sep}", f.gets(sep)
        assert_nil f.gets(sep)
      end
      # The tail of a separator left unmatched at the end of the file is
      # still part of the last line.
      File.open(path, "wb") { |f| f.write "#{head}#{sep[0]}" }
      File.open(path, "rb") do |f|
        assert_equal "#{head}#{sep[0]}", f.gets(sep)
        assert_nil f.gets(sep)
      end
    end
  ensure
    File.delete(path) rescue nil
    MRubyIOTestUtil.rmdir dir
  end
end

assert('IO.popen') do
  begin
    $? = nil
    io = IO.popen("#{$cmd}echo mruby-io")
    # A port without close-on-exec still runs the command and reports the
    # child, so the rest of the test is for it too.
    assert_true io.close_on_exec? if io.respond_to?(:close_on_exec?)
    assert_equal Integer, io.pid.class

    out = io.read
    assert_equal out.class, String
    assert_include out, 'mruby-io'

    io.close
    if Object.const_defined? :Process
      assert_true $?.success?
    else
      assert_equal 0, $?
    end

    assert_true io.closed?
  rescue NotImplementedError => e
    skip e.message
  end
end

assert('IO.popen with in option') do
  begin
    IO.pipe do |r, w|
      w.write "hello\n"
      w.close
      assert_equal "hello\n", IO.popen($cat, "r", in: r) { |i| i.read }
      assert_equal "", r.read
    end
    assert_raise(ArgumentError) { IO.popen("hello", "r", in: Object.new) }
  rescue NotImplementedError => e
    skip e.message
  end
end

assert('IO.popen with a redirect descriptor past int') do
  # 2**32 + 1 was cut to 1, and the command wrote to the standard output.
  # Computed, not written out, so the file still compiles where mrb_int is
  # 32 bits.
  # A big integer is not an mrb_int either, and is no redirect action.
  shift = 32
  big = nil
  wide = begin
    big = (1 << shift) + 1  # RangeError where mrb_int is 32 bits and bigint is absent
    [][big]                 # nil for an mrb_int index, RangeError for a big integer
    true
  rescue RangeError
    false
  end
  skip "needs 64-bit mrb_int" unless wide
  begin
    assert_raise(RangeError) { IO.popen("#{$cmd}echo mruby-io", "r", out: big) { |i| i.read } }
    assert_raise(RangeError) { IO.popen($cat, "r", in: big) { |i| i.read } }
  rescue NotImplementedError => e
    skip e.message
  end
end

assert('IO.popen with out option') do
  begin
    IO.pipe do |r, w|
      IO.popen(MRubyIOTestUtil.win? ? "echo hello" : "echo 'hello'", "w", out: w) {}
      w.close
      assert_equal MRubyIOTestUtil.win? ? "hello\r\n" : "hello\n", r.read
    end
  rescue NotImplementedError => e
    skip e.message
  end
end

assert('IO.popen with err option') do
  begin
    IO.pipe do |r, w|
      cmd = MRubyIOTestUtil.win? ? "echo hello 1>&2" : "echo 'hello' 1>&2"
      assert_equal "", IO.popen(cmd, "r", err: w) { |i| i.read }
      w.close
      # cmd.exe's `echo` includes the space before the redirection operator
      # in what it prints, so the Windows side carries a trailing space.
      assert_equal MRubyIOTestUtil.win? ? "hello \r\n" : "hello\n", r.read
    end
  rescue NotImplementedError => e
    skip e.message
  end
end

assert('IO.popen("-")') do
  # The command was spawned as a shell command line instead of forking, so
  # the child never ran and a read waited for a writer that was the parent.
  begin
    out = IO.popen("-", "r+") do |io|
      if io
        io.write "ping\n"
        io.close_write
        io.read
      else
        $stdout.write "got #{$stdin.gets}"
      end
    end
    assert_equal "got ping\n", out
    if Object.const_defined? :Process
      assert_true $?.success?
    end
  rescue NotImplementedError => e
    skip e.message
  end
end

assert('Kernel#` with "-"') do
  skip "no popen" unless IO.respond_to?(:_popen)
  assert_raise(IOError) { Kernel.`("-") }
end

assert('IO#write to a duplex stream after a buffered read') do
  # The read caught more than the line it handed out, and what stayed behind
  # says nothing about where the write end stands.
  #
  # The read below is the one the write has to survive, and it has to happen
  # while the write end is still open. Windows stands in `findstr` for `cat`,
  # and that holds its output until its input is closed, so there is nothing
  # to read until the test is over.
  skip "no command that writes a line back as it arrives" if MRubyIOTestUtil.win?
  begin
    io = IO.popen($cat, "r+")
    io.write "a\nb\n"
    assert_equal "a\n", io.gets
    io.write "c\n"
    io.close_write
    assert_equal "b\nc\n", io.read
    io.close
  rescue NotImplementedError => e
    skip e.message
  end
end

assert('IO#close_write') do
  begin
    io = IO.popen($cat, "r+")
    io.write "mruby-io\n"
    io.close_write
    assert_false io.closed?
    assert_equal "mruby-io\n", io.read
    io.close
    assert_true io.closed?
  rescue NotImplementedError => e
    skip e.message
  end
end

assert('IO#close_write closes the stream for writing') do
  begin
    io = IO.popen($cat, "r+")
    io.write "mruby-io\n"
    io.close_write
    assert_raise(IOError) { io.write "again" }
    assert_raise(IOError) { io.syswrite "again" }
    assert_raise(IOError) { io.print "again" }
    assert_raise(IOError) { io.puts "again" }
    assert_raise(IOError) { io.putc "a" }
    assert_raise(IOError) { io << "again" }
    if MRubyIOTestUtil::MRB_USE_IO_PREAD_PWRITE
      assert_raise(IOError) { io.pwrite("again", 0) }
    end
    assert_equal "mruby-io\n", io.read
    io.close
  rescue NotImplementedError => e
    skip e.message
  end
end

assert('IO#close_write on a stream with no write end') do
  # A stream nothing reads from has only the end being closed.
  io = IO.new(IO.sysopen($mrbtest_io_wfname, "w"), "w")
  assert_nil io.close_write
  assert_true io.closed?

  # A stream something reads from has no write end to give up.
  io = IO.new(IO.sysopen($mrbtest_io_rfname), "r")
  assert_raise(IOError) { io.close_write }
  assert_false io.closed?
  io.close

  io = IO.new(IO.sysopen($mrbtest_io_wfname, "r+"), "r+")
  assert_raise(IOError) { io.close_write }
  assert_false io.closed?
  io.close
end

assert('IO#close_write on a pipe end') do
  begin
    r, w = IO.pipe
    assert_nil w.close_write
    assert_true w.closed?
    assert_equal "", r.read
    r.close

    r, w = IO.pipe
    assert_raise(IOError) { r.close_write }
    r.close
    w.close
  rescue NotImplementedError => e
    skip e.message
  end
end

assert('IO#close_write twice') do
  begin
    io = IO.popen($cat, "r+")
    io.write "mruby-io\n"
    io.close_write
    assert_equal "mruby-io\n", io.read
    # the write end is already gone, and what is left of the stream is the child
    assert_nil io.close_write
    assert_true io.closed?
  rescue NotImplementedError => e
    skip e.message
  end
end

assert('IO#close_write on a stream opened to a child') do
  begin
    io = IO.popen("#{$cmd}echo mruby-io", "r")
    assert_nil io.close_write
    assert_true io.closed?
  rescue NotImplementedError => e
    skip e.message
  end
end

assert('IO#close_write on a closed stream') do
  # The whole stream is gone, so there is no write end left to give up.
  io = IO.new(IO.sysopen($mrbtest_io_rfname))
  io.close
  assert_nil io.close_write
  assert_true io.closed?

  begin
    io = IO.popen($cat, "r+")
    io.close
    assert_nil io.close_write
    assert_true io.closed?
  rescue NotImplementedError => e
    skip e.message
  end
end

assert('IO.read') do
  # empty file
  fd = IO.sysopen $mrbtest_io_wfname, "w"
  io = IO.new(fd, "w")
  io.close
  assert_equal "",  IO.read($mrbtest_io_wfname)
  assert_equal nil, IO.read($mrbtest_io_wfname, 1)

  # one byte file
  fd = IO.sysopen $mrbtest_io_wfname, "w"
  io = IO.new(fd, "w")
  io.write "123"
  io.close
  assert_equal "123", IO.read($mrbtest_io_wfname)
  assert_equal "",    IO.read($mrbtest_io_wfname, 0)
  assert_equal "1",   IO.read($mrbtest_io_wfname, 1)
  assert_equal "",    IO.read($mrbtest_io_wfname, 0, 10)
  assert_equal "23",  IO.read($mrbtest_io_wfname, 2, 1)
  assert_equal "23",  IO.read($mrbtest_io_wfname, 10, 1)
  assert_equal "",    IO.read($mrbtest_io_wfname, nil, 10)
  assert_equal nil,   IO.read($mrbtest_io_wfname, 1, 10)
end

assert('IO#fileno') do
  fd = IO.sysopen $mrbtest_io_rfname
  io = IO.new(fd)
  assert_equal io.fileno, fd
  assert_equal io.to_i, fd
  io.close
end

assert('IO#close_on_exec') do
  fd = IO.sysopen $mrbtest_io_wfname, "w"
  io = IO.new(fd, "w")
  begin
    # IO.sysopen opens a file descriptor with O_CLOEXEC flag.
    assert_true io.close_on_exec?
  rescue ScriptError
    io.close
    skip "IO\#close_on_exec is not implemented."
  end

  io.close_on_exec = false
  assert_equal(false, io.close_on_exec?)
  io.close_on_exec = true
  assert_equal(true, io.close_on_exec?)
  io.close_on_exec = false
  assert_equal(false, io.close_on_exec?)

  io.close

  begin
    r, w = IO.pipe
    assert_equal(true, r.close_on_exec?)
    r.close_on_exec = false
    assert_equal(false, r.close_on_exec?)
    r.close_on_exec = true
    assert_equal(true, r.close_on_exec?)

    assert_equal(true, w.close_on_exec?)
    w.close_on_exec = false
    assert_equal(false, w.close_on_exec?)
    w.close_on_exec = true
    assert_equal(true, w.close_on_exec?)
  ensure
    r.close unless r.closed?
    w.close unless w.closed?
  end
end

assert('IO#sysseek') do
  IO.open(IO.sysopen($mrbtest_io_rfname)) do |io|
    assert_equal 2, io.sysseek(2)
    assert_equal 5, io.sysseek(3, IO::SEEK_CUR) # 2 + 3 => 5
    assert_equal $mrbtest_io_msg.size - 4, io.sysseek(-4, IO::SEEK_END)
  end
end

assert('IO#pread') do
  skip "IO#pread is not implemented on this configuration" unless MRubyIOTestUtil::MRB_USE_IO_PREAD_PWRITE

  IO.open(IO.sysopen($mrbtest_io_rfname, 'r'), 'r') do |io|
    assert_equal $mrbtest_io_msg.byteslice(5, 8), io.pread(8, 5)
    assert_equal 0, io.pos
    assert_equal $mrbtest_io_msg.byteslice(1, 5), io.pread(5, 1)
    assert_equal 0, io.pos
    assert_raise(Errno::EINVAL) { io.pread(20, -9) }
  end
end

assert('IO#pwrite') do
  skip "IO#pwrite is not implemented on this configuration" unless MRubyIOTestUtil::MRB_USE_IO_PREAD_PWRITE

  IO.open(IO.sysopen($mrbtest_io_wfname, 'w+'), 'w+') do |io|
    assert_equal 6, io.pwrite("Warld!", 7)
    assert_equal 0, io.pos
    assert_equal 7, io.pwrite("Hello, ", 0)
    assert_equal 0, io.pos
    assert_equal "Hello, Warld!", io.read
    assert_equal 6, io.pwrite("world!", 7)
    assert_equal 13, io.pos
    io.pos = 0
    assert_equal "Hello, world!", io.read
  end
end

assert('IO.pipe') do
  begin
    called = false
    IO.pipe do |r, w|
      assert_true r.kind_of?(IO)
      assert_true w.kind_of?(IO)
      assert_false r.closed?
      assert_false w.closed?
      assert_true FileTest.pipe?(r)
      assert_true FileTest.pipe?(w)
      assert_nil r.pid
      assert_nil w.pid
      assert_true 2 < r.fileno
      assert_true 2 < w.fileno
      assert_true r.fileno != w.fileno
      assert_false r.sync
      assert_true w.sync
      assert_equal 8, w.write('test for')
      assert_equal 'test', r.read(4)
      assert_equal ' for', r.read(4)
      assert_equal 5, w.write(' pipe')
      assert_equal nil, w.close
      assert_equal ' pipe', r.read
      called = true
      assert_raise(IOError) { r.write 'test' }
      # TODO:
      # This assert expect raise IOError but got RuntimeError
      # Because mruby-io not have flag for I/O readable
      # assert_raise(IOError) { w.read }
    end
    assert_true called

    assert_nothing_raised do
      IO.pipe { |r, w| r.close; w.close }
    end
  rescue NotImplementedError => e
    skip e.message
  end
end

assert('`cmd`') do
  begin
    result = `#{$cmd}echo foo`
    assert_equal "foo", result.chomp
  rescue NotImplementedError => e
    skip e.message
  end
end

assert('IO#autoclose?, IO#autoclose=') do
  io = IO.new(IO.sysopen($mrbtest_io_rfname), "r")
  assert_true io.autoclose?
  io.autoclose = false
  assert_false io.autoclose?
  io.autoclose = true
  assert_true io.autoclose?
  io.close
end

assert('IO.select with a Float timeout that stands for no Integer') do
  # The seconds are truncated toward zero, so a Float no `mrb_int` holds spells
  # no timeout at all and is out of range rather than whatever the C cast makes
  # of it: the cast read `Float::NAN` as a zero timeout on AArch64, so the
  # select returned at once instead of saying the timeout was unusable.
  skip unless Object.const_defined?(:Float)
  assert_raise(RangeError) { IO.select(nil, nil, nil, Float::INFINITY) }
  assert_raise(RangeError) { IO.select(nil, nil, nil, -Float::INFINITY) }
  assert_raise(RangeError) { IO.select(nil, nil, nil, Float::NAN) }
  assert_raise(RangeError) { IO.select(nil, nil, nil, 1e30) }
end

assert('IO.write, IO.binread and IO.binwrite') do
  assert_equal 3, IO.write($mrbtest_io_wfname, "abc")
  assert_equal "abc", IO.read($mrbtest_io_wfname)
  # an offset writes there and keeps the rest
  assert_equal 1, IO.write($mrbtest_io_wfname, "Z", 1)
  assert_equal "aZc", IO.read($mrbtest_io_wfname)
  # no offset truncates
  assert_equal 1, IO.write($mrbtest_io_wfname, "q")
  assert_equal "q", IO.read($mrbtest_io_wfname)
  assert_equal 2, IO.binwrite($mrbtest_io_wfname, "\xff\xfe")
  assert_equal "\xff\xfe".bytes, IO.binread($mrbtest_io_wfname).bytes
  assert_equal [0xfe], IO.binread($mrbtest_io_wfname, 1, 1).bytes
  assert_equal 1, IO.binwrite($mrbtest_io_wfname, "x", 1)
  assert_equal [0xff, 0x78], IO.binread($mrbtest_io_wfname).bytes
  assert_equal "q", File.write($mrbtest_io_wfname, "q") && File.read($mrbtest_io_wfname)
  File.open($mrbtest_io_wfname, "w") {}  # other tests expect it empty
end

assert('IO.write and IO.binwrite take perm:') do
  path = "#{$mrbtest_io_wfname}.write-perm"
  bin = "#{$mrbtest_io_wfname}.binwrite-perm"
  probe = "#{$mrbtest_io_wfname}.write-perm-probe"
  begin
    # where the caller writes whatever the bits say (root), a read-only
    # file tells nothing
    File.open(probe, 'w') {}
    File.chmod(0400, probe)
    enforced = begin
      File.open(probe, 'w') {}
      false
    rescue Errno::EACCES
      true
    end

    assert_equal 1, IO.write(path, "a", perm: 0400)
    assert_equal "a", File.read(path)
    assert_raise(Errno::EACCES) { File.open(path, 'w') {} } if enforced
    assert_equal 2, IO.binwrite(bin, "\xff\xfe", perm: 0400)
    assert_equal [0xff, 0xfe], IO.binread(bin).bytes
    assert_raise(Errno::EACCES) { File.open(bin, 'w') {} } if enforced
  ensure
    File.chmod(0600, path) rescue nil
    File.chmod(0600, bin) rescue nil
    File.chmod(0600, probe) rescue nil
    File.delete(path) rescue nil
    File.delete(bin) rescue nil
    File.delete(probe) rescue nil
  end
end

assert('IO.binwrite takes the options of IO.write') do
  path = $mrbtest_io_wfname
  assert_equal 2, IO.binwrite(path, "ab")
  assert_equal 2, IO.binwrite(path, "cd", mode: "a")
  assert_equal "abcd", IO.binread(path)
  assert_equal 1, IO.binwrite(path, "Q", 0)
  assert_equal "Qbcd", IO.binread(path)
  # a keyword it does not know is ignored, as IO.write ignores it
  assert_equal 1, IO.binwrite(path, "z", unknown_option: 1)
  assert_equal "z", IO.binread(path)
  # the descriptor is theirs to close, whatever autoclose: says: the next
  # open gets the lowest free one, the same as before
  fd = IO.sysopen(path)
  IO._sysclose(fd)
  IO.write(path, "a", autoclose: false)
  IO.binwrite(path, "b", autoclose: false)
  fd2 = IO.sysopen(path)
  IO._sysclose(fd2)
  assert_equal fd, fd2
  File.open(path, "w") {}  # other tests expect it empty
end

assert('IO.read, IO.write and File.open take an encoding') do
  path = $mrbtest_io_wfname
  assert_equal 5, File.write(path, "hello", encoding: "UTF-8")
  assert_equal 5, File.write(path, "hello", mode: "w:UTF-8")
  assert_equal "hello", File.read(path, encoding: "UTF-8")
  assert_equal "hello", File.read(path, mode: "r:UTF-8")
  assert_equal "hello", File.read(path, external_encoding: "UTF-8")
  assert_equal ["hello"], File.readlines(path, encoding: "UTF-8")
  lines = []
  File.foreach(path, encoding: "UTF-8") { |l| lines << l }
  assert_equal ["hello"], lines
  assert_equal "hello", File.open(path, "r:UTF-8") { |f| f.read }
  assert_equal "hello", File.open(path, "r:UTF-8:UTF-8") { |f| f.read }
  # an encoding mruby does not have reads as it is
  assert_equal "hello", File.open(path, "r:ISO-8859-1") { |f| f.read }

  # a binary encoding reads bytes
  File.write(path, "\xC3\xA9")
  assert_equal 2, File.open(path, "r:BINARY") { |f| f.read.size }
  assert_equal 2, File.read(path, encoding: "ASCII-8BIT").size
  File.open(path, "w") {}  # other tests expect it empty
end

assert('BOM| skips a byte order mark') do
  path = $mrbtest_io_wfname
  File.write(path, "\xEF\xBB\xBFhello")
  assert_equal 8, File.read(path, mode: "rb").bytesize
  assert_equal "hello", File.read(path, mode: "r:BOM|UTF-8")
  assert_equal "hello", File.read(path, encoding: "BOM|UTF-8")
  assert_equal "hello", File.open(path, "rb:BOM|UTF-8") { |f| f.read }
  # a file that does not start with one, or is shorter than one
  File.write(path, "hi")
  assert_equal "hi", File.read(path, mode: "r:BOM|UTF-8")
  File.write(path, "")
  assert_equal "", File.read(path, mode: "r:BOM|UTF-8")
  File.open(path, "w") {}  # other tests expect it empty
end

assert('File.foreach and IO#each take a separator') do
  path = $mrbtest_io_wfname
  File.write(path, "a|b|c")
  lines = []
  File.foreach(path, "|") { |l| lines << l }
  assert_equal ["a|", "b|", "c"], lines
  File.open(path) { |f| assert_equal ["a|", "b|", "c"], f.each("|").to_a } if Object.const_defined?(:Enumerator)
  File.open(path, "w") {}  # other tests expect it empty
end

assert('BOM| skips a byte order mark that comes in pieces') do
  skip "no popen" unless IO.respond_to?(:_popen) && !MRubyIOTestUtil.win?
  io = IO.popen("printf '\\357'; sleep 0.2; printf '\\273\\277hi'")
  begin
    r = IO.new(io.fileno, "r:BOM|UTF-8", autoclose: false)
    assert_equal "hi", r.read
  ensure
    io.close
  end
end

# opens a stream that cannot read its byte order mark, in a method of its own
# so that no register here holds the stream that did not open
def io_test_open_bom(dir, how)
  how == :read ? IO.read(dir, mode: "r:BOM|UTF-8") : File.open(dir, "r:BOM|UTF-8")
rescue SystemCallError
  :raised
end

assert('a stream that cannot read its byte order mark leaves the descriptor to its opener') do
  skip "a directory reads on Windows" if MRubyIOTestUtil.win?
  dir = MRubyIOTestUtil.mkdtemp("mruby-io-test.XXXXXX")
  begin
    [:read, :open].each do |how|
      assert_equal :raised, io_test_open_bom(dir, how)
      # the descriptor the opener closed is the one the next open is handed;
      # a stream that still held it would close it again when collected
      File.open($mrbtest_io_rfname) do |f|
        GC.start
        assert_equal $mrbtest_io_msg, f.read, how.to_s
      end
    end
  ensure
    MRubyIOTestUtil.rmdir dir
  end
end

assert('IO.read and IO.write with an offset that cannot be sought') do
  IO.write($mrbtest_io_wfname, "abc")
  assert_raise(Errno::EINVAL) { IO.write($mrbtest_io_wfname, "Z", -1) }
  assert_raise(Errno::EINVAL) { IO.binwrite($mrbtest_io_wfname, "Z", -1) }
  assert_equal "abc", IO.read($mrbtest_io_wfname)
  assert_raise(Errno::EINVAL) { IO.read($mrbtest_io_wfname, 1, -1) }
  assert_raise(Errno::EINVAL) { IO.binread($mrbtest_io_wfname, 1, -1) }
  assert_raise(TypeError) { IO.write($mrbtest_io_wfname, "Z", "1") }
  assert_raise(TypeError) { IO.read($mrbtest_io_wfname, 1, "1") }
  # nil is no offset, as it is for IO.write
  assert_equal "abc", IO.read($mrbtest_io_wfname, nil, nil)
  assert_equal "abc", IO.binread($mrbtest_io_wfname, nil, nil)
  File.open($mrbtest_io_wfname, "w") {}  # other tests expect it empty
end

assert('IO#initialize keeps its descriptor when an option lookup initializes the stream again') do
  fd1 = IO.sysopen($mrbtest_io_rfname)
  fd2 = IO.sysopen($mrbtest_io_rfname)
  io = IO.new(fd1, autoclose: false)
  opt = Hash.new { |h, k| io.instance_eval { initialize(fd2) } if k == :encoding; nil }
  io.instance_eval { initialize(fd1, "r", opt) }
  assert_equal fd1, io.fileno
  assert_equal $mrbtest_io_msg, io.read
  io.close
end

assert('IO#initialize does not adopt the descriptor its stream would close') do
  fd = IO.sysopen($mrbtest_io_rfname)
  io = IO.new(fd)
  assert_raise(SystemCallError) { io.instance_eval { initialize(fd) } }
  assert_equal fd, io.fileno
  assert_equal $mrbtest_io_msg, io.read

  # the same descriptor, made the stream's own by an option lookup
  io2 = IO.new(IO.sysopen($mrbtest_io_rfname), autoclose: false)
  fd2 = io2.fileno
  opt = Hash.new { |h, k| io2.instance_eval { initialize(fd2) } if k == :encoding; nil }
  assert_raise(SystemCallError) { io2.instance_eval { initialize(fd2, "r", opt) } }
  assert_equal fd2, io2.fileno
  assert_equal $mrbtest_io_msg, io2.read
  io.close
  io2.close
end

assert('IO#initialize does not adopt a descriptor an option lookup closed') do
  fd = IO.sysopen($mrbtest_io_rfname)
  io = IO.new(fd)
  opt = Hash.new { |h, k| io.close if k == :encoding; nil }
  assert_raise(SystemCallError) { io.instance_eval { initialize(fd, "r", opt) } }
  assert_true io.closed?
end

# readpartial, read_nonblock, write_nonblock and to_io, as CRuby has them

assert("IO#readpartial answers what is there, the bytes read ahead first") do
  IO.pipe do |r, w|
    w.write("ab\ncd")
    assert_equal "ab\n", r.gets
    assert_equal "cd", r.readpartial(10)
    w.write("efg")
    buf = "xxxxxx"
    assert_same buf, r.readpartial(2, buf)
    assert_equal "ef", buf
    assert_equal "g", r.readpartial(10)
    assert_equal "", r.readpartial(0)
    assert_raise(IOError) { w.readpartial(1) }
    w.close
    buf = "zz"
    assert_raise(EOFError) { r.readpartial(10, buf) }
    assert_equal "", buf
  end
end

assert("IO#readpartial, IO#read_nonblock leave a buffer alone where the stream cannot be read") do
  IO.pipe do |r, w|
    buf = "ab"
    assert_raise(IOError) { w.readpartial(64, buf) }
    assert_equal "ab", buf
    unless MRubyIOTestUtil.win?
      assert_raise(IOError) { w.read_nonblock(64, buf) }
      assert_equal "ab", buf
    end
  end
end

assert("IO#read_nonblock answers what is there without waiting") do
  skip "no O_NONBLOCK on Windows" if MRubyIOTestUtil.win?
  IO.pipe do |r, w|
    assert_equal :wait_readable, r.read_nonblock(8, exception: false)
    e = nil
    begin
      r.read_nonblock(8)
    rescue IO::WaitReadable => e
    end
    assert_kind_of IO::EAGAINWaitReadable, e
    assert_true IO::EAGAINWaitReadable.ancestors.include?(Errno::EAGAIN) if Object.const_defined?(:Errno)
    buf = "zz"
    assert_equal :wait_readable, r.read_nonblock(8, buf, exception: false)
    assert_equal "", buf
    w.write("ab\ncd")
    assert_equal "ab\n", r.gets
    assert_same buf, r.read_nonblock(8, buf, exception: false)
    assert_equal "cd", buf
    w.write("more")
    assert_equal "more", r.read_nonblock(8)
    w.close
    assert_nil r.read_nonblock(8, exception: false)
    assert_raise(EOFError) { r.read_nonblock(8) }
  end
end

assert("IO#write_nonblock writes what fits without waiting") do
  skip "no O_NONBLOCK on Windows" if MRubyIOTestUtil.win?
  IO.pipe do |r, w|
    assert_equal 3, w.write_nonblock("abc")
    assert_equal "abc", r.read(3)
    chunk = "x" * 65536
    written = 0
    while (n = w.write_nonblock(chunk, exception: false)) != :wait_writable
      written += n
      break if 8 * 1024 * 1024 < written
    end
    assert_true 0 < written
    e = nil
    begin
      w.write_nonblock("y")
    rescue IO::WaitWritable => e
    end
    assert_kind_of IO::EAGAINWaitWritable, e
    assert_raise(IOError) { r.write_nonblock("y") }
  end
end

assert("IO#to_io is the IO itself") do
  IO.pipe do |r, w|
    assert_same r, r.to_io
  end
end

assert("IO.select with a timeout waits it out when a signal interrupts it") do
  skip "no interval timer on Windows" if MRubyIOTestUtil.win?
  IO.pipe do |r, w|
    skip "cannot take SIGALRM here" unless MRubyIOTestUtil.start_interval_timer(1)
    begin
      # an interrupted wait is taken up again for what is left of its time:
      # nil at the timeout, never an empty answer before it
      assert_nil IO.select([r], nil, nil, 0.05)
      w.write("x")
      assert_equal [[r], [], []], IO.select([r], nil, nil, 0.05)
    ensure
      MRubyIOTestUtil.stop_interval_timer
    end
  end
end

assert("IO.select still refuses a negative timeout") do
  skip "no pipe select on Windows" if MRubyIOTestUtil.win?
  IO.pipe do |r, w|
    assert_raise(StandardError) { IO.select([r], nil, nil, -1) }
  end
end

# wait_readable, wait_writable and ready? (CRuby: io/wait)

assert("IO#wait_readable answers the IO once readable, nil at the timeout") do
  skip "select takes no pipe on Windows" if MRubyIOTestUtil.win?
  IO.pipe do |r, w|
    assert_nil r.wait_readable(0.01)
    w.write("x")
    assert_same r, r.wait_readable(1)
    assert_same r, r.wait_readable
    assert_same w, w.wait_writable(1)
    assert_true r.ready?
    r.read(1)
    assert_false r.ready?
  end
end

# IO#reopen. The two files are in one temporary directory; the block gets
# their paths and that of a file not there yet.
def reopen_files
  a = "#{$mrbtest_io_wfname}.a"
  b = "#{$mrbtest_io_wfname}.b"
  c = "#{$mrbtest_io_wfname}.c"
  File.open(a, "wb") { |f| f.write "aaa\nAAA\n" }
  File.open(b, "wb") { |f| f.write "bbb\nBBB\n" }
  yield a, b, c
ensure
  [a, b, c].each { |path| File.delete(path) if File.exist?(path) }
end

assert("IO#reopen with an IO") do
  reopen_files do |a, b, c|
    File.open(a, "rb") do |f|
      File.open(b, "rb") do |g|
        fd = f.fileno
        f.gets
        g.gets
        assert_same f, f.reopen(g)
        assert_equal fd, f.fileno
        assert_equal b, f.path
        assert_false g.closed?
        # it reads on from where the other one was, not from its own buffer
        assert_equal "BBB\n", f.gets
        assert_nil f.gets
        assert_same f, f.reopen(f)
      end
    end

    # the access is that of the other one
    File.open(a, "rb") do |f|
      File.open(c, "wb") { |g| f.reopen(g) }
      f.write "ccc"
      assert_raise(IOError) { f.read }
    end
    assert_equal "ccc", File.open(c, "rb") { |f| f.read }
    File.open(c, "wb") do |f|
      File.open(b, "rb") { |g| f.reopen(g) }
      assert_equal "bbb\nBBB\n", f.read
      assert_raise(IOError) { f.write "x" }
    end
  end
end

assert("IO#reopen takes the sync and binary modes of the other IO") do
  reopen_files do |a, b, c|
    File.open(a, "r") do |f|
      File.open(b, "rb") do |g|
        g.sync = true
        f.reopen(g)
        assert_true f.binmode?
        assert_true f.sync
      end
    end
  end
end

assert("IO#reopen with a pipe") do
  reopen_files do |a, b, c|
    IO.pipe do |r, w|
      File.open(a, "rb") do |f|
        w.write "1\n2\n"
        w.close
        assert_equal "1\n", r.gets
        f.reopen(r)
        # what a pipe has read ahead cannot be given back, and stays with it
        assert_nil f.gets
        assert_equal "2\n", r.gets
        assert_true r.eof?
      end
      # the end of the pipe is not that of the file
      File.open(b, "rb") { |g| r.reopen(g) }
      assert_equal "bbb\nBBB\n", r.read
    end
  end
end

assert("IO#reopen with a path") do
  reopen_files do |a, b, c|
    File.open(a, "rb") do |f|
      fd = f.fileno
      f.gets
      assert_same f, f.reopen(b, "rb")
      assert_equal fd, f.fileno
      assert_equal b, f.path
      assert_equal "bbb\nBBB\n", f.read

      f.reopen(c, mode: "wb")
      f.write "ccc"
      assert_raise(IOError) { f.read }
    end
    assert_equal "ccc", File.open(c, "rb") { |f| f.read }

    path = Object.new
    path.define_singleton_method(:to_path) { b }
    File.open(a, "rb") { |f| assert_equal "bbb\nBBB\n", f.reopen(path, "rb").read }
  end
end

assert("IO#reopen with a path keeps the mode") do
  reopen_files do |a, b, c|
    File.open(a, "rb") { |f| assert_equal "bbb\nBBB\n", f.reopen(b).read }

    File.open(c, "ab") { |f| f.reopen(b).write "c" }
    assert_equal "bbb\nBBB\nc", File.open(b, "rb") { |f| f.read }

    File.open(a, "r+b") { |f| f.reopen(b).write "c" }
    assert_equal "cbb\nBBB\nc", File.open(b, "rb") { |f| f.read }

    # "w" makes the file and empties the one there is
    File.open(c, "wb") { |f| f.reopen(b).write "d" }
    assert_equal "d", File.open(b, "rb") { |f| f.read }
    File.delete(c)
    File.open(b, "wb") { |f| f.reopen(c).write "e" }
    assert_equal "e", File.open(c, "rb") { |f| f.read }
  end
end

assert("IO#reopen that fails leaves the stream as it was") do
  reopen_files do |a, b, c|
    File.open(a, "rb") do |f|
      assert_equal "aaa\n", f.gets
      assert_raise(Errno::ENOENT) { f.reopen(c) }
      closed = File.open(b, "rb")
      closed.close
      assert_raise(IOError) { f.reopen(closed) }
      assert_raise(TypeError) { f.reopen(nil) }
      assert_raise(TypeError) { f.reopen(3) }
      assert_raise(ArgumentError) { f.reopen }
      assert_equal a, f.path
      assert_equal "AAA\n", f.gets
    end

    # a frozen one is refused before a file is opened, or emptied
    File.open(a, "rb") do |f|
      f.freeze
      assert_raise(FrozenError) { f.reopen(b, "wb") }
      File.open(b, "rb") { |g| assert_raise(FrozenError) { f.reopen(g) } }
      assert_equal "aaa\nAAA\n", f.read
    end
    assert_equal "bbb\nBBB\n", File.open(b, "rb") { |f| f.read }
  end
end

assert("IO#reopen of a closed stream") do
  reopen_files do |a, b, c|
    f = File.open(a, "rb")
    f.close
    File.open(b, "rb") { |g| assert_raise(IOError) { f.reopen(g) } }
    # a path gives it a descriptor again
    f.reopen(b, "rb")
    assert_false f.closed?
    assert_equal "bbb\nBBB\n", f.read
    f.close
    assert_true f.closed?

    next if MRubyIOTestUtil.win?
    # closed by another IO, so that the file can open on the same number
    f = File.open(a, "rb")
    IO.new(f.fileno).close
    f.reopen(b, "rb")
    assert_equal "bbb\nBBB\n", f.read
    f.close
  end
end

assert("IO#reopen takes what to_io answers") do
  reopen_files do |a, b, c|
    File.open(a, "rb") do |f|
      File.open(b, "rb") do |g|
        obj = Object.new
        obj.define_singleton_method(:to_io) { g }
        assert_equal "bbb\nBBB\n", f.reopen(obj).read
      end
    end
  end
end

assert("IO#reopen of a standard stream") do
  reopen_files do |a, b, c|
    saved = $stdout.dup
    begin
      File.open(c, "wb") { |f| $stdout.reopen(f) }
      $stdout.write "to the file"
    ensure
      $stdout.reopen(saved)
      saved.close
    end
    assert_equal 1, $stdout.fileno
    assert_equal "to the file", File.open(c, "rb") { |f| f.read }

    # it can still be written to, whatever it is reopened with
    File.open(a, "rb") { |f| assert_raise(ArgumentError) { $stdout.reopen(f) } }
    assert_raise(ArgumentError) { $stdout.reopen(a, "rb") }

    # and what it was given on top of that is no part of it
    saved = $stdout.dup
    readable = begin
      $stdout.reopen(a, "r+b")
      $stdout.gets
    ensure
      $stdout.reopen(saved)
      saved.close
    end
    assert_equal "aaa\n", readable
  end
end

assert("IO#reopen keeps what a child process inherits") do
  skip "no close-on-exec flag on Windows" if MRubyIOTestUtil.win?
  reopen_files do |a, b, c|
    File.open(a) do |f|
      File.open(b) { |g| f.reopen(g) }
      assert_true f.close_on_exec?
    end
    saved = $stdin.dup
    begin
      File.open(b) { |g| $stdin.reopen(g) }
      assert_false $stdin.close_on_exec?
      if IO.respond_to?(:_popen)
        assert_equal "bbb\nBBB\n", IO.popen($cat) { |io| io.read }
      end
    ensure
      $stdin.reopen(saved)
      saved.close
    end
  end
end

assert("IO#reopen of a stream with two descriptors") do
  begin
    io = IO.popen($cat, "r+")
  rescue NotImplementedError => e
    skip e.message
  end
  reopen_files do |a, b, c|
    # it gives the write end up too, so the child reads to its end
    pid = io.pid
    File.open(b, "rb") { |g| io.reopen(g) }
    assert_equal "bbb\nBBB\n", io.read
    assert_raise(IOError) { io.write "x" }
    # and is still the one that waits for the child
    assert_equal pid, io.pid
    io.close

    # its mode is one to open a file with
    io = IO.popen($cat, "w")
    io.reopen(c)
    io.write "c"
    io.close
    assert_equal "c", File.open(c, "rb") { |f| f.read }

    # and a stream with one takes both
    io = IO.popen($cat, "r+")
    # except the output that a child inherits, which is one descriptor
    assert_raise(ArgumentError) { $stdout.reopen(io) }
    File.open(a, "rb") do |f|
      f.reopen(io)
      io.close_write
      f.write "hello\n"
      f.close_write
      assert_equal "hello\n", f.read.sub("\r", "")
    end
    io.close
  end
end

assert("IO#reopen refuses what it cannot take") do
  reopen_files do |a, b, c|
    File.open(a) do |f|
      f.freeze
      assert_raise(FrozenError) { f.reopen(f) }
    end

    o = Object.new
    o.singleton_class.define_method(:to_path) { b }
    o.singleton_class.define_method(:to_io) { 3 }
    File.open(a, "r+") { |f| assert_raise(TypeError) { f.reopen(o) } }
    o.singleton_class.define_method(:to_io) { o }
    File.open(a, "r+") { |f| assert_raise(TypeError) { f.reopen(o) } }
    o.singleton_class.define_method(:to_io) { nil }
    File.open(a, "rb") { |f| assert_equal "bbb\n", f.reopen(o).gets }
  end
end

assert("IO#reopen keeps the exclusive mode") do
  reopen_files do |a, b, c|
    File.delete(c) if File.exist?(c)
    File.open(c, "wx") do |f|
      assert_raise(SystemCallError) { f.reopen(b) }
      g = f.dup
      assert_raise(SystemCallError) { g.reopen(b) }
      g.close
      File.open(a) do |h|
        h.reopen(f)
        assert_raise(SystemCallError) { h.reopen(b) }
      end
    end
    assert_equal "bbb\nBBB\n", File.open(b, "rb") { |f| f.read }
  end
end

assert("IO#reopen of a stream closed by another IO with two descriptors") do
  skip "the CRT aborts on a closed descriptor" if MRubyIOTestUtil.win?
  begin
    io = IO.popen($cat, "r+")
  rescue NotImplementedError => e
    skip e.message
  end
  reopen_files do |a, b, c|
    f = File.open(a, "rb")
    IO.new(f.fileno).close
    f.reopen(io)
    io.close_write
    f.write "hello\n"
    f.close_write
    assert_equal "hello\n", f.read.sub("\r", "")
    f.close
    io.close
  end
end

# Windows turns CRLF into LF in text mode, so the buffer holds fewer bytes than
# the file has. Elsewhere the text is read as it is.
assert("IO - the position in a file with CRLF") do
  reopen_files do |a, b, c|
    nl = MRubyIOTestUtil.win? ? "\n" : "\r\n"
    text = "a\r\nb\nc\r\n"
    File.open(a, "wb") { |f| f.write text }

    File.open(a) do |f|
      assert_equal "a" + nl, f.gets
      assert_equal 3, f.pos
      assert_equal "b\n", f.gets
      assert_equal 5, f.pos
      f.pos = 3
      f.seek(0, IO::SEEK_CUR)
      assert_equal "b\n", f.gets
      f.seek(-2, IO::SEEK_CUR)
      assert_equal "b\n", f.gets
      File.open(b) do |g|
        g.reopen(f)
        assert_equal "c" + nl, g.gets
      end
    end

    File.open(a, "r+") do |f|
      f.gets
      f.write "B"
    end
    assert_equal "a\r\nB\nc\r\n", File.open(a, "rb") { |f| f.read }

    # more than one buffer, whose end comes between CR and LF
    text = "x" * 4095 + "\r\n" + "yy\r\n" * 2000
    File.open(a, "wb") { |f| f.write text }
    File.open(a) do |f|
      f.gets
      assert_equal 4097, f.pos
      1000.times { f.gets }
      assert_equal 8097, f.pos
    end
  end
end

assert("IO#reopen with a path keeps the binary mode of the descriptor") do
  reopen_files do |a, b, c|
    File.open(b, "wb") { |f| f.write "b\r\n" }
    File.open(a, "rb:UTF-8") do |f|
      f.reopen(b)
      assert_equal "b\r\n", f.gets
    end
  end
end

assert('IO includes File::Constants') do
  assert_true IO.include?(File::Constants)
  assert_equal File::NULL, IO::NULL
  assert_equal File::RDONLY, IO::RDONLY
end

MRubyIOTestUtil.io_test_cleanup
