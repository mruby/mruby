assert 'StringIO#initialize' do
  assert_kind_of StringIO, StringIO.new
  assert_kind_of StringIO, StringIO.new('str')
  assert_kind_of StringIO, StringIO.new('str', 'r+')
  assert_raise(ArgumentError) { StringIO.new('', 'x') }
  assert_raise(ArgumentError) { StringIO.new('', 'r+x') }
  assert_raise(TypeError) { StringIO.new(nil) }
  assert_raise(TypeError) { StringIO.new('', nil) }

  frozen = ''.freeze
  assert_kind_of StringIO, StringIO.new(frozen)
  assert_raise(RuntimeError) { StringIO.new(frozen, 'r+') }

  o = Object.new
  def o.to_str
    nil
  end
  assert_raise(TypeError) { StringIO.new(o) }
  # def o.to_str
  #   ''
  # end
  # assert_kind_of StringIO, StringIO.new(o)
end

assert 'StringIO#dup' do
  begin
    f1 = StringIO.new("1234")
    assert_equal("1", f1.getc)
    f2 = f1.dup
    assert_equal("2", f2.getc)
    assert_equal("3", f1.getc)
    assert_equal("4", f2.getc)
    assert_equal(nil, f1.getc)
    assert_equal(true, f2.eof?)
    f1.close
    assert_equal(false, f2.closed?)
  ensure
    f1.close unless f1.closed?
    f2.close unless f2.closed?
  end
end

assert 'StringIO#pos' do
  f = StringIO.new("foo\nbar\nbaz\n")
  assert_equal([0, "foo\n"], [f.pos, f.gets])
  assert_equal([4, "bar\n"], [f.pos, f.gets])
  assert_raise(RuntimeError) { f.pos = -1 }
  f.pos = 1
  assert_equal([1, "oo\n"], [f.pos, f.gets])
  assert_equal([4, "bar\n"], [f.pos, f.gets])
  assert_equal([8, "baz\n"], [f.pos, f.gets])
  assert_equal([12, nil], [f.pos, f.gets])
end

assert 'StringIO#string' do
  s = "foo"
  strio = StringIO.new(s, 'w')
  assert_true s.equal?(strio.string)
end

assert 'StringIO#close' do
  strio = StringIO.new
  assert_nil strio.close
  # closing again does nothing, as in CRuby since 2.3
  assert_nil strio.close
end

assert 'StringIO#closed?' do
  strio = StringIO.new
  assert_false strio.closed?
  strio.close
  assert_true strio.closed?
end

assert 'StringIO.open' do
  ret = []
  value = StringIO.open("foo") do |io|
    ret << io
    :value
  end
  assert_equal :value, value
  strio = ret[0]
  assert_kind_of StringIO, strio
  assert_true strio.closed?
  assert_equal nil, strio.string

  strio = StringIO.open("foo")
  assert_false strio.closed?
  assert_equal "foo", strio.read
end

assert 'StringIO#rewind' do
  strio = StringIO.new("test")
  strio.pos = 2

  assert_equal 0, strio.rewind
  assert_equal 0, strio.pos
end

assert 'StringIO#size' do
  strio = StringIO.new("1234")
  assert_equal(4, strio.size)
end

assert 'StringIO#each' do
  f = StringIO.new("foo\nbar\nbaz\n")
  assert_equal(["foo\n", "bar\n", "baz\n"], f.each.to_a)
end

assert 'StringIO#write' do
  begin
    s = ""
    strio = StringIO.new(s, "w")
    assert_equal("", s)
    assert_equal 3, strio.write("foo")
    assert_equal("foo", s)
    assert_nil strio.close
    assert_equal("foo", s)

    strio = StringIO.new(s, "a")
    o = Object.new
    def o.to_s; "baz"; end
    strio.write(o)
    strio.close
    assert_equal("foobaz", s)
    assert_raise(IOError) { strio.write("") }
  ensure
    strio.close unless strio.closed?
  end
end

assert 'StringIO#write_nonblock' do
  assert_equal 1, StringIO.new.write_nonblock("a")
  assert_equal 1, StringIO.new.write_nonblock("a", exception: true)
  assert_equal 1, StringIO.new.write_nonblock("a", nil)
end

assert 'StringiO#print' do
  strio = StringIO.new("test")
  assert_nil strio.print("b")
  assert_equal "best", strio.string
end

assert 'StringIO#read' do
  strio = StringIO.new("test")
  assert_equal "test", strio.read

  strio.rewind
  assert_equal "t", strio.read(1)
  assert_equal "es", strio.read(2)
  assert_equal "t", strio.read(3)

  strio.rewind
  assert_raise(ArgumentError) { strio.read(-1) }
  assert_raise(ArgumentError) { strio.read(1, 2, 3) }
  assert_equal "test", strio.read

  strio.rewind
  assert_equal "test", strio.read(strio.size)

  strio.rewind
  assert_equal "test", strio.read(nil, nil)

  strio.rewind
  s = ""
  strio.read(nil, s)
  assert_equal "test", s

  strio.rewind
  s = "0123456789"
  strio.read(nil, s)
  assert_equal "test", s
end

assert 'StringIO#read_nonblock' do
  f = StringIO.new("\u3042\u3044")
  assert_raise(ArgumentError) { f.read_nonblock(-1) }
  assert_raise(ArgumentError) { f.read_nonblock(1, 2, 3) }
  assert_equal("\u3042\u3044", f.read_nonblock(100))
  assert_raise(EOFError) { f.read_nonblock(10) }
  f.rewind
  assert_equal("\u3042\u3044", f.read_nonblock(f.size))
end

assert 'read_nonblock_no_exceptions' do
  f = StringIO.new("\u3042\u3044")
  assert_raise(ArgumentError) { f.read_nonblock(-1, exception: false) }
  assert_raise(ArgumentError) { f.read_nonblock(1, 2, 3, exception: false) }
  assert_raise(ArgumentError) { f.read_nonblock }
  assert_equal("\u3042\u3044", f.read_nonblock(100, exception: false))
  assert_raise(EOFError) { f.read_nonblock(10, typo: false) }
  assert_equal(nil, f.read_nonblock(10, exception: false))
  f.rewind
  assert_equal("\u3042\u3044", f.read_nonblock(f.size))
  f.rewind
  # not empty buffer
  s = '0123456789'
  assert_equal("\u3042\u3044", f.read_nonblock(f.size, s))
end

assert 'StringIO#read_nonblock leaves its options unchanged' do
  options = {}
  stream = StringIO.new("a")
  assert_equal "a", stream.read_nonblock(1, options)
  assert_equal({}, options)

  stream.rewind
  assert_equal "a", stream.read_nonblock(1, {}.freeze)

  options = { ignored: false }.freeze
  stream.rewind
  assert_equal "a", stream.read_nonblock(1, options)
  assert_equal "", stream.read_nonblock(0, options)
  assert_raise(EOFError) { stream.read_nonblock(1, options) }
  assert_raise(EOFError) { stream.read_nonblock(1, { exception: true }.freeze) }
  assert_nil stream.read_nonblock(1, { exception: false }.freeze)
  assert_equal({ ignored: false }, options)
end

assert 'StringIO#sysread' do
  strio = StringIO.new("test")
  assert_equal "tes", strio.sysread(3)
  assert_equal "t", strio.sysread(10)
  assert_raise(EOFError){ strio.sysread(10) }
end

assert 'StringIO#getc' do
  strio = StringIO.new("abc")
  assert_equal "a", strio.getc
  assert_equal "b", strio.getc
  assert_equal "c", strio.getc
  assert_equal nil, strio.getc
end

assert 'StringIO#gets' do
  io = StringIO.new("this>is>an>example")
  assert_equal "this>", io.gets(">")
  assert_equal "is>", io.gets(">")
  assert_equal "an>", io.gets(">")
  assert_equal "example", io.gets(">")
  assert_equal nil, io.gets(">")

  io = StringIO.new("this>>is>>an>>example")
  assert_equal "this>>", io.gets(">>")
  assert_equal "is>>", io.gets(">>")
  assert_equal "an>>", io.gets(">>")
  assert_equal "example", io.gets(">>")
  assert_equal nil, io.gets(">>")
end

assert 'gets pos and lineno' do
  io = StringIO.new("this is\nan example\nfor StringIO#gets")
  io.gets
  assert_equal 8, io.pos
  assert_equal 1, io.lineno
  io.gets
  assert_equal 19, io.pos
  assert_equal 2, io.lineno
  io.gets
  assert_equal 36, io.pos
  assert_equal 3, io.lineno
end

assert 'gets1' do
  assert_equal(nil, StringIO.new("").gets)
  assert_equal("\n", StringIO.new("\n").gets)
  assert_equal("a\n", StringIO.new("a\n").gets)
  assert_equal("a\n", StringIO.new("a\nb\n").gets)
  assert_equal("a", StringIO.new("a").gets)
  assert_equal("a\n", StringIO.new("a\nb").gets)
  assert_equal("abc\n", StringIO.new("abc\n\ndef\n").gets)
  assert_equal("abc\n\ndef\n", StringIO.new("abc\n\ndef\n").gets(nil))
  assert_equal("abc\n\n", StringIO.new("abc\n\ndef\n").gets(""))
  assert_raise(TypeError){StringIO.new("").gets(1, 1)}
  assert_nothing_raised {StringIO.new("").gets(nil, nil)}
end

assert 'StringIO#gets of a paragraph' do
  # every newline between two paragraphs goes with the first
  io = StringIO.new("a\nb\n\n\n\nc\n")
  assert_equal ["a\nb\n\n\n\n", 7], [io.gets(""), io.pos]
  assert_equal ["c\n", 9], [io.gets(""), io.pos]
  assert_nil io.gets("")

  io = StringIO.new("a\n\n\nrest\n")
  assert_equal "a", io.gets("", chomp: true)
  assert_equal "rest\n", io.read

  # an empty line may end in "\r\n"
  io = StringIO.new("GET / HTTP/1.1\r\nHost: a\r\n\r\nbody")
  assert_equal "GET / HTTP/1.1\r\nHost: a\r\n\r\n", io.gets("")
  assert_equal "body", io.read

  # chomp takes the newlines of a paragraph that ends, not the last newline
  assert_equal ["a", "b", "c\n"], StringIO.new("a\n\n\nb\r\n\r\nc\n").readlines("", chomp: true)

  # nothing past the limit
  io = StringIO.new("a\n\n\nb")
  assert_equal ["a\n\n", 3], [io.gets("", 3), io.pos]
end

assert 'overwrite' do
  stringio = StringIO.new
  responses = ['', 'just another ruby', 'hacker']
  responses.each do |resp|
    stringio.puts(resp)
    stringio.rewind
  end
  assert_equal("hacker\nother ruby\n", stringio.string)
end

assert 'StringIO#seek' do
  begin
    f = StringIO.new("1234")
    assert_raise(RuntimeError) { f.seek(-1) }
    f.seek(-1, 2)
    assert_equal("4", f.getc)
    assert_raise(RuntimeError) { f.seek(0, 3) }
    f.close
    assert_raise(IOError) { f.seek(1) }
  ensure
    f.close unless f.closed?
  end
end

assert 'gets2' do
  f = StringIO.new("foo\nbar\nbaz\n")
  assert_equal("fo", f.gets(2))
  # o = Object.new
  # def o.to_str; "z"; end
  # assert_equal("o\nbar\nbaz", f.gets(o))

  f = StringIO.new("foo\nbar\nbaz\n")
  assert_equal("foo\nbar\nbaz", f.gets("az"))
  f = StringIO.new("a" * 10000 + "zz!")
  assert_equal("a" * 10000 + "zz", f.gets("zz"))
  f = StringIO.new("a" * 10000 + "zz!")
  assert_equal("a" * 10000 + "zz!", f.gets("zzz"))

  assert_equal("a", StringIO.new("a").gets(1))
  assert_equal("a", StringIO.new("a").gets(nil, 1))
end

assert 'seek_beyond_eof' do
  io = StringIO.new
  n = 10
  io.seek(n)
  io.print "last"
  assert_equal("\0" * n + "last", io.string)
end

assert 'eof?' do
  io = StringIO.new("test")
  assert_false io.eof?
  assert_false io.eof
  io.seek(3)
  assert_false io.eof?
  assert_false io.eof
  io.seek(4)
  assert_true io.eof?
  assert_true io.eof
end

assert 'StringIO#tty?' do
  assert_false StringIO.new.tty?
  assert_false StringIO.new.isatty
end

assert 'StringIO#sync' do
  s = StringIO.new
  assert_true s.sync
  assert_false s.sync = false
  assert_true s.sync
  assert_true s.sync = true
end

assert 'StringIO#fsync' do
  assert_equal 0, StringIO.new.fsync
end

assert 'StringIO#flush' do
  s = StringIO.new
  assert_equal s, s.flush
end

assert 'StringIO#reopen' do
  begin
    f = StringIO.new("foo\nbar\nbaz\n")
    assert_equal("foo\n", f.gets)
    f.reopen("qux\nquux\nquuux\n")
    assert_equal("qux\n", f.gets)

    f2 = StringIO.new("")
    f2.reopen(f)
    assert_equal("quux\n", f2.gets)
  ensure
    f.close unless f.closed?
  end
end

assert 'reopen with dup' do
  # CRuby shares the string between a stream and its dup, so a reopen of
  # one moves the other too. mruby keeps the string of each stream on its
  # own and the reopen leaves the other as it was.
  f = StringIO.new("foo\nbar\nbaz\n")
  assert_equal("foo\n", f.gets)
  d = f.dup
  d.reopen("qux\nquux\nquuux\n")
  assert_equal("qux\n", d.gets)
  assert_equal("bar\n", f.gets)
end

assert 'StringIO#reopen leaves the old string as it was' do
  s = "abc"
  f = StringIO.new(s)
  f.reopen("xyz")
  assert_equal "abc", s
  assert_equal "xyz", f.read

  # the old string may be frozen
  f = StringIO.new("lit".freeze)
  f.reopen("x")
  assert_equal "x", f.string
  assert_raise(FrozenError) { StringIO.new("y").freeze.reopen("x") }
end

assert 'StringIO#readchar' do
  f = StringIO.new('1234')
  a = ''
  assert_equal '1', a.replace(a + f.readchar)
  assert_equal '12', a.replace(a + f.readchar)
  assert_equal '123', a.replace(a + f.readchar)
  assert_equal '1234', a.replace(a + f.readchar)
  assert_raise(EOFError) { f.readchar }
end

assert 'StringIO#puts' do
  f = StringIO.new
  f.puts(1, 2, 3, 4)
  assert_equal("1\n2\n3\n4\n", f.string)

  f = StringIO.new
  f.puts('')
  assert_equal("\n", f.string)

  f = StringIO.new
  f.puts
  assert_equal("\n", f.string)

  f = StringIO.new('', 'r')
  assert_raise(IOError) { f.puts }
end

assert 'StringIO#ungetc' do
  s = "1234"
  f = StringIO.new(s, "r")
  f.ungetc("x")
  assert_equal("x", f.getc)
  assert_equal("1", f.getc)

  s = "1234"
  f = StringIO.new(s, "r")
  assert_equal("1", f.getc)
  f.ungetc("y")
  assert_equal("y", f.getc)
  assert_equal("2", f.getc)

  s = "12"
  f = StringIO.new(s)
  f.pos = 1
  f.ungetc('aaa')
  assert_equal("aaa2", f.string)

  s = "1"
  f = StringIO.new(s)
  f.pos = 1
  f.ungetc('aaa')   # more than the position holds: the front grows, as CRuby's
  assert_equal(["aaa", 0], [f.string, f.pos])

  s = StringIO.new("".freeze)
  assert_raise(IOError) {s.ungetc("x")}

  s = StringIO.new("", "w")
  assert_raise(IOError) {s.ungetc("x")}

  s = StringIO.new("").freeze
  assert_raise(FrozenError) {s.ungetc("x")}
end

assert 'StringIO#write with objects' do
  strio = StringIO.new
  assert_equal 3, strio.write("ab", 1, nil)
  assert_equal "ab1", strio.string
  assert_equal 0, strio.write
end

assert 'StringIO#<<' do
  strio = StringIO.new
  assert_true strio.equal?(strio << "a" << 1)
  assert_equal "a1", strio.string
end

assert 'StringIO#puts with arrays' do
  strio = StringIO.new
  assert_nil strio.puts([["a", nil], []], nil)
  assert_equal "a\n\n\n", strio.string
  strio = StringIO.new
  strio.puts([])
  assert_equal "", strio.string
end

assert 'StringIO#printf' do
  strio = StringIO.new
  assert_nil strio.printf("%s-%d", "x", 3)
  assert_equal "x-3", strio.string
end

assert 'StringIO#putc' do
  strio = StringIO.new
  assert_equal "xy", strio.putc("xy")
  assert_equal 321, strio.putc(321)
  assert_equal "xA", strio.string
end

assert 'StringIO.new with "w" truncates' do
  s = "abc"
  strio = StringIO.new(s, "w")
  assert_equal "", s
  assert_equal 0, strio.pos
  assert_equal "abc", StringIO.new("abc", "a+").string
end

assert 'StringIO#string=' do
  strio = StringIO.new("ab\nc")
  strio.gets
  assert_equal "cd", (strio.string = "cd")
  assert_equal 0, strio.pos
  assert_equal 0, strio.lineno
  assert_equal "cd", strio.read
  strio.string = "ef".freeze
  assert_raise(IOError) { strio.write("x") }
  assert_equal "ef", strio.read
end

assert 'StringIO#truncate' do
  strio = StringIO.new("abcd")
  strio.read(1)
  assert_equal 0, strio.truncate(2)
  assert_equal "ab", strio.string
  assert_equal 1, strio.pos
  strio.truncate(4)
  assert_equal "ab\0\0", strio.string
  assert_raise(StandardError) { strio.truncate(-1) }
  assert_raise(IOError) { StringIO.new("ab", "r").truncate(0) }
end

assert 'StringIO#getc by character' do
  strio = StringIO.new("\xE3\x81\x82b")
  assert_equal "\xE3\x81\x82", strio.getc
  assert_equal 3, strio.pos
  assert_equal "b", strio.getc
  assert_nil strio.getc
  # a byte that does not start a whole character is one
  strio = StringIO.new("\xE3\x81b")
  assert_equal "\xE3", strio.getc
  assert_equal "\x81", strio.getc
  assert_equal "b", strio.getc
end

assert 'StringIO#getbyte and #readbyte' do
  strio = StringIO.new("ab")
  assert_equal 97, strio.getbyte
  assert_equal 98, strio.readbyte
  assert_nil strio.getbyte
  assert_raise(EOFError) { strio.readbyte }
end

assert 'StringIO#each_char and #each_byte' do
  strio = StringIO.new("a\xE3\x81\x82")
  assert_equal ["a", "\xE3\x81\x82"], strio.each_char.to_a
  strio = StringIO.new("ab")
  assert_equal [97, 98], strio.each_byte.to_a
  ret = []
  strio.rewind
  assert_true strio.each_char { |c| ret << c }.equal?(strio)
  assert_equal ["a", "b"], ret
end

assert 'StringIO#gets with chomp' do
  strio = StringIO.new("a\r\nb\n")
  assert_equal "a", strio.gets(chomp: true)
  assert_equal "b", strio.gets(chomp: true)
  assert_nil strio.gets(chomp: true)
  assert_equal "a", StringIO.new("a,b").gets(",", chomp: true)
  assert_equal "a\n\n", StringIO.new("a\n\n").gets(nil, chomp: true)
end

assert 'StringIO#gets with a limit' do
  strio = StringIO.new("abc\nd")
  assert_equal "ab", strio.gets(2)
  assert_equal "c\n", strio.gets(5)
  assert_equal "d", strio.gets
  # a limit inside a character takes the whole character
  assert_equal "\xE3\x81\x82", StringIO.new("\xE3\x81\x82\xE3\x81\x84").gets(1)
end

assert 'StringIO#each_line with arguments' do
  assert_equal ["ab", "cd"], StringIO.new("abcd").each_line(2).to_a
  assert_equal ["ab", ",", "cd"], StringIO.new("ab,cd").each_line(",", 2).to_a
  assert_equal ["a", "b"], StringIO.new("a\nb\n").each_line(chomp: true).to_a
  strio = StringIO.new("a")
  assert_true strio.each_line {}.equal?(strio)
end

assert 'StringIO#readline' do
  strio = StringIO.new("a\nb\nc")
  assert_equal "a\n", strio.readline
  assert_equal "b", strio.readline(chomp: true)
  assert_equal "c", strio.readline
  assert_equal 3, strio.lineno
  assert_raise(EOFError) { strio.readline }
end

assert 'StringIO#readlines' do
  assert_equal ["a\n", "b\n"], StringIO.new("a\nb\n").readlines
  assert_equal ["a,", "b"], StringIO.new("a,b").readlines(",")
  assert_equal ["ab", "c\n", "d"], StringIO.new("abc\nd").readlines(2)
  assert_equal ["a", "b"], StringIO.new("a\r\nb\n").readlines(chomp: true)
  strio = StringIO.new("a\nb")
  strio.readlines
  assert_equal 2, strio.lineno
end

assert 'StringIO#gets with chomp leaves a carriage return without a newline' do
  # chomp takes the "\n" or "\r\n" that ends the line, as CRuby's does,
  # not a "\r" on its own, which String#chomp would take
  assert_equal "x\r", StringIO.new("x\r").gets(chomp: true)
  assert_equal "x\ry\r", StringIO.new("x\ry\r").gets(chomp: true)
  assert_equal ["a", "b\r"], StringIO.new("a\r\nb\r").readlines(chomp: true)
  assert_equal ["a\r", "", "b"], StringIO.new("a\r\nb").each_line(2, chomp: true).to_a
  assert_equal "x", StringIO.new("x\r\n").gets("\n", chomp: true)
end

assert 'StringIO#readpartial' do
  strio = StringIO.new("abc")
  assert_equal "ab", strio.readpartial(2)
  assert_equal "c", strio.readpartial(10)
  assert_raise(EOFError) { strio.readpartial(1) }
  assert_equal "", StringIO.new("").readpartial(0)
  buf = "zz"
  assert_equal "ab", StringIO.new("abc").readpartial(2, buf)
  assert_equal "ab", buf
end

assert 'StringIO#ungetbyte' do
  strio = StringIO.new("bc")
  strio.getc
  assert_nil strio.ungetbyte(65)
  assert_equal "Ac", strio.read
  assert_equal "Ac", strio.string
  strio = StringIO.new("bc")
  strio.getc
  strio.ungetbyte("xy")
  assert_equal "xyc", strio.read
  strio = StringIO.new("bc")
  strio.ungetbyte(65)
  assert_equal "Abc", strio.read
  assert_nil StringIO.new("bc").ungetbyte(nil)
end

assert 'StringIO#close_read' do
  strio = StringIO.new("a")
  assert_nil strio.close_read
  assert_true strio.closed_read?
  assert_false strio.closed_write?
  assert_false strio.closed?
  assert_raise(IOError) { strio.read }
  assert_equal 1, strio.write("x")
  assert_nil strio.close_read
  assert_raise(IOError) { StringIO.new("a", "w").close_read }
  assert_true StringIO.new("a", "w").closed_read?
end

assert 'StringIO#close_write' do
  strio = StringIO.new("a")
  assert_nil strio.close_write
  assert_true strio.closed_write?
  assert_false strio.closed?
  assert_raise(IOError) { strio.write("x") }
  assert_equal "a", strio.read
  strio.close_read
  assert_true strio.closed?
  assert_raise(IOError) { StringIO.new("a", "r").close_write }
end

assert 'StringIO#external_encoding' do
  utf8 = Object.const_defined?(:Encoding) ? Encoding::UTF_8 : nil
  binary = Object.const_defined?(:Encoding) ? Encoding::BINARY : nil
  strio = StringIO.new("ab")
  assert_equal utf8, strio.external_encoding
  assert_nil strio.internal_encoding
  assert_true strio.set_encoding(binary).equal?(strio)
  assert_equal binary, strio.external_encoding
  strio.set_encoding(nil)
  assert_equal utf8, strio.external_encoding
  assert_true strio.binmode.equal?(strio)
  assert_equal binary, strio.external_encoding
end

# The largest Integer a position can be, found without naming it: an
# Integer one bit wider overflows, turns into a Float or leaves the native
# range, depending on the mruby that runs this.
def stringio_max_pos
  max = 1
  begin
    62.times do
      n = max * 2 + 1
      break unless n.is_a?(Integer)
      StringIO.new.seek(n)
      max = n
    end
  rescue StandardError
  end
  max
end

assert 'StringIO#read with arguments of the wrong type' do
  strio = StringIO.new("abc")
  assert_raise(TypeError) { strio.read(2, 5) }
  assert_raise(TypeError) { strio.read(2, :sym) }
  assert_raise(TypeError) { strio.read("x") }
  assert_equal 0, strio.pos
  assert_equal "ab", strio.read(2)
end

assert 'StringIO#seek with a whence of the wrong type' do
  strio = StringIO.new("abc")
  assert_raise(TypeError) { strio.seek(0, "x") }
  assert_equal 0, strio.pos
end

assert 'StringIO#write at a position where the end overflows' do
  max = stringio_max_pos
  strio = StringIO.new("abc")
  strio.seek(max)
  assert_raise(ArgumentError) { strio.write("xy") }
  assert_equal "abc", strio.string
end

assert 'StringIO#seek to a position that overflows' do
  max = stringio_max_pos
  strio = StringIO.new("abc")
  strio.seek(max)
  pos = strio.pos
  assert_raise(StandardError) { strio.seek(max, IO::SEEK_CUR) }
  assert_equal pos, strio.pos
  strio.seek(1)
  assert_raise(StandardError) { strio.seek(max, IO::SEEK_END) }
  assert_equal 1, strio.pos
end

assert 'StringIO#lineno at the largest Integer' do
  max = stringio_max_pos
  strio = StringIO.new("a\nb\n")
  strio.lineno = max
  assert_equal "a\n", strio.gets
  assert_equal "b\n", strio.gets
  assert_kind_of Integer, strio.lineno
end

# The cases a review of the gem's import (mruby/mruby#8053) turned up,
# each checked against CRuby's stringio

assert 'StringIO#readlines and #each_line refuse a limit of 0' do
  assert_raise(ArgumentError) { StringIO.new("a\nb\n").readlines(0) }
  assert_raise(ArgumentError) { StringIO.new("a\nb\n").each_line(0) { } }
  assert_equal "", StringIO.new("a\nb\n").gets(0)
end

assert 'StringIO#ungetc as CRuby places the characters' do
  io = StringIO.new("abc")
  io.read
  io.ungetc("z")
  assert_equal ["abz", 2], [io.string, io.pos]

  io = StringIO.new("abc")
  io.pos = 1
  io.ungetc("xyz")
  assert_equal ["xyzbc", 0], [io.string, io.pos]

  io = StringIO.new("abc")
  io.seek(6)
  io.ungetc("Z")
  assert_equal ["abc\0\0Z", 5], [io.string, io.pos]

  io = StringIO.new("abc")
  io.ungetc("xy")
  assert_equal ["xyabc", 0], [io.string, io.pos]

  io = StringIO.new("abc")
  io.pos = 2
  io.ungetc("")
  io.ungetc(nil)
  assert_equal ["abc", 2], [io.string, io.pos]
  io.ungetc(65)
  assert_equal ["aAc", 1], [io.string, io.pos]
  assert_raise(TypeError) { io.ungetc(:a) }
end

assert 'StringIO#ungetbyte past the end pads with NULs' do
  io = StringIO.new("abc")
  io.seek(10)
  io.ungetbyte(65)
  assert_equal ["abc" + "\0" * 6 + "A", 9], [io.string, io.pos]
  io = StringIO.new("abc")
  io.read
  io.ungetbyte(65)
  assert_equal ["abA", 2], [io.string, io.pos]
end

assert 'StringIO.new takes the b and t mode flags and an encoding' do
  assert_kind_of StringIO, StringIO.new("", "rb")
  assert_equal "x", StringIO.new("x", "r+b").read
  assert_equal 1, StringIO.new("", "wb").write("a")
  assert_equal "x", StringIO.new("x", "r:UTF-8").read
  assert_equal "x", StringIO.new("x", "rt").read
  assert_raise(ArgumentError) { StringIO.new("x", "rx") }
end

assert 'StringIO#reopen checks its arguments' do
  assert_raise(TypeError) { StringIO.new("a").reopen(42) }
  assert_raise(TypeError) { StringIO.new("a").reopen(42, "r") }
  # no implicit conversion: to_strio is not called
  o = Object.new
  def o.to_strio; StringIO.new("z"); end
  assert_raise(TypeError) { StringIO.new("a").reopen(o) }
  # another Data object is no StringIO
  assert_raise(TypeError) { StringIO.new("a").reopen(Random.new) } if Object.const_defined?(:Random)
  e = assert_raise(ArgumentError) { StringIO.new("a").reopen("a", "r", "x") }
  assert_equal "wrong number of arguments (given 3, expected 0..2)", e.message
end

assert 'StringIO#gets checks the limit type' do
  assert_raise(TypeError) { StringIO.new("a").gets(:a) }
  assert_raise(TypeError) { StringIO.new("a,b").gets(",", :x) }
  if Object.const_defined?(:Float)
    assert_equal "a", StringIO.new("abc").gets(1.5)
    assert_raise(RangeError) { StringIO.new("a").gets(1e100) }
  end
  width = 100   # a variable, so that the shift is not folded into a literal
  big = begin
    1 << width
  rescue RangeError
    nil
  end
  # a big integer where mruby-bigint is in: beyond a limit, not the wrong kind
  assert_raise(RangeError) { StringIO.new("a").gets(big) } if big.is_a?(Integer) && 0 < big && (big >> width) == 1
end

assert 'StringIO#ungetc works in bytes and takes a character code' do
  io = StringIO.new("abc")
  io.pos = 3
  io.ungetc("\u00e9")
  assert_equal ["a\u00e9", 1], [io.string, io.pos]
  io = StringIO.new("abc")
  io.read
  io.ungetc(0xE9)
  assert_equal ["a\u00e9", 1], [io.string, io.pos]
  io = StringIO.new("ab")
  io.pos = 5
  io.ungetc(io.string)
  assert_equal ["ab\0ab", 3], [io.string, io.pos]
  io = StringIO.new("abc", "rb")
  io.read
  io.ungetc(0xE9)
  assert_equal ["ab\xE9", 2], [io.string, io.pos]
  assert_raise(RangeError) { StringIO.new("abc").ungetc(0x110000) }
end

assert 'StringIO#ungetbyte of the backing string itself past the end' do
  io = StringIO.new("A" * 64)
  io.pos = 128
  io.ungetbyte(io.string)
  assert_equal [128, 64, "A" * 128], [io.string.size, io.pos, io.string]
end

assert 'StringIO#readlines and #each_line refuse a Float limit that reads as 0' do
  if Object.const_defined?(:Float)
    assert_raise(ArgumentError) { StringIO.new("a\nb").readlines(0.5) }
    assert_raise(ArgumentError) { StringIO.new("a\nb").each_line(0.5) { } }
  end
  assert_raise(ArgumentError) { StringIO.new("a\nb").each_line(0) { } }
end

assert 'StringIO in binary mode reads a byte at a time' do
  assert_equal "\xC3", StringIO.new("\u00e9", "rb").getc
  io = StringIO.new("\u00e9")
  io.binmode
  assert_equal "\xC3", io.getc
  assert_equal "\u00e9", StringIO.new("\u00e9").getc
end

assert 'StringIO#reopen of a frozen StringIO raises before it changes anything' do
  a = StringIO.new("x")
  b = StringIO.new("y").freeze
  assert_raise(FrozenError) { b.reopen(a) }
  GC.start
  assert_equal "x", a.read
  assert_equal "y", b.string
end

assert 'StringIO#write converts its argument before it reads the stream' do
  a = StringIO.new("x")
  b = StringIO.new("y")
  o = Object.new
  def o.to_s
    $__strio_b.reopen($__strio_a)
    "z"
  end
  $__strio_a = a
  $__strio_b = b
  b.write(o)
  GC.start
  assert_equal a.string, b.string
  assert_true b.string.include?("z")
end

assert 'StringIO#pos and #lineno carry any Integer' do
  # a value a 32-bit mrb_int has no room for. The shift count is a variable
  # so that the compiler does not fold the shift into a literal, which a
  # 32-bit VM would refuse when it loads this file, outside any rescue
  width = 62
  big = begin
    1 << width
  rescue RangeError
    nil
  end
  skip "the Integer is not that wide" unless big.is_a?(Integer) && 0 < big && (big >> width) == 1
  io = StringIO.new("abc")
  begin
    io.pos = big
  rescue RangeError
    # a big integer (mruby-bigint) beyond a 32-bit mrb_int: no position
    # holds it, as CRuby raises for a position beyond a long
    skip "the position cannot hold the Integer"
  end
  assert_equal big, io.pos
  io.lineno = big
  assert_equal big, io.lineno
end

assert 'IO::SEEK_SET, SEEK_CUR and SEEK_END are 0, 1 and 2' do
  assert_equal [0, 1, 2], [IO::SEEK_SET, IO::SEEK_CUR, IO::SEEK_END]
end

assert 'StringIO#gets reads nothing for a limit of 0 given with a separator' do
  # a limit of 0 reads nothing, whatever the separator and the position
  io = StringIO.new("abc")
  assert_equal "", io.gets("b", 0)
  assert_equal "", io.gets("", 0)
  assert_equal "", io.gets(nil, 0)
  assert_equal 0, io.pos
  assert_equal 0, io.lineno
  io.read
  assert_equal "", io.gets("b", 0)
  assert_equal "", io.readline("b", 0)
end

assert 'StringIO#putc writes to the stream without calling write' do
  c = Class.new(StringIO) do
    def write(*)
      raise "write called"
    end
  end
  f = c.new(String.new)
  f.putc "a"
  f.putc 0x62
  assert_equal "ab", f.string
end

assert 'StringIO#read into its own backing string' do
  io = StringIO.new("0123456789" * 100)
  io.pos = 900
  assert_equal "0123456789", io.read(10, io.string)
  assert_equal ["0123456789", 910], [io.string, io.pos]
  io = StringIO.new("0123456789" * 10)
  io.pos = 10
  assert_equal "0123456789" * 5, io.read(50, io.string)
  io = StringIO.new("0123456789" * 100)
  io.pos = 900
  assert_equal "0123456789" * 10, io.read(nil, io.string)
end

assert 'StringIO#eof? after StringIO.open lets go of the string' do
  escaped = nil
  StringIO.open("hello") { |io| escaped = io }
  assert_equal true, escaped.eof?
  assert_equal true, escaped.dup.eof?
end

# 日本 is 2 characters, or 6 bytes to a binary String
def binary_strings?
  "日本".length == 2 && "".respond_to?(:b) && "日本".b.length == 6
end

assert("StringIO#read(length) reads a binary String") do
  skip "requires binary Strings" unless binary_strings?
  io = StringIO.new("日本")
  assert_equal 6, io.read(6).length
  io.rewind
  assert_equal 2, io.read.length
  io.rewind
  assert_equal 6, io.sysread(6).length
  io.rewind
  assert_equal 6, io.readpartial(6).length
  io.rewind
  assert_equal 6, io.read_nonblock(6).length
  # a buffer keeps its own encoding
  io.rewind
  buf = +""
  assert_equal 2, io.read(6, buf).length
  io.rewind
  buf = "".b
  io.read(6, buf)
  assert_equal 6, buf.length
end

assert("StringIO of a binary String reads binary Strings") do
  skip "requires binary Strings" unless binary_strings?
  s = "日本\nx".b
  assert_equal 8, StringIO.new(s).read.length
  assert_equal 8, StringIO.new(s).read(nil, +"").length
  assert_equal 7, StringIO.new(s).gets.length
  assert_equal 1, StringIO.new(s).gets(1).bytesize
  assert_equal [7, 1], StringIO.new(s).readlines.map { |l| l.length }
  assert_equal 1, StringIO.new(s).getc.bytesize
  n = 0
  StringIO.new(s).each_char { n += 1 }
  assert_equal 8, n
  assert_equal 8, StringIO.new(s).dup.read.length
  io = StringIO.new("abc")
  io.reopen(s)
  assert_equal 8, io.read.length
  io = StringIO.new("a".b)
  io.ungetc(233)
  assert_equal 2, io.string.bytesize
end

assert("StringIO in binary mode reads binary Strings") do
  skip "requires binary Strings" unless binary_strings?
  assert_equal 6, StringIO.new("日本", "rb").read.length
  assert_equal 1, StringIO.new("日本", "rb").gets(1).bytesize
  assert_equal 6, StringIO.new("日本").binmode.read.length
  io = StringIO.new("日本", "rb")
  io.string = "日本"
  assert_equal 6, io.read.length
end

assert("StringIO#write keeps the encoding of the String") do
  skip "requires binary Strings" unless binary_strings?
  io = StringIO.new
  io.write("a", "日本".b)
  assert_equal 3, io.string.length
  io = StringIO.new("".b)
  io.write("日本")
  assert_equal 6, io.string.length
  io.write("日本")
  assert_equal 12, io.string.length
end

assert("StringIO#set_encoding says how the String is read") do
  skip "requires mruby-encoding" unless Object.const_defined?(:Encoding) && binary_strings?
  assert_equal Encoding::BINARY, StringIO.new("a".b).external_encoding
  assert_equal Encoding::UTF_8, StringIO.new("a").external_encoding
  [Encoding::BINARY, "ASCII-8BIT", "binary"].each do |enc|
    assert_equal 6, StringIO.new("日本").set_encoding(enc).read.length
  end
  assert_equal 2, StringIO.new("日本".b).set_encoding(Encoding::UTF_8).read.length
  io = StringIO.new("日本".b).set_encoding(nil)
  assert_equal Encoding::UTF_8, io.external_encoding
  assert_equal 2, io.read.length
  assert_equal 2, StringIO.new("日本".b.freeze).set_encoding("UTF-8").read.length
  assert_equal 2, StringIO.new("日本", "rb").set_encoding("UTF-8").read.length
end

assert("StringIO#hash does not read the stream") do
  io = StringIO.new("a\nb\n")
  assert_true io.hash.is_a?(Integer)
  assert_equal "a\nb\n", io.read
end
