##
# IO.copy_stream

class CopyStreamSource
  def initialize(*chunks)
    @chunks = chunks
    @sizes = []
  end
  attr_reader :sizes
end

# reads as an IO does: EOFError at the end
class CopyStreamPartial < CopyStreamSource
  def readpartial(size, buf)
    @sizes << size
    raise EOFError, "end of file reached" if @chunks.empty?
    buf.replace(@chunks.shift)
  end
end

# nil at the end
class CopyStreamRead < CopyStreamSource
  def read(size, buf)
    @sizes << size
    @chunks.empty? ? nil : buf.replace(@chunks.shift)
  end
end

class CopyStreamSink
  def initialize
    @string = ""
  end
  attr_reader :string

  def write(str)
    @string += str
    str.bytesize
  end
end

class CopyStreamPath
  def initialize(path)
    @path = path
  end

  def to_path
    @path
  end
end

# an open file, as a Tempfile
class CopyStreamFile < CopyStreamPath
  def initialize(io)
    super(io.path)
    @io = io
  end

  def to_io
    @io
  end
end

def copy_stream_test(content = "0123456789")
  src = "copy_stream_src.#{$$ || __id__}.tmp"
  dst = "copy_stream_dst.#{$$ || __id__}.tmp"
  File.open(src, "wb") { |f| f.write content }
  yield src, dst
ensure
  File.delete(src) if File.exist?(src)
  File.delete(dst) if File.exist?(dst)
end

assert("IO.copy_stream from path to path") do
  copy_stream_test do |src, dst|
    assert_equal 10, IO.copy_stream(src, dst)
    assert_equal "0123456789", IO.read(dst)
    # the destination is truncated
    assert_equal 3, IO.copy_stream(src, dst, 3)
    assert_equal "012", IO.read(dst)
    assert_equal 10, IO.copy_stream(CopyStreamPath.new(src), CopyStreamPath.new(dst))
    assert_equal "0123456789", IO.read(dst)
    assert_raise(SystemCallError, IOError) { IO.copy_stream("#{src}.none", dst) }
  end
end

assert("IO.copy_stream with a length and an offset") do
  copy_stream_test do |src, dst|
    copied = ->(*args) { [IO.copy_stream(src, dst, *args), IO.read(dst)] }
    assert_equal [3, "456"], copied.(3, 4)
    assert_equal [6, "456789"], copied.(nil, 4)
    assert_equal [0, ""], copied.(0)
    assert_equal [10, "0123456789"], copied.(100)
    assert_equal [0, ""], copied.(nil, 100)
    # below 0 is as none given
    assert_equal [10, "0123456789"], copied.(-1)
    assert_equal [1, "0"], copied.(1, -1)
    assert_raise(TypeError) { IO.copy_stream(src, dst, "1") }
  end
end

assert("IO.copy_stream copies more than its buffer, in binary") do
  content = "\x00\xff\r\n" * 10_001
  copy_stream_test(content) do |src, dst|
    assert_equal 40_004, IO.copy_stream(src, dst)
    assert_true IO.binread(dst) == IO.binread(src)
    assert_equal 20_000, IO.copy_stream(src, dst, 20_000, 16_384)
    assert_true IO.binread(dst) == IO.binread(src, 20_000, 16_384)
  end
end

assert("IO.copy_stream with IO objects") do
  copy_stream_test do |src, dst|
    File.open(src, "rb") do |from|
      from.getc                 # what it read ahead is copied too
      File.open(dst, "wb") do |to|
        to.write "<"
        assert_equal 3, IO.copy_stream(from, to, 3)
        to.write ">"
        assert_equal 2, IO.copy_stream(CopyStreamFile.new(from), CopyStreamFile.new(to), 2)
        assert_false to.closed?
      end
      assert_equal "<123>45", IO.read(dst)
      assert_equal 6, from.pos

      # an offset leaves the position alone
      assert_equal 2, IO.copy_stream(from, dst, 2, 1)
      assert_equal "12", IO.read(dst)
      assert_equal 6, from.pos
      assert_equal "6789", from.read
      assert_equal 0, IO.copy_stream(from, dst)
      assert_false from.closed?
    end
  end
end

assert("IO.copy_stream with IO objects in text mode copies the bytes as they are") do
  content = "a\r\nb\nc\x1ad\r\n"
  copy_stream_test(content) do |src, dst|
    File.open(src, "r") do |from|
      File.open(dst, "w") do |to|
        assert_equal content.bytesize, IO.copy_stream(from, to)
        assert_true to.binmode?
      end
    end
    assert_true IO.binread(dst) == IO.binread(src)
  end
end

assert("IO.copy_stream with a path whose to_io is nil") do
  copy_stream_test do |src, dst|
    from = CopyStreamPath.new(src)
    to = CopyStreamPath.new(dst)
    def from.to_io; nil; end
    def to.to_io; nil; end
    assert_equal 10, IO.copy_stream(from, to)
    assert_equal "0123456789", IO.read(dst)
  end
end

assert("IO.copy_stream with other objects") do
  from = CopyStreamPartial.new("ab", "cde")
  to = CopyStreamSink.new
  assert_equal 5, IO.copy_stream(from, to)
  assert_equal "abcde", to.string

  from = CopyStreamPartial.new("ab", "c", "d")
  to = CopyStreamSink.new
  assert_equal 3, IO.copy_stream(from, to, 3)
  assert_equal "abc", to.string
  assert_equal [3, 1], from.sizes

  from = CopyStreamRead.new("ab", "cde")
  to = CopyStreamSink.new
  assert_equal 5, IO.copy_stream(from, to)
  assert_equal "abcde", to.string

  # an empty read is the end; an empty readpartial is not
  from = CopyStreamRead.new("ab", "", "cde")
  to = CopyStreamSink.new
  assert_equal 2, IO.copy_stream(from, to)
  assert_equal "ab", to.string
  from = CopyStreamPartial.new("ab", "", "cde")
  to = CopyStreamSink.new
  assert_equal 5, IO.copy_stream(from, to)
  assert_equal "abcde", to.string

  assert_raise(ArgumentError) { IO.copy_stream(CopyStreamRead.new("ab"), to, 1, 1) }
  assert_raise(NoMethodError) { IO.copy_stream(Object.new, to) }
  assert_raise(NoMethodError) { IO.copy_stream(CopyStreamRead.new("ab"), Object.new) }
end
