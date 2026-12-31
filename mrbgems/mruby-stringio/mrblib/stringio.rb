class StringIO
  include Enumerable

  READABLE  = 0x0001
  WRITABLE  = 0x0002
  READWRITE = READABLE | WRITABLE
  BINMODE   = 0x0004
  UTF8      = 0x1000
  APPEND    = 0x0040
  CREATE    = 0x0080
  TRUNC     = 0x0800
  DEFAULT_RS = "\n"

  class << self
    # Without a block, the same as new. With one, the value of the block,
    # and the StringIO is closed and lets go of its string after it.
    def open(*args, &block)
      instance = new(*args)
      return instance unless block
      begin
        block.call instance
      ensure
        instance.close unless instance.closed?
        instance.__send__(:__release)
      end
    end
  end

  attr_reader :string

  # Reads and writes str from its start; a frozen str is read only.
  def string=(str)
    raise TypeError, "no implicit conversion of #{str.class} into String" unless str.is_a?(String)
    self.pos = 0
    self.lineno = 0
    @flags = (str.frozen? ? READABLE : READWRITE) | (@flags & (BINMODE | UTF8))
    @string = str
  end

  alias_method :tell, :pos

  alias_method :__write, :write
  private :__write

  # Writes each object as a String, and answers the number of bytes.
  def write(*objs)
    n = 0
    objs.each do |obj|
      n += __write(obj)
    end
    n
  end

  def <<(obj)
    write obj
    self
  end

  def printf(format_string, *args)
    write format(format_string, *args)
    nil
  end

  def print(*strings)
    strings.each do |string|
      str = string.to_s
      write str
    end
    nil
  end

  def puts(*strings)
    if strings.length == 0
      write DEFAULT_RS
      return nil
    end

    strings.each do |string|
      __puts(string)
    end
    nil
  end

  def read_nonblock(*args)
    exception = true
    if Hash === args.last
      options = args.pop
      exception = options[:exception] if options.key?(:exception)
    end

    if args.length == 0
      raise ArgumentError, "wrong number of arguments (given 0, expected 1..2)"
    end

    str = read(*args)
    if str.nil?
      if exception
        raise EOFError, "end of file reached"
      else
        nil
      end
    end
    str
  end

  def write_nonblock(*args)
    case args.last
    when Hash, NilClass
      args.pop
    end
    write(*args)
  end

  def sysread(*args)
    str = read(*args)
    if str == nil
      raise EOFError, "end of file reached"
    end
    str
  end

  alias_method :readpartial, :sysread

  def readchar
    c = getc
    raise EOFError, 'end of file reached' if c.nil?
    c
  end

  def readbyte
    b = getbyte
    raise EOFError, 'end of file reached' if b.nil?
    b
  end

  alias_method :__gets, :gets
  private :__gets

  # As gets of the C side (a separator, a limit or both), and with chomp
  # the line comes without its separator. The options are a trailing Hash,
  # not keyword arguments, for mruby 2, which does not tell them from
  # *args.
  def gets(*args)
    __line(args, __chomp_option(args))
  end

  def readline(*args)
    line = __line(args, __chomp_option(args))
    raise EOFError, 'end of file reached' if line.nil?
    line
  end

  def readlines(*args)
    chomp = __chomp_option(args)
    __check_limit(args, "readlines")
    lines = []
    while line = __line(args, chomp)
      lines << line
    end
    lines
  end

  def each_char(&block)
    return to_enum(:each_char) unless block
    while c = getc
      block.call(c)
    end
    self
  end

  def each_byte(&block)
    return to_enum(:each_byte) unless block
    while b = getbyte
      block.call(b)
    end
    self
  end

  # Push characters back before the position, as CRuby's does: their
  # bytes replace what is before it, grow the front when they are more
  # than the position holds, and a position past the end is first filled
  # with NULs (ungetbyte does the byte work). An Integer is a character
  # code, encoded for the stream; nil and "" do nothing.
  def ungetc(str)
    raise FrozenError, "can't modify frozen String" if frozen?
    raise IOError, "not modifiable string" if string.frozen?
    raise IOError, "not opened for reading" unless (@flags & READABLE) == READABLE
    return nil if str.nil?
    str = __chr(str) if str.is_a?(Integer)
    raise TypeError, "no implicit conversion of #{str.class} into String" unless str.is_a?(String)
    ungetbyte(str)
  end

  def each(*args, &block)
    return to_enum(:each, *args) unless block
    chomp = __chomp_option(args)
    __check_limit(args, "each_line")
    while line = __line(args, chomp)
      block.call(line)
    end
    self
  end
  alias each_line each

  alias_method :__close, :close
  private :__close

  # Closing again does nothing, as in CRuby since 2.3.
  def close
    __close unless closed?
    nil
  end

  def close_read
    unless closed_read?
      @flags &= ~READABLE
      @closed_read = true
      return nil
    end
    return nil if @closed_read || closed?
    raise IOError, "closing non-duplex IO for reading"
  end

  def close_write
    unless closed_write?
      @flags &= ~WRITABLE
      @closed_write = true
      return nil
    end
    return nil if @closed_write || closed?
    raise IOError, "closing non-duplex IO for writing"
  end

  def closed_read?
    (@flags & READABLE) == 0
  end

  def closed_write?
    (@flags & WRITABLE) == 0
  end

  # The encoding of the string unless set_encoding or binmode said
  # otherwise; nil where there is no Encoding (mruby-encoding)
  def external_encoding
    enc = @external_encoding
    return enc if enc
    return nil unless Object.const_defined?(:Encoding)
    return Encoding::BINARY if (@flags & BINMODE) != 0
    return Encoding::UTF_8 if (@flags & UTF8) != 0
    @string ? @string.encoding : Encoding::UTF_8
  end

  def internal_encoding
    nil
  end

  # Takes the external encoding; nil is the default one, UTF-8. A binary
  # one is as binmode, and any other reads UTF-8.
  def set_encoding(ext, int = nil, opt = nil)
    name = ext.to_s.split(":")[0].to_s.upcase
    @flags &= ~(BINMODE | UTF8)
    @flags |= (name == "BINARY" || name == "ASCII-8BIT") ? BINMODE : UTF8
    @external_encoding = ext
    self
  end

  # Binary mode: getc reads a byte at a time, and the encoding is BINARY
  def binmode
    @flags = (@flags & ~UTF8) | BINMODE
    @external_encoding = Object.const_defined?(:Encoding) ? Encoding::BINARY : nil
    self
  end

  def fileno
    nil
  end

  private

  # The next line, as gets(*args) of the C side reads it, without its
  # separator when chomp. (mruby 2.1 appends to the Array of a call like
  # m(*args, x), so the options are not passed on that way.)
  def __line(args, chomp)
    line = __gets(*args)
    return line unless chomp && line
    sep = (args.empty? || args[0].is_a?(Integer)) ? DEFAULT_RS : args[0]
    return line if sep.nil?
    # a paragraph without an empty line after it keeps its newline
    return line if sep == "" && line[-2, 2] != "\n\n" && line[-3, 3] != "\n\r\n"
    return line.chomp(sep) unless sep == DEFAULT_RS
    # as CRuby's: a "\n" or a "\r\n" goes, a "\r" without "\n" stays
    line[-1] == "\n" ? line.chomp : line
  end

  # A limit of 0 would read nothing forever: CRuby refuses it for the
  # iterators (gets(0) alone answers "")
  def __check_limit(args, name)
    args.each do |a|
      # a Float below 1 reads as 0 too (named through Numeric: a build
      # without Float has no constant of that name)
      zero = a.is_a?(Integer) ? a == 0 : (a.is_a?(Numeric) && a > -1 && a < 1)
      raise ArgumentError, "invalid limit: 0 for #{name}" if zero
    end
  end

  # Takes the options Hash off the end of args: its chomp
  def __chomp_option(args)
    return false unless args.last.is_a?(Hash)
    args.pop[:chomp] ? true : false
  end

  # StringIO.open lets go of the string after its block
  def __release
    @string = nil
  end

  # An Array puts each of its elements, and an empty one nothing.
  def __puts(obj)
    if obj.is_a?(Array)
      obj.each do |o|
        __puts(o)
      end
      return
    end
    str = obj.to_s
    write str
    if str.length == 0 || str[str.length-1] != DEFAULT_RS
      write DEFAULT_RS
    end
  end

  public

  def tty?
    false
  end
  alias_method :isatty, :tty?

  def sync
    true
  end

  def sync=(val)
    val
  end

  def fsync
    0
  end

  def flush
    self
  end
end
