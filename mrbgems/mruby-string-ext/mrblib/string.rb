class String

  ##
  # Call the given block for each character of
  # `self`.
  def each_char(&block)
    return to_enum(:each_char) { size } unless block
    str = byteslice(0, bytesize)  # the block may change self
    pos = 0
    while char = str.__char_at(pos)
      pos += char.bytesize
      yield char
    end
    self
  end

  ##
  # call-seq:
  #    str.chars                   -> array
  #    str.chars {|char| block }   -> str
  #
  # Returns an array of characters in str when called without a block.
  # When called with a block, passes each character to the block.
  #
  #    "hello".chars                #=> ["h", "e", "l", "l", "o"]
  #    "hello".chars {|c| print c } #=> "hello"
  #
  def chars(&block)
    if block_given?
      __chars.each(&block)
      self
    else
      __chars
    end
  end

  def codepoints(&block)
    cp = __codepoints()
    if block_given?
      cp.each do|x|
        block.call(x)
      end
      self
    else
      cp
    end
  end
  alias each_codepoint codepoints

  ##
  #  call-seq:
  #    string.lines(separator = "\n", chomp: false)                ->  array of string
  #    string.lines(separator = "\n", chomp: false) {|s| block}    ->  array of string
  #
  #  Returns strings per line, split as `each_line` splits them;
  #
  #    a = "abc\ndef"
  #    a.lines                 #=> ["abc\n", "def"]
  #    a.lines(chomp: true)    #=> ["abc", "def"]
  #    "a,b".lines(",")        #=> ["a,", "b"]
  #
  #  If a block is given, it works the same as `each_line`.
  def lines(separator = "\n", chomp: false, &blk)
    if separator == "\n" && !chomp
      lines = self.__lines
    else
      lines = []
      each_line(separator, chomp: chomp) { |line| lines << line }
    end
    if blk
      lines.each do |line|
        blk.call(line)
      end
      self
    else
      lines
    end
  end

  ##
  #  call-seq:
  #     str.upto(other_str, exclusive=false) {|s| block }   -> str
  #     str.upto(other_str, exclusive=false)                -> an_enumerator
  #
  #  Iterates through successive values, starting at *str* and
  #  ending at *other_str* inclusive, passing each value in turn to
  #  the block. The `String#succ` method is used to generate
  #  each value. If optional second argument exclusive is omitted or is false,
  #  the last value will be included; otherwise it will be excluded.
  #
  #  If no block is given, an enumerator is returned instead.
  #
  #     "a8".upto("b6") {|s| print s, ' ' }
  #     for s in "a8".."b6"
  #       print s, ' '
  #     end
  #
  #  <em>produces:</em>
  #
  #     a8 a9 b0 b1 b2 b3 b4 b5 b6
  #     a8 a9 b0 b1 b2 b3 b4 b5 b6
  #
  #  If *str* and *other_str* contains only ascii numeric characters,
  #  both are recognized as decimal numbers. In addition, the width of
  #  string (e.g. leading zeros) is handled appropriately.
  #
  #     "9".upto("11").to_a   #=> ["9", "10", "11"]
  #     "25".upto("5").to_a   #=> []
  #     "07".upto("11").to_a  #=> ["07", "08", "09", "10", "11"]
  def upto(max, exclusive=false, &block)
    return to_enum(:upto, max, exclusive) unless block
    raise TypeError, "no implicit conversion of #{max.class} into String" unless String === max

    len = self.length
    maxlen = max.length
    # single character
    if len == 1 and maxlen == 1
      c = self.ord
      e = max.ord
      while c <= e
        break if exclusive and c == e
        yield c.chr(__ENCODING__)
        c += 1
      end
      return self
    end
    # both edges are all digits: succ counts them up, and no Integer is needed,
    # which could be too small for them
    if last = __upto_last_digits(max)
      return self if last.length == len and self > last
      s = self.dup
      until s == last
        succ = s.succ
        yield s
        s = succ
      end
      yield s unless exclusive
      return self
    end
    # step by succ up to max, which a shorter string reaches past others
    # that sort after it ("b" comes between "a" and "aa"); stop when the
    # string grows longer than max. The loop follows rb_str_upto_each()
    # in CRuby's string.c, used with the permission of its author
    # (Copyright (C) 1993-2007 Yukihiro Matsumoto).
    n = (self <=> max)
    return self if n > 0 || (exclusive && n == 0)
    after_max = max.succ
    bs = self
    while bs != after_max
      succ = (exclusive || bs != max) ? bs.succ : nil
      yield bs
      break if succ.nil?
      bs = succ
      break if exclusive && bs == max
      bsiz = bs.size
      break if bsiz > maxlen || bsiz == 0
    end
    self
  end

  # internal: ASCII digits and nothing else? Bytes are read, as the string may
  # not be valid UTF-8.
  def __digits?
    i = size = self.bytesize
    while i > 0
      i -= 1
      byte = self.getbyte(i)
      return false if byte < 48 or byte > 57
    end
    size > 0
  end

  # internal: the number of `max` in the width of self, which is where #upto
  # ends when both are all digits; nil when they are not
  def __upto_last_digits(max)
    return nil unless self.__digits? and max.__digits?
    size = max.length
    zeros = 0
    zeros += 1 while zeros < size - 1 and max[zeros] == "0"
    max[zeros..-1].rjust(self.length, "0")
  end

  # internal: is `str` one of the strings that #upto yields?
  def __upto_include?(max, exclusive, str)
    if last = __upto_last_digits(max)
      # the longer one is the greater, as only the width of self has zeros
      len = self.length
      size = str.length
      return false unless str.__digits? and size >= len
      return false if size > len ? str[0] == "0" : str < self
      return size < last.length if size != last.length
      return exclusive ? str < last : str <= last
    end
    upto(max, exclusive) {|s| return true if s == str }
    false
  end

  def __upto_endless(&block)
    len = self.length
    # both edges are all digits
    bi = self.to_i(10)
    if bi > 0 or bi == "0"*len
      while true
        s = bi.to_s
        s = s.rjust(len, "0") if s.length < len
        yield s
        bi += 1
      end
      return self
    end
    bs = self
    while true
      yield bs
      bs = bs.succ
    end
    self
  end

  ##
  # call-seq:
  #    str.scrub                                   -> new_str
  #    str.scrub(repl)                             -> new_str
  #    str.scrub {|bytes| block }                  -> new_str
  #
  # Returns a copy of +self+ with each maximal run of invalid UTF-8 bytes
  # replaced by +repl+ (U+FFFD if +repl+ is omitted), or by the value
  # returned from the block when one is given. The block receives the
  # invalid bytes as a String.
  #
  #    "abc\x80def".scrub          #=> "abc\u{FFFD}def"
  #    "abc\x80def".scrub("?")     #=> "abc?def"
  #    "\xE3\x81".scrub             #=> "\u{FFFD}"
  #    "\x80\x81".scrub { |b| b.bytes.map { |c| "<%02X>" % c }.join }
  #                                #=> "<80><81>"
  def scrub(repl = nil, &block)
    return __scrub(repl) unless block
    chunks = __scrub_chunks
    return chunks[0] if chunks.length == 1
    result = chunks[0].dup
    i = 1
    while i < chunks.length
      result << yield(chunks[i]).to_s
      result << chunks[i + 1] if i + 1 < chunks.length
      i += 2
    end
    result
  end

  ##
  # call-seq:
  #    str.scrub!                                  -> str
  #    str.scrub!(repl)                            -> str
  #    str.scrub! {|bytes| block }                 -> str
  #
  # Replaces the invalid UTF-8 bytes of +self+ as String#scrub does and
  # returns +self+. A string with nothing to replace is left as it is,
  # frozen or not.
  #
  #    s = "abc\x80def"
  #    s.scrub!                    #=> "abc\u{FFFD}def"
  #    s                           #=> "abc\u{FFFD}def"
  def scrub!(repl = nil, &block)
    str = scrub(repl, &block)
    replace(str) unless str == self
    self
  end
end
