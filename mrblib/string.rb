##
# String
#
# ISO 15.2.10
class String
  # ISO 15.2.10.3
  include Comparable

  ##
  # Calls the given block for each line
  # and pass the respective line.
  #
  # In paragraph mode (an empty separator), a paragraph ends where a line
  # break ("\n" or "\r\n") follows another one, and the line breaks after
  # it are skipped, as in CRuby.
  #
  # With chomp: true, each line is passed without its separator. For the
  # separator "\n", a CR before it goes too. In paragraph mode, the two
  # line breaks that end the paragraph go.
  #
  # ISO 15.2.10.5.15
  def each_line(separator = "\n", chomp: false, &block)
    return to_enum(:each_line, separator, chomp: chomp) unless block

    if separator.nil?
      yield(self)
      return self
    end
    raise TypeError unless String === separator

    start = 0
    string = dup
    self_len = self.bytesize

    if separator.empty?
      # the end of the line break at i, or nil when there is none
      break_end = lambda do |i|
        b = string.getbyte(i)
        if b == 10 # 10 == \n
          i + 1
        elsif b == 13 && string.getbyte(i + 1) == 10 # 13 == \r
          i + 2
        end
      end
      search = 0
      while (newline = string.byteindex("\n", search))
        line_stop = break_end.call(newline + 1)
        unless line_stop
          search = newline + 1
          next
        end
        pointer = line_stop
        while (after = break_end.call(pointer))
          pointer = after
        end
        if chomp
          line_end = newline
          line_end -= 1 if start < line_end && string.getbyte(line_end - 1) == 13
          yield(string.byteslice(start, line_end - start))
        else
          yield(string.byteslice(start, line_stop - start))
        end
        start = search = pointer
      end
    else
      sep_len = separator.bytesize
      crlf = chomp && separator == "\n"
      while (pointer = string.__byteindex_unchecked(separator, start))
        line_end = pointer
        pointer += sep_len
        if chomp
          line_end -= 1 if crlf && start < line_end && string.getbyte(line_end - 1) == 13 # 13 == \r
          yield(string.byteslice(start, line_end - start))
        else
          yield(string.byteslice(start, pointer - start))
        end
        start = pointer
      end
    end
    return self if start == self_len

    yield(string.byteslice(start, self_len - start))
    self
  end

  ##
  # Replace all matches of `pattern` with `replacement`.
  # Call block (if given) for each match and replace
  # `pattern` with the value of the block. Return the
  # final value.
  #
  # ISO 15.2.10.5.18
  def gsub(*args, &block)
    return to_enum(:gsub, *args) if args.length == 1 && !block
    raise ArgumentError, "wrong number of arguments (given #{args.length}, expected 1..2)" unless (1..2).include?(args.length)

    pattern, replace = *args
    plen = pattern.bytesize
    if args.length == 2 && block
      block = nil
    end
    offset = 0
    result = []
    while found = self.__byteindex_unchecked(pattern, offset)
      result << self.byteslice(offset, found - offset)
      offset = found + plen
      result << if block
        yield(pattern).to_s
      else
        self.__sub_replace(replace, pattern, found)
      end
      if plen == 0
        # step over one character (4 bytes hold any; nil if the block shortened self)
        char = self.byteslice(offset, 4).to_s[0]
        break unless char
        result << char
        offset += char.bytesize
      end
    end
    result << self.byteslice(offset..-1) if offset < bytesize
    result.join
  end

  ##
  # Replace all matches of `pattern` with `replacement`.
  # Call block (if given) for each match and replace
  # `pattern` with the value of the block. Modify
  # `self` with the final value.
  #
  # ISO 15.2.10.5.19
  def gsub!(*args, &block)
    __check_frozen
    return to_enum(:gsub!, *args) if args.length == 1 && !block
    str = self.gsub(*args, &block)
    return nil unless self.byteindex(args[0])
    self.replace(str)
  end

#  ##
#  # Calls the given block for each match of `pattern`
#  # If no block is given return an array with all
#  # matches of `pattern`.
#  #
#  # ISO 15.2.10.5.32
#  def scan(pattern, &block)
#    # TODO: String#scan is not implemented yet
#  end

  ##
  # Replace only the first match of `pattern` with
  # `replacement`. Call block (if given) for each
  # match and replace `pattern` with the value of the
  # block. Return the final value.
  #
  # ISO 15.2.10.5.36
  def sub(*args, &block)
    unless (1..2).include?(args.length)
      raise ArgumentError, "wrong number of arguments (given #{args.length}, expected 2)"
    end

    pattern, replace = *args
    if args.length == 2 && block
      block = nil
    end
    result = []
    found = self.byteindex(pattern)
    return self.dup unless found
    result << self.byteslice(0, found)
    offset = found + pattern.bytesize
    result << if block
      yield(pattern).to_s
    else
      self.__sub_replace(replace, pattern, found)
    end
    result << self.byteslice(offset..-1) if offset < bytesize
    result.join
  end

  ##
  # Replace only the first match of `pattern` with
  # `replacement`. Call block (if given) for each
  # match and replace `pattern` with the value of the
  # block. Modify `self` with the final value.
  #
  # ISO 15.2.10.5.37
  def sub!(*args, &block)
    __check_frozen
    str = self.sub(*args, &block)
    return nil unless self.byteindex(args[0])
    self.replace(str)
  end

  ##
  # Call the given block for each byte of `self`.
  def each_byte(&block)
    return to_enum(:each_byte) { bytesize } unless block
    pos = 0
    while pos < bytesize
      yield(getbyte(pos))
      pos += 1
    end
    self
  end

  # those two methods requires Regexp that is optional in mruby
  ##
  # ISO 15.2.10.5.3
  #def =~(re)
  # re =~ self
  #end

  ##
  # ISO 15.2.10.5.27
  #def match(re, &block)
  #  re.match(self, &block)
  #end
end
