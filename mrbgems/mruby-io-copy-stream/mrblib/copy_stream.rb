class IO
  #
  # call-seq:
  #   IO.copy_stream(src, dst, src_length = nil, src_offset = nil) -> integer
  #
  # Copies src to dst and returns the number of bytes copied: all of it, or
  # src_length bytes at most. Each is an IO, a path, or an object that reads
  # (readpartial or read) or writes (write) as an IO does. With src_offset
  # the copy starts there, and the position of an IO src does not change.
  # An IO dst is put into binary mode, and on Windows an IO src is too.
  #
  #   IO.copy_stream("from", "to")       #=> 10
  #   IO.copy_stream("from", "to", 3, 4) #=> 3, bytes 4 to 6
  #
  def self.copy_stream(src, dst, src_length = nil, src_offset = nil)
    length = src_length.nil? ? nil : Integer.__ensure(src_length)
    offset = src_offset.nil? ? nil : Integer.__ensure(src_offset)
    length = nil if length && length < 0
    offset = nil if offset && offset < 0
    from = to = nil
    begin
      src = __copy_stream_io(src)
      src = from = File.open(src, "rb") if __copy_stream_path?(src)
      if offset && !src.is_a?(IO)
        raise ArgumentError, "cannot specify src_offset for non-IO"
      end
      dst = __copy_stream_io(dst)
      dst = to = File.open(dst, "wb") if __copy_stream_path?(dst)
      # text mode translates newlines on Windows; elsewhere a source keeps
      # its mode, since binmode would change the encoding it reads in
      src.binmode if File::ALT_SEPARATOR && src.is_a?(IO)
      dst.binmode if dst.is_a?(IO)
      __copy_stream(src, dst, length, offset)
    ensure
      from.close if from
      to.close if to
    end
  end

  class << self
    private

    def __copy_stream_path?(obj)
      obj.is_a?(String) || (!obj.is_a?(IO) && obj.respond_to?(:to_path))
    end

    # an object with a path that is open already, as a Tempfile, is its IO
    def __copy_stream_io(obj)
      (obj.to_io if __copy_stream_path?(obj) && obj.respond_to?(:to_io)) || obj
    end

    def __copy_stream(src, dst, length, offset)
      # without pread (Windows), an offset is a seek there and back
      pread = offset && src.respond_to?(:pread)
      if offset && !pread
        pos = src.pos
        src.seek(offset)
      end
      partial = src.respond_to?(:readpartial)
      buf = ""
      copied = 0
      while length.nil? || length > 0
        size = length && length < 16384 ? length : 16384
        begin
          if pread
            str = src.pread(size, offset, buf)
            offset += str.bytesize
          elsif partial
            str = src.readpartial(size, buf)
          else
            str = src.read(size, buf)
          end
        rescue EOFError
          break
        end
        # an empty read is the end too, as CRuby has it
        break if str.nil? || (!partial && str.empty?)
        length -= str.bytesize if length
        copied += dst.write(str)
      end
      copied
    ensure
      src.seek(pos) if pos
    end
  end
end
