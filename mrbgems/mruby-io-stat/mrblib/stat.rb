class File
  class Stat
    include Comparable

    # Compares the modification times; nil for anything but a File::Stat.
    def <=>(other)
      return nil unless other.is_a?(File::Stat)
      __mtime <=> other.__mtime
    end

    def atime
      Time.at(*__atime)
    end

    def mtime
      Time.at(*__mtime)
    end

    def ctime
      Time.at(*__ctime)
    end

    # "file", "directory", "characterSpecial", "blockSpecial", "fifo",
    # "link", "socket" or "unknown"
    def ftype
      case mode & 0170000
      when 0100000 then "file"
      when 0040000 then "directory"
      when 0020000 then "characterSpecial"
      when 0060000 then "blockSpecial"
      when 0010000 then "fifo"
      when 0120000 then "link"
      when 0140000 then "socket"
      else "unknown"
      end
    end

    def file?;      mode & 0170000 == 0100000; end
    def directory?; mode & 0170000 == 0040000; end
    def chardev?;   mode & 0170000 == 0020000; end
    def blockdev?;  mode & 0170000 == 0060000; end
    def pipe?;      mode & 0170000 == 0010000; end
    def symlink?;   mode & 0170000 == 0120000; end
    def socket?;    mode & 0170000 == 0140000; end

    def setuid?; mode & 04000 != 0; end
    def setgid?; mode & 02000 != 0; end
    def sticky?; mode & 01000 != 0; end

    def zero?
      size == 0
    end

    def size?
      s = size
      s == 0 ? nil : s
    end

    # the permission bits when others may read (write), or nil
    def world_readable?
      mode & 04 != 0 ? mode & 0777 : nil
    end

    def world_writable?
      mode & 02 != 0 ? mode & 0777 : nil
    end

    # __owner is defined where the mruby-io port can tell who the process
    # is (MRB_HAL_IO_HAS_OWNER); without it these are left out
    if method_defined?(:__owner)
      def owned?
        __owner & 1 != 0
      end

      def grpowned?
        __owner & 2 != 0
      end

      # by the effective user and group: root reads and writes anything,
      # and executes what anyone may, or a directory
      def readable?
        __permitted?(0444)
      end

      def writable?
        __permitted?(0222)
      end

      def executable?
        o = __owner
        if o & 4 != 0
          return directory? || mode & 0111 != 0
        end
        __permitted?(0111, o)
      end

      private def __permitted?(bits, o = __owner)
        return true if o & 4 != 0
        if o & 1 != 0
          mode & bits & 0700 != 0
        elsif o & 2 != 0
          mode & bits & 0070 != 0
        else
          mode & bits & 0007 != 0
        end
      end
    end

    def inspect
      "#<File::Stat dev=0x#{dev.to_s(16)}, ino=#{ino}, mode=0#{mode.to_s(8)}, " \
      "nlink=#{nlink}, uid=#{uid}, gid=#{gid}, rdev=0x#{rdev.to_s(16)}, " \
      "size=#{size}, blksize=#{blksize}, blocks=#{blocks}, " \
      "atime=#{atime.inspect}, mtime=#{mtime.inspect}, ctime=#{ctime.inspect}>"
    end
  end
end
