module Process
  ##
  # call-seq:
  #   Process._fork  -> integer
  #
  # Creates a child process and returns its pid in the parent and 0 in the
  # child. Process.fork and Kernel#fork call this method, so a library that
  # has something to do in every child can override it and call super. It is
  # not meant to be called directly.
  def self._fork
    __fork
  end

  ##
  # call-seq:
  #   Process.fork                  -> integer or nil
  #   Process.fork { block }        -> integer
  #
  # Creates a child process. The parent gets the child's pid. Without a
  # block the child gets nil; with one, the child runs the block and
  # exits, with status 0 when it finishes, the status of a SystemExit it
  # raises, or 1 for any other exception, which is reported.
  def self.fork
    pid = _fork
    return pid if pid != 0
    return nil unless block_given?
    begin
      yield
    rescue Exception => e
      __exit_child(e)
    end
    __exit_child(nil)
  end
end
