class Thread
  ##
  # call-seq:
  #   Thread.each_caller_location(start = 1) {|loc| ... }          -> nil
  #   Thread.each_caller_location(range) {|loc| ... }              -> nil
  #   Thread.each_caller_location(start, length) {|loc| ... }      -> nil
  #
  # Yields the locations `caller_locations` answers with for the same
  # arguments, one Thread::Backtrace::Location at a time, made as it is
  # yielded: a block that finds what it looks for can break early.
  #
  #   def find_caller
  #     Thread.each_caller_location { |loc| return loc if loc.path != __FILE__ }
  #   end
  def self.each_caller_location(*args)
    raise LocalJumpError, "no block given" unless block_given?
    loc, n = Thread.__caller_location_range(*args)
    while loc
      yield loc
      n -= 1
      break if n == 0
      loc = loc.__succ
    end
    nil
  end
end
