# ThreadGroup, as CRuby has it: every thread is in one group, Default
# unless added to another, and a new thread starts in its parent's. A group
# lists its live threads; an enclosed one takes no thread in and lets none
# out. (A server keeps its connection threads in a group of its own, and
# timeout.rb asks whether Default is enclosed.)
class ThreadGroup
  def initialize
    @enclosed = false
  end

  # the live threads whose group this is
  def list
    threads = Thread.list
    out = []
    i = 0
    n = threads.size
    while i < n
      th = threads[i]
      out << th if th.group.equal?(self)
      i += 1
    end
    out
  end

  # Move thread into this group, out of the one it was in
  def add(thread)
    raise ThreadError, "can't move to the enclosed thread group" if @enclosed
    from = thread.group
    if from && from.enclosed?
      raise ThreadError, "can't move from the enclosed thread group"
    end
    thread.__group = self
    self
  end

  def enclose
    @enclosed = true
    self
  end

  def enclosed?
    @enclosed
  end

  Default = new
end

class Thread
  # The group the thread is in: Default unless added to another; nil once
  # it ended
  def group
    return nil unless alive?
    @group || ThreadGroup::Default
  end

  def __group=(group)
    @group = group
  end
end
