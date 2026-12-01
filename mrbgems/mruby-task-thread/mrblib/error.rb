# The error classes CRuby's thread API raises
class ThreadError < StandardError
end

class ClosedQueueError < StopIteration
end
