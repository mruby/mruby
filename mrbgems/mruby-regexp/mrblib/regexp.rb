class Regexp
  def self.compile(pattern, *args)
    new(pattern, *args)
  end
end

class MatchData
  # named_captures is implemented in C via md->regexp

  def names
    regexp.names
  end
end
