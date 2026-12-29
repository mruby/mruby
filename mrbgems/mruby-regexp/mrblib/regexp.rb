class MatchData
  # named_captures is implemented in C via md->regexp

  def names
    regexp.names
  end
end
