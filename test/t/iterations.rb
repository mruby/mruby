assert('while expression', '11.5.2.3.2') do
  idx = 10
  all = []
  res = while idx > 0
    all << idx
    idx -= 1
  end

  assert_equal nil, res
  assert_equal [10,9,8,7,6,5,4,3,2,1], all
end

assert('until expression', '11.5.2.3.3') do
  idx = 10
  all = []
  res = until idx == 0
    all << idx
    idx -= 1
  end

  assert_equal nil, res
  assert_equal [10,9,8,7,6,5,4,3,2,1], all
end

assert('break expression', '11.5.2.4.3') do
  assert_equal :result do
    while true
      break :result
    end
  end

  assert_equal :result do
    until false
      break :result
    end
  end
end

assert('break from a block given in a recursive call') do
  # the block runs right under a frame of the method it was written in, but
  # that is the frame of the inner call, which break has to leave
  def self.search(n, max)
    if n == 0
      yield 1
      yield 2
      return :no_break
    end
    r = search(n - 1, max) { |x| break [:found, x] if x >= max }
    [n, r]
  end

  assert_equal [1, [:found, 1]], search(1, 1) { }
  assert_equal [1, [:found, 2]], search(1, 2) { }
  assert_equal [1, :no_break], search(1, 3) { }
end

assert('next expression', '11.5.2.4.4') do
  assert_equal [8,6,4,2,0] do
    all = []
    idx = 10
    while idx > 0
      idx -= 1
      next if (idx % 2) == 1
      all << idx
    end
    all
  end

  assert_equal [8,6,4,2,0] do
    all = []
    idx = 10
    until idx == 0
      idx -= 1
      next if (idx % 2) == 1
      all << idx
    end
    all
  end
end
