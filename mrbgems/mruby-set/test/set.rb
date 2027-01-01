##
## Set Test
##

assert("Set.new") do
  assert_nothing_raised {
    Set.new()
    Set.new(nil)
    Set.new([])
    Set.new([1,2])
    Set.new(1..3)
  }
  assert_raise(ArgumentError) { Set.new(false) }
  assert_raise(ArgumentError) { Set.new(1) }
  assert_raise(ArgumentError) { Set.new(1,2) }

  ary = [2,4,6,4]
  set = Set.new(ary)
  ary.clear
  assert_false set.empty?
  assert_equal(3, set.size)

  ary = [1,2,3]

  s = Set.new(ary) { |o| o * 2 }
  assert_equal([2,4,6], s.sort)
end

assert("Set.[]") do
  assert_nothing_raised {
    Set[]
    Set[nil]
    Set[[]]
    Set[[1,2]]
    Set['a'..'c']
    Set[false]
    Set[1]
    Set[1,2]
  }

  ary = [2,4,6,4]
  set = Set[ary]
  ary.clear
  assert_false set.empty?
  assert_equal([[]], set.to_a)
end

assert("Set of a subclass whose initialize does not call super") do
  klass = Class.new(Set) do
    def initialize(*args)
      super unless args.empty?
    end
  end

  set = klass[1, 2]
  assert_equal(klass, set.class)
  assert_equal(Set[1, 2], set)

  set = klass.new([1, 2])
  intersection = set & Set[2, 3]
  assert_equal(klass, intersection.class)
  assert_equal(Set[2], intersection)

  xor = set ^ Set[2, 3]
  assert_equal(klass, xor.class)
  assert_equal(Set[1, 3], xor)

  nested = klass.new([Set[1], 2])
  flattened = nested.flatten
  assert_equal(klass, flattened.class)
  assert_equal(Set[1, 2], flattened)

  assert_same(nested, nested.flatten!)
  assert_equal(Set[1, 2], nested)
end

assert("Set#clone") do
  set1 = Set.new
  set2 = set1.clone

  assert_false set1.equal?(set2) # assert_not_same

  assert_equal(set1, set2)

  set1 << 'abc'

  assert_equal(Set.new, set2)
end

assert("Set#dup") do
  set1 = Set[1,2]
  set2 = set1.dup

  assert_false set1.equal?(set2) # assert_not_same

  assert_equal(set1, set2)

  set1 << 'abc'

  assert_equal(Set[1,2], set2)
end

assert("Set#initialize_copy keeps the elements of an old receiver alive") do
  # An old receiver takes young elements in one copy; without a barrier the
  # next minor GCs free them while the receiver still holds them.
  origin = [GC.generational_mode, GC.interval_ratio]
  begin
    GC.generational_mode = true
    # A minor GC every GC_STEP_SIZE allocations, in a heap with many more
    # free slots than that: a small heap runs out first, and the full GC that
    # reclaims it marks the receiver. Pages stay while any slot is live, so
    # one object kept in sixteen holds a heap grown with the GC off.
    GC.interval_ratio = 100
    GC.disable
    ballast = Array.new(8192) { |i| s = "b" * 30; s if i % 8 == 0 }
    GC.enable
    copy_young = ->(t, n) {
      s = Set.new
      n.times { |i| s << "value#{i}" * 4 }
      t.__send__(:initialize_copy, s)
    }
    target = Set.new
    GC.start
    copy_young.(target, 20)
    100_000.times { "garbage" * 4 }
    assert_equal 20, target.size
    20.times { |i| assert_include target.to_a, "value#{i}" * 4 }
    assert_equal 8192, ballast.size
  ensure
    GC.enable
    GC.generational_mode, GC.interval_ratio = origin
  end
end

assert("Set#^ keeps the elements of a result its initialize made old") do
  # Set#^ copies the receiver into a new result in one go; a subclass's
  # initialize can run GC and leave that result old, so without a barrier the
  # next minor GCs free the copied elements while the result holds them.
  origin = [GC.generational_mode, GC.interval_ratio]
  klass = Class.new(Set) do
    def initialize(*a)
      super
      h = $set_xor_hook
      $set_xor_hook = nil
      h.call if h
    end
  end
  begin
    GC.generational_mode = true
    GC.interval_ratio = 100
    GC.disable
    ballast = Array.new(8192) { |i| s = "b" * 30; s if i % 8 == 0 }
    GC.enable
    recv = klass.new
    recv << 0
    other = klass.new
    $set_xor_hook = -> {
      GC.start
      young = klass.new
      20.times { |i| young << "value#{i}" * 4 }
      recv.__send__(:initialize_copy, young)
      young.clear
    }
    result = recv ^ other
    recv.clear
    100_000.times { "garbage" * 4 }
    assert_equal 20, result.size
    20.times { |i| assert_include result.to_a, "value#{i}" * 4 }
    assert_equal 8192, ballast.size
  ensure
    $set_xor_hook = nil
    GC.enable
    GC.generational_mode, GC.interval_ratio = origin
  end
end

assert("Set#size") do
  assert_equal(0, Set[].size)
  assert_equal(1, Set[nil].size)
  assert_equal(1, Set[[]].size)
  assert_equal(1, Set[[nil]].size)
end

assert("Set#empty?") do
  assert_true Set[].empty?
  assert_false Set[1,2].empty?
end

assert("Set#clear") do
  set = Set[1,2]
  ret = set.clear

  assert_true set.equal?(ret) # assert_same
  assert_true set.empty?
end

assert("Set#replace") do
  set = Set[1,2]
  assert_same set, set.replace(set)
  assert_equal Set[1,2], set

  ret = set.replace(['a','b','c'])

  assert_true set.equal?(ret) # assert_same
  assert_equal(Set['a','b','c'], set)


  set = Set[1,2]
  ret = set.replace(Set['a','b','c'])

  assert_true set.equal?(ret) # assert_same
  assert_equal(Set['a','b','c'], set)
end

assert("Set#to_a") do
  set = Set[1,2,3,2]
  ary = set.to_a

  assert_equal([1,2,3], ary.sort)
end

assert("Set#flatten") do
  # test1
  set1 = Set[
    1,
    Set[
      5,
      Set[7,
        Set[0]
      ],
      Set[6,2],
      1
    ],
    3,
    Set[3,4]
  ]

  set2 = set1.flatten
  set3 = Set.new(0..7)

  assert_false set1.equal?(set2) # assert_not_same
  assert_equal(set3, set2)


  # test2; multiple occurrences of a set in an set
  set1 = Set[1, 2]
  set2 = Set[set1, Set[set1, 4], 3]

  assert_nothing_raised {
    set3 = set2.flatten
  }

  assert_equal(Set.new(1..4), set3)


  # test3; recursion
  set2 = Set[]
  set1 = Set[1, set2]
  set2.add(set1)

  assert_raise(ArgumentError) {
    set1.flatten
  }

  # A finite nesting depth is not recursion.
  deep = Set[0]
  32.times { deep = Set[deep] }
  assert_equal Set[0], deep.flatten

  # comparing by identity keeps #hash from walking down the sets as they are
  # built
  nest = ->(depth) {
    set = Set[0]
    depth.times { outer = Set[].compare_by_identity; outer << set; set = outer }
    set
  }
  assert_equal [0], nest.(1000).flatten.to_a

  # test4; miscellaneous
  empty = Set[]
  set = Set[Set[empty, "a"], Set[empty, "b"]]

  assert_nothing_raised {
    set.flatten
  }
end

assert("Set#flatten!") do
  # test1
  set1 = Set[
    1,
    Set[
      5,
      Set[7,
        Set[0]
      ],
      Set[6,2],
      1
    ],
    3,
    Set[3,4]
  ]

  set3 = Set.new(0..7)
  orig_set1 = set1
  set1.flatten!

  assert_true orig_set1.equal?(set1) # assert_same
  assert_equal(set3, set1)


  # test2; multiple occurrences of a set in an set
  set1 = Set[1, 2]
  set2 = Set[set1, Set[set1, 4], 3]

  assert_nothing_raised {
    set2.flatten!
  }

  assert_equal(Set.new(1..4), set2)


  # test3; recursion
  set2 = Set[]
  set1 = Set[1, set2]
  set2.add(set1)

  assert_raise(ArgumentError) {
    set1.flatten!
  }

  # test4; miscellaneous
  assert_nil(Set.new(0..31).flatten!)

  x = Set[Set[],Set[1,2]].flatten!
  y = Set[1,2]

  assert_equal(x, y)
end

assert("Set#include?") do
  set = Set[1,2,3]

  assert_true set.include?(1)
  assert_true set.include?(2)
  assert_true set.include?(3)
  assert_false set.include?(0)
  assert_false set.include?(nil)

  set = Set["1",nil,"2",nil,"0","1",false]
  assert_true set.include?(nil)
  assert_true set.include?(false)
  assert_true set.include?("1")
  assert_false set.include?(0)
  assert_false set.include?(true)
  assert_false set.include?(2)
end

assert("Set#superset?") do
  set = Set[1,2,3]

  assert_raise(ArgumentError) { set.superset?(nil) }
  assert_raise(ArgumentError) { set.superset?(2) }
  assert_raise(ArgumentError) { set.superset?([2]) }

  assert_true set.superset?(Set[])
  assert_true set.superset?(Set[1,2])
  assert_true set.superset?(Set[1,2,3])
  assert_false set.superset?(Set[1,2,3,4])
  assert_false set.superset?(Set[1,4])

  assert_true set >= Set[1,2]
  assert_true set >= Set[1,2,3]

  assert_true Set[].superset?(Set[])
end

assert("Set#proper_superset?") do
  set = Set[1,2,3]

  assert_raise(ArgumentError) { set.proper_superset?(nil) }
  assert_raise(ArgumentError) { set.proper_superset?(2) }
  assert_raise(ArgumentError) { set.proper_superset?([2]) }

  assert_true set.proper_superset?(Set[])
  assert_true set.proper_superset?(Set[1,2])
  assert_false set.proper_superset?(Set[1,2,3])
  assert_false set.proper_superset?(Set[1,2,3,4])
  assert_false set.proper_superset?(Set[1,4])

  assert_true set > Set[1,2]
  assert_false set > Set[1,2,3]

  assert_false Set[].proper_superset?(Set[])
end

assert("Set#subset?") do
  set = Set[1,2,3]

  assert_raise(ArgumentError) { set.subset?(nil) }
  assert_raise(ArgumentError) { set.subset?(2) }
  assert_raise(ArgumentError) { set.subset?([2]) }

  assert_true set.subset?(Set[1,2,3,4])
  assert_true set.subset?(Set[1,2,3])
  assert_false set.subset?(Set[1,2])
  assert_false set.subset?(Set[])

  assert_true set <= Set[1,2,3]
  assert_false set <= Set[1,2]

  assert_true Set[].subset?(Set[1])
  assert_true Set[].subset?(Set[])
end

assert("Set#proper_subset?") do
  set = Set[1,2,3]

  assert_raise(ArgumentError) { set.proper_subset?(nil) }
  assert_raise(ArgumentError) { set.proper_subset?(2) }
  assert_raise(ArgumentError) { set.proper_subset?([2]) }

  assert_true set.proper_subset?(Set[1,2,3,4])
  assert_false set.proper_subset?(Set[1,2,3])
  assert_false set.proper_subset?(Set[1,2])
  assert_false set.proper_subset?(Set[])

  assert_true set < Set[1,2,3,4]
  assert_false set < Set[1,2,3]

  assert_true Set[].proper_subset?(Set[1])
  assert_false Set[].proper_subset?(Set[])
end

assert("Set#<=>") do
  set = Set[1,2,3]

  assert_equal(-1, set <=> Set[1,2,3,4])
  assert_equal(-1, Set[2] <=> set)
  assert_equal(-1, Set[] <=> set)
  assert_equal 0, set <=> Set[3,2,1]
  assert_equal 0, Set[] <=> Set[]
  assert_equal 1, set <=> Set[1,2]
  assert_equal 1, set <=> Set[]

  assert_nil set <=> Set[1,2,4]
  assert_nil set <=> Set[1,4]
  assert_nil set <=> Set[1,2,4,5]
  assert_nil set <=> [1,2,3]

  assert_equal [Set[1], Set[1,2], set], [set, Set[1], Set[1,2]].sort
end

assert("Set#intersect?") do
  set = Set[3,4,5]

  assert_raise(ArgumentError) { set.intersect?(3) }
  assert_raise(ArgumentError) { set.intersect?(nil) }

  assert_true set.intersect?([2,4,6])
  assert_true set.intersect?(5..9)
  assert_true set.intersect?(1..)
  assert_true Set[[1,2]].intersect?({1=>2})
  assert_false set.intersect?([])
  assert_false set.intersect?([2,6])
  assert_false set.intersect?({3=>4})

  assert_true set.intersect?(set)
  assert_true set.intersect?(Set[2,4])
  assert_true set.intersect?(Set[5,6,7])
  assert_true set.intersect?(Set[1,2,6,8,4])

  assert_false(set.intersect?(Set[]))
  assert_false(set.intersect?(Set[0,2]))
  assert_false(set.intersect?(Set[0,2,6]))
  assert_false(set.intersect?(Set[0,2,6,8,10]))

  # Make sure set hasn't changed
  assert_equal(Set[3,4,5], set)
end

assert("Set#disjoint?") do
  set = Set[3,4,5]

  assert_raise(ArgumentError) { set.disjoint?(3) }
  assert_raise(ArgumentError) { set.disjoint?(nil) }

  assert_false set.disjoint?([2,4,6])
  assert_false set.disjoint?(5..9)
  assert_true set.disjoint?([])
  assert_true set.disjoint?([2,6])

  assert_true(set.disjoint?(Set[]))
  assert_true(set.disjoint?(Set[0,2]))
  assert_true(set.disjoint?(Set[0,2,6]))
  assert_true(set.disjoint?(Set[0,2,6,8,10]))

  assert_false set.disjoint?(set)
  assert_false set.disjoint?(Set[2,4])
  assert_false set.disjoint?(Set[5,6,7])
  assert_false set.disjoint?(Set[1,2,6,8,4])

  # Make sure set hasn't changed
  assert_equal(Set[3,4,5], set)
end

assert("Set#each") do
  ary = [1,3,5,7,10,20]
  set = Set.new(ary)

  ret = set.each { |o| }
  assert_true set.equal?(ret) # assert_same

  e = set.each
  assert_true e.instance_of?(Enumerator)

  assert_nothing_raised {
    set.each { |o|
      ary.delete(o) or raise "unexpected element: #{o}"
    }
    ary.empty? or raise "forgotten elements: #{ary.join(', ')}"
  }
end

assert("Set#add") do
  set = Set[1,2,3]

  ret = set.add(2)
  assert_true set.equal?(ret) # assert_same
  assert_equal(Set[1,2,3], set)

  ret = set.add(4)
  assert_true set.equal?(ret) # assert_same
  assert_equal(Set[1,2,3,4], set)
end

assert("Set#add?") do
  set = Set[1,2,3]

  ret = set.add?(2)
  assert_nil ret
  assert_equal(Set[1,2,3], set)

  ret = set.add?(4)
  assert_true set.equal?(ret) # assert_same
  assert_equal(Set[1,2,3,4], set)
end

assert("Set#delete") do
  set = Set[1,2,3]

  ret = set.delete(4)
  assert_true set.equal?(ret) # assert_same
  assert_equal(Set[1,2,3], set)

  ret = set.delete(2)
  assert_true set.equal?(ret) # assert_same
  assert_equal(Set[1,3], set)
end

assert("Set#delete?") do
  set = Set[1,2,3]

  ret = set.delete?(4)
  assert_nil ret
  assert_equal(Set[1,2,3], set)

  ret = set.delete?(1)
  assert_true set.equal?(ret) # assert_same
  assert_equal(Set[2,3], set)
end

assert("Set#delete_if") do
  set = Set.new(1..10)
  ret = set.delete_if { |i| i > 10 }
  assert_true set.equal?(ret) # assert_same
  assert_equal(Set.new(1..10), set)

  set = Set.new(1..10)
  ret = set.delete_if { |i| i % 3 == 0 }
  assert_true set.equal?(ret) # assert_same
  assert_equal(Set[1,2,4,5,7,8,10], set)
end

assert("Set#keep_if") do
  set = Set.new(1..10)
  ret = set.keep_if { |i| i <= 10 }
  assert_true set.equal?(ret) # assert_same
  assert_equal(Set.new(1..10), set)

  set = Set.new(1..10)
  ret = set.keep_if { |i| i % 3 != 0 }
  assert_true set.equal?(ret) # assert_same
  assert_equal(Set[1,2,4,5,7,8,10], set)
end

assert("Set#collect!") do
  set = Set[1,2,3,'a','b','c',-1..1,2..4]

  ret = set.collect! { |i|
    case i
    when Numeric
      i * 2
    when String
      i.upcase
    else
      nil
    end
  }

  assert_true set.equal?(ret) # assert_same
  assert_equal(Set[2,4,6,"A","B","C",nil], set)
end

assert("Set#reject!") do
  set = Set.new(1..10)

  ret = set.reject! { |i| i > 10 }
  assert_nil(ret)
  assert_equal(Set.new(1..10), set)

  ret = set.reject! { |i| i % 3 == 0 }
  assert_true set.equal?(ret) # assert_same
  assert_equal(Set[1,2,4,5,7,8,10], set)
end

# this test is not in CRuby
assert("Set#select!") do
  set = Set.new(1..10)

  ret = set.select! { |i| i <= 10 }
  assert_nil(ret)
  assert_equal(Set.new(1..10), set)

  ret = set.select! { |i| i % 3 != 0 }
  assert_true set.equal?(ret) # assert_same
  assert_equal(Set[1,2,4,5,7,8,10], set)
end

assert("Set#delete_if and others left before the end") do
  {delete_if: true, reject!: true, keep_if: false, select!: false}.each do |meth, reject|
    set = Set[1, 2, 3, 4]
    assert_equal(:left, set.__send__(meth) { |i| break :left if i == 3; (i == 1) == reject })
    assert_equal([2, 3, 4], set.to_a, meth.to_s)
    assert_raise(RuntimeError) { set.__send__(meth) { |i| raise "x" if i == 4; reject } }
    assert_equal([4], set.to_a, meth.to_s)
  end
end

assert("Set#merge") do
  set = Set[1,2,3]

  ret = set.merge([2,4,6])
  assert_true set.equal?(ret) # assert_same
  assert_equal(Set[1,2,3,4,6], set)

  ret = set.merge([7], Set[8], 9..10)
  assert_true set.equal?(ret) # assert_same
  assert_equal(Set[1,2,3,4,6,7,8,9,10], set)

  assert_true set.equal?(set.merge)
  assert_raise(ArgumentError) { set.merge([11], 12) }
end

assert("Set#merge with the set itself") do
  s = Set[3, 1, 2]
  assert_same s, s.merge(s)
  assert_equal [3, 1, 2], s.to_a
  if Object.const_defined?(:Float)
    # not equal to itself, so it is not found in the set
    s = Set[0.0/0.0, 1]
    s.merge(s)
    assert_equal 2, s.size
  end
end

assert("Set#subtract") do
  set = Set[1,2,3]
  assert_same set, set.subtract(set)
  assert_true set.empty?

  set = Set[1,2,3]
  ret = set.subtract([2,4,6])
  assert_true set.equal?(ret) # assert_same
  assert_equal(Set[1,3], set)
end

assert("Set#+") do
  set = Set[1,2,3]

  ret = set + [2,4,6]
  assert_false set.equal?(ret) # assert_not_same
  assert_equal(Set[1,2,3,4,6], ret)
  assert_equal(Set[1,2,3], set, "original set should not be modified")

  # Set + Set
  set2 = Set[3, 4, 5]
  assert_equal(Set[1, 2, 3, 4, 5], set + set2)

  # Set + empty Set
  assert_equal(set, set + Set[])

  # empty Set + Set
  assert_equal(set, Set[] + set)

  # Set + Array with no common elements
  assert_equal(Set[1, 2, 3, 4, 5], set + [4, 5])

  # Set + self
  assert_equal(set, set + set)

  # with various object types
  s1 = Set["a", "b", "c"]
  s2 = Set["c", "d", "e"]
  assert_equal(Set["a", "b", "c", "d", "e"], s1 + s2)
end

assert("Set#-") do
  set = Set[1,2,3]

  ret = set - [2,4,6]
  assert_false set.equal?(ret) # assert_not_same
  assert_equal(Set[1,3], ret)
  assert_equal(Set[1,2,3], set, "original set should not be modified")

  # Set - Set
  set2 = Set[3, 4, 5]
  assert_equal(Set[1, 2], set - set2)

  # Set - empty Set
  assert_equal(set, set - Set[])

  # empty Set - Set
  assert_equal(Set[], Set[] - set)

  # Set - Array with no common elements
  assert_equal(set, set - [4, 5])

  # Set - self
  assert_equal(Set[], set - set)

  # with various object types
  s1 = Set["a", "b", "c"]
  s2 = Set["b", "c", "d"]
  assert_equal(Set["a"], s1 - s2)
end

assert("Set#&") do
  set = Set[1,2,3,4]

  ret = set & [2,4,6]
  assert_false set.equal?(ret) # assert_not_same
  assert_equal(Set[2,4], ret)
  assert_equal(Set[1, 2, 3, 4], set, "original set should not be modified")

  # Set & Set
  set2 = Set[3, 4, 5]
  assert_equal(Set[3, 4], set & set2)

  # Set & empty Set
  assert_equal(Set[], set & Set[])

  # empty Set & Set
  assert_equal(Set[], Set[] & set)

  # Set & Array with no common elements
  assert_equal(Set[], set & [5, 6, 7])

  # Set & self
  assert_equal(set, set & set)

  # with various object types
  s1 = Set["a", "b", "c"]
  s2 = Set["b", "c", "d"]
  assert_equal(Set["b", "c"], s1 & s2)
end

assert("Set#^") do
  set = Set[1,2,3,4]

  ret = set ^ [2,4,5,5]
  assert_false set.equal?(ret) # assert_not_same
  assert_equal(Set[1,3,5], ret)
end

assert("Set#==") do
  set1 = Set[2,3,1]
  set2 = Set[1,2,3]

  assert_equal(set1, set1)
  assert_equal(set1, set2)
  assert_not_equal(Set[1], [1])

  set1 = Class.new(Set)["a", "b"]
  set2 = Set["a", "b", set1]
  set1 = set1.add(set1.clone)

  assert_equal(set2, set2.clone)
  assert_equal(set1.clone, set1)
end

assert('Set - rebuilding a table of many elements') do
  # used to overflow the arena under MRB_GC_FIXED_ARENA on 32-bit platforms
  s = Set.new
  500.times { |i| s << i }
  assert_equal 500, s.size
  assert_true s.include?(499)

  c = Class.new do
    def initialize(n); @s = "k#{n}"; end
    def hash; "#{@s}!".hash; end
  end
  a = Array.new(300) { |i| c.new(i) }
  assert_equal 300, Set.new(a).size
end

assert('Set keeps the order elements are added in') do
  [3, 10, 200, 300, 60000].each do |n|
    # neither sorted nor the order of the hash codes
    a = Array.new(n) { |i| i * 7919 % 100003 }
    s = Set.new(a)
    assert_equal a, s.to_a
    assert_equal a, s.dup.to_a

    # adding one again leaves it in its place
    s << a[0] << a[n/2]
    assert_equal a, s.to_a

    # a deleted one goes to the end when it is added again
    s.delete(a[1])
    assert_equal a - [a[1]], s.to_a if n < 1000
    s << a[1]
    assert_equal a[1], s.to_a[-1]
    assert_equal n, s.size
  end

  assert_equal "Set[3, 1, 2]", Set[3, 1, 2].inspect
  assert_equal "3-1-2", Set[3, 1, 2].join("-")
  assert_equal [3, 1, 2], Set[3, 1, 2, 1].compare_by_identity.to_a
end

assert('Set keeps the order when elements are deleted and the table is rebuilt') do
  s = Set.new
  a = []
  1000.times do |i|
    e = i * 7919 % 1009
    s << e
    a << e
    s.delete(a.delete_at(i * 31 % a.size)) if i % 3 != 0
  end
  assert_equal a, s.to_a
  assert_equal a, s.reset.to_a
  assert_equal a.select { |x| x % 2 == 0 }, s.dup.select! { |x| x % 2 == 0 }.to_a

  s.clear
  s << 9 << 1 << 5 << 3 << 7 << 2
  assert_equal [9, 1, 5, 3, 7, 2], s.to_a
end

assert('Set operations and the order of the elements') do
  a = Set[9, 2, 7, 4, 5, 1, 8]
  b = Set[8, 6, 5, 9, 3]
  assert_equal [9, 2, 7, 4, 5, 1, 8, 6, 3], (a | b).to_a
  assert_equal [2, 7, 4, 1], (a - b).to_a
  # the order of the smaller one, and of the argument when neither is
  assert_equal [8, 5, 9], (a & b).to_a
  assert_equal [8, 5, 9], (b & a).to_a
  assert_equal [2, 1], (Set[1, 2] & Set[2, 1]).to_a
  assert_equal [2, 7, 4, 1, 6, 3], (a ^ b).to_a
  assert_equal [6, 3, 2, 7, 4, 1], (b ^ a).to_a
  assert_equal [6, 3, 2, 7, 4, 1], (b ^ a.to_a).to_a
  assert_equal [[9, 7, 5, 1], [2, 4, 8]], a.classify { |x| x % 2 }.values.map(&:to_a)
  assert_equal [3, 1, 2, 5, 4], Set[3, Set[1, 2], Set[Set[5], 1], 4].flatten.to_a
end

assert("Set#classify") do
  set = Set.new(1..10)
  ret = set.classify { |i| i % 3 }

  assert_equal(3, ret.size)
  assert_equal(Hash, ret.class)
  ret.each_value { |v| assert_equal(Set, v.class) }
  assert_equal(Set[3,6,9], ret[0])
  assert_equal(Set[1,4,7,10], ret[1])
  assert_equal(Set[2,5,8], ret[2])
end

assert("Set#divide") do
  # arity is 1
  set = Set.new(1..10)
  ret = set.divide { |i| i % 3 }

  assert_equal(3, ret.size)
  n = 0
  ret.each { |s| n += s.size }
  assert_equal(set.size, n)
  assert_equal(set, ret.flatten)

  assert_equal(Set, ret.class)
  assert_true(ret.include?(Set[3,6,9]))
  assert_true(ret.include?(Set[1,4,7,10]))
  assert_true(ret.include?(Set[2,5,8]))


  # arity is 2
  set = Set[7,10,5,11,1,3,4,9,0]
  assert_raise(NotImplementedError) {
    ret = set.divide { |a, b| (a - b).abs == 1 }
  }

  # assert_equal(4, ret.size)
  # n = 0
  # ret.each { |s| n += s.size }
  # assert_equal(set.size, n)
  # assert_equal(set, ret.flatten)

  # assert_equal(Set, ret.class)
end

assert("Set#inspect") do
  set = Set[1,1,1]
  assert_equal("Set[1]", set.inspect)
end

assert("Set operations with custom objects") do
  class MySettable
    attr_reader :val
    def initialize(val)
      @val = val
    end

    def hash
      @val.hash
    end

    def eql?(other)
      other.is_a?(self.class) && self.val.eql?(other.val)
    end

    def ==(other)
      eql?(other)
    end

    def to_s
      "MySettable(#{@val})"
    end
    alias inspect to_s
  end

  obj1 = MySettable.new(1)
  obj2 = MySettable.new(2)
  obj3 = MySettable.new(3)
  obj4 = MySettable.new(4)

  set1 = Set[obj1, obj2]
  set2 = Set[obj2, obj3]

  # Test for Set#+
  set_union = set1 + set2
  assert_equal(3, set_union.size)
  assert_true(set_union.include?(obj1))
  assert_true(set_union.include?(obj2))
  assert_true(set_union.include?(obj3))

  # Test for Set#-
  set_diff = set1 - set2
  assert_equal(1, set_diff.size)
  assert_equal(obj1, set_diff.to_a[0])

  # Test for Set#&
  set_intersect = set1 & set2
  assert_equal(1, set_intersect.size)
  assert_equal(obj2, set_intersect.to_a[0])

  # Test with an array of objects
  arr = [obj2, obj4]
  set_intersect_arr = set1 & arr
  assert_equal(1, set_intersect_arr.size)
  assert_equal(obj2, set_intersect_arr.to_a[0])
end

assert("Set#hash") do
  set = Set[1, 2, 3]
  assert_kind_of(Integer, set.hash)
  hash = set.hash
  assert_equal(hash, Set[3, 1, 2].hash)
  assert_not_equal(hash, Set[1, 2, 4].hash)
  assert_not_equal(hash, Set[].hash)

  recursive = Set.new
  recursive.add(recursive)
  assert_kind_of Integer, recursive.hash
end

assert('Set reentrant mutation during #eql? is rejected, not a use-after-free') do
  # A #hash/#eql? that adds to the same Set can trigger a rehash that frees the
  # bucket array the probe is walking. The operation must raise rather than
  # dereference the freed pointers (GHSA-4jw6-mq65-g3c8).
  cls = Class.new do
    attr_accessor :target, :armed
    def hash; 42; end
    def eql?(other)
      if @armed
        @armed = false
        @target.add(:grow)   # crosses the small-table threshold -> rehash
      end
      false
    end
  end
  s = Set.new
  t = cls.new
  t.target = s
  s.add(t); s.add(1); s.add(2); s.add(3)
  t.armed = true
  assert_raise(RuntimeError) { s.include?(:probe) }
end

assert('Set takes no element whose #hash or #eql? raises') do
  cls = Class.new do
    def initialize(where); @where = where; end
    def hash; @where == :hash ? raise('hash') : 42; end
    def eql?(other); self.class === other && raise('eql?'); end
  end

  s = Set[1, 2, 3, 4, 5, 6]
  assert_raise_with_message(RuntimeError, 'hash') { s << cls.new(:hash) }
  assert_raise_with_message(RuntimeError, 'hash') { s.add?(cls.new(:hash)) }
  assert_equal Set[1, 2, 3, 4, 5, 6], s

  [2, 20].each do |n|
    s = Set.new([cls.new(:eql?), *1...n])
    assert_raise_with_message(RuntimeError, 'eql?') { s << cls.new(:eql?) }
    assert_equal n, s.size
  end
end

assert('Set keeps its elements when one raises as the table grows') do
  cls = Class.new do
    attr_writer :broken
    def hash; @broken ? raise('hash') : 42; end
  end

  elem = cls.new
  s = Set.new([elem, *1..20])
  elem.broken = true
  n = 20
  assert_raise_with_message(RuntimeError, 'hash') { s << (n += 1) while n < 100 }
  elem.broken = false
  assert_equal n, s.size
  assert_true (1...n).all? { |i| s.include?(i) }
  assert_true s.include?(elem)
end

assert('Set keeps its elements alive while the table is rebuilt') do
  cls = Class.new do
    class << self
      attr_accessor :on_eql
    end
    attr_reader :name
    def initialize(name); @name = name; end
    def hash; 1; end
    def eql?(other)
      self.class.on_eql&.call(self)
      false
    end
  end

  s = Set.new
  12.times { |i| s << cls.new(:element) }
  names = []
  others = nil
  cls.on_eql = lambda do |elem|
    names << elem.name
    if names.size == 11
      # the elements moved so far are only in the new table now
      s.clear
      GC.start
      others = Array.new(1000) { cls.new(:other) }
    end
  end
  assert_raise(RuntimeError) { s.reset }
  assert_equal [:element], names.uniq
  assert_equal 15, names.size
end

assert('Set lets a #hash leave the method it was called from') do
  cls = Class.new do
    def initialize(&block); @block = block; end
    def hash; @block.call; end
  end

  caller = Class.new do
    def self.add(set, cls)
      set << cls.new { return :left }
      :not_left
    end
  end

  s = Set[1, 2, 3, 4, 5, 6]
  assert_equal :left, caller.add(s, cls)
  assert_equal 6, s.size
end

assert('Set - adding and deleting past the small-table mode') do
  # The hash a Set is built on marks a deleted bucket rather than emptying
  # it. A set that is grown and then has members added and removed one at a
  # time keeps its live count low while spending a fresh bucket on every
  # turn. The deleted ones have to count when it is time to rebuild: once no
  # bucket is empty, the probe that stops on one has nothing to stop at.
  # Reported for mrb_gc_register/unregister, which is the same table.
  # Note this fails by not finishing rather than by answering wrongly.
  s = Set.new
  100.times { |i| s.add("seed#{i}") }
  300.times do |i|
    k = "fresh#{i}"
    s.add(k)
    s.delete(k)
  end
  assert_equal 100, s.size
  assert_true s.include?("seed0")
  assert_false s.include?("fresh0")
end

assert('Set - a window of the last elements added') do
  [5, 6, 100, 250, 400].each do |n|
    [Set.new, Set.new.compare_by_identity].each do |s|
      missing = 0
      3000.times do |i|
        s << i
        s.delete(i - n)
        missing += 1 if s.include?(i - n) || !s.include?(i) || (i >= n && !s.include?(i - n + 1))
      end
      assert_equal 0, missing
      assert_equal n, s.size
      assert_equal (3000 - n...3000).to_a, s.to_a.sort
    end
  end
end

assert('Set - #eql? that adds an element') do
  c = Class.new do
    attr_accessor :on_eql
    def hash; 1; end
    def eql?(other)
      f, self.on_eql = on_eql, nil
      f&.call
      equal?(other)
    end
  end

  # it takes the deleted bucket that was free for the outer one
  first, second, added, last = Array.new(4) { c.new }
  s = Set[*2..9, first, second]
  s.delete(first)
  second.on_eql = -> { s << added }
  s << last
  assert_true s.include?(added)
  assert_true s.include?(last)
  assert_equal 11, s.size

  # it takes the last bucket before the limit; without an empty one the
  # search for a missing element would not finish
  a = Array.new(6) { c.new }
  s = Set.new
  a.each { |x| s << x }
  a[0].on_eql = -> { s << added }
  s << last
  assert_equal 8, s.size
  assert_true s.include?(added)
  assert_true s.include?(last)
  assert_false s.include?(c.new)
end

assert('Set - #eql? that deletes elements') do
  c = Class.new do
    attr_accessor :on_eql
    def hash; 1; end
    def eql?(other)
      return false unless self.class === other
      f, self.on_eql = on_eql, nil
      f&.call
      true
    end
  end

  # a few elements, and enough of them for a table with an index
  [[2, 3], [*2..9]].each do |rest|
    # the one it is called for
    e = c.new
    s = Set[e, *rest]
    e.on_eql = -> { s.delete(e) }
    s.delete(c.new)
    assert_equal rest, s.to_a

    e = c.new
    s = Set[*rest, e]
    e.on_eql = -> { s.delete(e) }
    added = c.new
    s << added
    assert_equal [*rest, added], s.to_a

    # all of them
    e = c.new
    s = Set[*rest, e]
    e.on_eql = -> { s.clear; GC.start }
    added = c.new
    s << added
    assert_equal [added], s.to_a
    assert_true s.include?(added)

    # one before it
    e = c.new
    s = Set[*rest, e]
    e.on_eql = -> { s.delete(2) }
    s.delete(c.new)
    assert_equal rest - [2], s.to_a

    # all of them, with others taking their places
    e = c.new
    s = Set[e, *rest]
    e.on_eql = -> { s.clear; [*20..rest.size+20].each { |x| s << x } }
    assert_raise(RuntimeError) { s << c.new }
    assert_equal [*20..rest.size+20], s.to_a
  end
end

assert("Set#join joins nested arrays") do
  assert_equal("1-2-3", Set[[1, [2, 3]]].join("-"))
  assert_equal("123", Set[[1, [2, 3]]].join)
  assert_equal("123", Set[[1, [2, 3]]].join(nil))
  assert_equal("", Set[[]].join("-"))
  # more elements than a GC arena of fixed size holds; a Set has its own order
  assert_equal((1..200).to_a, Set.new((1..200).to_a).join("-").split("-").map(&:to_i).sort)
end

assert("Set#inspect and Set#join keep the string they build out of reach") do
  skip unless Object.const_defined?(:ObjectSpace)
  seen = []
  w = Class.new do
    define_method(:inspect) do
      ObjectSpace.each_object(String) { |o| seen << o }
      "w"
    end
    alias_method :to_s, :inspect
  end.new
  s = Set[w].inspect
  assert_equal "Set[w]", s
  assert_false seen.any? { |o| o.equal?(s) }
  seen.clear
  s = Set[w].join("-")
  assert_equal "w", s
  assert_false seen.any? { |o| o.equal?(s) }
end

assert("Set: instance variables") do
  c = Class.new(Set) { attr_accessor :tag }
  s = c.new([1])
  s.tag = "tag"
  d = s.dup
  GC.start
  assert_equal "tag", s.tag
  assert_equal "tag", d.tag
end

assert("Enumerable#to_set") do
  assert_equal Set[3, 1], [3, 1, 3].to_set
  assert_equal Set[2, 4, 6], (1..3).to_set { |x| x * 2 }
  assert_equal Set[[:a, 1]], {a: 1}.to_set
  assert_kind_of Set, [].to_set
end

assert("Set takes values yielded together for one element") do
  c = Class.new do
    include Enumerable
    def each
      yield 1, 2
      yield 3
      yield
      yield [4]
      self
    end
  end
  e = c.new
  all = Set[[1, 2], 3, nil, [4]]

  assert_equal all, Set.new(e)
  assert_equal all, e.to_set
  assert_equal Set[["a", 0], ["b", 1]], %w[a b].each_with_index.to_set
  assert_equal Set[["a", 0]], Set.new(["a"].each_with_index)

  assert_equal Set[[[1, 2]], [3], [nil], [[4]]], Set.new(e) { |x| [x] }
  assert_equal Set["a0", "b1"], %w[a b].each_with_index.to_set { |s, i| "#{s}#{i}" }
  assert_equal Set[[["a", 0]]], ["a"].each_with_index.to_set(&->(x) { [x] })

  assert_equal Set[9, [1, 2], 3, nil, [4]], Set[9].merge(e)
  assert_equal all, Set[9].replace(e)
  assert_equal Set[1], Set[1, 3, [1, 2]].subtract(e)
  assert_equal Set[3, [1, 2]], Set[1, 3, [1, 2]] & e
  assert_equal Set[1, [1, 2], 3, nil, [4]], Set[1] | e
  assert_equal Set[1], Set[1, 3, [1, 2]] - e
  assert_equal Set[1, nil, [4]], Set[1, 3, [1, 2]] ^ e
end

assert("Set#to_set") do
  s = Set[1, 2]
  assert_same s, s.to_set
  assert_equal Set[2, 3], s.to_set { |x| x + 1 }
  sub = Class.new(Set)
  t = sub.new([1]).to_set
  assert_equal Set, t.class
  assert_equal Set[1], t
end

assert("Set#dup of an empty Set") do
  d = Set.new.dup
  assert_equal Set[:x], d.add(:x)
  assert_equal Set[:x], Set.new.clone.add(:x)
  assert_equal Set[:x], Set.new.freeze.dup.add(:x)
  assert_equal Set[:x], Set.new.freeze + [:x]
  assert_equal Set[], Set.new.dup
end

assert("Set refuses changes once frozen") do
  s = Set[1, 2].freeze
  [-> { s.add(3) }, -> { s << 3 }, -> { s.add?(3) }, -> { s.delete(1) },
   -> { s.delete(9) }, -> { s.delete?(1) }, -> { s.clear }, -> { s.merge([3]) },
   -> { s.merge(Set[]) }, -> { s.subtract(Set[1]) }, -> { s.replace([3]) },
   -> { s.delete_if { true } }, -> { s.keep_if { false } }, -> { s.map! { _1 } },
   -> { s.instance_eval { initialize_copy(Set[3]) } }, -> { s.clone.add(3) },
   -> { Set.new.freeze.clone.add(:x) }, -> { Set[Set[1]].freeze.flatten! }].each do |change|
    assert_raise(FrozenError) { change.call }
  end
  assert_equal Set[1, 2], s
  # nothing to change: as in CRuby, no refusal
  assert_nil s.add?(1)
  assert_nil s.delete?(9)
  assert_nil s.reject! { false }
  assert_nil s.flatten!
  assert_same s, s.delete_if { false }
  assert_equal Set[1, 2, 3], s.dup.add(3)
end

assert('symbol GC keeps the symbols in a Set') do
  stress
  s = Set["gc-set-element-#{1}".to_sym]

  6000.times { |i| "gc-filler-set-element-#{i}".to_sym }
  GC.start

  assert_equal ["gc-set-element-1"], s.to_a.map(&:to_s)
end

assert("Set keeps an element it adds alive while the #hash of others runs") do
  # the table of the result is rebuilt as it grows, which calls #hash again
  k = Class.new do
    class << self; attr_accessor :source; end
    def hash
      if (s = self.class.source)
        self.class.source = nil
        s.clear
        GC.start
      end
      1
    end
  end
  [
    ->(s) { Set[s].flatten },
    ->(s) { Set.new.merge(s) },
    ->(s) { Set.new([1]) | s },
    ->(s) { Set.new(s) },
    ->(s) { Set.new ^ s }
  ].each do |make|
    source = Set.new
    5.times { source << k.new }
    k.source = source
    result = make.call(source)
    k.source = nil
    # these take the slot of an element that was freed
    fill = Array.new(1000) { "unrelated".dup }
    assert_equal [k], result.to_a.map(&:class).uniq - [Integer]
    fill.clear
  end
end

assert("Set#flatten keeps a nested set alive while an element's #hash runs") do
  k = Class.new do
    attr_accessor :outer
    def hash
      if @outer
        o = @outer
        @outer = nil
        o.clear
        GC.start
      end
      1
    end
    def eql?(o) = equal?(o)
  end
  e = k.new
  outer = Set[Set.new([e, *(1..20).map { |i| "x#{i}" }])]
  e.outer = outer
  assert_equal 21, outer.flatten.size
end

assert("Set#inspect overridden with super") do
  c = Class.new(Set) { def inspect; "<#{super}>"; end }
  assert_include c.new([1]).inspect, "[1]>"
end

assert('Set#compare_by_identity') do
  a = [1]
  b = [1]
  s = Set.new
  assert_false s.compare_by_identity?
  assert_same s, s.compare_by_identity
  assert_true s.compare_by_identity?

  s << a << b << a
  assert_equal 2, s.size
  assert_true s.include?(a)
  assert_true s.include?(b)
  assert_false s.include?([1])
  assert_nil s.add?(a)
  assert_nil s.delete?([1])
  s.delete(a)
  assert_equal 1, s.size
  assert_true s.to_a[0].equal?(b)

  # elements already there are kept
  s = Set[a, 1, :b]
  s.compare_by_identity
  assert_equal 3, s.size
  assert_true s.include?(a)
  assert_true s.include?(1)
  assert_true s.include?(:b)
  assert_false s.include?(b)
end

assert('Set#compare_by_identity with many elements') do
  keys = (0...50).map { "k".dup }
  s = Set.new.compare_by_identity
  2.times { keys.each { |k| s << k } }
  assert_equal 50, s.size
  assert_true keys.all? { |k| s.include?(k) }
  assert_false s.include?("k".dup)
  keys.each_with_index { |k, i| s.delete(k) if i % 2 == 0 }
  assert_equal 25, s.size
  s.reset
  assert_equal 25, s.size
  assert_true s.include?(keys[1])
  assert_false s.include?(keys[0])

  # a table that is already hashed is hashed anew
  arys = (0...50).map { |i| [i] }
  s = Set.new(arys).compare_by_identity
  assert_equal 50, s.size
  assert_true arys.all? { |k| s.include?(k) }
  assert_false s.include?([1])
end

assert('Set#compare_by_identity does not call #hash and #eql?') do
  c = Class.new do
    def hash; raise "hash"; end
    def eql?(other); raise "eql?"; end
  end
  objs = (0...20).map { c.new }
  s = Set.new.compare_by_identity
  objs.each { |o| s << o }
  assert_equal 20, s.size
  assert_true objs.all? { |o| s.include?(o) }
end

assert('Set#compare_by_identity on a frozen set') do
  assert_raise(FrozenError) { Set[1].freeze.compare_by_identity }
  s = Set[1].compare_by_identity.freeze
  assert_same s, s.compare_by_identity
end

assert('Set#compare_by_identity and the sets made from one') do
  a = [1]
  b = [1]
  s = Set.new.compare_by_identity
  s << a << b
  n = Set[[1]]

  assert_true s.dup.compare_by_identity?
  assert_equal 2, s.dup.size
  assert_true s.clone.compare_by_identity?
  assert_false Set.new(s).compare_by_identity?
  assert_equal 1, Set.new(s).size
  assert_true s.dup.clear.compare_by_identity?

  # the receiver decides, for a set and for another enumerable
  [n, n.to_a].each do |other|
    assert_equal [3, true], (r = s | other; [r.size, r.compare_by_identity?])
    assert_equal [0, true], (r = s & other; [r.size, r.compare_by_identity?])
    assert_equal [2, true], (r = s - other; [r.size, r.compare_by_identity?])
    assert_equal [3, true], (r = s ^ other; [r.size, r.compare_by_identity?])
  end
  assert_equal [1, false], (r = n | s; [r.size, r.compare_by_identity?])
  assert_false((n & s).compare_by_identity?)
  assert_equal [0, false], (r = n - s; [r.size, r.compare_by_identity?])
  assert_false((n ^ s).compare_by_identity?)
  assert_equal [2, true], (r = s ^ Set.new; [r.size, r.compare_by_identity?])
  assert_equal [2, true], (r = s & [a, b, a]; [r.size, r.compare_by_identity?])

  assert_true s.dup.map! { |x| x }.compare_by_identity?
  assert_equal 2, s.dup.map! { |x| x }.size
  assert_equal [2, true], (r = s.classify { 1 }[1]; [r.size, r.compare_by_identity?])

  # replace takes the comparison of a set along with its elements
  assert_false s.dup.replace(Set[1]).compare_by_identity?
  assert_equal [2, true], (r = Set[1].replace(s); [r.size, r.compare_by_identity?])
  assert_true s.dup.replace([1]).compare_by_identity?
end

assert('Set#compare_by_identity and #flatten') do
  a = [1]
  b = [1]
  s = Set.new.compare_by_identity
  s << a << Set[b]
  assert_equal [2, true], (r = s.flatten; [r.size, r.compare_by_identity?])
  s.flatten!
  assert_equal [2, true], [s.size, s.compare_by_identity?]
  assert_true s.flatten.compare_by_identity?
  assert_equal [1, false], (r = Set[Set[a].compare_by_identity, Set[b]].flatten; [r.size, r.compare_by_identity?])
end

assert('Set#compare_by_identity and comparing sets') do
  a = [1]
  b = [1]
  id = ->(*x) { Set.new.compare_by_identity.merge(x) }
  assert_true id[a] == id[a]
  assert_false id[a] == id[b]
  assert_false id[1] == Set[1]
  assert_false Set[1] == id[1]
  assert_true id[] == Set[]
  assert_true id[a] <= id[a, 1]
  assert_false id[a] <= id[b, 1]
  assert_true id[a].disjoint?(id[b])
  assert_false id[a].disjoint?(id[a, b])
end

assert('Set#compare_by_identity and a set replaced by itself') do
  s = Set.new.compare_by_identity
  s.replace(s)
  assert_true s.compare_by_identity?
end

assert('Set#compare_by_identity in the initialize of a subclass') do
  c = Class.new(Set) do
    def initialize(*)
      super
      compare_by_identity
    end
  end
  assert_equal 2, c.new.add([1]).add([1]).size

  # however it compares now, what is made from it does the same, and the
  # elements are found that way
  s = c.new.replace(Set[1, [2]])
  id = s.compare_by_identity?
  assert_equal id, (s & Set[1]).compare_by_identity?
  assert_equal id, (s & [1]).compare_by_identity?
  assert_equal id, s.classify { 1 }[1].compare_by_identity?
  s.map! { |x| x }
  assert_equal id, s.compare_by_identity?
  assert_equal !id, s.include?([2])
  s << Set[3]
  s.flatten!
  assert_equal id, s.compare_by_identity?
  assert_equal !id, s.include?([2])
  assert_true s.include?(3)
end

assert('Set#compare_by_identity called by the #hash of an element') do
  c = Class.new do
    attr_accessor :set
    def hash
      @set.compare_by_identity if @set
      1
    end
  end

  o = c.new
  s = Set[1, o]
  o.set = s
  assert_raise(RuntimeError) { s.reset }
  assert_true s.include?(o)
  assert_true s.include?(1)

  o = c.new
  inner = Set.new.compare_by_identity
  inner << o << 1 << 2 << 3 << 4 << 5
  s = Set[inner]
  o.set = s
  s.flatten!
  assert_true s.compare_by_identity?
  assert_true s.include?(o)
  assert_true s.include?(5)
end

assert("Set#first") do
  s = Set.new
  assert_nil s.first
  assert_equal [], s.first(2)
  s << false << 1
  assert_equal false, s.first
  assert_equal [false, 1], s.first(3)
  assert_raise(ArgumentError) { s.first(-1) }

  # emptied from the front, and filled again
  s = Set.new(1..100)
  a = []
  until s.empty?
    x = s.first
    a << x
    s.delete(x)
    s << x + 100 if x < 40
  end
  assert_equal (1..139).to_a, a
  assert_nil s.first
  s << 7
  assert_equal 7, s.first
  assert_equal [7], s.to_a

  # those that are not at the front go first
  s = Set.new(1..10)
  [3, 2, 5, 1].each { |i| s.delete(i) }
  assert_equal 4, s.first
  assert_equal [4, 6, 7, 8, 9, 10], s.dup.to_a
  s.clear
  assert_nil s.first

  # it goes by #each where that is another one
  c = Class.new(Set) { def each; yield :own; end }
  assert_equal :own, c.new([1]).first
  c = Class.new(Set) { def to_a = super.sort }
  assert_equal 1, c.new([3, 1, 2]).first
  s = Set.new([1])
  def s.each; yield :single; end
  assert_equal :single, s.first
end
