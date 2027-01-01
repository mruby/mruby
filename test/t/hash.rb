##
# Hash ISO Test

class HashKey
  attr_accessor :value, :error, :callback

  self.class.alias_method :[], :new

  def initialize(value, error: nil, callback: nil)
    @value = value
    @error = error
    @callback = callback
  end

  def ==(other)
    @callback.(:==, self, other) if @callback
    return raise_error(:==) if @error == true || @error == :==
    other.kind_of?(self.class) && @value == other.value
  end

  def eql?(other)
    @callback.(:eql?, self, other) if @callback
    return raise_error(:eql?) if @error == true || @error == :eql?
    other.kind_of?(self.class) && @value.eql?(other.value)
  end

  def hash
    @callback.(:hash, self) if @callback
    return raise_error(:hash) if @error == true || @error == :hash
    @value % 3
  end

  def to_s
    "#{self.class}[#{@value}]"
  end
  alias inspect to_s

  def raise_error(name)
    raise "##{self}: #{name} error"
  end
end

class HashEntries < Array
  self.class.alias_method :[], :new

  def initialize(entries) self.replace(entries) end
  def key(index, k=get=true) get ? self[index][0] : (self[index][0] = k) end
  def value(index, v=get=true) get ? self[index][1] : (self[index][1] = v) end
  def keys; map{|k, v| k} end
  def values; map{|k, v| v} end
  def each_key(&block) each{|k, v| block.(k)} end
  def each_value(&block) each{|k, v| block.(v)} end
  def dup2; self.class[*map{|k, v| [k.dup, v.dup]}] end
  def to_s; "#{self.class}#{super}" end
  alias inspect to_s

  def hash_for(hash={}, &block)
    each{|k, v| hash[k] = v}
    block.(hash) if block
    hash
  end
end

def ar_entries
  HashEntries[
    [1, "one"],
    [HashKey[2], :two],
    [nil, :two],
    [:one, 1],
    ["&", "&amp;"],
    [HashKey[6], :six],
    [HashKey[5], :five],  # same hash code as HashKey[2]
  ]
end

def ht_entries
  ar_entries.dup.push(
    ["id", 32],
    [:date, "2020-05-02"],
    [200, "OK"],
    ["modifiers", ["left_shift", "control"]],
    [:banana, :yellow],
    ["JSON", "JavaScript Object Notation"],
    [:size, :large],
    ["key_code", "h"],
    ["h", 0x04],
    [[3, 2, 1], "three, two, one"],
    [:auto, true],
    [HashKey[12], "December"],
    [:path, "/path/to/file"],
    [:name, "Ruby"],
  )
end

def merge_entries!(entries1, entries2)
  entries2.each do |k2, v2|
    entry1 = entries1.find{|k1, _| k1.eql?(k2)}
    entry1 ? (entry1[1] = v2) : (entries1 << [k2, v2])
  end
  entries1
end

def product(*arrays, &block)
  sizes = Array.new(arrays.size+1, 1)
  (arrays.size-1).downto(0){|i| sizes[i] = arrays[i].size * sizes[i+1]}
  size = sizes[0]
  results = Array.new(size){[]}
  arrays.each_with_index do |array, arrays_i|
    results_i = -1
    (size / sizes[arrays_i]).times do
      array.each do |v|
        sizes[arrays_i+1].times{results[results_i+=1] << v}
      end
    end
  end
  results.each{block.(_1)}
end

def assert_iterator(exp, obj, meth)
  params = []
  obj.__send__(meth) {|param| params << param}
  assert_equal(exp, params)
end

def assert_nothing_crashed(&block)
  block.call rescue nil
  pass
end

assert('Hash', '15.2.13') do
  assert_equal(Class, Hash.class)
end

[[:==, '15.2.13.4.1'], [:eql?, '']].each do |meth, iso|
  assert("Hash##{meth}", iso) do
    cls = Class.new(Hash){attr_accessor :foo}
    [ar_entries, ht_entries].each do |entries|
      h1 = entries.hash_for
      h2 = entries.dup.reverse!.hash_for
      assert_operator(h1, meth, h2)
      assert_operator(h1, meth, h1)
      assert_not_operator(h1, meth, true)
      assert_operator({}, meth, Hash.new)

      h1 = entries.hash_for(cls.new(1)) {|h| h.foo = 1}
      h2 = entries.hash_for(cls.new(2)) {|h| h.foo = 2}
      assert_operator(h1, meth, h2)

      h1 = entries.hash_for
      h2 = entries.hash_for(cls.new)
      assert_operator(h1, meth, h2)

      h1 = (entries.dup << [:_k, 1]).hash_for
      h2 = (entries.dup << [:_k, 2]).hash_for
      assert_not_operator(h1, meth, h2)

      h1 = (entries.dup << [:_k1, 0]).hash_for
      h2 = (entries.dup << [:_k2, 0]).hash_for
      assert_not_operator(h1, meth, h2)

      h1 = entries.hash_for
      h2 = (entries.dup << [:_k, 2]).hash_for
      assert_not_operator(h1, meth, h2)

      k1, v1 = HashKey[-1], HashKey[-2]
      k2, v2 = HashKey[-1], HashKey[-2]
      h1 = (entries.dup << [k1, v1]).hash_for
      h2 = (entries.dup << [k2, v2]).hash_for
      product([h1, h2], [k1, k2], %i[eql? hash]) do |h, k, m|
        [k1, k2].each{_1.callback = nil}
        k.callback = ->(name, *){h.clear if name == m}
        assert_nothing_crashed{h1.__send__(meth, h2)}
      end
      product([h1, h2], [v1, v2]) do |h, v|
        [v1, v2].each{_1.callback = nil}
        v.callback = ->(name, *){h.clear if name == meth}
        assert_nothing_crashed{h1.__send__(meth, h2)}
      end

      if Object.const_defined?(:Float)
        h1 = (entries.dup << [-1, true]).hash_for
        h2 = (entries.dup << [-1.0, true]).hash_for
        assert_not_operator(h1, meth, h2)
        h1 = (entries.dup << [-1.0, true]).hash_for
        h2 = (entries.dup << [-1, true]).hash_for
        assert_not_operator(h1, meth, h2)

        h1 = (entries.dup << [:_k, 1]).hash_for
        h2 = (entries.dup << [:_k, 1.0]).hash_for
        if meth == :==
          assert_operator(h1, meth, h2)
        else
          assert_not_operator(h1, meth, h2)
        end
      end
    end
  end
end

assert('Hash#[]', '15.2.13.4.2') do
  [ar_entries, ht_entries].each do |entries|
    h = entries.hash_for
    assert_equal(entries.size, h.size)
    entries.each{|k, v| assert_equal(v, h[k])}
    assert_equal(nil, h["_not_found_"])
    assert_equal(nil, h[:_not_dound_])
    assert_equal(nil, h[-2])

    k = HashKey[-4]
    h[HashKey[-1]] = -1
    h[k] = -4
    h.delete(k)
    assert_equal(nil, h[k])

    if Object.const_defined?(:Float)
      h[-2] = 22
      assert_equal(nil, h[-2.0])
      h[-3.0] = 33
      assert_equal(nil, h[-3])
      assert_equal(33, h[-3.0])
    end

    k = HashKey[-2]
    k.callback = ->(name, *){h.clear if name == :eql?}
    assert_nothing_crashed{h[k]}
    k.callback = ->(name, *){h.clear if name == :hash}
    assert_nothing_crashed{h[k]}
  end

  # Hash#[] should call #default (#3272)
  h = {}
  def h.default(k); self[k] = 1; end
  h[:foo] += 1
  assert_equal(2, h[:foo])
end

[%w[[]= 3], %w[store 26]].each do |meth, no|
  assert("Hash##{meth}", "15.2.13.4.#{no}") do
    [{}, ht_entries.hash_for].each do |h|
      # duplicated key
      k = :_dup_key
      h.__send__(meth, k, 1)
      size = h.size
      h.__send__(meth, k, 2)
      assert_equal(size, h.size)
      assert_equal(2, h[k])

      # freeze string key
      k = "_mutable"
      h.__send__(meth, k, 1)
      h_k = h.keys[-1]
      assert_not_same(k, h_k)
      assert_predicate(h_k, :frozen?)
      assert_not_predicate(k, :frozen?)

      # a store to a key the hash already has keeps the key it holds
      size = h.size
      h.__send__(meth, k, 2)
      assert_equal(size, h.size)
      assert_same(h_k, h.keys[-1])
      assert_equal(2, h[k])

      # frozen string key
      k = "_immutable".freeze
      h.__send__(meth, k, 2)
      h_k = h.keys[-1]
      assert_same(k, h_k)
      assert_predicate(h_k, :frozen?)

      # numeric key
      if Object.const_defined?(:Float)
        h.__send__(meth, 3, :fixnum)
        h.__send__(meth, 3.0, :float)
        assert_equal(:fixnum, h[3])
        assert_equal(:float, h[3.0])
        h.__send__(meth, 4.0, :float)
        h.__send__(meth, 4, :fixnum)
        assert_equal(:fixnum, h[4])
        assert_equal(:float, h[4.0])
      end

      # other key
      k = [:_array]
      h.__send__(meth, k, :_array)
      h_k = h.keys[-1]
      assert_same(k, h_k)
      assert_not_predicate(h_k, :frozen?)
      assert_not_predicate(k, :frozen?)

      # deleted key
      k1, k2, k3 = HashKey[-1], HashKey[-4], HashKey[-7]  # same hash code
      h.__send__(meth, k1, 1)
      h.__send__(meth, k2, -4)
      h.__send__(meth, k3, 73)
      size = h.size
      h.delete(k1)
      h.delete(k2)
      h.__send__(meth, k2, 40)
      assert_equal(nil, h[k1])
      assert_equal(40, h[k2])
      assert_equal(73, h[k3])
      assert_equal(size - 1, h.size)

      # frozen
      h.freeze
      assert_raise(FrozenError){h.__send__(meth, -100, 1)}
    end

    [ar_entries.hash_for, ht_entries.hash_for].each do |h|
      k = HashKey[-2]
      k.callback = ->(name, *){h.clear if name == :eql?}
      assert_nothing_crashed{h.__send__(meth, k, 2)}
      k.callback = ->(name, *){h.clear if name == :hash}
      assert_nothing_crashed{h.__send__(meth, k, 2)}
    end
  end
end

assert('Hash#clear', '15.2.13.4.4') do
  [ar_entries, ht_entries].each do |entries|
    h = entries.hash_for
    assert_same(h, h.clear)
    assert_equal(0, h.size)
    assert_nil(h[entries.key(3)])

    h.freeze
    assert_raise(FrozenError){h.clear}
  end

  h = {}.freeze
  assert_raise(FrozenError){h.clear}
end

assert('Hash#dup') do
  cls = Class.new(Hash){attr_accessor :foo}
  [ar_entries, ht_entries].each do |entries|
    h1 = entries.hash_for(cls.new(61)){|h| h.foo = 23}.freeze
    h2 = h1.dup
    assert_not_predicate(h2, :frozen?)
    assert_equal(h1.class, h2.class)
    assert_equal(entries, h2.to_a)
    assert_equal(23, h2.foo)
    assert_equal(61, h2["_not_found_"])
    h2[-10] = 10
    assert_equal(10, h2[-10])
    assert_not_operator(h1, :key?, -10)

    h = entries.hash_for
    k = HashKey[-1]
    h[k] = 1
    k.callback = ->(*){h.clear}
    assert_nothing_crashed{h.dup}
  end
end

assert('Hash#default', '15.2.13.4.5') do
  [ar_entries, ht_entries].each do |entries|
    h = entries.hash_for(Hash.new)
    assert_equal(nil, h.default)
    assert_equal(nil, h.default(-2))

    h = entries.hash_for(Hash.new(-88))
    assert_equal(-88, h.default)
    assert_equal(-88, h.default(-2))
    assert_not_operator(h, :key?, -2)
    assert_raise(ArgumentError){h.default(-2,-2)}

    proc = ->(h, k){h[k] = k * 3}
    h = entries.hash_for(Hash.new(proc))
    assert_equal(proc, h.default(-2))

    h = entries.hash_for(Hash.new(&proc))
    assert_equal(nil, h.default)
    assert_not_operator(h, :key?, -2)
    assert_equal(-6, h.default(-2))
    assert_equal(-6, h[-2])
    h[-2] = -5
    assert_equal(-6, h.default(-2))
    assert_equal(-6, h[-2])
  end
end

assert('Hash#default=', '15.2.13.4.6') do
  [ar_entries, ht_entries].each do |entries|
    h = entries.hash_for(Hash.new)
    h.default = 3
    assert_equal(3, h[-2])
    assert_equal(entries.value(0), h[entries.key(0)])

    h.default = 4
    assert_equal(4, h[-2])

    h.default = nil
    assert_equal(nil, h[-2])

    h.default = [5]
    assert_same(h[-2], h[-3])

    h.freeze
    assert_raise(FrozenError){h.default = 3}
  end
end

assert('Hash#default_proc', '15.2.13.4.7') do
  [ar_entries, ht_entries].each do |entries|
    h = entries.hash_for({})
    assert_nil(h.default_proc)

    h = entries.hash_for(Hash.new(34))
    assert_nil(h.default_proc)

    h = entries.hash_for(Hash.new{|h, k| h[k] = k * 3})
    proc = h.default_proc
    assert_equal(Proc, proc.class)
    assert_equal(6, proc.(h, 2))
    assert_equal([2, 6], h.to_a[-1])
  end
end

assert('Hash#delete', '15.2.13.4.8') do
  yielded = false
  assert_raise(FrozenError) do
    {}.freeze.delete(:missing) { yielded = true }
  end
  assert_false yielded

  [ar_entries, ht_entries].each do |entries|
    h = entries.hash_for
    pairs = entries.dup
    [0, 2, -1].each do |i|
      k, v = pairs.delete_at(i)
      assert_equal(v, h.delete(k))
      assert_equal(nil, h[k])
      assert_equal(false, h.key?(k))
    end
    [entries.key(0), "_not_found_"].each {|k|assert_equal(nil, h.delete(k))}
    assert_equal(pairs.size, h.size)
    assert_equal(pairs, h.to_a)
    pairs.each {|k, v| assert_equal(v, h[k])}

    h = entries.hash_for
    pairs = entries.dup
    [pairs.delete_at(1), ["_not_found_", "_default"]].each do |k, v|
      assert_equal(v, h.delete(k){"_default"})
      assert_equal(nil, h[k])
      assert_equal(false, h.key?(k))
    end
    assert_equal(pairs.size, h.size)
    assert_equal(pairs, h.to_a)
    pairs.each {|k, v| assert_equal(v, h[k])}

    if Object.const_defined?(:Float)
      h = entries.dup.push([-5, 1], [-5.0, 2], [-6.0, 3], [-6, 4]).hash_for
      assert_equal(1, h.delete(-5))
      assert_equal(3, h.delete(-6.0))
    end

    # nil value with block
    h = entries.hash_for
    k = "_nil"
    h[k] = nil
    assert_equal(nil, h.delete(k){"blk"})
    assert_equal(false, h.key?(k))

    k = HashKey[-31, callback: ->(*){h.clear}]
    assert_nothing_crashed{h.delete(k)}
  end

  assert_raise(ArgumentError){{}.delete}
  assert_raise(ArgumentError){{}.delete(1,2)}

  h = {}.freeze
  assert_raise(FrozenError){h.delete(1)}
end

[%w[each 9], %w[each_key 10], %w[each_value 11]].each do |meth, no|
  assert("Hash##{meth}", "15.2.13.4.#{no}") do
    [ar_entries, ht_entries].each do |entries|
      exp = []
      entries.__send__(meth){|param| exp << param}
      assert_iterator(exp, entries.hash_for, meth)

      h = entries.hash_for
      entries.shift
      h.shift
      entry = entries.delete_at(1)
      h.delete(entry[0])
      h.delete(entries.delete_at(-4)[0])
      entries << entry
      h.store(*entry)
      exp = []
      entries.__send__(meth){|param| exp << param}
      assert_iterator(exp, h, meth)
    end

    assert_iterator([], {}, meth)
  end
end

assert('Hash#empty?', '15.2.13.4.12') do
  [ar_entries, ht_entries].each do |entries|
    assert_not_predicate entries.hash_for, :empty?

    h = entries.hash_for
    h.shift
    h.delete(entries.key(-1))
    assert_not_predicate h, :empty?

    h = entries.hash_for
    entries.size.times{h.shift}
    assert_predicate(h, :empty?)

    h = entries.hash_for
    entries.each {|k, v| h.delete(k)}
    assert_predicate(h, :empty?)
  end

  assert_predicate(Hash.new, :empty?)
  assert_predicate(Hash.new(1), :empty?)
  assert_predicate(Hash.new{|h, k| h[k] = 2}, :empty?)
end

[%w[has_key? 13], %w[include? 15], %w[key? 18], %w[member? 21]].each do |meth,no|
  assert("Hash##{meth}", "15.2.13.4.#{no}") do
    [ar_entries, ht_entries].each do |entries|
      pairs = entries.dup.push([HashKey[-3], 3], [nil, "NIL"])
      h = pairs.hash_for
      pairs.each{|k, v| assert_operator(h, meth, k)}
      assert_not_operator(h, meth, HashKey[-6])
      assert_not_operator(h, meth, 3)

      if Object.const_defined?(:Float)
        hh = entries.push([-7, :i], [-8.0, :f]).hash_for
        assert_not_operator(hh, meth, -7.0)
        assert_not_operator(hh, meth, -8)
        assert_operator(hh, meth, -8.0)
      end

      h.shift
      assert_not_operator(h, meth, pairs.key(0))

      h.delete(pairs.key(3))
      assert_not_operator(h, meth, pairs.key(3))

      k = HashKey[-31, callback: ->(*){h.clear}]
      assert_nothing_crashed{h.__send__(meth, k)}
    end
  end

  h = Hash.new{|h, k| h[1] = 1}
  assert_not_operator(h, meth, 1)
end

[%w[has_value? 14], %w[value? 24]].each do |meth, no|
  assert("Hash##{meth}", "15.2.13.4.#{no}") do
    [ar_entries, ht_entries].each do |entries|
      entries.push([HashKey[-5], -8], ["NIL", nil])
      h = entries.hash_for
      entries.each{|k, v| assert_operator(h, meth, v)}
      assert_operator(h, meth, -8.0) if Object.const_defined?(:Float)
      assert_not_operator(h, meth, "-8")

      h.shift
      assert_not_operator(h, meth, entries.value(0))

      h.delete(entries.key(3))
      assert_not_operator(h, meth, entries.value(3))

      v = HashKey[-31, callback: ->(*){h.clear}]
      assert_nothing_crashed{h.__send__(meth, v)}
    end
  end

  h = Hash.new{|h, k| h[1] = 1}
  assert_not_operator(h, meth, 1)
end

assert('Hash#initialize', '15.2.13.4.16') do
  h = Hash.new
  assert_equal(Hash, h.class)
  assert_not_operator(h, :key?, 1)
  assert_equal(nil, h[1])

  h = Hash.new([8])
  assert_not_operator(h, :key?, 1)
  assert_equal([8], h[1])
  assert_same(h[1], h[2])

  k = "key"
  h = Hash.new{|hash, key| [hash, key]}
  assert_not_operator(h, :key?, k)
  assert_equal([h, k], h[k])
  assert_same(h, h[k][0])
  assert_same(k, h[k][1])

  assert_raise(ArgumentError){Hash.new(1,2)}
  assert_raise(ArgumentError){Hash.new(1){}}
end

[%w[keys 19], %w[values 28]].each do |meth, no|
  assert("Hash##{meth}", "15.2.13.4.#{no}") do
    [ar_entries, ht_entries].each do |entries|
      h = entries.hash_for
      assert_equal(entries.__send__(meth), h.__send__(meth))

      h.shift
      entries.shift
      h.delete(entries.delete_at(3)[0])
      assert_equal(entries.__send__(meth), h.__send__(meth))
    end

    assert_equal([], {}.__send__(meth))
  end
end

[%w[length 20], %w[size 25]].each do |meth, no|
  assert("Hash##{meth}", "15.2.13.4.#{no}") do
    [ar_entries, ht_entries].each do |entries|
      h = entries.hash_for
      assert_equal(entries.size, h.__send__(meth))

      h.shift
      entries.shift
      h.delete(entries.delete_at(3)[0])
      assert_equal(entries.size, h.__send__(meth))
    end

    assert_equal(0, Hash.new.__send__(meth))
  end
end

assert('Hash#merge', '15.2.13.4.22') do
  cls = Class.new(Hash){attr_accessor :foo}
  ar_pairs = HashEntries[
    ["id", 32],
    [nil, :two],
    ["&", "&amp;"],
    [:same_key, :AR],
    [HashKey[2], 20],
  ]
  ht_pairs = HashEntries[
    *(1..20).map{[_1, _1.to_s]},
    [:same_key, :HT],
    [:age, 32],
    [HashKey[5], 500],
  ]

  [[ar_pairs, ht_pairs], [ht_pairs, ar_pairs]].each do |entries1, entries2|
    h1 = entries1.hash_for(cls.new(:dv1)){|h| h.foo = :iv1}.freeze
    h2 = entries2.hash_for(Hash.new(:dv2)).freeze
    h3 = h1.merge(h2)
    assert_equal(entries1, h1.to_a)
    assert_equal(merge_entries!(entries1.dup2, entries2), h3.to_a)
    assert_equal(cls, h3.class)
    assert_equal(:dv1, h3.default)
    assert_equal(:iv1, h3.foo)

    h3 = {}.merge(entries2.hash_for(cls.new))
    assert_equal(merge_entries!([], entries2), h3.to_a)
    assert_equal(Hash, h3.class)

    h3 = entries1.hash_for.merge({})
    assert_equal(merge_entries!(entries1.dup2, []), h3.to_a)

    h1 = entries1.hash_for
    h2 = entries2.hash_for
    h3 = h1.merge(h2){|k, v1, v2| [k, v1, v2]}
    exp = merge_entries!(entries1.dup2, entries2)
    exp.find{|k, _| k == :same_key}[1] = [
      :same_key,
      entries1.find{|k, _| k == :same_key}[1],
      entries2.find{|k, _| k == :same_key}[1],
    ]
    assert_equal(exp, h3.to_a)

    assert_raise(TypeError){entries1.hash_for.merge("str")}

    k2 = HashKey[-2]
    entries2 << [k2, 234]
    h1, h2 = entries1.hash_for, entries2.hash_for
    k2.callback = ->(name, *){h1.clear if name == :eql?}
    assert_nothing_crashed{h1.merge(h2)}
    h1, h2 = entries1.hash_for, entries2.hash_for
    k2.callback = ->(name, *){h2.clear if name == :eql?}
    assert_nothing_crashed{h1.merge(h2)}
    h1, h2 = entries1.hash_for, entries2.hash_for
    k2.callback = ->(name, *){h1.clear if name == :hash}
    assert_nothing_crashed{h1.merge(h2)}
    h1, h2 = entries1.hash_for, entries2.hash_for
    k2.callback = ->(name, *){h2.clear if name == :hash}
    assert_nothing_crashed{h1.merge(h2)}

    # single arguments
    assert_equal({a:1,b:2}, {a:1}.merge({b:2}))
    # multiple arguments
    assert_equal({a:1,b:2,c:3}, {a:1}.merge({b:2},{c:3}))
    # no arguments
    h = {a:1}
    assert_equal({a:1}, h.merge)
    assert_not_same(h, h.merge)
  end
end

assert('Hash#merge with a block and several hashes') do
  # the block sees the value merged so far, not only the receiver's
  assert_equal({a: 6}, {a: 1}.merge({a: 2}, {a: 3}) {|k, v1, v2| v1 + v2})
  assert_equal({a: 1, b: 5}, {a: 1}.merge({b: 2}, {b: 3}) {|k, v1, v2| v1 + v2})
  h = {foo: 0, bar: 1, baz: 2}
  assert_equal({foo: 0, bar: 5, baz: 2, bat: 9, bam: 5},
               h.merge({bat: 3, bar: 4}, {bam: 5, bat: 6}) {|k, v1, v2| v1 + v2})
  assert_equal({foo: 0, bar: 1, baz: 2}, h)
end

assert("Hash#replace", "15.2.13.4.23") do
  cls = Class.new(Hash){attr_accessor :foo}
  e = [ar_entries, ht_entries]
  [e, e.reverse].each do |entries1, entries2|
    h1 = entries1.hash_for
    assert_same(h1, h1.replace(h1))
    assert_equal(entries1, h1.to_a)

    h1 = {}
    assert_same(h1, h1.replace(entries2.hash_for))
    assert_equal(entries2, h1.to_a)

    h1 = entries1.hash_for
    assert_same(h1, h1.replace({}))
    assert_predicate(h1, :empty?)

    pairs2 = entries2.dup
    h2 = pairs2.hash_for
    pairs2.shift
    h2.shift
    h2.delete(pairs2.delete_at(2)[0])
    h2.delete(pairs2.delete_at(4)[0])
    h1 = entries1.hash_for
    assert_same(h1, h1.replace(h2))
    assert_equal(pairs2, h1.to_a)

    h1 = entries1.hash_for(Hash.new(10))
    h2 = entries2.hash_for(Hash.new(20))
    assert_same(h1, h1.replace(h2))
    assert_equal(entries2, h1.to_a)
    assert_equal(20, h1.default)

    h1 = entries1.hash_for(Hash.new{_2})
    h2 = entries2.hash_for(Hash.new{_2.to_s})
    assert_same(h1, h1.replace(h2))
    assert_equal(entries2, h1.to_a)
    assert_equal("-11", h1[-11])

    h1 = entries1.hash_for(Hash.new(10))
    h2 = entries2.hash_for(Hash.new{_2.to_s})
    assert_same(h1, h1.replace(h2))
    assert_equal(entries2, h1.to_a)
    assert_equal("-11", h1[-11])

    h1 = entries1.hash_for(Hash.new{_2})
    h2 = entries2.hash_for(Hash.new(20))
    assert_same(h1, h1.replace(h2))
    assert_equal(entries2, h1.to_a)
    assert_equal(20, h1[-1])

    h1 = entries1.hash_for(cls.new(10)){|h| h.foo = 41}
    h2 = entries2.hash_for(cls.new(20)){|h| h.foo = 42}.freeze
    assert_same(h1, h1.replace(h2))
    assert_equal(entries2, h1.to_a)
    assert_equal(20, h1.default)
    assert_equal(41, h1.foo)

    h1 = entries1.hash_for
    h2 = entries2.hash_for(cls.new)
    assert_same(h1, h1.replace(h2))
    assert_equal(entries2, h1.to_a)

    assert_raise(TypeError){entries1.hash_for.replace([])}

    k2 = HashKey[-2]
    pairs2 = entries2.dup
    pairs2 << [k2, 23]
    h1 = entries1.hash_for
    h2 = pairs2.hash_for
    k2.callback = ->(*){h1.clear; h2.clear}
    assert_nothing_crashed{h1.replace(h2)}

    assert_raise(FrozenError){h1.freeze.replace(h1)}
    assert_raise(FrozenError){{}.freeze.replace({})}
  end
end

assert('Hash#replace keeps the entries of an old receiver alive') do
  # An old receiver takes young entries in one copy; without a barrier the
  # next minor GCs free them while the receiver still holds them.
  origin = GC.generational_mode
  begin
    GC.generational_mode = true
    young = ->(n) { s = {}; n.times { |i| s["key#{i}"] = "value#{i}" * 4 }; s }
    [4, 20].each do |n| # the entry array alone, and with a hash table
      target = {}
      GC.start
      target.replace(young.(n))
      100_000.times { "garbage" * 4 }
      assert_equal n, target.size
      target.each { |k, v| assert_equal "value#{k[3..]}" * 4, v }
    end
  ensure
    GC.generational_mode = origin
  end
end

assert('Hash#shift', '15.2.13.4.24') do
  [ar_entries, ht_entries].each do |entries|
    pairs = entries.dup
    h = pairs.hash_for
    h.delete(pairs.delete_at(0)[0])
    h.delete(pairs.delete_at(3)[0])
    until pairs.empty?
      exp = pairs.shift
      act = h.shift
      assert_equal(Array, act.class)
      assert_equal(exp, act)
      assert_equal(exp.size, act.size)
      assert_not_operator(h, :key?, exp[0])
    end

    assert_equal(nil, h.shift)
    assert_equal(0, h.size)

    h.default = -456
    assert_equal(nil, h.shift)
    assert_equal(0, h.size)

    h.freeze
    assert_raise(FrozenError){h.shift}
  end

  h = Hash.new{|h, k| [h, k]}
  assert_equal(0, h.size)
  assert_equal(nil, h.shift)
end

assert('Hash#shift among other changes of the entries') do
  # the model is an Array of pairs in the order of insertion
  h = {}
  pairs = []
  check = ->{
    exp = pairs.shift
    assert_equal(exp, h.shift)
    assert_equal(pairs.size, h.size)
  }
  add = ->(keys){keys.each{|k| h[k] = -k; pairs << [k, -k]}}
  del = ->(keys){keys.each{|k| h.delete(k); pairs = pairs.reject{|pk, _| pk == k}}}

  add.(1..100)
  30.times{check.()}
  # behind the first entry, and the first entry itself
  del.(35..40)
  del.([31])
  10.times{check.()}
  # a copy goes on from the same place
  copy = h.dup
  assert_equal(pairs[0], copy.shift)
  assert_equal(pairs[1..-1], copy.to_a)
  # enough new entries to move the others to the front
  add.(101..400)
  20.times{check.()}
  h.rehash
  20.times{check.()}
  del.([pairs[0][0]])
  check.()
  # empty it, and use it again
  check.() until pairs.empty?
  assert_nil(h.shift)
  add.(1..50)
  check.() until pairs.empty?
  assert_equal({}, h)
end

# Not ISO specified

%i[reject select].each do |meth|
  assert("Hash##{meth}") do
    cls = Class.new(Hash){attr_accessor :foo}
    [ar_entries, ht_entries].each do |entries|
      params = nil
      filter = Proc.new do |k, v|
        params << [k, v]
        String === k
      end

      h = entries.hash_for(cls.new(1))
      params = []
      ret = h.__send__(meth, &filter)
      assert_equal(entries, params)
      assert_equal(entries, h.to_a)
      assert_equal(1, h.default)
      assert_equal(entries.__send__(meth, &filter), ret.to_a)
      assert_equal(Hash, ret.class)
      assert_equal(nil, ret.default)

      params = []
      assert_predicate({}.__send__(meth, &filter), :empty?)
      assert_predicate(params, :empty?)
    end
  end
end

%i[reject! select!].each do |meth|
  assert("Hash##{meth}") do
    [ar_entries, ht_entries].each do |entries|
      params = nil
      filter = Proc.new do |k, v|
        params << [k, v]
        String === k
      end

      pairs = entries.dup << ["_str", 5]
      h = pairs.hash_for(Hash.new(1))
      params = []
      ret = h.__send__(meth, &filter)
      assert_same(h, ret)
      assert_equal(pairs, params)
      assert_equal(pairs.__send__(meth.to_s[0..-2], &filter), h.to_a)
      assert_equal(1, h.default)

      h = pairs.hash_for
      ret = h.__send__(meth){meth == :select!}
      assert_nil(ret)
      assert_equal(pairs, h.to_a)

      assert_raise(FrozenError){h.freeze.__send__(meth, &filter)}
      # A block that leaves every pair where it is never reaches the delete
      # that carries the frozen check.
      assert_raise(FrozenError){h.freeze.__send__(meth){meth == :select!}}
    end

    h = {}
    assert_nil(h.__send__(meth){})
    assert_predicate(h, :empty?)
    assert_raise(FrozenError){{}.freeze.__send__(meth){}}
  end

  assert("Hash##{meth} left before the end") do
    reject = meth == :reject!
    h = {a: 1, b: 2, c: 3, d: 4}
    assert_equal(:left, h.__send__(meth) {|k, v| break :left if v == 3; (v == 1) == reject })
    assert_equal({b: 2, c: 3, d: 4}, h)
    assert_raise(RuntimeError) { h.__send__(meth) {|k, v| raise "x" if v == 4; reject } }
    assert_equal({d: 4}, h)
  end
end

%i[inspect to_s].each do |meth|
  assert("Hash##{meth}") do
    assert_equal('{}', Hash.new.__send__(meth))

    h1 = {s: 0, a: [1,2], 37 => :b, d: "del", "c" => nil}
    h1.shift
    h1.delete(:d)
    s1 = 'a: [1, 2], 37 => :b, "c" => nil'
    h2 = Hash.new(100)

    (1..14).each{h2[_1] = _1 * 2}
    h2 = {**h2, **h1}
    s2 = "1 => 2, 2 => 4, 3 => 6, 4 => 8, 5 => 10, 6 => 12, 7 => 14, 8 => 16, " \
         "9 => 18, 10 => 20, 11 => 22, 12 => 24, 13 => 26, 14 => 28, #{s1}"

    [[h1, s1], [h2, s2]].each do |h, s|
      assert_equal("{#{s}}", h.__send__(meth))

      hh = {}
      hh[:recur] = hh
      h.each{|k, v| hh[k] = v}
      assert_equal("{recur: {...}, #{s}}", hh.__send__(meth))

      hh = h.dup
      hh[hh] = :recur
      assert_equal("{#{s}, {...} => :recur}", hh.__send__(meth))
    end
  end
end

assert('Hash#inspect with symbol keys that need quotes') do
  %i[a A _a a1 a? A? a! if nil].each do |key|
    assert_equal("{#{key}: 1}", {key => 1}.inspect)
  end

  ["", "a b", "a-b", "9", "a=", "a?=", "?", "+", "!", "==", "[]", "@a", "@@a", "$a"].each do |name|
    assert_equal("{\"#{name}\": 1}", {name.to_sym => 1}.inspect)
  end

  assert_equal('{"a\nb": 1, "a\"b": 2, "a\x00b": 3}', {"a\nb": 1, "a\"b": 2, "a\0b": 3}.inspect)
  assert_equal("{\u3042: 1}", {"\u3042": 1}.inspect)
end

assert('Hash#rehash') do
  cls = Class.new(Hash){attr_accessor :foo}
  [ar_entries, ht_entries].each do |entries|
    k1, k2, k3 = HashKey[-1], HashKey[-2], HashKey[-3]
    pairs = entries.dup.push(
      [-4, -40],
      [HashKey[-11], -5],
      [:_del, "_del"],
      [k1, :_k1],
      ["_a", "_b"],
      [k2, :_k2],
      ["_c", "_d"],
      [HashKey[-22], -21],
      [k3, :_k3],
    )
    h = pairs.hash_for(cls.new(:defvar)){|h| h.foo = "f"}
    k1.value, k2.value, k3.value = -11, -11, -22
    pairs1 = pairs.dup
    pairs1.delete([:_del, h.delete(:_del)])
    exp_pairs1 = pairs1.hash_for.to_a
    assert_same(h, h.rehash)
    assert_equal(exp_pairs1, h.to_a)
    assert_equal(exp_pairs1.size, h.size)
    assert_equal(:defvar, h.default)
    assert_equal("f", h.foo)
    exp_pairs1.each {|k, v| assert_equal(v, h[k])}

    # If an error occurs during rehash, at least the entry list is not broken.
    k1.value, k2.value, k3.value = -1, -2, -3
    h = pairs.hash_for
    k1.value = -11
    pairs2 = pairs.dup
    pairs2.delete([:_del, h.delete(:_del)])
    exp_pairs2 = pairs2.hash_for.to_a
    k2.error = :eql?
    assert_raise{h.rehash}
    act_pairs2 = h.to_a
    unless pairs2 == act_pairs2 && pairs2.size == h.size
      assert_equal(exp_pairs2, act_pairs2)
      assert_equal(exp_pairs2.size, h.size)
    end

    k1.value = -1
    k2.error = false
    h = pairs.hash_for
    k1.callback = ->(name, *){h.clear if name == :eql?}
    assert_nothing_crashed{h.rehash}
    k1.callback = ->(name, *){h.clear if name == :hash}
    assert_nothing_crashed{h.rehash}
  end

  h = {}
  assert_same(h, h.rehash)
  assert_predicate(h, :empty?)

  h = {}
  (1..17).each{h[_1] = _1 * 2}
  (2..16).each{h.delete(_1)}
  assert_same(h, h.rehash)
  assert_equal([[1, 2], [17, 34]], h.to_a)
  assert_equal(2, h.size)
  [1, 17].each{assert_equal(_1 * 2, h[_1])}
end

assert('Hash#rehash that raises leaves every key findable') do
  # A hash table is reindexed in place, so the entries a raising rehash had not
  # reached were left out of the index (#7862, #7864). A key Ruby adds from
  # #eql? meanwhile is refused.
  key = Class.new do
    attr_accessor :mode
    def initialize(h) @h, @mode = h, nil end
    def eql?(o)
      if @mode == :raise
        @mode = nil
        begin
          @h[:added] = 0
        rescue RuntimeError
          raise "eql"
        end
      end
      equal?(o)
    end
    def hash
      case @mode
      when :hash then raise "hash"
      when :grow then @h[Object.new] = 0
      end
      1
    end
  end

  h = {}
  300.times { |i| h[i] = i }
  k1, k2 = key.new(h), key.new(h)
  h[k1] = 1; h[k2] = 2
  k1.mode = :raise
  assert_raise_with_message(RuntimeError, "eql") { h.rehash }
  assert_equal 302, h.size
  assert_equal h.size, h.keys.size
  h.keys.each { |x| assert_true(h.key?(x)) }
  assert_equal [0, 1, 2], [h[0], h[k1], h[k2]]
  300.times { |i| h[i] = i }
  assert_equal 302, h.size

  # a key whose hash raises again while the index is rebuilt is no longer
  # found, but the table holding it stays sound
  k1.mode = :hash
  assert_raise(RuntimeError) { h.rehash }
  assert_equal h.size, h.keys.size
  h.keys.each { |x| assert_true(h.key?(x)) unless x.equal?(k1) }
  300.times { |i| h[i] = i }
  assert_equal 302, h.size

  # nor when its hash adds keys every time it is asked: the rebuild stops
  # asking then, and only the keys hashed without Ruby are found
  h = {}
  300.times { |i| h[i] = i }
  k = key.new(h)
  h[k] = 1
  k.mode = :grow
  h.rehash rescue nil
  k.mode = nil
  assert_equal h.size, h.keys.size
  300.times { |i| assert_equal i, h[i] }
  300.times { |i| h[i] = i }
  assert_equal h.size, h.keys.size
end

assert('Hash iteration with entries deleted ahead of the cursor') do
  # Regression for GHSA-jfmr-44fc-gfhg: a block that deletes not-yet-visited
  # entries during iteration must not let the entry scan run past the end of
  # the entry array (heap out-of-bounds read / type confusion).
  h = {}
  20.times { |i| h[i] = i * 10 }
  visited = 0
  h.each do |k, v|
    visited += 1
    # On the first call, delete every entry except the current one.
    h.keys.each { |kk| h.delete(kk) unless kk == k } if visited == 1
  end
  assert_true(visited >= 1)   # must have run without crashing
  assert_equal(1, h.size)     # only the first-visited entry remains

  # Deleting the current entry on every step (delete_if-style) stays correct.
  g = {}
  20.times { |i| g[i] = i }
  g.each { |k, v| g.delete(k) }
  assert_predicate(g, :empty?)
end

assert('Hash lookup with entries deleted by an eql? callback') do
  # Regression for GHSA-2778-fvwg-5m8w: a delete touches the count and the
  # slot's key and nothing else, so it reallocates nothing and the reentry
  # guard, which watched the capacity and the pointers, did not see it. A
  # lookup that had already read the count then walked past the end of the
  # entry array and handed what it found there to eql? as a key. Each entry
  # below has to answer with the exception, never by reading out of bounds.
  evil = Class.new do
    def initialize(h, keys) @h, @keys = h, keys end
    def eql?(other) @keys.each { |k| @h.delete(k) }; false end
    def hash; 0 end
  end
  ar = lambda { {"k0" => 0, "k1" => 1, "k2" => 2, "k3" => 3, "k4" => 4} }
  ar_keys = ["k1", "k2", "k3", "k4"]

  # Hash#[], and the two that reach the same scan through it.
  h = ar.call
  assert_raise(RuntimeError) { h[evil.new(h, ar_keys)] }
  h3 = ar.call
  assert_raise(RuntimeError) { h3.key?(evil.new(h3, ar_keys)) }

  # A store reads the array the same way before it writes.
  h4 = ar.call
  assert_raise(RuntimeError) { h4[evil.new(h4, ar_keys)] = 9 }

  # An HT-form hash reaches it too.
  t = {}
  20.times { |i| t["h#{i}"] = i }
  assert_raise(RuntimeError) { t[evil.new(t, (1...20).map { |i| "h#{i}" })] }

  # A delete and an add together leave the count where it was, which is what
  # the guard reads, so the bound on the entry array is what has to answer for
  # this one. Whether the add also moves the array, and so is seen by the
  # guard after all, is up to the allocator, so the lookup is asked only to
  # finish: either it raises or it answers, never reads past the end.
  swapper = Class.new do
    def initialize(h) @h = h end
    def eql?(other) @h.delete("k1"); @h["zz"] = 99; false end
    def hash; 0 end
  end
  m = ar.call
  begin
    assert_nil(m[swapper.new(m)])
  rescue RuntimeError
    # the guard saw the array move; either way nothing was read out of bounds
  end
  assert_true(m.size >= 4)

  # A hash nothing touched during the lookup still answers.
  q = {"a" => 1, "b" => 2}
  assert_equal(1, q["a"])
  assert_equal(2, q.size)
  assert_equal(2, q.rehash.size)
end

assert('Hash lookup with the matched entry vacated by an eql? callback') do
  # A companion to the case above, with the callback returning true. It deletes
  # the very entry the search matched and inserts another, which puts the count
  # back: the guard watches the count and the pointers and so sees nothing, and
  # the slot the search is standing on has been vacated all the same. Answering
  # from it hands #[] the value of an entry the collector no longer keeps and
  # lets #delete take it a second time, dropping the count below the entries the
  # table still holds. Each operation has to report the change, not answer from
  # the vacated slot.
  swapper = Class.new do
    def initialize(h) @h, @fired = h, false end
    def eql?(other)
      unless @fired
        @fired = true
        @h.delete(other)
        @h[:added] = :added_value
      end
      true
    end
    def hash; 42 end
  end
  # The indexed (HT) shape, and the AR shape with a leading hole: word boxing
  # reads an AR hash's first slot as the pointer the guard watches, so only a
  # hole ahead of that slot exposes the AR path the way HT is already exposed.
  ht = lambda { h = {}; 20.times { |i| h[i] = i }; h }
  ar = lambda { h = {}; 12.times { |i| h[i] = i }; h.delete(0); h }

  [ht, ar].each do |build|
    [ lambda { |h, k| h.delete(k) },
      lambda { |h, k| h[k] },
      lambda { |h, k| h[k] = :stored },
      lambda { |h, k| h.key?(k) } ].each do |op|
      h = build.call
      assert_raise(RuntimeError) { op.call(h, swapper.new(h)) }
      # What the table can find and what it iterates stay the same entries.
      h.keys.each { |k| assert_true(h.key?(k)) }
      assert_equal(h.key?(:added), h.keys.include?(:added))
    end
  end
end

assert('Hash scans with the matched entry vacated by an eql? callback') do
  # The same delete-and-reinsert from eql?, reached from the scans that read
  # the entry after the comparison: #assoc and #rassoc build a pair from it,
  # #== and #eql? compare its value. In #assoc the STORED key answers eql?,
  # in #rassoc the stored value does, and in #== / #eql? the key of the
  # receiver hash does while it is looked up in the other hash.
  swapper = Class.new do
    attr_accessor :armed
    def initialize(h, key) @h, @key, @armed = h, key, false end
    def eql?(other)
      if @armed
        @armed = false
        @h.delete(@key || self)
        @h[:added] = :added_value
      end
      other.class == self.class
    end
    def hash; 42 end
  end

  h = {}
  20.times { |i| h[i] = i }
  k = swapper.new(h, nil)
  h[k] = "value"
  k.armed = true
  assert_raise(RuntimeError) { h.assoc(swapper.new(h, nil)) }
  h.keys.each { |x| assert_true(h.key?(x)) }

  h = {}
  20.times { |i| h[i] = i }
  v = swapper.new(h, :k)
  h[:k] = v
  v.armed = true
  assert_raise(RuntimeError) { h.rassoc(swapper.new(h, nil)) }
  h.keys.each { |x| assert_true(h.key?(x)) }

  [:==, :eql?].each do |op|
    h1 = {}
    20.times { |i| h1[i] = i }
    k = swapper.new(h1, nil)
    h1[k] = "value"
    h2 = {}
    20.times { |i| h2[i] = i }
    h2[swapper.new(h2, nil)] = "value"
    k.armed = true
    assert_raise(RuntimeError) { h1.__send__(op, h2) }
    h1.keys.each { |x| assert_true(h1.key?(x)) }
  end
end

assert('Hash keeps its keys when #hash raises while it makes room') do
  # More room means a new index, and that takes the hash code of every key. The
  # old one was gone when a key raised, and the keys after it with it.
  key = Class.new do
    attr_reader :n
    def initialize(n, busy) @n, @busy = n, busy end
    def eql?(other) n == other.n end
    def hash
      raise "busy" if @busy[0] == n
      n
    end
  end

  [false, true].each do |delete|
    busy, h, keys, raised = [], {}, [], 0
    100.times do |i|
      h.delete(keys.shift) if delete && i >= 20
      busy[0] = keys[1]&.n
      k = key.new(i, busy)
      begin
        h[k] = i
      rescue RuntimeError
        raised += 1
        busy[0] = nil
        assert_equal keys.size, h.size
        assert_true keys.all? { |x| h[x] == x.n }
        h[k] = i
      end
      busy[0] = nil
      keys << k
    end
    assert_operator raised, :>, 1
    assert_equal keys.map(&:n), h.values
    assert_true keys.all? { |x| h[x] == x.n }
  end
end

assert('Hash refuses a change by a key it asks while it makes room') do
  # The hash codes would not be those of the entries any more, and the size is
  # the same again after a delete and an insert
  key = Class.new do
    attr_reader :n
    def initialize(n, change) @n, @change = n, change end
    def eql?(other) n == other.n end
    def hash
      change = n == 3 ? @change.pop : nil
      change.call if change
      n
    end
  end

  [16, 24].each do |size|
    change, h = [], {}
    size.times { |i| h[key.new(i, change)] = i }
    change << ->{ h.delete(key.new(1, [])); h[key.new(100, [])] = 100 }
    assert_raise(RuntimeError) { h[key.new(size, change)] = size }
    assert_equal (0...size).to_a, h.values
    assert_true h.keys.all? { |k| h[k] == k.n }
  end
end

assert('Hash scans that read the entry back after a callback') do
  # The same delete-and-reinsert, reached from the scans that read an entry
  # again once a callback has returned: #inspect prints the value after the
  # key printed itself, the walk behind `**rest` stores the pair after the key
  # answered #==, and #rehash moves the pair after the #eql? that asked
  # whether an earlier key is the same one. A rehash reads two entries, and
  # the #eql? can vacate either: the one it is moving, or the one it matched.
  swapper = Class.new do
    attr_accessor :armed
    def initialize(h, victim) @h, @victim, @armed = h, victim, false end
    def fire
      return false unless @armed
      @armed = false
      @h.delete(@victim || self)
      @h[:added] = :added_value
      true
    end
    def inspect; fire; "swapper" end
    def ==(other) fire; false end
    def eql?(other)
      return true if (@victim.nil? || @victim.equal?(other)) && fire
      equal?(other)
    end
    def hash; 42 end
  end

  h = {}
  20.times { |i| h[i] = i }
  k = swapper.new(h, nil)
  h[k] = "value"
  k.armed = true
  assert_raise(RuntimeError) { h.inspect }
  h.keys.each { |x| assert_true(h.key?(x)) }

  h = {}
  20.times { |i| h[i] = i }
  k = swapper.new(h, nil)
  h[k] = "value"
  k.armed = true
  assert_raise(RuntimeError) { h.__except([:absent]) }
  h.keys.each { |x| assert_true(h.key?(x)) }

  # The list (AR) shape, where the duplicate is looked for by walking the
  # entries already moved.
  h = {first: "value"}
  k = swapper.new(h, nil)
  h[k] = "dup"
  k.armed = true
  assert_raise(RuntimeError) { h.rehash }
  h.keys.each { |x| assert_true(h.key?(x)) }

  # The indexed (HT) shape, which refuses any change until the new index is
  # complete.
  h = {}
  20.times { |i| h[i] = i }
  first = swapper.new(h, nil)
  h[first] = "value"
  k = swapper.new(h, first)
  h[k] = "dup"
  k.armed = true
  assert_raise(RuntimeError) { h.rehash }
  assert_false(h.key?(:added))
  assert_equal(22, h.size)
  h.keys.each { |x| assert_true(h.key?(x)) }
end

assert('Hash#rehash with many keys whose #hash raises') do
  # what each of them raised is not kept until all were asked
  key = Class.new do
    def initialize(busy) @busy = busy end
    def hash; raise "busy" if @busy[0]; 1 end
    def eql?(other) equal?(other) end
  end
  busy, h = [], {}
  150.times { |i| h[key.new(busy)] = i }
  busy[0] = true
  assert_raise_with_message(RuntimeError, "busy") { h.rehash }
  busy[0] = nil
  assert_equal 150, h.size
  h.clear
  assert_equal 0, h.size
end

assert('Hash#rehash and #shift with a key that changes the hash') do
  key = Class.new do
    attr_reader :n
    def initialize(n, change) @n, @change = n, change end
    def call(on)
      return if @change[0] != on
      @change[0] = nil
      @change[1].call
    end
    def hash; call(:hash); @n % 3 end
    def eql?(other) call(:eql); n == other.n end
  end
  change = []
  make = ->do
    h = {}
    18.times { |i| h[key.new(i, change)] = i }
    h
  end

  changes = [
    ->(h) { h.rehash },
    ->(h) { h.shift; h[:added] = 1 },
    ->(h) { h.delete(h.keys[9]); h[:added] = 1 },
    ->(h) { h.clear },
    ->(h) { h.dup },            # without the rest of the index
  ]
  changes.each do |f|
    %i[hash eql].each do |on|
      h = make.call
      change.replace([on, ->{ f.call(h) }])
      assert_raise(RuntimeError) { h.rehash }
      assert_equal((0...18).to_a, h.values)
      assert_equal((0...18).to_a, h.keys.map { |k| h[k] })
    end
  end

  h = make.call
  change.replace([:hash, ->{ h.shift; h[:added] = 1 }])
  assert_raise(RuntimeError) { h.shift }
  assert_equal((1...18).to_a + [1], h.values)
  h.shift until h.empty?
  assert_equal 0, h.size
end

assert('Hash#rehash of a small hash with a key that changes the hash') do
  # 8 entries stay in the array-table form; its rehash asks #eql? too, so a
  # key changing the hash there must raise just as on the hash-table path,
  # instead of leaving a deleted slot to be indexed later (#8389).
  key = Class.new do
    attr_reader :n
    def initialize(n, change) @n, @change = n, change end
    def hash; @n % 3 end
    def eql?(other)
      if @change[0] == @n
        @change[0] = nil
        @change[1].call
      end
      other.is_a?(self.class) && @n == other.n
    end
  end
  change = []
  h = {}
  8.times { |i| h[key.new(i, change)] = i }
  change.replace([2, ->{ h.delete(key.new(1, change)); h[key.new(99, change)] = 99 }])
  assert_raise(RuntimeError) { h.rehash }
  assert_equal 8, h.size
  assert_equal((0...8).to_a, h.values)
  (100...110).each { |i| h[key.new(i, change)] = i }
  assert_equal 18, h.size
  assert_equal((0...8).to_a + (100...110).to_a, h.values)
end

assert('Hash scans that carry a pair into a set the hash no longer holds') do
  # A scan that stores the pair it is standing on somewhere else hands it to a
  # set, and the set asks the key for its hash code before it stores anything.
  # Ruby there can take the pair out of the hash the scan is reading, and the
  # only reference left is the one the scan holds in C, which the collector
  # does not scan. The pair has to survive the set that is carrying it.
  thief = Class.new do
    attr_accessor :armed
    def initialize(h) @h, @armed = h, false end
    def hash
      if @armed
        @armed = false
        @h.delete(self)
        @h[:added] = :added_value
        GC.start
      end
      42
    end
    def eql?(other) equal?(other) end
    # The value is built here and not in the assertion so that returning drops
    # it from the arena: what keeps it alive from then on is the entry alone,
    # which is what the callback takes away.
    def self.armed_hash
      h = {}
      20.times { |i| h[i] = i }
      k = new(h)
      h[k] = "the value only that entry holds"
      k.armed = true
      [h, k]
    end
  end

  # The hash being written into holds enough entries to be indexed, which is
  # what asks a key for its hash code in the first place. `armed` goes back
  # down when the callback has run, so the assertion says the set reached it
  # and the value is not being answered from a walk that never ran Ruby.
  h2, k = thief.armed_hash
  h1 = {}
  20.times { |i| h1[i + 100] = i }
  merged = h1.merge(h2)
  assert_false(k.armed)
  assert_equal("the value only that entry holds", merged[k])

  h, k = thief.armed_hash
  excepted = h.__except([:absent])
  assert_false(k.armed)
  assert_equal("the value only that entry holds", excepted[k])
end

assert('Hash#assoc, Hash#rassoc') do
  h = {foo: 0, bar: 1, baz: 2}
  assert_equal([:bar, 1], h.assoc(:bar))
  assert_nil(h.assoc(:quux))
  assert_equal([:foo, 0], h.rassoc(0))
  assert_nil(h.rassoc(4))
end

assert('Hash#rassoc returns the value matched before an eql? callback replaces it') do
  value_class = Class.new do
    def initialize(hash, key, replacement)
      @hash, @key, @replacement = hash, key, replacement
    end
    def eql?(other)
      @hash[@key] = @replacement
      GC.start
      true
    end
    def ==(other)
      eql?(other)
    end
  end

  # a change in the first entries of a small hash can raise "hash modified"
  # where a pointer has 32 bits, so the pair comes after some others
  h = {a: 1, b: 2, c: 3, d: 4, e: 5}
  matched = value_class.new(h, :key, :replacement)
  h[:key] = matched
  pair = h.rassoc(value_class.new(h, :key, :unused))
  assert_equal(:key, pair[0])
  assert_same(matched, pair[1])
  assert_equal(:replacement, h[:key])
end

assert('#== receiver should be specified value') do
  [ar_entries, ht_entries].each do |entries|
    h = entries.hash_for
    v0 = HashKey[-99]
    h[-99] = v0

    v1 = HashKey[-3, error: :==]
    %i[has_value? value?].each{|m| assert_raise{h.__send__(m, v1)}}
    v0.error = :==
    v1.error = false
    %i[has_value? value?].each{|m| assert_nothing_raised{h.__send__(m, v1)}}
  end
end

assert('test value omission') do
  x = 1
  y = 2
  assert_equal({x:1, y:2}, {x:, y:})
end

assert('Hash#[] and Hash#[]= redefined on Hash itself reach the redefinition') do
  # `OP_GETIDX`, `OP_GETIDX0` and `OP_SETIDX` answer from C whenever the
  # receiver's class is exactly `Hash`, which they may only do while `Hash#[]`
  # and `Hash#[]=` are still the builtins they reimplement. Each tests the
  # receiver against `mrb->idx_class[]`, which the method table drops the
  # moment the operator is replaced, so a redefinition installed on `Hash`
  # itself is honored as in CRuby.
  Hash.class_eval do
    alias_method :__aref_before_test, :[]
    alias_method :__aset_before_test, :[]=
    def [](*args)
      :overridden
    end
    def []=(*args)
      $hash_aset_redefinition_args = args
    end
  end
  begin
    h = {0 => :zero, 1 => :one}
    got0 = h[0]
    got1 = h[1]
    h[2] = :two
    seen = $hash_aset_redefinition_args
    untouched = h.size
    sub = Class.new(Hash).new
    got_sub = sub[0]
  ensure
    Hash.class_eval do
      alias_method :[], :__aref_before_test
      alias_method :[]=, :__aset_before_test
      # `remove_method` comes from mruby-metaprog, which the core test build
      # does not have; the saved aliases are harmless where it is missing.
      if respond_to?(:remove_method, true)
        remove_method :__aref_before_test
        remove_method :__aset_before_test
      end
    end
    $hash_aset_redefinition_args = nil
  end
  assert_equal :overridden, got0
  assert_equal :overridden, got1
  assert_equal :overridden, got_sub
  assert_equal [2, :two], seen
  assert_equal 2, untouched
  # Aliasing the original implementations back re-arms the opcodes.
  h = {0 => :zero, 1 => :one}
  h[2] = :two
  assert_equal :zero, h[0]
  assert_equal :one, h[1]
  assert_equal 3, h.size
end

assert('Hash#[] with a default proc that grows the VM stack') do
  # The default proc re-enters the VM, and enough frames of it reallocate the
  # stack. `OP_GETIDX0` and `OP_GETIDX` answer from C, so each has to store its
  # result through the refreshed registers rather than the ones it came in
  # with. The corruption is silent without a sanitizer, so this only fails
  # reliably under `build_config/clang-asan.rb`.
  def self.deep(n)
    return 0 if n == 0
    deep(n - 1)
  end
  h = Hash.new { |_, _| deep(50); :from_proc }
  assert_equal :from_proc, h[0]
  assert_equal :from_proc, h[1]
end

assert('Hash#== and #eql? with recursive values') do
  # see the Array case: the pair under comparison is assumed equal and the
  # rest of the entries settle it.
  a = {x: 1}; a[:s] = a
  b = {x: 1}; b[:s] = b
  c = {x: 9}; c[:s] = c
  [:==, :eql?].each do |op|
    assert_true a.__send__(op, a), op.to_s
    assert_true a.__send__(op, b), op.to_s
    assert_false a.__send__(op, c), op.to_s
  end
end

assert('Hash#hash does not depend on the order of entries') do
  [ar_entries, ht_entries].each do |entries|
    h1 = entries.hash_for
    h2 = entries.dup.reverse!.hash_for
    assert_operator h1, :eql?, h2
    assert_equal h1.hash, h2.hash
    assert_equal [h1].hash, [h2].hash
  end
  assert_not_equal({a: 1, b: 2}.hash, {a: 2, b: 1}.hash)
  assert_not_equal({a: :x, b: :y}.hash, {a: :y, b: :x}.hash)
  assert_not_equal({a: 1}.hash, {a: 2}.hash)
  assert_not_equal({1 => 2}.hash, {2 => 1}.hash)

  a = {x: 1}; a[:s] = a
  b = {}; b[:s] = b; b[:x] = 1
  assert_equal a.hash, b.hash

  # a value that answers eql? and hash as a Hash does
  row = Class.new do
    def to_hash; {}; end
    def eql?(other); {}.eql?(other); end
    def hash; {}.hash; end
  end.new
  assert_operator({a: row}, :eql?, {a: {}})
  assert_equal({a: row}.hash, {a: {}}.hash)

  # strings are eql? by content, even if a subclass has its own hash
  str = Class.new(String) { def hash; 1; end }.new("x")
  assert_operator({a: str}, :eql?, {a: "x"})
  assert_equal({a: str}.hash, {a: "x"}.hash)

  bad = Class.new { def hash; "x"; end }.new
  assert_raise(TypeError) { {a: bad}.hash }

  # enough keys for the table to be looked up by hash value
  h = {}
  20.times { |i| h[{id: i, name: "x"}] = i }
  20.times { |i| assert_equal i, h[{name: "x", id: i}] }
end

assert('Hash#== and #eql? leave the answer to an object that has to_hash') do
  row = Class.new do
    def initialize(hash) = @hash = hash
    def to_hash = raise("not to be called")
    def ==(other) = @hash == other
    def eql?(other) = @hash.eql?(other)
  end

  [:==, :eql?].each do |op|
    assert_true({a: 1}.__send__(op, row.new({a: 1})), op.to_s)
    assert_false({a: 1}.__send__(op, row.new({a: 2})), op.to_s)
    assert_true({}.__send__(op, row.new({})), op.to_s)
  end
  loose = Class.new do
    def ==(other) = true
    def eql?(other) = false
  end.new
  assert_true({a: 1} == row.new({a: loose}))
  assert_false({a: 1}.eql?(row.new({a: loose})))
  assert_false({a: 1} != row.new({a: 1}))
  assert_true([{a: 1}] == [row.new({a: 1})])

  # the answer is true or false, whatever the method gives
  truthy = Class.new do
    def to_hash; end
    def ==(other) = :yes
  end
  assert_same(true, {}.__send__(:==, truthy.new))

  # the method of a String is called as well
  str = Class.new(String) do
    def to_hash; end
    def eql?(other) = true
  end
  assert_true({}.eql?(str.new))

  # without to_hash the object is not asked
  always = Class.new do
    def ==(other) = true
    def eql?(other) = true
  end
  assert_false({} == always.new)
  assert_false({}.eql?(always.new))

  # an object that asks the hash back does not recurse without end
  back = Class.new do
    def to_hash; end
    def ==(other) = other == self
  end
  assert_false({} == back.new)
end

assert('Hash#compare_by_identity') do
  a = "k"
  h = {}
  assert_same h, h.compare_by_identity
  assert_true h.compare_by_identity?
  assert_false({}.compare_by_identity?)
  h[a] = 1
  h["k".dup] = 2
  assert_equal 2, h.size
  assert_equal 1, h[a]
  assert_nil h["k".dup]
  # a String key is the object itself, not a frozen copy
  assert_same a, h.keys[0]
  assert_false h.keys[0].frozen?
  assert_equal [a, 1], h.assoc(a)
  # assoc walks the pairs and asks each key, as in CRuby
  assert_equal [a, 1], h.assoc("k".dup)
  assert_equal 1, h.delete(a)
  assert_equal 1, h.size
  # Symbols and Integers are the same objects when equal
  s = {}.compare_by_identity
  s[:x] = 1
  s[1] = 2
  assert_equal 1, s[:x]
  assert_equal 2, s[1]
  assert_nil s[1.0]
end

assert('Hash#compare_by_identity rehashes what the hash holds') do
  h = {1 => :a, "x" => :b}
  h.compare_by_identity
  assert_equal :a, h[1]
  assert_nil h["x"]
  big = {}
  keys = (0...40).map { |i| "k#{i}" }
  keys.each_with_index { |k, i| big[k] = i }
  # the copies the hash made of the unfrozen keys are what it holds
  held = big.keys
  big.compare_by_identity
  assert_equal 40, big.size
  assert_equal 7, big[held[7]]
  assert_nil big[keys[7]]
end

assert('Hash#compare_by_identity is kept by dup, clone and replace') do
  h = {}.compare_by_identity
  h["a"] = 1
  assert_true h.dup.compare_by_identity?
  assert_true h.clone.compare_by_identity?
  assert_true h.merge({}).compare_by_identity?
  x = {}
  x.replace(h)
  assert_true x.compare_by_identity?
  y = {}.compare_by_identity
  y.replace({})
  assert_false y.compare_by_identity?
end

assert('Hash#== and #eql? with a hash that compares by identity') do
  assert_true({}.compare_by_identity == {})
  assert_false({"a" => 1}.compare_by_identity == {"a" => 1})
  assert_false({"a" => 1} == {"a" => 1}.compare_by_identity)
  assert_false({"a" => 1}.compare_by_identity.eql?({"a" => 1}))
  a = "a".freeze
  assert_true({a => 1}.compare_by_identity == {a => 1}.compare_by_identity)
end

assert('Hash#compare_by_identity on a frozen Hash') do
  assert_raise(FrozenError) { {}.freeze.compare_by_identity }
  f = {}.compare_by_identity.freeze
  assert_same f, f.compare_by_identity
end

assert('Hash#select and Hash#reject keep compare_by_identity') do
  h = {}.compare_by_identity
  h["a".dup] = 1
  h["a".dup] = 2
  assert_true h.select { true }.compare_by_identity?
  assert_equal 2, h.select { true }.size
  assert_true h.reject { false }.compare_by_identity?
  assert_equal 2, h.reject { false }.size
  assert_false({"a" => 1}.select { true }.compare_by_identity?)
end

assert('Hash#inspect overridden with super') do
  c = Class.new(Hash) { def inspect; "<1 #{super}>"; end }
  d = Class.new(c) { def inspect; "<2 #{super}>"; end }
  h = c.new
  assert_equal "<1 {}>", h.inspect
  h[:a] = 1
  assert_equal "<1 {a: 1}>", h.inspect
  h[:a] = h
  assert_equal "<1 {a: <1 {...}>}>", h.inspect

  h = d.new
  h[:a] = 1
  assert_equal "<2 <1 {a: 1}>>", h.inspect
end

assert('Hash#== and #eql? overridden twice with super') do
  c = Class.new(Hash) do
    def ==(other); super; end
    def eql?(other); super; end
  end
  d = Class.new(c) do
    def ==(other); super; end
    def eql?(other); super; end
  end
  a, b = d.new, d.new
  a[1] = 1
  b[1] = 2
  assert_false a == b
  assert_false a.eql?(b)
end

assert('Hash with many keys whose #hash is not an immediate value') do
  c = Class.new {
    attr_reader :hash
    def initialize(hash) @hash = hash end
    def eql?(o) @hash == o.hash end
  }
  # boxed with 32 and with 64 bits; needs MRB_GC_FIXED_ARENA to fail
  [30, 62].each do |bits|
    base = (1 << bits rescue next)
    h = {}
    200.times { |i| h[c.new(base + i)] = i }
    assert_equal 200, h.size
    assert_equal 77, h[c.new(base + 77)]
  end
end

assert('Hash#select and Hash#reject call the block with two arguments') do
  pair = ->(k, v) { v == [2] }
  h = {a: [1], b: [2]}
  assert_equal({b: [2]}, h.select(&pair))
  assert_equal({a: [1]}, h.reject(&pair))
  assert_equal({b: [2]}, h.dup.select!(&pair))
  assert_equal({a: [1]}, h.dup.reject!(&pair))

  %i[select reject select! reject!].each do |m|
    args = nil
    {a: [1]}.__send__(m) { |*x| args = x }
    assert_equal [:a, [1]], args, m.to_s
    {a: [1]}.__send__(m) { |x| args = x }
    assert_equal :a, args, m.to_s
  end
end

assert('Hash with keys whose #hash differs only in the upper bits') do
  calls = 0
  c = Class.new {
    attr_reader :hash
    define_method(:initialize) { |hash| @hash = hash }
    define_method(:eql?) { |o| calls += 1; @hash == o.hash }
  }
  skip "an Integer has 32 bits" unless (1 << 32 rescue nil)

  [->(i) { i << 32 }, ->(i) { (i / 10) << 32 | i % 10 }].each do |f|
    calls = 0
    h = {}
    100.times { |i| h[c.new(f.call(i))] = i }
    assert_equal 100, h.size
    assert_equal 77, h[c.new(f.call(77))]
    # 5000 when all of them get the same place
    assert_operator calls, :<, 500
  end
end

assert('Hash with a key whose #hash is a big Integer') do
  skip "no big Integer" unless (1 << 200 rescue nil)

  c = Class.new {
    def hash; (1 << 200) + 5; end
    def eql?(o); o.class == self.class; end
  }
  h = {}
  20.times { |i| h[i] = i }
  h[c.new] = :a
  assert_equal :a, h[c.new]
  h[c.new] = :b
  assert_equal 21, h.size

  # each rehash asks all keys, and the GC arena may have a fixed size
  d = Class.new {
    attr_reader :hash
    define_method(:initialize) { |hash| @hash = hash }
    def eql?(o); @hash == o.hash; end
  }
  h = {}
  300.times { |i| h[d.new(i << 70)] = i }
  assert_equal 300, h.size
  assert_equal 77, h[d.new(77 << 70)]
end
