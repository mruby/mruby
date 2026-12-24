##
# IndexError ISO Test

assert('IndexError', '15.2.33') do
  assert_equal Class, IndexError.class
end

assert('KeyError#key and #receiver') do
  e = KeyError.new('a', receiver: 1, key: :b)
  assert_equal 'a', e.message
  assert_equal 1, e.receiver
  assert_equal :b, e.key

  e = KeyError.new(receiver: nil, key: nil)
  assert_equal 'KeyError', e.message
  assert_nil e.receiver
  assert_nil e.key

  assert_raise(ArgumentError) { KeyError.new('a').receiver }
  assert_raise(ArgumentError) { KeyError.new('a', receiver: 1).key }
  assert_raise(ArgumentError) { KeyError.new('a', bogus: 1) }
end
