##
# FrozenError Test

assert('FrozenError#receiver') do
  e = FrozenError.new('a', receiver: 1)
  assert_equal 1, e.receiver
  assert_raise(ArgumentError) { FrozenError.new('a').receiver }
  assert_raise(ArgumentError) { FrozenError.new('a', bogus: 1) }

  # the frozen object, from C and from mrblib
  a = [].freeze
  e = assert_raise(FrozenError) { a.push(1) }
  assert_same a, e.receiver
  e = assert_raise(FrozenError) { a.collect! { |x| x } }
  assert_same a, e.receiver
  s = "a".freeze
  e = assert_raise(FrozenError) { s.gsub!("a", "b") }
  assert_same s, e.receiver
  h = {}.freeze
  e = assert_raise(FrozenError) { h.reject! { true } }
  assert_same h, e.receiver
end
