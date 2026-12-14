assert('Encoding.find') do
  assert_equal Encoding::UTF_8, Encoding.find("UTF-8")
  assert_equal Encoding::UTF_8, Encoding.find("utf-8")
  assert_true Encoding.find("utf-8").equal?(Encoding::UTF_8)
  assert_equal Encoding::ASCII_8BIT, Encoding.find("ASCII-8BIT")
  assert_equal Encoding::ASCII_8BIT, Encoding.find("binary")
  assert_equal Encoding::US_ASCII, Encoding.find("US-ASCII")
  assert_equal Encoding::US_ASCII, Encoding.find("ascii")
  assert_equal Encoding::UTF_8, Encoding.find(Encoding::UTF_8)
  assert_raise(ArgumentError) { Encoding.find("foo") }
  assert_raise(TypeError) { Encoding.find(:utf_8) }
  assert_raise(TypeError) { Encoding.find(nil) }
end

assert('Encoding.find with the special names') do
  assert_equal Encoding::UTF_8, Encoding.find("locale")
  assert_equal Encoding::UTF_8, Encoding.find("LOCALE")
  assert_equal Encoding::UTF_8, Encoding.find("filesystem")
  assert_equal Encoding::UTF_8, Encoding.find("external")
  assert_nil Encoding.find("internal")
end
