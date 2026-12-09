##
# BasicObject

assert('BasicObject') do
  assert_equal(Class, BasicObject.class)
end

assert('BasicObject superclass') do
  assert_nil(BasicObject.superclass)
end

assert('super in a BasicObject method finds no method') do
  # An undef leaves cleared method cache entries, whose class is NULL; a
  # super from BasicObject searches from no class, and found one of them,
  # with the method it had held.
  BasicObject.class_eval { def __mc_probe; :old; end }
  objs = Array.new(2000) { Class.new(BasicObject).new }
  i = 0
  while i < objs.size
    objs[i].__mc_probe
    i += 1
  end
  BasicObject.class_eval do
    undef_method :__mc_probe
    def __mc_probe; super; end
  end
  r = begin
    BasicObject.new.__mc_probe
  rescue NoMethodError
    :no_method
  end
  BasicObject.class_eval { undef_method :__mc_probe }
  assert_equal :no_method, r
end
