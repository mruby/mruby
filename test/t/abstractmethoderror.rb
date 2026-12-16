##
# AbstractMethodError Test (CRuby [Feature #18915])

assert('AbstractMethodError') do
  assert_equal Class, AbstractMethodError.class
  assert_equal ScriptError, AbstractMethodError.superclass
end

assert('AbstractMethodError is not a StandardError') do
  assert_false AbstractMethodError.ancestors.include?(StandardError)
  assert_false AbstractMethodError.ancestors.include?(NotImplementedError)
end

assert('AbstractMethodError raised from an abstract method') do
  base = Class.new do
    def area
      raise AbstractMethodError, "#{self.class}#area must be implemented"
    end
  end
  sub = Class.new(base) do
    def area
      42
    end
  end

  assert_equal 42, sub.new.area
  e = assert_raise(AbstractMethodError) { base.new.area }
  assert_include e.message, "#area must be implemented"
end

assert('bare rescue does not catch AbstractMethodError') do
  result = begin
    begin
      raise AbstractMethodError
    rescue
      :standard
    end
  rescue ScriptError
    :script
  end
  assert_equal :script, result
end
