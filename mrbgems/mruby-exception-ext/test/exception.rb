##
# Exception ext Test

assert('Exception#detailed_message') do
  assert_equal "boom (RuntimeError)", RuntimeError.new("boom").detailed_message
  assert_equal "bad (ArgumentError)", ArgumentError.new("bad").detailed_message
  # the message of an exception made without one is its class name
  assert_equal "RuntimeError (RuntimeError)", RuntimeError.new.detailed_message
  assert_equal "l1 (RuntimeError)\nl2\nl3", RuntimeError.new("l1\nl2\nl3").detailed_message
  assert_equal "l1 (RuntimeError)", RuntimeError.new("l1\n").detailed_message
  assert_equal "l1 (RuntimeError)\n\n", RuntimeError.new("l1\n\n").detailed_message
  assert_equal " (RuntimeError)\nl2", RuntimeError.new("\nl2").detailed_message
end

assert('Exception#detailed_message with an empty message') do
  assert_equal "unhandled exception", RuntimeError.new("").detailed_message
  assert_equal "ArgumentError", ArgumentError.new("").detailed_message
end

assert('Exception#detailed_message of an anonymous class') do
  c = Class.new(StandardError)
  assert_equal "x", c.new("x").detailed_message
  assert_equal c.to_s, c.new.detailed_message
  assert_equal c.to_s, c.new("").detailed_message
end

assert('Exception#detailed_message with highlight') do
  assert_equal "\e[1mboom (\e[1;4mRuntimeError\e[m\e[1m)\e[m", RuntimeError.new("boom").detailed_message(highlight: true)
  assert_equal "\e[1ml1 (\e[1;4mRuntimeError\e[m\e[1m)\e[m\n\e[1ml2\e[m", RuntimeError.new("l1\nl2").detailed_message(highlight: true)
  assert_equal "\e[1ml1 (\e[1;4mRuntimeError\e[m\e[1m)\e[m\n\n\e[1ml3\e[m", RuntimeError.new("l1\n\nl3").detailed_message(highlight: true)
  assert_equal "\e[1;4munhandled exception\e[m", RuntimeError.new("").detailed_message(highlight: true)
  assert_equal "\e[1mx\e[m", Class.new(StandardError).new("x").detailed_message(highlight: true)
  assert_equal "boom (RuntimeError)", RuntimeError.new("boom").detailed_message(highlight: false)
  assert_equal "boom (RuntimeError)", RuntimeError.new("boom").detailed_message(highlight: nil)
end

assert('Exception#detailed_message takes keywords only') do
  # other keywords are for a subclass that takes them
  assert_equal "boom (RuntimeError)", RuntimeError.new("boom").detailed_message(foo: 1)
  assert_raise(ArgumentError) { RuntimeError.new("boom").detailed_message(highlight: 1) }
  assert_raise(ArgumentError) { RuntimeError.new("boom").detailed_message(1) }
end

assert('Exception#detailed_message decorates message') do
  class ExceptionExtTestCustomMessage < StandardError
    def message
      "custom"
    end
  end
  assert_equal "custom (ExceptionExtTestCustomMessage)", ExceptionExtTestCustomMessage.new("x").detailed_message
end

assert('Exception#full_message') do
  e = RuntimeError.new("x")
  e.set_backtrace(["a.rb:1:in m", "a.rb:9"])
  assert_equal "a.rb:1:in m: x (RuntimeError)\n\tfrom a.rb:9\n", e.full_message(highlight: false)
  assert_equal "a.rb:1:in m: x (RuntimeError)\n\tfrom a.rb:9\n", e.full_message(highlight: false, order: :top)
  assert_equal "Traceback (most recent call last):\n\t1: from a.rb:9\na.rb:1:in m: x (RuntimeError)\n", e.full_message(highlight: false, order: :bottom)
  one = RuntimeError.new("x")
  one.set_backtrace(["a.rb:1:in m"])
  assert_equal "a.rb:1:in m: x (RuntimeError)\n", one.full_message(highlight: false)
  assert_equal "Traceback (most recent call last):\na.rb:1:in m: x (RuntimeError)\n", one.full_message(highlight: false, order: :bottom)
end

assert('Exception#full_message with a multi-line message') do
  e = RuntimeError.new("l1\nl2")
  e.set_backtrace(["a:1", "b:2"])
  assert_equal "a:1: l1 (RuntimeError)\nl2\n\tfrom b:2\n", e.full_message(highlight: false)
  assert_equal "Traceback (most recent call last):\n\t1: from b:2\na:1: l1 (RuntimeError)\nl2\n", e.full_message(highlight: false, order: :bottom)
end

assert('Exception#full_message with highlight') do
  e = RuntimeError.new("x")
  e.set_backtrace(["a:1"])
  assert_equal "a:1: \e[1mx (\e[1;4mRuntimeError\e[m\e[1m)\e[m\n", e.full_message(highlight: true)
end

assert('Exception#full_message without a backtrace') do
  assert_equal "x (RuntimeError)\n", RuntimeError.new("x").full_message(highlight: false)
  e = RuntimeError.new("x")
  e.set_backtrace([])
  assert_equal "x (RuntimeError)\n", e.full_message(highlight: false)
  assert_equal "Traceback (most recent call last):\nx (RuntimeError)\n", e.full_message(highlight: false, order: :bottom)
end

assert('Exception#full_message of a raised exception') do
  e = nil
  begin
    raise "boom"
  rescue => e
  end
  skip "backtrace isn't available" if e.backtrace.nil? || e.backtrace.empty?
  s = e.full_message(highlight: false)
  head = "#{e.backtrace[0]}: boom (RuntimeError)\n"
  assert_equal head, s[0, head.size]
  assert_equal "\n", s[-1]
end

assert('Exception#full_message calls detailed_message') do
  class ExceptionExtTestDetailed < StandardError
    def detailed_message(**opts)
      "DM"
    end
  end
  e = ExceptionExtTestDetailed.new("x")
  e.set_backtrace(["a:1"])
  assert_equal "a:1: DM\n", e.full_message(highlight: false)
end

assert('Exception#full_message arguments') do
  e = RuntimeError.new("x")
  e.set_backtrace(["a:1"])
  assert_equal "a:1: x (RuntimeError)\n", e.full_message
  assert_equal "a:1: x (RuntimeError)\n", e.full_message(order: "top")
  assert_equal "a:1: x (RuntimeError)\n", e.full_message(highlight: nil, order: nil)
  assert_raise(ArgumentError) { e.full_message(order: :middle) }
  assert_raise(ArgumentError) { e.full_message(highlight: "x") }
end

assert('FrozenError#receiver') do
  # raised by a C function
  c = [1].freeze
  e = assert_raise(FrozenError) { c << 2 }
  assert_same c, e.receiver
  # raised by a method written in Ruby
  a = [].freeze
  e = assert_raise(FrozenError) { a.collect! { |x| x } }
  assert_same a, e.receiver
  h = {}.freeze
  e = assert_raise(FrozenError) { h.reject! { true } }
  assert_same h, e.receiver
  assert_equal "can't modify frozen Hash", e.message
end

assert('FrozenError.new with receiver:') do
  e = FrozenError.new("m", receiver: 3)
  assert_equal "m", e.message
  assert_equal 3, e.receiver
  assert_nil FrozenError.new("m", receiver: nil).receiver
  assert_raise(ArgumentError) { FrozenError.new("m").receiver }
  assert_raise(ArgumentError) { FrozenError.new("m", foo: 1) }
end
