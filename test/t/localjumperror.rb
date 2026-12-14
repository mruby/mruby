##
# LocalJumpError ISO Test

assert('LocalJumpError', '15.2.25') do
  assert_equal Class, LocalJumpError.class
#  assert_raise LocalJumpError do
#    # this will cause an exception due to the wrong location
#    retry
#  end
end

# TODO 15.2.25.2.1 LocalJumpError#exit_value
# TODO 15.2.25.2.2 LocalJumpError#reason

assert('return in a block returns from the define_method body or lambda around it') do
  c = Class.new do
    define_method(:each_ret) { [1].each { return 5 }; 9 }
    define_method(:nested) { [1].each { [2].each { return 7 } }; 9 }
    define_method(:from_proc) { pr = Proc.new { return 8 }; pr.call; 9 }
    define_method(:ensured) do |log|
      begin
        [1].each { return 6 }
      ensure
        log << :ensure
      end
      9
    end
  end
  o = c.new
  assert_equal 5, o.each_ret
  assert_equal 5, o.each_ret
  assert_equal 7, o.nested
  assert_equal 8, o.from_proc
  log = []
  assert_equal 6, o.ensured(log)
  assert_equal [:ensure], log

  # a lambda whose defining method has returned
  mk = Class.new { def mk; lambda { [1].each { return 4 }; 9 }; end }
  assert_equal 4, mk.new.mk.call

  # the frame to return from is gone
  gone = lambda { Proc.new { return 1 } }.call
  assert_raise(LocalJumpError) { gone.call }
end
