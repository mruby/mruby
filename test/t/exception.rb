##
# Exception ISO Test

assert('Exception', '15.2.22') do
  assert_equal Class, Exception.class
end

assert('Exception.exception', '15.2.22.4.1') do
  e = Exception.exception('a')

  assert_equal Exception, e.class
end

assert('Exception#exception', '15.2.22.5.1') do
  e = Exception.new
  re = RuntimeError.new
  assert_equal e, e.exception
  assert_equal e, e.exception(e)
  assert_equal re, re.exception(re)
  changed_re = re.exception('message has changed')
  assert_not_equal re, changed_re
  assert_equal 'message has changed', changed_re.message
end

assert('Exception#message', '15.2.22.5.2') do
  e = Exception.exception('a')

  assert_equal 'a', e.message
end

assert('Exception#to_s', '15.2.22.5.3') do
  e = Exception.exception('a')

  assert_equal 'a', e.to_s
end

assert('Exception.exception', '15.2.22.4.1') do
  e = Exception.exception()
  e.__send__(:initialize,'a')

  assert_equal 'a', e.message
end

assert('NameError', '15.2.31') do
  assert_raise(NameError) do
    raise NameError.new
  end

  e = NameError.new("msg", "name")
  assert_equal "msg", e.message
  assert_equal "name", e.name
end

assert('ScriptError', '15.2.37') do
  assert_raise(ScriptError) do
    raise ScriptError.new
  end
end

assert('SyntaxError', '15.2.38') do
  assert_raise(SyntaxError) do
    raise SyntaxError.new
  end
end

# Not ISO specified

assert('Exception#==') do
  e = RuntimeError.new('a')
  assert_true e == e
  assert_true e == e.dup
  assert_true e == RuntimeError.new('a')
  assert_true RuntimeError.new == RuntimeError.new
  assert_true [e] == [RuntimeError.new('a')]

  assert_false e == RuntimeError.new('b')
  assert_false e == StandardError.new('a')
  assert_false e == 'a'
  assert_false RuntimeError.new == RuntimeError.new('RuntimeError')

  f = RuntimeError.new('a')
  f.set_backtrace(['x:1'])
  assert_false e == f
  e.set_backtrace(['x:1'])
  assert_true e == f
  e.set_backtrace(['x:2'])
  assert_false e == f
end

assert('Exception#set_backtrace with nil') do
  e = RuntimeError.new('a')
  e.set_backtrace(RuntimeError.new('b').backtrace)
  assert_nil e.backtrace

  # takes a backtrace away, and raise records a new one
  e.set_backtrace(['x:1'])
  assert_nil e.set_backtrace(nil)
  assert_nil e.backtrace
  begin
    raise e
  rescue => e
  end
  assert_kind_of Array, e.backtrace
  assert_not_include e.backtrace, 'x:1'
end

assert('Exception#set_backtrace with nil after the backtrace was read') do
  e = RuntimeError.new('a')
  begin
    raise e
  rescue => e
  end
  # what was read is kept, and must not come back
  e.backtrace << 'x:1'

  e.set_backtrace(nil)
  assert_nil e.backtrace
  begin
    raise e
  rescue => e
  end
  assert_kind_of Array, e.backtrace
  assert_not_include e.backtrace, 'x:1'
end

assert('Exception frozen mutation') do
  e = RuntimeError.new('a').freeze
  assert_raise(FrozenError) { e.__send__(:initialize, 'b') }
  assert_raise(FrozenError) { e.set_backtrace(['x:1']) }
  assert_raise(FrozenError) { e.set_backtrace(nil) }
end

assert('Exception 1') do
r=begin
    1+1
  ensure
    2+2
  end
  assert_equal 2, r
end

assert('Exception 2') do
r=begin
    1+1
    begin
      2+2
    ensure
      3+3
    end
  ensure
    4+4
  end
  assert_equal 4, r
end

assert('Exception 3') do
r=begin
    1+1
    begin
      2+2
    ensure
      3+3
    end
  ensure
    4+4
    begin
      5+5
    ensure
      6+6
    end
  end
  assert_equal 4, r
end

assert('Exception 4') do
  a = nil
  1.times{|e|
    begin
    rescue => err
    end
    a = err.class
  }
  assert_equal NilClass, a
end

assert('Exception 5') do
  $ans = []
  def m
    $!
  end
  def m2
    1.times{
      begin
        return
      ensure
        $ans << m
      end
    }
  end
  m2
  assert_equal [nil], $ans
end

assert('Exception 6') do
  $i = 0
  def m
    iter{
      begin
        $i += 1
        begin
          $i += 2
          break
        ensure

        end
      ensure
        $i += 4
      end
      $i = 0
    }
  end

  def iter
    yield
  end
  m
  assert_equal 7, $i
end

assert('Exception 7') do
  $i = 0
  def m
    begin
      $i += 1
      begin
        $i += 2
        return
      ensure
        $i += 3
      end
    ensure
      $i += 4
    end
    p :end
  end
  m
  assert_equal 10, $i
end

assert('Exception 8') do
r=begin
    1
  rescue
    2
  else
    3
  end
  assert_equal 3, r
end

assert('Exception 9') do
r=begin
    1+1
  rescue
    2+2
  else
    3+3
  ensure
    4+4
  end
  assert_equal 6, r
end

assert('Exception 10') do
r=begin
    1+1
    begin
      2+2
    rescue
      3+3
    else
      4+4
    end
  rescue
    5+5
  else
    6+6
  ensure
    7+7
  end
  assert_equal 12, r
end

assert('Exception 11') do
  a = :ok
  begin
    begin
      raise Exception
    rescue
      a = :ng
    end
  rescue Exception
  end
  assert_equal :ok, a
end

assert('Exception 12') do
  a = :ok
  begin
    raise Exception rescue a = :ng
  rescue Exception
  end
  assert_equal :ok, a
end

assert('Exception 13') do
  a = :ng
  begin
    raise StandardError
  rescue TypeError, ArgumentError
    a = :ng
  rescue
    a = :ok
  else
    a = :ng
  end
  assert_equal :ok, a
end

assert('Exception 14') do
  def (o = Object.new).exception_test14; UnknownConstant end
  a = :ng
  begin
    o.__send__(:exception_test14)
  rescue
    a = :ok
  end

  assert_equal :ok, a
end

assert('Exception 15') do
  a = begin
        :ok
      rescue
        :ko
      end
  assert_equal :ok, a
end

assert('Exception 16') do
  begin
    raise "foo"
    false
  rescue => e
    assert_equal "foo", e.message
  end
end

assert('Exception 17') do
r=begin
    raise "a"  # RuntimeError
  rescue ArgumentError
    1
  rescue StandardError
    2
  else
    3
  ensure
    4
  end
  assert_equal 2, r
end

assert('Exception 18') do
r=begin
    0
  rescue ArgumentError
    1
  rescue StandardError
    2
  else
    3
  ensure
    4
  end
  assert_equal 3, r
end

assert('Exception 19') do
  class Class4Exception19
    def a
      r = @e = false
      begin
        b
      rescue TypeError
        r = self.z
      end
      [ r, @e ]
    end

    def b
      begin
        1 * "b"
      ensure
        @e = self.zz
      end
    end

    def zz
      true
    end
    def z
      true
    end
  end
  assert_equal [true, true], Class4Exception19.new.a
end

assert('Exception#message and #inspect with to_s overridden') do
  c = Class.new(StandardError) do
    def to_s; "<#{super}>"; end
  end
  assert_equal "<a>", c.new("a").message
  assert_include c.new("a").inspect, ": <a>>"
  begin
    raise c, "b"
  rescue => e
    assert_equal "<b>", e.message
  end

  empty = Class.new(StandardError) { def to_s; ""; end }
  assert_equal "", empty.new("a").message
  assert_equal empty.to_s, empty.new("a").inspect

  # message is overridden apart from to_s
  d = Class.new(StandardError) { def message; "m"; end }
  assert_equal "a", d.new("a").to_s
  assert_include d.new("a").inspect, ": a>"
end

assert('Exception#inspect') do
  assert_equal "Exception", Exception.new.inspect
  assert_equal "Exception", Exception.new("").inspect
  assert_equal "#<Exception: error!>", Exception.new("error!").inspect
  assert_equal '#<Exception:"a\nb\"">', Exception.new("a\nb\"").inspect
end

assert('Exception#backtrace') do
  assert_nothing_raised do
    begin
      raise "get backtrace"
    rescue => e
      e.backtrace
    end
  end
end

assert('Raise in ensure') do
  assert_raise(ArgumentError) do
    begin
      raise "" # RuntimeError
    ensure
      raise ArgumentError
    end
  end
end

def backtrace_available?
  begin
    raise "XXX"
  rescue => exception
    return false if exception.backtrace.empty?
    not exception.backtrace[0].include?("unknown")
  end
end

assert('rescue asks a class or module with a `===` of its own') do
  temporary = Module.new { def self.===(e) = e.message[0, 9] == "temporary" }
  strict = Class.new(StandardError) { def self.===(e) = e.class == self && :yes }
  try = lambda do |*args|
    raise(*args)
  rescue temporary
    :temporary
  rescue strict
    :strict
  rescue => e
    e.message
  end

  assert_equal :temporary, try.call("temporary outage")
  assert_equal :temporary, try.call(strict, "temporary")
  assert_equal :strict, try.call(strict, "gone")
  assert_equal "gone", try.call(Class.new(strict), "gone")

  # what `===` raises takes the place of the exception
  broken = Module.new { def self.===(e) = raise(TypeError, "in ===") }
  assert_raise_with_message(TypeError, "in ===") do
    begin
      raise "x"
    rescue broken
      flunk
    end
  end

  # the call can move the stack the frame lives on
  deep = Module.new do
    def self.down(n) = n == 0 || [down(n - 1), 1, 2, 3, 4, 5, 6, 7, 8, 9][0]
    def self.===(e) = down(30)
  end
  a, b = 1, 2
  r = begin
    raise "x"
  rescue deep => e
    [a, b, e.message]
  end
  assert_equal [1, 2, "x"], r
end

assert('GC in rescue') do
  skip "backtrace isn't available" unless backtrace_available?

  line = nil
  begin
    [1].each do
      [2].each do
        [3].each do
          line = __LINE__; raise "XXX"
        end
      end
    end
  rescue => exception
    GC.start
    assert_equal("#{__FILE__}:#{line}",
                 exception.backtrace.first)
  end
end

assert('Method call in rescue') do
  skip "backtrace isn't available" unless backtrace_available?

  line = nil
  begin
    [1].each do
      [2].each do
        line = __LINE__; raise "XXX"
      end
    end
  rescue => exception
    [3].each do
    end
    assert_equal("#{__FILE__}:#{line}",
                 exception.backtrace.first)
  end
end

assert('the line of a call written over several lines') do
  skip "backtrace isn't available" unless backtrace_available?
  # lines from the start of the block to the call that raised
  at = lambda do |from, &blk|
    begin
      blk.call
    rescue NoMethodError, TypeError => e
      e.backtrace[0][(__FILE__.size + 1)..-1].to_i - from
    end
  end
  o = Object.new
  def o.me; self; end

  # the line of the method name, not the one of the last argument
  assert_equal 1, at.call(__LINE__) {
    o.no_such_method(
      1,
      2
    )
  }
  # and not the one the receiver starts on
  assert_equal 3, at.call(__LINE__) {
    o
      .me
      .no_such_method
  }
  assert_equal 1, at.call(__LINE__) {
    1 +
      nil
  }
  assert_equal 2, at.call(__LINE__) {
    x = 1
    x +=
      nil
  }
  # the line of the target of a multiple assignment, not the one of a value
  # or of an index
  assert_equal 2, at.call(__LINE__) {
    x,
    o.no_such_writer = 1,
      2
  }
  assert_equal 1, at.call(__LINE__) {
    1[
      0
    ], x = 1,
      2
  }
end

assert('break value from begin/rescue/ensure in while loop') do
  # https://github.com/mruby/mruby/issues/6927
  side = []
  v = while true
    begin
      break 123
    rescue
      side << :rescue
    ensure
      side << :ensure
    end
  end
  assert_equal 123, v
  assert_equal [:ensure], side

  v = while true
    begin
      raise "e"
    rescue
      break 9
    ensure
      side << :ensure2
    end
  end
  assert_equal 9, v
  assert_equal [:ensure, :ensure2], side
end

assert('next inside rescue continues the loop') do
  i = 0
  v = while true
    i += 1
    begin
      raise "e" if i < 3
      break i * 100
    rescue
      next
    end
  end
  assert_equal 300, v
end

assert('retry in an else clause') do
  # it retries the begin whose rescue clause it is in, not its own begin
  a = []
  n = 0
  begin
    a << :body
    raise 'a' if n < 2
  rescue
    begin
      a << :inner
      n += 1
    rescue
      a << :unreachable
    else
      retry if n < 3
    end
    a << :after
  end
  assert_equal [:body, :inner, :body, :inner, :body], a

  # the ensure clauses on the way run
  a = []
  n = 0
  begin
    a << :body
    raise 'a' if n < 2
  rescue
    begin
      n += 1
    rescue
      a << :unreachable
    else
      begin
        a << :else
      rescue
        a << :unreachable
      else
        retry if n < 3
      ensure
        a << :ensure
      end
    ensure
      a << :ensure2
    end
    a << :after
  end
  assert_equal [:body, :else, :ensure, :ensure2, :body, :else, :ensure, :ensure2, :body], a
end

assert('$! names the exception a rescue clause is running') do
  # `$!` is read where a clause is entered and put back where it is left, so
  # it names the exception only for as long as a clause of that begin runs.
  # The restore is also an ensure over the clauses, so `return`, `break` and a
  # raise of the clause's own leave the name as they found it.
  assert_equal 'a', (begin; raise 'a'; rescue; $!.message; end)
  assert_nil $!

  # `rescue => e` names the same object
  assert_true (begin; raise 'b'; rescue => e; e.equal?($!); end)

  # a nested rescue puts back what the outer one set
  outer = begin
            raise 'outer'
            rescue
              begin; raise 'inner'; rescue; end
              $!.message
            end
  assert_equal 'outer', outer
  assert_nil $!

  # the clause that matches is the one that names it
  assert_equal TypeError, (begin; raise TypeError, 't'; rescue ArgumentError; nil; rescue TypeError; $!.class; end)
  assert_nil $!

  # a clause left by return or break is left restored
  def self.__bang_ret; begin; raise 'r'; rescue; return $!.message; end; end
  assert_equal 'r', __bang_ret
  assert_nil $!

  # an exception no clause matches carries on with the name untouched
  assert_equal 'inner', (begin
                           begin; raise TypeError, 'inner'; rescue ArgumentError; nil; end
                         rescue TypeError
                           $!.message
                         end)
  assert_nil $!
end

assert('$! names the exception a rescue modifier is running') do
  # The modifier is a begin with one StandardError clause, so `$!` names the
  # exception in the rescue expression and is put back afterwards.
  assert_equal 'a', (raise('a') rescue $!.message)
  assert_nil $!
  assert_equal TypeError, ((raise TypeError, 't') rescue $!.class)
  assert_nil $!
  x = raise('b') rescue "#{$!.message}!"
  assert_equal 'b!', x
  assert_nil $!

  # the value lands where the expression's own would have
  assert_equal 42, 1 + (raise('a') rescue 41)
  assert_equal ['a', 2], [(raise('a') rescue $!.message), 2]
  assert_equal [1, nil], [(1 rescue $!), $!]

  # a nested modifier puts back what the outer clause set
  outer = begin
            raise 'outer'
          rescue
            inner = (raise('inner') rescue $!.message)
            [inner, $!.message]
          end
  assert_equal ['inner', 'outer'], outer
  assert_nil $!

  # an exception the modifier does not catch carries on with the name untouched
  assert_equal 'big', (begin; raise Exception, 'big' rescue nil; rescue Exception; $!.message; end)
  assert_nil $!

  # a rescue expression left by return, break or a raise of its own is left restored
  def self.__bang_mod_ret; raise('r') rescue return($!.message); end
  assert_equal 'r', __bang_mod_ret
  assert_nil $!
  assert_equal 5, [1, 2].each { raise('x') rescue break 5 }
  assert_nil $!
  assert_equal 'ab', ((raise('a') rescue raise($!.message + 'b')) rescue $!.message)
  assert_nil $!
  outer = begin
            raise 'outer'
          rescue
            begin; raise('a') rescue raise('b'); rescue; inner = $!.message; end
            [inner, $!.message]
          end
  assert_equal ['b', 'outer'], outer
  assert_nil $!

  # so a bare raise in the rescue expression re-raises it
  assert_raise_with_message(RuntimeError, 'a') { raise('a') rescue raise }
  assert_nil $!
end

assert('$! names the exception an ensure is unwinding') do
  # An ensure entered by an exception names it for as long as the ensure
  # runs, and puts back what `$!` held before on the way out.
  seen = nil
  caught = begin
             begin; raise 'e'; ensure; seen = $!; end
           rescue => e
             e
           end
  assert_true seen.equal?(caught)
  assert_nil $!

  # an ensure entered normally, or after a clause of its own begin ran,
  # leaves the name alone
  seen = :unset
  begin; 1; ensure; seen = $!; end
  assert_nil seen
  seen = :unset
  begin; raise 'e'; rescue; nil; ensure; seen = $!; end
  assert_nil seen
  assert_nil $!
  outer = begin
            raise 'outer'
          rescue
            seen = :unset
            begin; 1; ensure; seen = $!.message; end
            [seen, $!.message]
          end
  assert_equal ['outer', 'outer'], outer

  # so does one entered by return or break
  def self.__bang_ens_ret(s); begin; return 1; ensure; s << $!; end; end
  s = []
  assert_equal 1, __bang_ens_ret(s)
  assert_equal [nil], s
  s = []
  while true
    begin; break; ensure; s << $!; end
  end
  assert_equal [nil], s
  assert_nil $!

  # a nested raise names its own exception in its ensure and the outer clause
  # gets its own back
  outer = begin
            raise 'outer'
          rescue
            seen = nil
            begin
              begin; raise 'inner'; ensure; seen = $!.message; end
            rescue
            end
            [seen, $!.message]
          end
  assert_equal ['inner', 'outer'], outer
  assert_nil $!

  # an ensure left by return, break or a raise of its own is left restored
  def self.__bang_ens_raise_ret; begin; raise 'e'; ensure; return $!.message; end; end
  assert_equal 'e', __bang_ens_raise_ret
  assert_nil $!
  v = while true
        begin; raise 'e'; ensure; break $!.message; end
      end
  assert_equal 'e', v
  assert_nil $!
  assert_equal ['f', 'f'], (begin; begin; raise 'e'; ensure; raise 'f'; end; rescue => e; [e.message, $!.message]; end)
  assert_nil $!
  outer = begin
            raise 'outer'
          rescue
            begin; begin; 1; ensure; raise 'f'; end; rescue; inner = $!.message; end
            [inner, $!.message]
          end
  assert_equal ['f', 'outer'], outer
  assert_nil $!

  # a method body's ensure is the same, and one entered by a raise of the
  # method's own rescue clause names that
  def self.__bang_def_ens(s); raise 'd'; rescue; s << $!.message; ensure; s << $!; end
  s = []
  __bang_def_ens(s)
  assert_equal ['d', nil], s
  assert_nil $!
  def self.__bang_def_ens_raise(s); raise 'a'; rescue; raise 'b'; ensure; s << $!.message; end
  s = []
  assert_raise_with_message(RuntimeError, 'b') { __bang_def_ens_raise(s) }
  assert_equal ['b'], s
  assert_nil $!

  # so a bare raise in the ensure re-raises the exception it is unwinding
  assert_raise_with_message(RuntimeError, 'e') { begin; raise 'e'; ensure; raise; end }
  assert_nil $!

  # an exception that is not a StandardError is named too
  s = []
  hard = Class.new(Exception)
  begin; begin; raise hard; ensure; s << $!.class; end; rescue hard; end
  assert_equal [hard], s
  assert_nil $!

  # the class the ensure asks about is `::Exception`, whatever the scope names
  module BangEnsureShadow
    Exception = Class.new(StandardError)
    def self.run(s); begin; raise 'e'; ensure; s << $!.message; end; end
  end
  s = []
  assert_raise_with_message(RuntimeError, 'e') { BangEnsureShadow.run(s) }
  assert_equal ['e'], s
  assert_nil $!
end

assert('raise without arguments re-raises the exception being rescued') do
  # Inside a rescue clause it is that exception, which `$!` names, and so
  # it works across a method boundary too.
  e = nil
  begin
    begin
      raise TypeError, "inner"
    rescue
      raise
    end
  rescue => ex
    e = ex
  end
  assert_equal TypeError, e.class
  assert_equal "inner", e.message

  def reraise_now
    raise
  end
  begin
    begin
      raise ArgumentError, "through a method"
    rescue
      reraise_now
    end
  rescue => ex
    e = ex
  end
  assert_equal ArgumentError, e.class
  assert_equal "through a method", e.message

  # Where there is nothing being rescued there is nothing to re-raise, and
  # that is a RuntimeError: outside any clause, and after one has finished.
  assert_raise(RuntimeError) { raise }
  begin
    raise TypeError, "done with"
  rescue
  end
  assert_raise(RuntimeError) { raise }
end

assert('Exception#cause') do
  assert_nil RuntimeError.new("x").cause
  e = begin
    raise "b"
  rescue => x
    x
  end
  assert_nil e.cause
end

assert('Exception#cause is what $! names when it is raised') do
  e = begin
    begin
      raise "a"
    rescue
      raise "b"
    end
  rescue => x
    x
  end
  assert_equal "b", e.message
  assert_equal "a", e.cause.message
  # an exception raised in C from a rescue clause, too
  e = begin
    begin
      raise "a"
    rescue
      nil.no_such_method
    end
  rescue NoMethodError => x
    x
  end
  assert_equal "a", e.cause.message
  # from an ensure clause, the exception unwinding through it
  e = begin
    begin
      raise "a"
    ensure
      raise "b" rescue nil
      raise "c"
    end
  rescue => x
    x
  end
  assert_equal "c", e.message
  assert_equal "a", e.cause.message
  # none once the rescue clause is left
  e = begin
    begin
      raise "a"
    rescue
    end
    raise "b"
  rescue => x
    x
  end
  assert_nil e.cause
end

assert('Exception#cause is kept when the exception is raised again') do
  b = begin
    begin
      raise "a"
    rescue
      raise "b"
    end
  rescue => x
    x
  end
  e = begin
    begin
      raise "z"
    rescue
      raise b
    end
  rescue => x
    x
  end
  assert_same b, e
  assert_equal "a", e.cause.message
  # one raised with no cause takes the one at hand when raised again
  n = begin; raise "n"; rescue => x; x; end
  e = begin
    begin
      raise "z"
    rescue
      raise n
    end
  rescue => x
    x
  end
  assert_equal "z", e.cause.message
  # raising $! itself gives it no cause
  e = begin
    begin
      raise "a"
    rescue => y
      raise y
    end
  rescue => x
    x
  end
  assert_nil e.cause
end

assert('Exception#cause does not make a cycle') do
  a = RuntimeError.new("a")
  b = begin
    begin
      raise a
    rescue
      raise "b"
    end
  rescue => x
    x
  end
  assert_same a, b.cause
  e = begin
    begin
      raise b
    rescue
      raise a
    end
  rescue => x
    x
  end
  assert_same a, e
  assert_nil a.cause
end

assert('Kernel#raise with cause:') do
  c = RuntimeError.new("c")
  e = begin; raise "b", cause: c; rescue => x; x; end
  assert_same c, e.cause
  e = begin; raise ArgumentError, "b", cause: c; rescue => x; x; end
  assert_kind_of ArgumentError, e
  assert_same c, e.cause
  # nil takes no cause from $!, for this raise only
  e = begin
    begin
      raise "a"
    rescue
      raise "b", cause: nil
    end
  rescue => x
    x
  end
  assert_nil e.cause
  e2 = begin
    begin
      raise "z"
    rescue
      raise e
    end
  rescue => x
    x
  end
  assert_equal "z", e2.cause.message
  # an explicit cause replaces the one there was, and nil leaves it
  q = begin; raise "q", cause: RuntimeError.new("c1"); rescue => x; x; end
  e = begin; raise q, cause: nil; rescue => x; x; end
  assert_equal "c1", e.cause.message
  e = begin; raise q, cause: RuntimeError.new("c2"); rescue => x; x; end
  assert_equal "c2", e.cause.message
  # the exception itself as its cause is ignored
  s = RuntimeError.new("s")
  e = begin; raise s, cause: s; rescue => x; x; end
  assert_nil e.cause
end

assert('Kernel#raise refuses a bad cause:') do
  assert_raise_with_message(ArgumentError, "only cause is given with no arguments") do
    raise cause: RuntimeError.new
  end
  assert_raise_with_message(TypeError, "exception object expected") do
    raise "b", cause: 1
  end
  a = RuntimeError.new("a")
  b = begin; raise "b", cause: a; rescue => x; x; end
  assert_raise_with_message(ArgumentError, "circular causes") do
    raise a, cause: b
  end
end

assert('Kernel#raise takes other keywords as a Hash argument') do
  e = begin; raise RuntimeError, foo: 1; rescue => x; x; end
  assert_kind_of RuntimeError, e
  assert_equal({foo: 1}.to_s, e.message)
end

assert('Kernel#raise with cause: nil holds on the way up') do
  # past an ensure, where $! names "a" again as the exception is handed on
  e = begin
    begin
      raise "a"
    rescue
      begin
        raise "b", cause: nil
      ensure
        nil
      end
    end
  rescue => x
    x
  end
  assert_equal "b", e.message
  assert_nil e.cause
  # past a C function that called back into Ruby
  o = Object.new
  def o.to_s; raise "b", cause: nil; end
  e = begin
    begin
      raise "a"
    rescue
      [o].join
    end
  rescue => x
    x
  end
  assert_equal "b", e.message
  assert_nil e.cause
  # the next raise of it settles the cause anew
  e = begin
    begin
      raise "z"
    rescue
      raise e
    end
  rescue => x
    x
  end
  assert_equal "z", e.cause.message
end

def exc_cause_overflow
  exc_cause_overflow
end

assert('Exception#cause stays off what every SystemStackError shares') do
  e = begin
    begin
      raise "a"
    rescue
      exc_cause_overflow
    end
  rescue SystemStackError => x
    x
  end
  assert_nil e.cause
end

assert('SystemStackError keeps its message across GC') do
  GC.start
  2.times do
    msg, frozen = 1.times do
      begin
        exc_cause_overflow
      rescue SystemStackError => e
        e.backtrace
        break [e.message, e.message.frozen?]
      end
    end
    assert_equal "stack level too deep", msg
    assert_true frozen
    GC.start
  end
end

class SystemStackError
  def __gc_gray_test_tag; @__gc_gray_test_tag; end
  def __gc_gray_test_tag=(v); @__gc_gray_test_tag = v; end
end

assert('SystemStackError held in a container during incremental GC keeps backtrace and ivars') do
  origin_gen = GC.generational_mode
  origin_limit = GC.step_limit
  origin_thresh = GC.malloc_threshold
  begin
    keep = Array.new(200) { [Object.new] }
    GC.generational_mode = false
    GC.step_limit = 1
    GC.malloc_threshold = 4096
    GC.start

    # Advance one byte-triggered step into MRB_GC_STATE_MARK while gc_debt
    # still has >= 1024 objects of credit so small allocations below do not
    # step (under MRB_GC_STRESS every allocation runs a full GC instead).
    "x" * 8192

    box = 1.times do
      begin
        exc_cause_overflow
      rescue SystemStackError => e
        e.set_backtrace(["kept:1"])
        e.__gc_gray_test_tag = :alive
        break [e]
      end
    end
    1.times do
      a = b = c = d = nil
      [a, b, c, d]
    end

    # Finish the in-progress mark (runs final_marking_phase) and sweep.
    GC.step_limit = 0
    4.times { "x" * 8192 }

    assert_equal 200, keep.size
    assert_equal ["kept:1"], box[0].backtrace
    assert_equal :alive, box[0].__gc_gray_test_tag

    # Once the container is dropped, the next GC still clears ivars (#5789).
    box = nil
    1.times do
      a = b = c = d = nil
      [a, b, c, d]
    end
    GC.start
    tag_after = 1.times do
      begin
        exc_cause_overflow
      rescue SystemStackError => e
        break e.__gc_gray_test_tag
      end
    end
    assert_nil tag_after
  ensure
    GC.malloc_threshold = origin_thresh
    GC.step_limit = origin_limit
    GC.generational_mode = origin_gen
    GC.start
  end
end

assert('Kernel#raise with cause: leaves a frozen exception as it is') do
  f = RuntimeError.new("f").freeze
  e = begin
    raise f, cause: RuntimeError.new("c")
  rescue => x
    x
  end
  assert_same f, e
  assert_nil e.cause
end

assert('Exception#dup and #clone keep the message and the backtrace') do
  e = begin
    raise "msg"
  rescue => x
    x
  end
  [e.dup, e.clone].each do |c|
    assert_equal "msg", c.message
    assert_equal e.backtrace, c.backtrace
  end
  e2 = RuntimeError.new("set")
  e2.set_backtrace(["a:1"])
  assert_equal "set", e2.dup.message
  assert_equal ["a:1"], e2.dup.backtrace
end

assert('Exception with nil for the message') do
  assert_equal 'StandardError', StandardError.new(nil).message
  assert_equal 'StandardError', StandardError.new('a').exception(nil).message
  assert_equal 'NameError', NameError.new.message
  assert_equal 'NoMethodError', NoMethodError.new.message
  e = assert_raise(NameError) { raise NameError }
  assert_equal 'NameError', e.message
  e = assert_raise(RuntimeError) { raise RuntimeError, nil }
  assert_equal 'RuntimeError', e.message

  assert_equal '', StandardError.new('').message
  assert_equal 'false', StandardError.new(false).message
end

assert('rescue => attribute or element') do
  o = Class.new do
    attr_accessor :e
    def run; begin; raise 'self'; rescue => self.e; end; end
  end.new
  begin; raise 'attribute'; rescue => o.e; end
  assert_equal 'attribute', o.e.message
  o.run
  assert_equal 'self', o.e.message

  h = {}
  begin; raise 'element'; rescue => h[:a]; end
  begin; raise 'splat'; rescue TypeError; rescue => h[*[:b]]; end
  assert_equal ['element', 'splat'], h.values.map(&:message)
end

assert('raise calls exception') do
  raised = ->(*args) do
    begin
      raise(*args)
    rescue Exception => e
      [e.class, e.message]
    end
  end

  # an object that is not an exception
  o = Object.new
  def o.exception(*args) ArgumentError.new("from #{args.inspect}"); end
  assert_equal [ArgumentError, 'from []'], raised.(o)
  assert_equal [ArgumentError, 'from ["m"]'], raised.(o, 'm')
  assert_equal [ArgumentError, 'from [nil]'], raised.(o, nil)

  # a class and an instance that override it
  c = Class.new(StandardError) do
    def self.exception(*args) ArgumentError.new("class #{args.inspect}"); end
    def exception(*args) ArgumentError.new("object #{args.inspect}"); end
  end
  assert_equal [ArgumentError, 'class []'], raised.(c)
  assert_equal [ArgumentError, 'class ["m"]'], raised.(c, 'm')
  assert_equal [ArgumentError, 'object []'], raised.(c.new)
  assert_equal [ArgumentError, 'object ["m"]'], raised.(c.new, 'm')

  # the exception itself without a message, a copy with one
  e = RuntimeError.new('a')
  assert_same e, (begin; raise e; rescue => x; x; end)
  copy = (begin; raise e, 'b'; rescue => x; x; end)
  assert_not_same e, copy
  assert_equal ['a', 'b'], [e.message, copy.message]
  # nil is a message that was given
  assert_equal [RuntimeError, 'RuntimeError'], raised.(e, nil)
end

assert('raise with what is not an exception') do
  [Object, Class, Module.new, Object.new, 1, nil].each do |x|
    assert_raise_with_message(TypeError, 'exception class/object expected') { raise x }
    assert_raise_with_message(TypeError, 'exception class/object expected') { raise x, 'm' }
  end
  o = Object.new
  def o.exception(*) 1; end
  assert_raise_with_message(TypeError, 'exception object expected') { raise o }
end
