class Proc

  #
  # call-seq:
  #   prc === obj -> result_of_proc
  #
  # Invokes the block with obj as the parameter like Proc#call.
  # This allows a proc object to be the target of a when clause
  # in a case statement.
  #
  #   def the_answer
  #     42
  #   end
  #
  #   case the_answer
  #   when proc { |x| x > 40 }
  #     "correct"
  #   else
  #     "incorrect"
  #   end
  #   #=> "correct"
  #
  alias === call

  #
  # call-seq:
  #   prc.yield(params,...) -> obj
  #
  # Invokes the block with the given arguments. This method is provided
  # for compatibility and is equivalent to Proc#call.
  #
  #   prc = proc { |x| x * 2 }
  #   prc.yield(5)   #=> 10
  #
  alias yield call

  #
  # call-seq:
  #   prc.to_proc -> prc
  #
  # Part of the protocol for converting objects to Proc objects.
  # Instances of class Proc simply return themselves.
  #
  #   prc = proc { "hello" }
  #   prc.to_proc   #=> #<Proc:0x401b3d30@(irb):3>
  #
  def to_proc
    self
  end

  #
  # call-seq:
  #   prc.curry -> curried_proc
  #   prc.curry(arity) -> curried_proc
  #
  # Returns a curried proc. If the optional arity argument is given, it
  # determines the number of arguments. A curried proc receives some
  # arguments. If a sufficient number of arguments are supplied, it passes
  # the supplied arguments to the original proc and returns the result.
  # Otherwise, returns another curried proc that takes the rest of arguments.
  #
  #   b = proc {|x, y, z| (x||0) + (y||0) + (z||0) }
  #   p b.curry[1][2][3]           #=> 6
  #   p b.curry[1, 2][3, 4]        #=> 6
  #   p b.curry(5)[1][2][3][4][5]  #=> 6
  #
  def curry(arity=nil)
    __curry(self, arity)
  end

  # Curries callable, which is this proc or the Method that it was made from.
  # The proc of a Method takes any arguments, so arity and parameters are asked
  # of the callable.
  def __curry(callable, arity)
    type = :proc
    abs = lambda {|a| a < 0 ? -a - 1 : a}
    arity = abs[callable.arity] if arity.nil?
    if lambda?
      type = :lambda
      self_arity = callable.arity
      min_req = abs[self_arity]
      if self_arity < 0
        max_arity = 0
        has_keyword = false
        params = callable.parameters
        # there is nothing to count without the names of the parameters, which
        # `mrbc --remove-lv` takes away
        has_rest = params.empty?
        params.each do |p|
          case p[0]
          when :rest then has_rest = true
          when :req, :opt then max_arity += 1
          when :key, :keyreq, :keyrest then has_keyword = true
          end
        end
        # all keywords together are one argument
        max_arity += 1 if has_keyword
        if arity < min_req || (!has_rest && arity > max_arity)
          expected = (!has_rest && max_arity != min_req) ? "#{min_req}..#{max_arity}" : min_req.to_s
          raise ArgumentError, "wrong number of arguments (given #{arity}, expected #{expected})"
        end
      elsif arity != self_arity
        raise ArgumentError, "wrong number of arguments (given #{arity}, expected #{self_arity})"
      end
    end

    make_curry = proc do |given_args=[]|
      __send__(type) do |*args, &block|
        new_args = given_args + args
        if new_args.size >= arity
          callable.call(*new_args, &block)
        else
          make_curry[new_args]
        end
      end
    end
    make_curry.call
  end

  #
  # call-seq:
  #   prc << other_proc -> new_proc
  #
  # Returns a new Proc which is the composition of this proc and the given
  # other_proc. The returned proc takes a variable number of arguments, calls
  # other_proc with them then calls this proc with the result.
  #
  #   f = proc {|x| x * x }
  #   g = proc {|x| x + x }
  #   p (f << g).call(2) #=> 16
  #
  def <<(other)
    ->(*args, **opts, &block) { call(other.call(*args, **opts, &block)) }
  end

  #
  # call-seq:
  #   prc >> other_proc -> new_proc
  #
  # Returns a new Proc which is the composition of this proc and the given
  # other_proc. The returned proc takes a variable number of arguments, calls
  # this proc with them then calls other_proc with the result.
  #
  #   f = proc {|x| x * x }
  #   g = proc {|x| x + x }
  #   p (f >> g).call(2) #=> 8
  #
  def >>(other)
    ->(*args, **opts, &block) { other.call(call(*args, **opts, &block)) }
  end

end
