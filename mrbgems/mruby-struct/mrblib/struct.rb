##
# Struct
#
# ISO 15.2.18
class Struct
  include Enumerable

  ##
  # Calls the given block for each element of `self`
  # and pass the respective element.
  #
  # ISO 15.2.18.4.4
  def each(&block)
    return to_enum(:each) unless block
    self.class.members.each {|field|
      block.call(self[field])
    }
    self
  end

  ##
  # Calls the given block for each element of `self`
  # and pass the name and value of the respective
  # element, as an array of the two.
  #
  # ISO 15.2.18.4.5
  def each_pair(&block)
    return to_enum(:each_pair) unless block
    self.class.members.each {|field|
      block.call([field.to_sym, self[field]])
    }
    self
  end

  ##
  # Calls the given block for each element of `self`
  # and returns an array with all elements of which
  # block is not false.
  #
  # ISO 15.2.18.4.7
  def select(&block)
    return to_enum(:select) unless block
    ary = []
    self.class.members.each {|field|
      val = self[field]
      ary.push(val) if block.call(val)
    }
    ary
  end

  ##
  #  call-seq:
  #    struct.to_h                -> hash
  #    struct.to_h {|k, v| ... }  -> hash
  #
  #  Create a hash from member names and struct values. If a block is
  #  given, it is called with each member name and value, and it should
  #  return a `[key, value]` pair to construct the hash.
  #
  #     Customer = Struct.new(:name, :zip)
  #     Customer.new("Joe", 12345).to_h{|k, v| [k.to_s, v]}
  #       # => {"name" => "Joe", "zip" => 12345}
  #
  def to_h(&blk)
    h = __to_h
    return h unless blk
    ret = {}
    h.each {|k, v|
      pair = blk.call(k, v)
      raise TypeError, "wrong element type #{pair.class} (expected Array)" unless Array === pair
      raise ArgumentError, "element has wrong array length (expected 2, was #{pair.size})" if pair.size != 2
      ret[pair[0]] = pair[1]
    }
    ret
  end

  ##
  # 15.2.18.4.11(x)
  #
  alias to_s inspect

  ##
  # call-seq:
  #   hsh.dig(key,...)                 -> object
  #
  # Extracts the nested value specified by the sequence of *key*
  # objects by calling `dig` at each step, returning `nil` if any
  # intermediate step is `nil`, or if *key* names no member.
  #
  def dig(idx,*args)
    n = __lookup(idx)
    if args.size > 0
      n&.dig(*args)
    else
      n
    end
  end

  # Bridge used by the C constructor when #initialize is overridden.
  # mruby has no C API to send keyword arguments, so the arguments are
  # re-sent to the (user-defined) #initialize here; kw is always a hash,
  # possibly empty, matching what Class#new's forwarding would send.
  private def __struct_init_fwd(args, kw, &blk)
    initialize(*args, **kw, &blk)
  end
end
