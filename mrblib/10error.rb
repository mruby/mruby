# ISO 15.2.31
class NameError < StandardError
  attr_accessor :name

  def initialize(message=nil, name=nil, **opts)
    @name = name
    unless opts.empty?
      opts.each_key do |k|
        raise ArgumentError, "unknown keyword: #{k.inspect}" unless k == :receiver
      end
      @receiver = opts[:receiver]
    end
    super(message)
  end

  # The object the name was looked up on: what a missing method was
  # called for, or the module a missing constant was looked up in.
  # Raises ArgumentError for an error that was given none.
  def receiver
    raise ArgumentError, "no receiver is available" unless defined?(@receiver)
    @receiver
  end
end

# ISO 15.2.32
class NoMethodError < NameError
  attr_reader :args

  def initialize(message=nil, name=nil, args=nil, **opts)
    @args = args
    super(message, name, **opts)
  end
end

class KeyError
  def initialize(message=nil, **opts)
    opts.each_key do |k|
      raise ArgumentError, "unknown keyword: #{k.inspect}" unless k == :receiver || k == :key
    end
    @receiver = opts[:receiver] if opts.key?(:receiver)
    @key = opts[:key] if opts.key?(:key)
    super(message)
  end

  # The object the key was looked up in. Raises ArgumentError for an error
  # that was given none.
  def receiver
    raise ArgumentError, "no receiver is available" unless defined?(@receiver)
    @receiver
  end

  # The key that was not found. Raises ArgumentError for an error that was
  # given none.
  def key
    raise ArgumentError, "no key is available" unless defined?(@key)
    @key
  end
end

class StopIteration < IndexError
  attr_accessor :result
end
