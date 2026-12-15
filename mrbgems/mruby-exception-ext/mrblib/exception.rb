class Exception
  # The message with the class name after its first line, as the
  # interpreter prints an uncaught exception: "boom (RuntimeError)". An
  # empty message is "unhandled exception" for a RuntimeError and the
  # class name for any other class; an anonymous class adds no name.
  # highlight: true wraps it in the terminal escapes of CRuby's.
  # Other keywords are for subclasses that take them.
  def detailed_message(highlight: false, **_opts)
    unless highlight == true || highlight == false || highlight.nil?
      raise ArgumentError, "expected true or false as highlight: #{highlight.inspect}"
    end
    msg = message.to_s
    klass = self.class.to_s
    if msg.empty?
      msg = self.class == RuntimeError ? "unhandled exception" : klass
      return highlight ? "\e[1;4m#{msg}\e[m" : msg
    end
    klass = nil if klass[0] == "#"
    nl = msg.index("\n")
    if nl
      first = msg[0, nl]
      rest = msg[nl + 1, msg.size - nl - 1]
    else
      first = msg
      rest = ""
    end
    if highlight
      out = klass ? "\e[1m#{first} (\e[1;4m#{klass}\e[m\e[1m)\e[m" : "\e[1m#{first}\e[m"
    else
      out = klass ? "#{first} (#{klass})" : first
    end
    return out if rest.empty?
    out += "\n"
    return out + rest unless highlight
    lines = rest.split("\n", -1)
    i = 0
    n = lines.size
    while i < n
      out += "\n" if i > 0
      out += "\e[1m#{lines[i]}\e[m" unless lines[i].empty?
      i += 1
    end
    out
  end

  # The backtrace and the detailed message as the interpreter prints an
  # uncaught exception: the first frame with the message, then "\tfrom"
  # lines; with order: :bottom, the frames in reverse under a "Traceback"
  # line and the message last. Without a backtrace, the message alone.
  def full_message(highlight: false, order: :top)
    unless highlight == true || highlight == false || highlight.nil?
      raise ArgumentError, "expected true or false as highlight: #{highlight.inspect}"
    end
    bottom = case order
             when :top, "top", nil then false
             when :bottom, "bottom" then true
             else raise ArgumentError, "expected :top or :bottom as order: #{order.inspect}"
             end
    msg = detailed_message(highlight: highlight)
    bt = backtrace || []
    n = bt.size
    if n == 0
      return bottom ? "Traceback (most recent call last):\n#{msg}\n" : "#{msg}\n"
    end
    if bottom
      out = "Traceback (most recent call last):\n"
      i = n - 1
      while i >= 1
        out += "\t#{i}: from #{bt[i]}\n"
        i -= 1
      end
      out + "#{bt[0]}: #{msg}\n"
    else
      out = "#{bt[0]}: #{msg}\n"
      i = 1
      while i < n
        out += "\tfrom #{bt[i]}\n"
        i += 1
      end
      out
    end
  end
end

class FrozenError
  def initialize(message = nil, **opts)
    unless opts.empty?
      opts.each_key do |k|
        raise ArgumentError, "unknown keyword: #{k.inspect}" unless k == :receiver
      end
      @receiver = opts[:receiver]
    end
    super(message)
  end

  # The frozen object the error was raised for. Raises ArgumentError for
  # an error that was given none.
  def receiver
    raise ArgumentError, "no receiver is available" unless defined?(@receiver)
    @receiver
  end
end
