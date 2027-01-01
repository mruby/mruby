##
# Kernel
#
# ISO 15.3.1
module Kernel

  # 15.3.1.2.1 Kernel.`
  # provided by Kernel#`
  # 15.3.1.3.3
  def `(s)
    raise NotImplementedError.new("backquotes not implemented")
  end

  ##
  # 15.3.1.2.3  Kernel.eval
  # 15.3.1.3.12 Kernel#eval
  # NotImplemented by mruby core; use mruby-eval gem

  ##
  # ISO 15.3.1.2.8 Kernel.loop
  # not provided by mruby

  ##
  # Calls the given block repetitively.
  #
  # ISO 15.3.1.3.29
  module_function def loop(&block)
    unless block
      return to_enum(:loop) { Float::INFINITY if Object.const_defined?(:Float) }
    end

    while true
      yield
    end
  rescue StopIteration => e
    e.result
  end

  def to_enum(*a)
    raise NotImplementedError.new("fiber required for enumerator")
  end
end
