# sleep as a thread takes it: the other threads run meanwhile, on the root
# context too, and Thread#wakeup ends it early. With no duration it lasts
# until a wakeup.
module Kernel
  alias __task_sleep sleep

  def sleep(*args)
    Thread.__kernel_sleep(args)
  end

  class << self
    def sleep(*args)
      Thread.__kernel_sleep(args)
    end
  end
end
