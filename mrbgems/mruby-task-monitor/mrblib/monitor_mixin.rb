# MonitorMixin gives an object a Monitor of its own, reached through the
# mon_* methods. The monitor is made when the object is initialized (through
# initialize, or extend_object when the module is extended onto an object),
# or on the first new_cond of an object whose initialize never reached this
# module's. CRuby's rules for a second mon_initialize are kept: a quiet
# return when new_cond made the monitor, ThreadError when the same object
# was initialized once already, a fresh monitor for a copy of the object.
module MonitorMixin
  ConditionVariable = Monitor::ConditionVariable

  def self.extend_object(obj)
    super
    obj.__send__(:mon_initialize)
  end

  def mon_try_enter
    @mon_data.try_enter
  end
  alias try_mon_enter mon_try_enter

  def mon_enter
    @mon_data.enter
  end

  def mon_exit
    mon_check_owner
    @mon_data.exit
  end

  def mon_locked?
    @mon_data.mon_locked?
  end

  def mon_owned?
    @mon_data.mon_owned?
  end

  def mon_synchronize(&block)
    @mon_data.synchronize(&block)
  end
  alias synchronize mon_synchronize

  def new_cond
    unless defined?(@mon_data)
      mon_initialize
      @mon_initialized_by_new_cond = true
    end
    ConditionVariable.new(@mon_data)
  end

  private

  def initialize(...)
    super
    mon_initialize
  end

  def mon_initialize
    if defined?(@mon_data)
      if defined?(@mon_initialized_by_new_cond)
        return nil
      elsif @mon_data_owner_object_id == object_id
        raise ThreadError, "already initialized"
      end
    end
    @mon_data = ::Monitor.new
    @mon_data_owner_object_id = object_id
    nil
  end

  def mon_check_owner
    @mon_data.mon_check_owner
  end
end
