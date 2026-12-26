class Symbol
  def to_proc
    mid = self
    ->(obj,*args,**opts,&block) do
      obj.__public_send(mid, *args, **opts, &block)
    end
  end
end
