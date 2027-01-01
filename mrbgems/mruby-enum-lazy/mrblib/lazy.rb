module Enumerable

  #
  # call-seq:
  #   enum.lazy -> lazy_enumerator
  #
  # Returns an Enumerator::Lazy, which redefines most Enumerable
  # methods to postpone enumeration and enumerate values only on an
  # as-needed basis.
  #
  # === Example
  #
  # The following program finds pythagorean triples:
  #
  #   def pythagorean_triples
  #     (1..Float::INFINITY).lazy.flat_map {|z|
  #       (1..z).flat_map {|x|
  #         (x..z).select {|y|
  #           x*x + y*y == z*z
  #         }.map {|y|
  #           [x, y, z]
  #         }
  #       }
  #     }
  #   end
  #   # show first ten pythagorean triples
  #   p pythagorean_triples.take(10).force # take is lazy, so force is needed
  #   p pythagorean_triples.first(10)      # first is eager
  #   # show pythagorean triples less than 100
  #   p pythagorean_triples.take_while { |*, z| z < 100 }.force
  #
  def lazy
    Enumerator::Lazy.new(self, -> { size if respond_to?(:size) })
  end
end

class Enumerator
  # == Acknowledgements
  #
  #   Based on https://github.com/yhara/enumerable-lazy
  #   Inspired by https://github.com/antimon2/enumerable_lz
  #   http://jp.rubyist.net/magazine/?0034-Enumerable_lz (ja)
  class Lazy < Enumerator
    #
    # call-seq:
    #   Lazy.new(obj, size = nil, &block)
    #
    # Creates a new Lazy enumerator. When the enumerator is actually enumerated
    # (e.g. by calling #force), obj will be enumerated and each value passed
    # to the given block. The block can yield values back by calling yielder.yield.
    # For example, to create a method that acts like Array#select:
    #
    #   def select
    #     Lazy.new(self) do |yielder, value|
    #       yielder.yield(value) if yield(value)
    #     end
    #   end
    #
    # `size` is what #size returns, or a Proc that gives it.
    #
    def initialize(obj, size=nil, &block)
      @from = obj
      @from_meth = :each if block
      super(size){|yielder|
        if @chain
          @chain.call(->(val, packed) { yielder << val })
        elsif block
          obj.each {|*vals| block.call(yielder, *vals) }
        else
          obj.each {|*vals| yielder.yield(*vals) }
        end
      }
    end

    # internal method: calls the block with each element and whether it is
    # `packed`, an array made of values yielded together. The methods chained
    # to this one read it through here, as some of them give their block the
    # values apart again; #each gives out the element alone.
    def __each_element(&block)
      if @chain
        @chain.call(block)
      else
        each {|*vals| block.call(vals.__svalue, vals.size > 1) }
      end
    end

    # internal method: a Lazy whose elements are the ones `chain` calls its
    # argument with, each along with its `packed`. `meth` and `args` are the
    # call that made it, for #inspect. `size` is a Proc for its #size, if that
    # can be told without enumerating.
    def __chain(meth, args=[], size=nil, &chain)
      lz = Lazy.new(self, size)
      lz.instance_eval {
        @chain = chain
        @from_meth = meth
        @from_args = args
      }
      lz
    end

    #
    # call-seq:
    #   lazy.inspect -> string
    #
    # Returns a string with the object the elements come from and the methods
    # chained to it.
    #
    #   (1..3).lazy.map {|i| i * 2 }.take(2).inspect
    #   #=> "#<Enumerator::Lazy: #<Enumerator::Lazy: #<Enumerator::Lazy: 1..3>:map>:take(2)>"
    #
    def inspect
      return super unless Generator === @obj # made by #to_enum
      # #each may have been given arguments
      __inspect(@from, @from_meth, @from_args || @args)
    end

    #
    # call-seq:
    #   lazy.to_enum(method = :each, *args)                 -> lazy_enum
    #   lazy.to_enum(method = :each, *args) {|*args| ... }  -> lazy_enum
    #   lazy.enum_for(method = :each, *args)                -> lazy_enum
    #   lazy.enum_for(method = :each, *args) {|*args| ... } -> lazy_enum
    #
    # Similar to Object#to_enum, except it returns a lazy enumerator.
    # This makes it easy to define Enumerable methods that will
    # naturally remain lazy if called on a lazy enumerator.
    #
    #   For example:
    #
    #   module Enumerable
    #     def filter_map(&block)
    #       map(&block).compact
    #     end
    #   end
    #
    def to_enum(meth=:each, *args, &block)
      unless self.respond_to?(meth)
        raise ArgumentError, "undefined method #{meth}"
      end
      lz = Lazy.new(self)
      obj = self
      lz.instance_eval {
        @obj = obj
        @meth = meth
        @args = args
        @size = block || NONE
        @sized_by_args = !block.nil?
      }
      lz
    end

    #
    # call-seq:
    #   lazy.compact -> lazy_enumerator
    #
    # Like Enumerable#compact, but chains operation to be lazy-evaluated.
    #
    #   [1, nil, 2].lazy.compact.map {|i| i * 2 }.force
    #   #=> [2, 4]
    #
    def compact
      __chain(:compact) {|out|
        __each_element {|val, packed|
          out.call(val, packed) unless nil.equal?(val)
        }
      }
    end
    alias enum_for to_enum

    #
    # call-seq:
    #   lazy.map {|obj| block } -> lazy_enumerator
    #   lazy.collect {|obj| block } -> lazy_enumerator
    #
    # Like Enumerable#map, but chains operation to be lazy-evaluated.
    #
    #   (1..Float::INFINITY).lazy.map {|i| i**2 }
    #   #=> #<Enumerator::Lazy: #<Enumerator::Lazy: 1..Infinity>:map>
    #   (1..Float::INFINITY).lazy.map {|i| i**2 }.first(3)
    #   #=> [1, 4, 9]
    #
    def map(&block)
      raise ArgumentError, "tried to call lazy map without a block" unless block
      __chain(:map, [], -> { size }) {|out|
        __each_element {|val, packed|
          out.call(packed ? block.call(*val) : block.call(val), false)
        }
      }
    end
    alias collect map

    #
    # call-seq:
    #   lazy.select {|obj| block } -> lazy_enumerator
    #   lazy.find_all {|obj| block } -> lazy_enumerator
    #   lazy.filter {|obj| block } -> lazy_enumerator
    #
    # Like Enumerable#select, but chains operation to be lazy-evaluated.
    #
    #   (1..Float::INFINITY).lazy.select {|i| i.even? }.first(3)
    #   #=> [2, 4, 6]
    #
    def select(&block)
      raise ArgumentError, "tried to call lazy select without a block" unless block
      __chain(:select) {|out|
        __each_element {|val, packed|
          out.call(val, packed) if block.call(val)
        }
      }
    end
    alias find_all select
    alias filter select

    #
    # call-seq:
    #   lazy.filter_map {|obj| block } -> lazy_enumerator
    #
    # Like Enumerable#filter_map, but chains operation to be lazy-evaluated.
    #
    #   (1..Float::INFINITY).lazy.filter_map {|i| i * 2 if i.even? }.first(3)
    #   #=> [4, 8, 12]
    #
    def filter_map(&block)
      raise ArgumentError, "tried to call lazy filter_map without a block" unless block
      __chain(:filter_map) {|out|
        __each_element {|val, packed|
          result = packed ? block.call(*val) : block.call(val)
          out.call(result, false) if result
        }
      }
    end

    #
    # call-seq:
    #   lazy.reject {|obj| block } -> lazy_enumerator
    #
    # Like Enumerable#reject, but chains operation to be lazy-evaluated.
    #
    #   (1..Float::INFINITY).lazy.reject {|i| i.even? }.first(3)
    #   #=> [1, 3, 5]
    #
    def reject(&block)
      raise ArgumentError, "tried to call lazy reject without a block" unless block
      __chain(:reject) {|out|
        __each_element {|val, packed|
          out.call(val, packed) unless block.call(val)
        }
      }
    end

    #
    # call-seq:
    #   lazy.grep(pattern) -> lazy_enumerator
    #   lazy.grep(pattern) {|obj| block } -> lazy_enumerator
    #
    # Like Enumerable#grep, but chains operation to be lazy-evaluated.
    # With a block, its results take the place of the elements.
    #
    #   (1..Float::INFINITY).lazy.grep(1..10).force
    #   #=> [1, 2, 3, 4, 5, 6, 7, 8, 9, 10]
    #
    def grep(pattern, &block)
      __chain(:grep, [pattern]) {|out|
        __each_element {|val, packed|
          if pattern === val
            if block
              out.call(block.call(val), false)
            else
              out.call(val, packed)
            end
          end
        }
      }
    end

    #
    # call-seq:
    #   lazy.grep_v(pattern) -> lazy_enumerator
    #   lazy.grep_v(pattern) {|obj| block } -> lazy_enumerator
    #
    # Like Enumerable#grep_v, but chains operation to be lazy-evaluated.
    # With a block, its results take the place of the elements.
    #
    #   (1..Float::INFINITY).lazy.grep_v(2..4).first(3)
    #   #=> [1, 5, 6]
    #
    def grep_v(pattern, &block)
      __chain(:grep_v, [pattern]) {|out|
        __each_element {|val, packed|
          unless pattern === val
            if block
              out.call(block.call(val), false)
            else
              out.call(val, packed)
            end
          end
        }
      }
    end

    #
    # call-seq:
    #   lazy.drop(n) -> lazy_enumerator
    #
    # Like Enumerable#drop, but chains operation to be lazy-evaluated.
    #
    #   (1..Float::INFINITY).lazy.drop(3).first(3)
    #   #=> [4, 5, 6]
    #
    def drop(n)
      n = Integer.__ensure(n)
      raise ArgumentError, "attempt to drop negative size" if n < 0
      __chain(:drop, [n], -> { (s = size) && (s > n ? s - n : 0) }) {|out|
        dropped = 0
        __each_element {|val, packed|
          if dropped < n
            dropped += 1
          else
            out.call(val, packed)
          end
        }
      }
    end

    #
    # call-seq:
    #   lazy.drop_while {|obj| block } -> lazy_enumerator
    #
    # Like Enumerable#drop_while, but chains operation to be lazy-evaluated.
    #
    #   (1..Float::INFINITY).lazy.drop_while {|i| i < 4 }.first(3)
    #   #=> [4, 5, 6]
    #
    def drop_while(&block)
      raise ArgumentError, "tried to call lazy drop_while without a block" unless block
      __chain(:drop_while) {|out|
        dropping = true
        __each_element {|val, packed|
          if dropping
            unless packed ? block.call(*val) : block.call(val)
              out.call(val, packed)
              dropping = false
            end
          else
            out.call(val, packed)
          end
        }
      }
    end

    #
    # call-seq:
    #   lazy.take(n) -> lazy_enumerator
    #
    # Like Enumerable#take, but chains operation to be lazy-evaluated.
    #
    #   (1..Float::INFINITY).lazy.take(3).force
    #   #=> [1, 2, 3]
    #
    def take(n)
      n = Integer.__ensure(n)
      raise ArgumentError, "attempt to take negative size" if n < 0
      limit = -> { (s = size) && (s < n ? s : n) }
      return __chain(:take, [n], limit) {|out| } if n == 0
      __chain(:take, [n], limit) {|out|
        taken = 0
        __each_element {|val, packed|
          out.call(val, packed)
          taken += 1
          break if taken >= n
        }
      }
    end

    #
    # call-seq:
    #   lazy.take_while {|obj| block } -> lazy_enumerator
    #
    # Like Enumerable#take_while, but chains operation to be lazy-evaluated.
    #
    #   (1..Float::INFINITY).lazy.take_while {|i| i < 4 }.force
    #   #=> [1, 2, 3]
    #
    def take_while(&block)
      raise ArgumentError, "tried to call lazy take_while without a block" unless block
      __chain(:take_while) {|out|
        __each_element {|val, packed|
          if packed ? block.call(*val) : block.call(val)
            out.call(val, packed)
          else
            break
          end
        }
      }
    end

    #
    # call-seq:
    #   lazy.flat_map {|obj| block } -> lazy_enumerator
    #   lazy.collect_concat {|obj| block } -> lazy_enumerator
    #
    # Like Enumerable#flat_map, but chains operation to be lazy-evaluated.
    # Besides an array, a result that is itself lazy (responds to +each+
    # and +force+) is flattened.
    #
    #   ["foo", "bar"].lazy.flat_map {|i| i.each_char.lazy}.force
    #   #=> ["f", "o", "o", "b", "a", "r"]
    #
    def flat_map(&block)
      raise ArgumentError, "tried to call lazy flat_map without a block" unless block
      __chain(:flat_map) {|out|
        __each_element {|val, packed|
          result = packed ? block.call(*val) : block.call(val)
          if Array === result
            result.each {|x| out.call(x, false) }
          elsif result.respond_to?(:each) && result.respond_to?(:force)
            result.each {|*vals| out.call(vals.__svalue, vals.size > 1) }
          else
            out.call(result, false)
          end
        }
      }
    end
    alias collect_concat flat_map

    #
    # call-seq:
    #   lazy.zip(arg, ...) -> lazy_enumerator
    #   lazy.zip(arg, ...) {|arr| block } -> lazy_enumerator
    #
    # Like Enumerable#zip, but chains operation to be lazy-evaluated.
    # However, if a block is given to zip, values are enumerated immediately.
    #
    #   (1..Float::INFINITY).lazy.zip(('a'..'z').cycle).first(3)
    #   #=> [[1, "a"], [2, "b"], [3, "c"]]
    #
    def zip(*args, &block)
      args.each {|a|
        unless a.respond_to?(:each)
          raise TypeError, "wrong argument type #{a.class} (must respond to :each)"
        end
      }
      __chain(:zip, args, -> { size }) {|out|
        enums = args.map {|a| a.to_enum}
        __each_element {|val, packed|
          ary = [val]
          enums.each {|e|
            begin
              ary << e.next
            rescue StopIteration
              ary << nil
            end
          }
          if block
            out.call(block.call(ary), false)
          else
            out.call(ary, false)
          end
        }
      }
    end

    #
    # call-seq:
    #   lazy.chunk {|obj| block } -> lazy_enumerator
    #
    # Like Enumerable#chunk, but the result is lazy as well.
    #
    #   (1..Float::INFINITY).lazy.chunk {|i| i.div(3) }.map {|_, a| a }.first(2)
    #   #=> [[1, 2], [3, 4, 5]]
    #
    def chunk(&block)
      super.lazy
    end

    #
    # call-seq:
    #   lazy.chunk_while {|before, after| block } -> lazy_enumerator
    #
    # Like Enumerable#chunk_while, but the result is lazy as well.
    #
    #   (1..Float::INFINITY).lazy.chunk_while {|_, i| i % 3 != 0 }.map {|a| a.sum }.first(2)
    #   #=> [3, 12]
    #
    def chunk_while(&block)
      super.lazy
    end

    #
    # call-seq:
    #   lazy.slice_before(pattern) -> lazy_enumerator
    #   lazy.slice_before {|obj| block } -> lazy_enumerator
    #
    # Like Enumerable#slice_before, but the result is lazy as well.
    #
    #   (1..Float::INFINITY).lazy.slice_before {|i| i % 3 == 0 }.map {|a| a.sum }.first(2)
    #   #=> [3, 12]
    #
    def slice_before(*args, &block)
      super.lazy
    end

    #
    # call-seq:
    #   lazy.slice_after(pattern) -> lazy_enumerator
    #   lazy.slice_after {|obj| block } -> lazy_enumerator
    #
    # Like Enumerable#slice_after, but the result is lazy as well.
    #
    #   (1..Float::INFINITY).lazy.slice_after {|i| i % 3 == 0 }.map {|a| a.sum }.first(2)
    #   #=> [6, 15]
    #
    def slice_after(*args, &block)
      super.lazy
    end

    #
    # call-seq:
    #   lazy.uniq -> lazy_enumerator
    #   lazy.uniq {|item| block } -> lazy_enumerator
    #
    # Like Enumerable#uniq, but chains operation to be lazy-evaluated.
    #
    #   (1..Float::INFINITY).lazy.map {|i| i % 3}.uniq.first(3)
    #   #=> [1, 2, 0]
    #
    def uniq(&block)
      __chain(:uniq) {|out|
        hash = {}
        __each_element {|val, packed|
          if block
            v = block.call(val)
          else
            v = val
          end
          unless hash.include?(v)
            out.call(val, packed)
            hash[v] = val
          end
        }
      }
    end

    #
    # call-seq:
    #   lazy.tap_each {|obj| block } -> lazy_enumerator
    #
    # Yields each element to the block for side effects (e.g. logging,
    # debugging) and passes it through unmodified.
    #
    #   (1..Float::INFINITY).lazy
    #     .tap_each {|i| puts "saw: #{i}" }
    #     .select(&:even?)
    #     .first(3)
    #   #=> [2, 4, 6]  (prints "saw: 1", "saw: 2", ... along the way)
    #
    def tap_each(&block)
      raise ArgumentError, "tried to call lazy tap_each without a block" unless block
      __chain(:tap_each) {|out|
        __each_element {|val, packed|
          block.call(val)
          out.call(val, packed)
        }
      }
    end

    #
    # call-seq:
    #   lazy.with_index(offset = 0) {|(*args), idx| block } -> lazy_enumerator
    #   lazy.with_index(offset = 0) -> lazy_enumerator
    #
    # Like Enumerator#with_index, but chains operation to be lazy-evaluated.
    # Without a block, the value and its index are yielded as a pair.
    #
    #   (1..Float::INFINITY).lazy.with_index.map {|x, i| x * i }.first(3)
    #   #=> [0, 2, 6]
    #
    def with_index(offset=0, &block)
      offset = offset.nil? ? 0 : Integer.__ensure(offset)
      __chain(:with_index, [offset], -> { size }) {|out|
        n = offset
        __each_element {|val, packed|
          if block
            block.call(val, n)
            out.call(val, false)
          else
            out.call([val, n], false)
          end
          n += 1
        }
      }
    end

    def each_with_index(&block)
      with_index(0, &block)
    end

    #
    # call-seq:
    #   lazy.force -> array
    #
    # Forces lazy evaluation and returns an array containing the values
    # enumerated by the lazy enumerator. This is an alias for to_a.
    #
    #   (1..Float::INFINITY).lazy.take(3).force
    #   #=> [1, 2, 3]
    #
    alias force to_a

    #
    # call-seq:
    #   lazy.eager -> enumerator
    #
    # Returns an Enumerator of the same elements that is not lazy: its #map,
    # #select and so on return arrays. Nothing is enumerated until then.
    #
    #   (1..Float::INFINITY).lazy.map {|i| i * 2 }.take(3).eager.map {|i| i + 1 }
    #   #=> [3, 5, 7]
    #
    def eager
      Enumerator.new(self)
    end
  end
end
