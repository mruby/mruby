# IO.popen with what Process.spawn takes, in a build that has mruby-io
if Process.respond_to?(:__popen_io)
  class IO
    class << self
      alias __popen_command popen
      private :__popen_command

      ##
      # call-seq:
      #   IO.popen([env,] command, mode = "r" [, options])               -> io
      #   IO.popen([env,] command, mode = "r" [, options]) {|io| block } -> obj
      #
      # Runs the command as Process.spawn does, its standard output and
      # input being the other ends of the returned IO.  _command_ is a
      # command line, or an Array of a program and its arguments, run
      # without a shell; the Array can begin with an environment and end
      # with options, too.  "-" forks this program instead.
      #
      #   IO.popen(["echo", "$HOME *"]) {|io| io.read }  #=> "$HOME *\n"
      #   IO.popen({"X" => "1"}, "echo $X", &:read)      #=> "1\n"
      #   IO.popen("make", err: [:child, :out], &:read)
      def popen(*args, **opts, &block)
        env = args[0].is_a?(Hash) ? args.shift : nil
        unless (1..2).include?(args.size)
          raise ArgumentError, "wrong number of arguments (given #{args.size}, expected 1..2)"
        end
        command, mode = args
        if opts.key?(:mode)
          raise ArgumentError, "mode specified twice" unless mode.nil?
          mode = opts.delete(:mode)
        end
        mode = "r" if mode.nil?
        # mruby-io can be built without it
        unless respond_to?(:_popen)
          raise NotImplementedError, "popen is not supported on this platform"
        end
        if command == "-"
          raise NotImplementedError, "no environment for a forked child" if env
          return __popen_command(command, mode, **opts, &block)
        end

        args, opts = __popen_args(env, command, opts)
        io = __popen_spawn(args, mode, opts)
        return io unless block
        begin
          yield io
        ensure
          begin
            io.close unless io.closed?
          rescue IOError
            # nothing
          end
        end
      end

      private

      # The command as the arguments of Process.spawn, and the options
      def __popen_args(env, command, opts)
        return [env ? [env, command] : [command], opts] unless command.is_a?(Array)
        args = command.dup
        own_env = args[0].is_a?(Hash) ? args.shift : nil
        env ||= own_env
        if args.last.is_a?(Hash)
          own = args.pop
          own.each_key do |key|
            raise ArgumentError, "#{key} specified twice" if opts.key?(key)
          end
          opts = own.merge(opts)
        end
        raise ArgumentError, "wrong number of arguments (given 0, expected 1+)" if args.empty?
        # a program alone would be a command line there
        args[0] = [args[0], args[0]] if args.size == 1 && !args[0].is_a?(Array)
        args.unshift(env) if env
        [args, opts]
      end

      # A pipe whose end for the child, 0 to read or 1 to write, is none of
      # the descriptors _named_: a redirection of that one would come before
      # the child has its copy.  _pipes_ gets every end opened.
      def __popen_pipe(pipes, named, child)
        while true
          pipe = IO.pipe
          pipes << pipe[0] << pipe[1]
          return pipe unless named.include?(pipe[child].fileno)
        end
      end

      def __popen_spawn(args, mode, opts)
        if mode.is_a?(String)
          # as in CRuby, "r:BOM|UTF-8" skips no mark of a command, and for_fd
          # would read one before there is a child to write it
          colon = mode.index(":")
          while colon && mode[colon + 1, 4].upcase == "BOM|"
            mode = mode[0..colon] + mode[(colon + 5)..]
          end
          both = (colon ? mode[0, colon] : mode).include?("+")
          readable = both || mode[0] == "r"
          writable = both || !readable
        elsif mode.is_a?(Integer)
          access = mode & (File::WRONLY | File::RDWR)
          readable = access != File::WRONLY
          writable = access != File::RDONLY
        else
          raise TypeError, "no implicit conversion of #{mode.class} into String"
        end
        named = Process.__spawn_redirects(opts).map { |redirect| redirect[0] }
        raise ArgumentError, "fd 1 specified twice" if readable && named.include?(1)
        raise ArgumentError, "fd 0 specified twice" if writable && named.include?(0)
        # the pipes come after the other redirections, which name the
        # descriptors of this process
        opts = opts.dup
        pipes = []
        begin
          if readable
            out, child_out = __popen_pipe(pipes, named, 1)
            opts[1] = child_out
          end
          if writable
            child_in, into = __popen_pipe(pipes, named, 0)
            opts[0] = child_in
          end
          env, prog, argv, redirects = Process.__spawn_args(args + [opts])
          io = for_fd((out || into).fileno, mode, autoclose: false)
          pid = Process.__spawn(env, prog, argv, redirects, true)
          Process.__popen_io(io, pid, out && into ? into.fileno : -1)
          out.autoclose = false if out
          into.autoclose = false if into
          io
        ensure
          i = 0
          while i < pipes.size
            pipes[i].close
            i += 1
          end
        end
      end
    end
  end
end
