module Process
  # A command line with one of these goes to the shell, as it does in CRuby
  SHELL_META = "*?{}[]<>()~&|\\$;'`\"\n#"
  # and one whose first word is a reserved word or a special builtin, which
  # no program on the PATH stands for
  SHELL_WORDS = %w[
    ! . : break case continue do done elif else esac eval exec exit export
    fi for if in readonly return set shift then times trap unset until while
  ]
  private_constant :SHELL_META, :SHELL_WORDS

  ##
  # call-seq:
  #   Process.spawn([env,] command [, options])            -> pid
  #   Process.spawn([env,] program, arg1, ... [, options]) -> pid
  #
  # Starts a child process running the command and returns its pid without
  # waiting for it; Process.wait reaps it.  A single _command_ is a command
  # line, run by the shell when it has a shell metacharacter, a reserved
  # word or an assignment, and as words otherwise; with arguments,
  # _program_ is found through PATH and run without a shell.  _program_
  # can be <code>[program, argv0]</code>.
  #
  # _env_ is a Hash of String names to the String values the child gets,
  # or nil to remove a name.  The options redirect the child's descriptors:
  # the key is <code>:in</code>, <code>:out</code>, <code>:err</code>, an
  # Integer, an IO or an Array of them, and the value is one of
  #
  # - an IO, an Integer, or <code>:in</code>, <code>:out</code> or
  #   <code>:err</code>: that descriptor of this process
  # - a String: a path, opened to read for <code>:in</code> and to write
  #   otherwise
  # - <code>[path, mode]</code> or <code>[path, mode, perm]</code>, the mode
  #   one of "r", "w", "a" with an optional "+"
  # - <code>[:child, fd]</code>: the child's own descriptor, after the
  #   other redirections
  # - <code>:close</code>
  #
  # With <code>unsetenv_others: true</code> the child gets the variables of
  # _env_ and no others.
  #
  # Raises SystemCallError when the child cannot be started.
  #
  #   pid = Process.spawn("echo", "hi", out: "/tmp/hi")
  #   Process.wait(pid)
  def self.spawn(*args)
    __spawn(*__spawn_args(args), true)
  end

  # The arguments of Process.spawn as Process.__spawn takes them:
  # [env, unsetenv_others, program, argv, redirections].  The program is also the name
  # CRuby gives the command in a message: the command line the shell runs,
  # or the program otherwise.
  def self.__spawn_args(args)
    args = args.dup
    opts = args.last.is_a?(Hash) && args.size > 1 ? args.pop : nil
    env = args.first.is_a?(Hash) ? __spawn_env(args.shift) : nil
    raise ArgumentError, "wrong number of arguments (given 0, expected 1+)" if args.empty?
    prog, argv = __spawn_argv(args)
    [env, __spawn_unsetenv_others(opts), prog, argv, __spawn_redirects(opts)]
  end

  def self.__spawn_unsetenv_others(opts)
    value = opts && opts[:unsetenv_others]
    return value if value.nil? || value == true || value == false
    raise ArgumentError, "expected true or false as unsetenv_others: #{value}"
  end

  # [program, argv], with argv nil for a command line the shell runs
  def self.__spawn_argv(args)
    first = args[0]
    if first.is_a?(Array)
      raise ArgumentError, "wrong first argument" unless first.size == 2
      prog = __spawn_str(first[0])
      return [prog, [__spawn_str(first[1]), *args[1..]]]
    end
    prog = __spawn_str(first)
    return [prog, args.dup] if args.size > 1
    return [prog, nil] if __spawn_shell?(prog)
    words = __spawn_words(prog)
    words = [""] if words.empty?
    [words[0], words]
  end

  def self.__spawn_str(obj)
    return obj if obj.is_a?(String)
    raise TypeError, "no implicit conversion of #{obj.class} into String"
  end

  # The words of a command line, as CRuby splits one: only a space and a
  # tab part them, so a word keeps a carriage return or a form feed
  def self.__spawn_words(line)
    words = []
    start = nil
    i = 0
    n = line.bytesize
    while i < n
      b = line.getbyte(i)
      if b == 32 || b == 9
        if start
          words << line.byteslice(start, i - start)
          start = nil
        end
      elsif start.nil?
        start = i
      end
      i += 1
    end
    words << line.byteslice(start, n - start) if start
    words
  end

  def self.__spawn_shell?(cmd)
    # each metacharacter looked for in the whole line, rather than the line
    # read a character at a time, which is quadratic in a UTF-8 String
    i = 0
    n = SHELL_META.size
    while i < n
      return true if cmd.include?(SHELL_META[i])
      i += 1
    end
    first = __spawn_words(cmd)[0]
    !first.nil? && (first.include?("=") || SHELL_WORDS.include?(first))
  end

  def self.__spawn_env(env)
    env.map do |name, value|
      name = __spawn_str(name)
      raise ArgumentError, "environment name contains a equal : #{name}" if name.include?("=")
      [name, value.nil? ? nil : __spawn_str(value)]
    end
  end

  # The redirections of the options.  A path an Array key names is opened
  # once, for its first descriptor, and the others are copies of it.  The
  # redirections to the child's own descriptors come last, each after the
  # one that sets the descriptor it copies, so that they read what the
  # others left.
  def self.__spawn_redirects(opts)
    redirects = []
    later = []
    return redirects unless opts
    named = []
    opts.each do |key, value|
      next if key == :unsetenv_others
      fds = key.is_a?(Array) ? key.map { |k| __spawn_fd(k) } : [__spawn_fd(key)]
      if fds.include?(nil)
        raise ArgumentError, "wrong exec option symbol: #{key}" if key.is_a?(Symbol)
        raise ArgumentError, "wrong exec option"
      end
      next if fds.empty?
      fds.each do |fd|
        raise ArgumentError, "fd #{fd} specified twice" if named.include?(fd)
        named << fd
      end
      if value.is_a?(Array) && value[0] == :child
        src = value.size == 2 && __spawn_fd(value[1])
        raise ArgumentError, "wrong exec redirect action" unless src
        fds.each { |fd| later << [fd, :dup, src] }
      else
        # a path is read when :in is among the descriptors, as in CRuby
        read = fds.include?(0)
        first = __spawn_redirect(fds[0], value, read)
        redirects << first
        fds[1..].each do |fd|
          redirects << (first[1] == :open ? [fd, :dup, fds[0]] : __spawn_redirect(fd, value, read))
        end
      end
    end
    redirects + __spawn_order(later)
  end

  # The redirections to the child's own descriptors, each after the one
  # that sets the descriptor it copies.  A cycle raises, as in CRuby.
  def self.__spawn_order(later)
    ordered = []
    later = later.dup
    until later.empty?
      # the first whose source no other one left sets
      i = 0
      while i < later.size
        src = later[i][2]
        j = 0
        # one that copies itself is a cycle too
        j += 1 while j < later.size && later[j][0] != src
        break if j == later.size
        i += 1
      end
      if i == later.size
        raise ArgumentError, "cyclic child fd redirection from #{later[0][0]}"
      end
      ordered << later.delete_at(i)
    end
    ordered
  end

  # The descriptor a key or a redirection names, or nil
  def self.__spawn_fd(obj)
    case obj
    when :in then 0
    when :out then 1
    when :err then 2
    when Integer then obj
    else obj.respond_to?(:fileno) ? obj.fileno : nil
    end
  end

  def self.__spawn_redirect(fd, value, read)
    if value == :close
      [fd, :close]
    elsif value.is_a?(String)
      [fd, :open, value, read ? "r" : "w", 0644]
    elsif value.is_a?(Array)
      raise ArgumentError, "wrong exec redirect action" unless (1..3).include?(value.size)
      [fd, :open, __spawn_str(value[0]), value[1] || "r", value[2] || 0644]
    elsif (src = __spawn_fd(value))
      [fd, :dup, src]
    else
      raise ArgumentError, "wrong exec redirect action"
    end
  end
end

module Kernel
  module_function

  ##
  # call-seq:
  #   spawn([env,] command [, options])            -> pid
  #   spawn([env,] program, arg1, ... [, options]) -> pid
  #
  # Process.spawn.
  def spawn(*args)
    Process.spawn(*args)
  end

  ##
  # call-seq:
  #   system([env,] command [, options], exception: false)            -> true, false or nil
  #   system([env,] program, arg1, ... [, options], exception: false) -> true, false or nil
  #
  # Runs the command as Process.spawn does, waits for it, and answers true
  # when it exits with status 0, false when it fails, and nil when it could
  # not be run at all.  The status is left in <code>$?</code>.  With
  # <code>exception: true</code> a failure raises RuntimeError, and a
  # command that cannot be run raises SystemCallError, instead.
  #
  #   system("echo hi")          #=> true, writing "hi"
  #   system("exit 1")           #=> false
  #   system("no-such-command")  #=> nil
  def system(*args)
    exception = false
    if args.size > 1 && args.last.is_a?(Hash) && args.last.key?(:exception)
      opts = args.last.dup
      exception = opts.delete(:exception)
      args = args[0..-2]
      args << opts unless opts.empty?
    end
    spawn_args = Process.__spawn_args(args)
    prog = spawn_args[2]
    pid = Process.__spawn(*spawn_args, exception)
    return nil unless pid
    # the status of this child, not one another task leaves in $? meanwhile
    status = Process.waitpid2(pid)[1]
    return true if status.success?
    if exception
      # "pid 1234 exit 1" without the pid
      how = status.to_s
      how = how[(how.index(" ", 4) + 1)..]
      raise RuntimeError, "Command failed with #{how}: #{prog}"
    end
    false
  end
end
