require 'open3'

# exec replaces the process with another program, and the scheduler tick
# must not follow it there: an interval timer survives execve, its SIGALRM
# arrives in the new program, whose handler did not survive, and kills it.
# The program here outlives many ticks. It takes mruby-process for exec and
# a POSIX `sleep`.
assert('exec outlives the scheduler tick') do
  skip "POSIX only" if target_win?
  out, = Open3.capture2(*cmd_list("mruby"), "-e", "print defined?(Process) && Process.respond_to?(:exec)")
  skip "needs Process.exec (mruby-process)" unless out == "true"

  _out, err, stat = Open3.capture3(*cmd_list("mruby"), "-e", 'exec "sleep", "0.2"')
  assert_equal "", err
  assert_true stat.success?, "exit status #{stat.inspect}"
end

# fork leaves the child no ticker thread; the child starts its own, so a
# task that sleeps there wakes up. It takes mruby-process for fork.
assert('a forked child ticks') do
  skip "POSIX only" if target_win?
  out, = Open3.capture2(*cmd_list("mruby"), "-e", "print defined?(Task) && defined?(Process) && Process.respond_to?(:fork)")
  skip "needs Task and Process.fork (mruby-process)" unless out == "true"

  code = 'pid = Process.fork { Task.new { sleep 0.05; print "woke" }; Task.run }; Process.wait(pid)'
  out, err, stat = Open3.capture3(*cmd_list("mruby"), "-e", code)
  # LeakSanitizer in the child still lists the parent's ticker thread,
  # which fork did not copy, and says so on exit
  err = err.lines.reject { |l| l.include?("was not suspended. False leaks are possible.") }.join
  assert_equal "", err
  assert_equal "woke", out
  assert_true stat.success?, "exit status #{stat.inspect}"
end
