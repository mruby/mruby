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
