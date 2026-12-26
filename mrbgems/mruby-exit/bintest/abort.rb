require 'open3'

# Kernel#abort writes to the error output, so these run the mruby command.
def abort_run(code)
  out, err, stat = Open3.capture3(*cmd_list("mruby"), "-e", code)
  [out, err, stat.exitstatus]
end

def abort_mruby?
  File.exist?(cmd_bin("mruby"))
end

assert('abort writes its message and ends the program in failure') do
  skip "no mruby command" unless abort_mruby?
  out, err, status = abort_run('at_exit { puts "bye" }; abort "no luck"; puts "never"')
  assert_equal "bye\n", out
  assert_equal "no luck\n", err
  assert_equal 1, status
  assert_equal "one line\n", abort_run('abort "one line\n"')[1]
end

assert('abort without a message') do
  skip "no mruby command" unless abort_mruby?
  assert_equal ["", "", 1], abort_run('abort')
  _, err, status = abort_run('begin; raise "boom"; rescue; abort; end')
  assert_true err.include?("boom (RuntimeError)"), err
  assert_equal 1, status
end

assert('abort raises SystemExit with the message and the status') do
  skip "no mruby command" unless abort_mruby?
  code = 'begin; abort "no luck"; rescue SystemExit => e; puts e.message, e.status; end; ' \
         'begin; Kernel.abort; rescue SystemExit => e; puts e.message, e.status; end'
  out, _, status = abort_run(code)
  assert_equal "no luck\n1\nexit\n1\n", out
  assert_equal 0, status
end

assert('abort writes to $stderr') do
  skip "no mruby command" unless abort_mruby?
  code = 'e = Object.new; def e.puts(s) = STDOUT.puts("to puts: #{s}"); $stderr = e; abort "x"'
  out, err, _ = abort_run(code)
  assert_equal "to puts: x\n", out
  assert_equal "", err
  # the exception being rescued too
  out, err, _ = abort_run(code.sub('abort "x"', 'begin; raise "boom"; rescue; abort; end'))
  assert_true out.start_with?("to puts: "), out
  assert_true out.include?("boom (RuntimeError)"), out
  assert_equal "", err
end
