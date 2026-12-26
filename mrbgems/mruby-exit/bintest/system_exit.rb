require 'open3'

# How the program ends is the mruby command's to say, so these run it.
def system_exit_run(code)
  out, err, stat = Open3.capture3(*cmd_list("mruby"), "-e", code)
  [out, err, stat.exitstatus]
end

assert('raising a SystemExit ends the program as exit does') do
  skip "no mruby command" unless File.exist?(cmd_bin("mruby"))
  assert_equal ["", "", 3], system_exit_run('raise SystemExit.new(3, "bye")')
  assert_equal ["", "", 1], system_exit_run('raise SystemExit.new(false)')
  assert_equal ["", "", 0], system_exit_run('raise SystemExit')
  assert_equal ["", "", 0], system_exit_run('raise SystemExit, "bye"')
  assert_equal ["", "", 4], system_exit_run('class Quit < SystemExit; def initialize = super(4); end; raise Quit')
  assert_equal ["", "", 5], system_exit_run('at_exit { raise SystemExit.new(5) }')
  assert_equal ["", "", 6], system_exit_run('begin; exit 6; rescue SystemExit => e; raise e; end')
  assert_equal ["", "", 7], system_exit_run('raise SystemExit.new(7), "bye"')
end

assert('a SystemExit without a usable status ends the program in failure') do
  skip "no mruby command" unless File.exist?(cmd_bin("mruby"))
  # not in an abort, which would leave out the at_exit blocks
  bye = 'at_exit { puts "bye" }; '
  assert_equal ["bye\n", "", 1], system_exit_run(bye + 'e = SystemExit.new; e.instance_variable_set(:@status, "x"); raise e')
  assert_equal ["bye\n", "", 1], system_exit_run(bye + 'class Quit < SystemExit; def initialize; end; end; raise Quit.new, "x"')
  assert_equal ["bye\n", "", 1], system_exit_run(bye + 'raise SystemExit.new((1 << 100 rescue false))')
  assert_equal ["bye\n", "", 1], system_exit_run(bye + 'raise SystemExit.new((1 << 40 rescue false))')
end
