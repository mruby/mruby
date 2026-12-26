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

assert('raising a SystemExit without a usable status ends the program in failure') do
  skip "no mruby command" unless File.exist?(cmd_bin("mruby"))
  # an initialize that skips super leaves no status, in a copy as well
  quit = 'class Quit < SystemExit; def initialize; end; end; at_exit { puts "cleanup" }; '
  codes = {
    quit + 'raise Quit' => 'Quit',
    quit + 'raise Quit.new, "bye"' => 'bye (Quit)',
    quit + 'raise Quit.new.dup' => 'Quit',
  }
  %w[2**40 2**100].each do |status|
    # not every build has an Integer for it
    next unless system_exit_run(status)[2] == 0
    codes["at_exit { puts \"cleanup\" }; raise SystemExit.new(#{status})"] = 'SystemExit'
  end
  codes.each do |code, report|
    out, err, status = system_exit_run(code)
    assert_equal ["cleanup", 1], [out.chomp, status], code
    assert_include err, report, code
  end
end
