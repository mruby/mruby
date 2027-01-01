assert('UDPSocket.new') do
  s = UDPSocket.new
  assert_true(s.is_a? UDPSocket)
  s.close
  true
end

assert('UDPSocket.new(AF_INET6)') do
  # A kernel built without IPv6, or booted with ipv6.disable=1, fails
  # socket(AF_INET6, SOCK_DGRAM, 0) with EAFNOSUPPORT. That is the host
  # reporting it has no IPv6, not UDPSocket misbehaving, so skip rather
  # than let the exception escape and be counted as a crash - the same
  # shape as the rescue-then-skip in mruby-io's File tests.
  #
  # Separate from the AF_INET case above on purpose: sharing one assert
  # meant that a host without IPv6 lost the IPv4 coverage as well.
  # EAFNOSUPPORT specifically, not any failure: every other errno from
  # socket() is a real fault and should still fail the run. Naming it
  # needs Errno, which is why mrbgem.rake takes mruby-errno as a test
  # dependency - without it this raises a RuntimeError that spells the
  # errno as a bare number, and there is no class to match on.
  begin
    s = UDPSocket.new(Socket::AF_INET6)
  rescue Errno::EAFNOSUPPORT => e
    skip e.message
  end
  assert_true(s.is_a? UDPSocket)
  s.close
  true
end

assert('UDPSocket#puts sends a line and its newline together') do
  skip "IO#puts takes no Winsock handle" if SocketTest.win?
  s = UDPSocket.new
  c = UDPSocket.new
  begin
    s.bind("127.0.0.1", 0)
    c.connect("127.0.0.1", s.addr[1])
    c.puts "a", "b\n", nil, ["c" * 300]
    assert_equal ["a\n", "b\n", "\n", "c" * 300 + "\n"], Array.new(4) { s.recvfrom(400)[0] }
  ensure
    c.close
    s.close
  end
end

#assert('UDPSocket#connect') do
#assert('UDPSocket#send') do
#assert('UDPSocket#recv') do

#assert('UDPSocket#bind') do
assert('UDPSocket#recvfrom_nonblock') do
  skip "left out on Windows" if SocketTest.win?
  s = UDPSocket.new
  begin
    s.bind("127.0.0.1", 0)
    assert_raise(IO::EAGAINWaitReadable) { s.recvfrom_nonblock(10) }
    assert_equal :wait_readable, s.recvfrom_nonblock(10, exception: false)
    s.send("abc", 0, "127.0.0.1", s.addr[1])
    IO.select([s])
    assert_equal "abc", s.recvfrom_nonblock(10)[0]
  ensure
    s.close
  end
end
