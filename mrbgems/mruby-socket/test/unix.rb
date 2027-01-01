unless SocketTest.win? || SocketTest.cygwin?

def unixserver_test_block
  path = SocketTest.tmppath
  File.unlink path rescue nil
  begin
    result = yield path
  ensure
    File.unlink path rescue nil
  end
  result
end

def with_unix_server
  unixserver_test_block do |path|
    UNIXServer.open(path) { |server|
      yield path, server
    }
  end
end

def with_unix_client
  with_unix_server do |path, server|
    UNIXSocket.open(path) do |csock|
      ssock = server.accept
      begin
        yield path, server, ssock, csock
      ensure
        ssock.close unless ssock.closed? rescue nil
      end
    end
  end
end

assert('UNIXServer.new') do
  unixserver_test_block do |path|
    server = UNIXServer.new(path)
    assert_true server.is_a? UNIXServer
    server.close
    File.unlink path

    s2 = nil
    result = UNIXServer.open(path) { |s1|
      assert_true s1.is_a? UNIXServer
      s2 = s1
      1234
    }
    assert_equal 1234, result
    assert_true s2.is_a? UNIXServer
    assert_true s2.closed?
  end
end

assert('writing to a socket whose peer is gone') do
  # it is an exception, not the end of the process
  %w[write puts print << syswrite send].each do |m|
    s1, s2 = UNIXSocket.pair
    begin
      s2.close
      args = m == "send" ? ["a", 0] : ["a"]
      assert_raise(Errno::EPIPE, m) { s1.__send__(m, *args) }
    ensure
      s1.close
    end
  end
end

assert('UNIXServer lets clients wait for accept') do
  with_unix_server do |path, server|
    socks = []
    begin
      10.times { socks << UNIXSocket.new(path) }
      assert_equal 10, socks.size
    ensure
      socks.each(&:close)
    end
  end
end

assert('UNIXServer#accept_nonblock') do
  with_unix_server do |path, server|
    assert_raise(IO::EAGAINWaitReadable) { server.accept_nonblock }
    assert_equal :wait_readable, server.accept_nonblock(exception: false)
    client = UNIXSocket.new(path)
    peer = server.accept_nonblock
    begin
      assert_kind_of UNIXSocket, peer
      assert_false SocketTest.nonblock?(peer.fileno)
    ensure
      peer.close
      client.close
    end
  end
end

assert('UNIXServer#addr') do
  with_unix_server do |path, server|
    assert_equal [ "AF_UNIX", path], server.addr
  end
end

assert('UNIXServer#path') do
  with_unix_server do |path, server|
    assert_equal path, server.path
  end
end

# assert('UNIXServer#peeraddr') - will raise a runtime exception

assert('UNIXServer#listen') do
  with_unix_server do |path, server|
    assert_equal 0, server.listen(1)
  end
end

assert('UNIXServer#sysaccept') do
  with_unix_server do |path, server|
    UNIXSocket.open(path) do |csock|
      begin
        fd = server.sysaccept
        assert_true fd.kind_of? Integer
      ensure
        IO._sysclose(fd) rescue nil
      end
    end
  end
end

assert('UNIXSocket.new') do
  with_unix_server do |path, server|
    c = UNIXSocket.new(path)
    assert_true c.is_a? UNIXSocket
    c.close
    true
  end
end

assert('UNIXSocket#addr') do
  with_unix_client do |path, server, ssock, csock|
    assert_equal [ "AF_UNIX", path ], ssock.addr
    assert_equal [ "AF_UNIX", "" ],   csock.addr
  end
end

assert('UNIXSocket#path') do
  with_unix_client do |path, server, ssock, csock|
    assert_equal path, ssock.path
    assert_equal "",   csock.path
  end
end

assert('UNIXSocket#peeraddr') do
  with_unix_client do |path, server, ssock, csock|
    assert_equal [ "AF_UNIX", ""   ], ssock.peeraddr
    assert_equal [ "AF_UNIX", path ], csock.peeraddr
  end
end

assert('UNIXSocket#recvfrom') do
  with_unix_client do |path, server, ssock, csock|
    str = "0123456789"
    ssock.send str, 0
    a = csock.recvfrom(8)
    assert_equal str[0, 8], a[0]
    assert_equal "AF_UNIX", a[1][0]
    # a[1][1] would be "" or something
  end
end

assert('Socket#recv and #recvfrom reject a negative length') do
  # A negative length must raise instead of allocating a tiny buffer and
  # passing a huge unsigned length to recv()/recvfrom(), which overflows the
  # heap (GHSA-qj89-7wc6-8hfr).
  with_unix_client do |path, server, ssock, csock|
    ssock.send "A" * 64, 0
    assert_raise(ArgumentError) { csock.recv(-1) }
    assert_raise(ArgumentError) { csock.recvfrom(-1) }
    # The raises happen before any data is consumed, so a valid read still works.
    assert_equal "A" * 8, csock.recv(8)
  end
end

# getpeereid(2) is compiled in only where the port declares
# MRB_HAL_SOCKET_HAS_GETPEEREID, which the POSIX port does on macOS and the
# BSDs. It answers for a connected Unix domain socket, and both ends of a
# pair belong to this process, so each reports the same credentials.
assert('BasicSocket#getpeereid on a socket pair') do
  a, b = UNIXSocket.socketpair
  begin
    if a.respond_to?(:getpeereid)
      ids = a.getpeereid
      assert_equal 2, ids.length
      assert_kind_of Integer, ids[0]
      assert_kind_of Integer, ids[1]
      assert_equal ids, b.getpeereid
    else
      assert_raise(NotImplementedError) { a.getpeereid }
    end
  ensure
    a.close rescue nil
    b.close rescue nil
  end
end

end # SocketTest.win?
