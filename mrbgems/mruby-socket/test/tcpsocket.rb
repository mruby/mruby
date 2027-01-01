assert('TCPServer#accept_nonblock') do
  skip "left out on Windows" if SocketTest.win?
  server = TCPServer.new("127.0.0.1", 0)
  client = peer = nil
  begin
    e = assert_raise(IO::EAGAINWaitReadable) { server.accept_nonblock }
    assert_kind_of IO::WaitReadable, e
    assert_kind_of Errno::EAGAIN, e
    assert_equal :wait_readable, server.accept_nonblock(exception: false)

    client = TCPSocket.new("127.0.0.1", server.addr[1])
    IO.select([server])
    peer = server.accept_nonblock
    assert_kind_of TCPSocket, peer
    # only the accept was not to block
    assert_false SocketTest.nonblock?(server.fileno)
    assert_false SocketTest.nonblock?(peer.fileno)

    assert_raise(IO::EAGAINWaitReadable) { peer.recv_nonblock(10) }
    assert_equal :wait_readable, peer.recv_nonblock(10, exception: false)
    client.write "abc"
    IO.select([peer])
    assert_equal "abc", peer.recv_nonblock(10)
  ensure
    peer.close if peer
    client.close if client
    server.close
  end
end

assert('Socket#accept_nonblock and #connect_nonblock') do
  skip "left out on Windows" if SocketTest.win?
  server = Socket.new(Socket::AF_INET, Socket::SOCK_STREAM, 0)
  client = Socket.new(Socket::AF_INET, Socket::SOCK_STREAM, 0)
  peer = nil
  begin
    server.bind(Socket.sockaddr_in(0, "127.0.0.1"))
    server.listen(1)
    assert_raise(IO::EAGAINWaitReadable) { server.accept_nonblock }
    assert_equal :wait_readable, server.accept_nonblock(exception: false)

    begin
      client.connect_nonblock(server.getsockname)
    rescue IO::WaitWritable => e
      # a connection to the same host may be there at once
      assert_kind_of IO::EINPROGRESSWaitWritable, e
      assert_kind_of Errno::EINPROGRESS, e
    end
    IO.select([server])
    peer, = server.accept_nonblock
    assert_false SocketTest.nonblock?(peer.fileno)
  ensure
    peer.close if peer
    client.close
    server.close
  end
end

#assert('TCPSocket.gethostbyname') do
#assert('TCPSocket.new') do
#assert('TCPSocket#close') do
#assert('TCPSocket#write') do
