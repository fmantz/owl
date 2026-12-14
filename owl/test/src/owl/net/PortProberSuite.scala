// Created by Claude Code
// Checked by Florian Mantz
package owl.net

import java.net.{InetAddress, ServerSocket}

import owl.sys.Posix

class PortProberSuite extends munit.FunSuite:
  private val localhost = Ipv4.of(127, 0, 0, 1)

  private def listen(backlog: Int = 1): ServerSocket =
    ServerSocket(0, backlog, InetAddress.getByAddress(localhost.bytes))

  test("SocketProber finds a listening port open and a closed one refused"):
    val server = listen()
    try assertEquals(SocketProber.probe(localhost, server.getLocalPort, 1000), ProbeResult.Open)
    finally server.close()
    val closed =
      val s = listen()
      try s.getLocalPort
      finally s.close()
    assertEquals(SocketProber.probe(localhost, closed, 1000), ProbeResult.Refused)

  test("a port whose server speaks first or closes at once is open, not refused"):
    // Scala Native's Socket.connect took a socket that is readable once connected, as these are, for a refused one
    // a backlog for all probes: a full accept queue drops the SYN, and the connect times out
    val server = listen(backlog = 32)
    val serving = Thread(() =>
      try
        while true do
          val client = server.accept()
          try client.getOutputStream.write("SSH-2.0-test\r\n".getBytes("US-ASCII"))
          finally client.close()
      catch case _: java.io.IOException => ()
    )
    serving.setDaemon(true)
    serving.start()
    try
      val results = Vector.fill(20)(SocketProber.probe(localhost, server.getLocalPort, 1000))
      assertEquals(results, Vector.fill(20)(ProbeResult.Open))
    finally server.close()

  test("the connect's error number gives the result: refused, timed out, or any other error by its text"):
    assertEquals(SocketProber.outcome(Right(())), ProbeResult.Open)
    assertEquals(SocketProber.outcome(Left(Posix.ConnectionRefused)), ProbeResult.Refused)
    assertEquals(SocketProber.outcome(Left(Posix.TimedOut)), ProbeResult.Timeout)
    assertEquals(SocketProber.outcome(Left(113)), ProbeResult.Error("No route to host"))

  test("a connect that gets no answer in time is a timeout"):
    // never accepted: once the accept queue is full, the kernel drops further SYNs
    val server = listen()
    try
      val results = Vector.fill(4)(SocketProber.probe(localhost, server.getLocalPort, 100))
      assertEquals(results.last, ProbeResult.Timeout)
    finally server.close()

  test("only open and refused prove a host alive"):
    assertEquals(
      List(ProbeResult.Open, ProbeResult.Refused, ProbeResult.Timeout, ProbeResult.Error("x")).map(_.isAlive),
      List(true, true, false, false)
    )

  test("InetResolver never gives the address itself as the name"):
    assert(!InetResolver.reverse(localhost).contains("127.0.0.1"))
