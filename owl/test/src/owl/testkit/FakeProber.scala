// Created by Claude Code
// Checked by Florian Mantz
package owl.testkit

import java.util.concurrent.ConcurrentLinkedQueue
import java.util.concurrent.atomic.AtomicInteger

import scala.jdk.CollectionConverters.*

import owl.net.{Ipv4, PortProber, ProbeResult}

/** A [[PortProber]] that answers from `results` and with `default` for every other port, after `delayMs`. It records
  * the probes and the most probes that were in flight at once.
  */
final class FakeProber(
    results: Map[(Ipv4, Int), ProbeResult],
    default: ProbeResult = ProbeResult.Timeout,
    delayMs: Long = 0
) extends PortProber:
  private val inFlight = AtomicInteger(0)
  private val peak = AtomicInteger(0)
  private val begun = AtomicInteger(0)
  private val log = ConcurrentLinkedQueue[(Ipv4, Int)]()

  def probe(ip: Ipv4, port: Int, timeoutMs: Int): ProbeResult =
    begun.incrementAndGet()
    peak.accumulateAndGet(inFlight.incrementAndGet(), (a, b) => a.max(b))
    try
      if delayMs > 0 then Thread.sleep(delayMs)
      log.add((ip, port))
      results.getOrElse((ip, port), default)
    finally inFlight.decrementAndGet()

  /** The number of probes begun so far, also those still running. */
  def started: Int = begun.get

  /** The finished probes in the order they finished. */
  def probes: Vector[(Ipv4, Int)] = log.asScala.toVector

  /** The most probes that ran at the same time. */
  def maxInFlight: Int = peak.get
