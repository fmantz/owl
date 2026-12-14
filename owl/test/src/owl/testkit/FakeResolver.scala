// Created by Claude Code
// Checked by Florian Mantz
package owl.testkit

import java.util.concurrent.ConcurrentLinkedQueue

import scala.jdk.CollectionConverters.*

import owl.net.{Ipv4, Resolver}

/** A [[Resolver]] that knows the names in `names` and records every lookup. */
final class FakeResolver(names: Map[Ipv4, String] = Map.empty) extends Resolver:
  private val log = ConcurrentLinkedQueue[Ipv4]()

  def reverse(ip: Ipv4): Option[String] =
    log.add(ip)
    names.get(ip)

  /** The addresses looked up so far. */
  def lookups: Vector[Ipv4] = log.asScala.toVector
