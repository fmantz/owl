// Created by Claude Code
// Checked by Florian Mantz
package owl.testkit

import owl.net.NetSource

/** A [[NetSource]] that returns fixed table texts; all default to the `proc/net_*` fixtures. */
final case class FakeNetSource(
    arp: Either[String, String] = Right(Fixtures.read("proc/net_arp")),
    route: Either[String, String] = Right(Fixtures.read("proc/net_route")),
    fib: Either[String, String] = Right(Fixtures.read("proc/net_fib_trie"))
) extends NetSource:
  def arpTable(): Either[String, String] = arp

  def routeTable(): Either[String, String] = route

  def fibTrie[A](read: Iterator[String] => A): Either[String, A] = fib.map(text => read(text.linesIterator))
