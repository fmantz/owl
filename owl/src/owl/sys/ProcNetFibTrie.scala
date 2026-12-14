// Created by Claude Code
// Checked by Florian Mantz
package owl.sys

import owl.net.Ipv4

/** Parses `/proc/net/fib_trie`, the kernel's routing tables as a trie. */
object ProcNetFibTrie:
  /** The addresses of this machine, in table order without duplicates: the leaves (`|-- a.b.c.d`) with a
    * `/32 host LOCAL` entry. Each appears in both the Main and the Local table; other lines are skipped.
    *
    * The lines are consumed only as far as the result is, since a router's tables can have a million routes: a lookup
    * stops at the address it looks for, and only the leaf lines and the `LOCAL` entries are split into fields.
    */
  def localAddresses(lines: Iterator[String]): Iterator[Ipv4] =
    var leaf = Option.empty[Ipv4]
    lines.flatMap { line =>
      val t = line.trim
      if t.startsWith("|--") then
        leaf = ProcNet.fields(t) match
          case Vector("|--", addr) => Ipv4.parse(addr).toOption
          case _                   => None
        None
      else if t.startsWith("/") then
        if t.endsWith("LOCAL") && ProcNet.fields(t) == Vector("/32", "host", "LOCAL") then leaf else None
      else
        leaf = None
        None
    }.distinct
