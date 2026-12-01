// Created by Claude Code
// Checked by Florian Mantz
package owl.net

import owl.util.Units

/** The ports `from` to `to`, both included. */
final case class PortRange(from: Int, to: Int):
  def size: Int = to - from + 1

  override def toString: String = if from == to then from.toString else s"$from-$to"

/** The ports a scan probes. */
enum PortSpec:
  /** The built-in list, [[Services.common]]. */
  case Common

  /** Every port, 1–65535. */
  case All

  /** Explicit ports and ranges, merged: sorted, without overlaps, and adjacent ranges joined. */
  case Custom(ranges: Vector[PortRange])

  /** The ports to probe, ascending and without duplicates. */
  def ports: Vector[Int] = this match
    case Common         => Services.common
    case All            => (PortSpec.MinPort to PortSpec.MaxPort).toVector
    case Custom(ranges) => ranges.flatMap(r => r.from to r.to)

  /** The number of [[ports]]. */
  def count: Int = this match
    case Common         => Services.common.size
    case All            => PortSpec.MaxPort
    case Custom(ranges) => ranges.iterator.map(_.size).sum

  /** The spec in the form [[PortSpec.parse]] reads back: `common`, `all` or e.g. `22,80,8000-8100`. */
  def text: String = this match
    case Common         => "common"
    case All            => "all"
    case Custom(ranges) => ranges.mkString(",")

  /** A short description for the status area, e.g. `common (100 ports)` or `22,80,8000-8100 (103 ports)`. */
  def describe: String = this match
    case All => s"all (${PortSpec.MinPort}–${PortSpec.MaxPort})"
    case _   => s"$text (${Units.grouped(count.toLong)} ${if count == 1 then "port" else "ports"})"

object PortSpec:
  val MinPort = 1
  val MaxPort = 65535

  /** Parses `common`, `all` (both case-insensitive) or a comma list of ports and ranges such as `22,80,8000-8100`.
    * Spaces around entries are ignored; an error names the offending entry.
    */
  def parse(s: String): Either[String, PortSpec] =
    val text = s.trim
    text.toLowerCase match
      case ""       => Left("no ports given; use e.g. 22,80,8000-8100, common or all")
      case "common" => Right(Common)
      case "all"    => Right(All)
      case _        =>
        val tokens = text.split(",", -1).toVector.map(_.trim)
        if tokens.exists(_.isEmpty) then Left(s"empty entry in port list \"$text\"")
        else
          val parsed = tokens.map(range)
          parsed.collectFirst { case Left(err) => err } match
            case Some(err) => Left(err)
            case None      => Right(Custom(merge(parsed.collect { case Right(r) => r })))

  private def range(token: String): Either[String, PortRange] =
    token.indexOf('-') match
      case -1 =>
        number(token) match
          case None                   => Left(s"invalid port \"$token\"")
          case Some(p) if !inRange(p) => Left(s"port \"$token\" is out of range ($MinPort–$MaxPort)")
          case Some(p)                => Right(PortRange(p, p))
      case i =>
        (number(token.take(i).trim), number(token.drop(i + 1).trim)) match
          case (Some(a), Some(b)) if !inRange(a) || !inRange(b) =>
            Left(s"port range \"$token\" is out of range ($MinPort–$MaxPort)")
          case (Some(a), Some(b)) if a > b => Left(s"port range \"$token\" starts above its end")
          case (Some(a), Some(b))          => Right(PortRange(a, b))
          case _                           => Left(s"invalid port range \"$token\"")

  /** A non-empty run of ASCII digits as a number; anything above [[MaxPort]] gives `MaxPort + 1`. */
  private def number(s: String): Option[Int] =
    if s.isEmpty || !s.forall(c => c >= '0' && c <= '9') then None
    else
      val digits = s.dropWhile(_ == '0')
      Some(if digits.length > 5 then MaxPort + 1 else if digits.isEmpty then 0 else digits.toInt)

  private def inRange(p: Int): Boolean = p >= MinPort && p <= MaxPort

  /** Sorts `ranges` and joins those that overlap or touch. */
  private def merge(ranges: Vector[PortRange]): Vector[PortRange] =
    ranges.sortBy(_.from).foldLeft(Vector.empty[PortRange]) { (acc, r) =>
      acc.lastOption match
        case Some(last) if r.from <= last.to + 1 => acc.init :+ PortRange(last.from, last.to.max(r.to))
        case _                                   => acc :+ r
    }
