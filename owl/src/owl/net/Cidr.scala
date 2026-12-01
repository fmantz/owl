// Created by Claude Code
// Checked by Florian Mantz
package owl.net

/** An IPv4 subnet such as `192.168.1.0/24`. The host bits of `network` are always zero. */
final case class Cidr private (network: Ipv4, prefix: Int):
  /** The netmask as 32 bits, e.g. `0xffffff00` for a /24. */
  def mask: Int = Cidr.maskOf(prefix)

  /** The last address of the subnet. */
  def broadcast: Ipv4 = Ipv4(network.bits | ~mask)

  /** True if `ip` lies in this subnet. */
  def contains(ip: Ipv4): Boolean = (ip.bits & mask) == network.bits

  /** The number of addresses [[hosts]] yields, e.g. 254 for a /24. */
  def size: Long = if prefix >= 31 then 1L << (32 - prefix) else (1L << (32 - prefix)) - 2

  /** The scannable addresses in ascending order: all but the network and broadcast address for /0–/30, both addresses
    * of a /31 (RFC 3021), and the single address of a /32.
    */
  def hosts: Iterator[Ipv4] =
    val first = network.toLong
    val last = broadcast.toLong
    val (from, to) = if prefix >= 31 then (first, last) else (first + 1, last - 1)
    Iterator.iterate(from)(_ + 1).takeWhile(_ <= to).map(Ipv4.fromLong)

  override def toString: String = s"$network/$prefix"

object Cidr:
  /** The shortest prefix owl scans: a /16 already has 65 534 hosts. */
  val MinScanPrefix = 16

  /** The subnet of `ip` with the given prefix length (0–32); the host bits are cleared. */
  def of(ip: Ipv4, prefix: Int): Either[String, Cidr] =
    if prefix < 0 || prefix > 32 then Left(s"prefix /$prefix is out of range (0–32)")
    else Right(new Cidr(Ipv4(ip.bits & maskOf(prefix)), prefix))

  /** The subnet of `ip` with the netmask `mask`, e.g. `255.255.255.0`; the mask's one bits must be contiguous. */
  def withMask(ip: Ipv4, mask: Ipv4): Either[String, Cidr] =
    val prefix = Integer.bitCount(mask.bits)
    if maskOf(prefix) != mask.bits then Left(s"netmask $mask is not contiguous") else of(ip, prefix)

  /** Parses `192.168.1.0/24`, clearing the host bits (`192.168.1.77/24` is `192.168.1.0/24`). Prefixes below
    * [[MinScanPrefix]] are rejected as too large to scan.
    */
  def parse(s: String): Either[String, Cidr] =
    val text = s.trim
    text.indexOf('/') match
      case -1 => Left(s"invalid subnet \"$text\": missing the prefix length, e.g. 192.168.1.0/24")
      case i  =>
        val digits = text.drop(i + 1)
        if digits.isEmpty || digits.length > 3 || !digits.forall(c => c >= '0' && c <= '9') then
          Left(s"invalid subnet \"$text\": prefix \"$digits\" is not a number 0–32")
        else
          val prefix = digits.toInt
          if prefix > 32 then Left(s"invalid subnet \"$text\": prefix /$prefix is above /32")
          else Ipv4.parse(text.take(i)).flatMap(of(_, prefix)).flatMap(scannable)

  /** `cidr` if owl can scan it, i.e. its prefix is at least [[MinScanPrefix]]. */
  def scannable(cidr: Cidr): Either[String, Cidr] =
    if cidr.prefix < MinScanPrefix then Left(s"subnet too large (max /$MinScanPrefix): $cidr") else Right(cidr)

  private def maskOf(prefix: Int): Int = if prefix == 0 then 0 else -1 << (32 - prefix)
