// Created by Claude Code
// Checked by Florian Mantz
package owl.net

/** An IPv4 address as its 32 bits; the first octet is the most significant byte. */
final case class Ipv4(bits: Int):
  /** The address as an unsigned number, e.g. for numeric sorting: `0.0.0.1` is 1, `255.255.255.255` is 4294967295. */
  def toLong: Long = bits.toLong & 0xffffffffL

  /** The four octets, first to last. */
  def octets: Vector[Int] = Vector(bits >>> 24, (bits >>> 16) & 0xff, (bits >>> 8) & 0xff, bits & 0xff)

  /** The four octets as bytes, first to last, as `java.net.InetAddress.getByAddress` takes them. */
  def bytes: Array[Byte] = octets.map(_.toByte).toArray

  /** True for `127.0.0.0/8`. */
  def isLoopback: Boolean = bits >>> 24 == 127

  /** The dotted-quad form, e.g. `192.168.1.10`. */
  def format: String = s"${bits >>> 24}.${(bits >>> 16) & 0xff}.${(bits >>> 8) & 0xff}.${bits & 0xff}"

  override def toString: String = format

object Ipv4:
  /** Orders addresses numerically, so `10.0.0.9` comes before `10.0.0.10`. */
  given Ordering[Ipv4] = Ordering.by(_.toLong)

  /** `127.0.0.1`, this machine's loopback address. */
  val Loopback: Ipv4 = Ipv4(0x7f000001)

  /** The address with the given octets; each is taken modulo 256. */
  def of(a: Int, b: Int, c: Int, d: Int): Ipv4 = Ipv4((a & 0xff) << 24 | (b & 0xff) << 16 | (c & 0xff) << 8 | d & 0xff)

  /** The address whose unsigned value is the low 32 bits of `value`. */
  def fromLong(value: Long): Ipv4 = Ipv4(value.toInt)

  /** Parses a dotted quad such as `192.168.1.10`: four decimal numbers 0–255 without leading zeros. */
  def parse(s: String): Either[String, Ipv4] =
    val text = s.trim
    def fail(why: String) = Left(s"invalid IPv4 address \"$text\": $why")
    val parts = text.split("\\.", -1)
    if parts.length != 4 then fail("expected four numbers like 192.168.1.10")
    else
      parts.find(p => p.isEmpty || p.length > 3 || !p.forall(c => c >= '0' && c <= '9')) match
        case Some(p) if p.isEmpty => fail("empty number")
        case Some(p)              => fail(s"\"$p\" is not a number 0–255")
        case None                 =>
          parts.find(p => p.length > 1 && p.charAt(0) == '0') match
            case Some(p) => fail(s"\"$p\" has a leading zero")
            case None    =>
              val n = parts.map(_.toInt)
              n.find(_ > 255) match
                case Some(v) => fail(s"$v is above 255")
                case None    => Right(of(n(0), n(1), n(2), n(3)))
