// Created by Claude Code
// Checked by Florian Mantz
package owl.ui

/** A pure decoder from raw terminal input bytes to [[Key]]s.
  *
  * `pending` holds the bytes of a key that is not complete yet: an ESC that may start a sequence, a CSI (`ESC [`) or
  * SS3 (`ESC O`) sequence, or a multi-byte UTF-8 character. The runtime feeds every byte it reads and calls [[flush]]
  * when no byte arrived for about 30 ms, which resolves a lone ESC.
  *
  * Bracketed paste (`ESC[200~` text `ESC[201~`) decodes to one [[Key.Paste]] of the keys of the text; `paste` collects
  * the text until the end marker. Text beyond [[KeyDecoder.MaxPaste]] bytes is dropped. Once [[flush]] ends a paste
  * whose end marker has not come yet, the decoder drains: it drops the rest of that paste, up to its end marker or the
  * next [[flush]], so the rest is never decoded as typed keys. Only Ctrl+C still counts while it drains.
  *
  * Modifier parameters such as `ESC[1;5A` are ignored, so Ctrl+Up decodes as Up; so is Alt in front of a control key.
  * Unknown sequences are dropped whole. A byte that cannot continue the pending bytes drops them and starts a new key,
  * so malformed input never desynchronises the decoder.
  */
final case class KeyDecoder(pending: Vector[Int] = Vector.empty, paste: Option[KeyDecoder.PasteBuffer] = None):
  import KeyDecoder.*

  /** True while bytes wait for the rest of a key or of a paste, which [[flush]] resolves. */
  def waiting: Boolean = pending.nonEmpty || paste.isDefined

  /** True while the decoder drops the rest of a paste that [[flush]] ended early. */
  def draining: Boolean = paste.exists(_.draining)

  /** Feeds one input byte; only its low 8 bits count, so sign-extended bytes are fine. Returns the next decoder and the
    * keys the byte completed.
    */
  def feed(b: Int): (KeyDecoder, List[Key]) = paste match
    case Some(p) =>
      p.feed(b & 0xff) match
        case Left(more) =>
          (KeyDecoder(paste = Some(more)), if p.draining && (b & 0xff) == CtrlC then List(QuitKey) else Nil)
        case Right(text) => (KeyDecoder(), if p.draining then Nil else List(pasted(text)))
    case None if pending == PasteStart && (b & 0xff) == '~' => (KeyDecoder(paste = Some(PasteBuffer())), Nil)
    case None                                               =>
      val (rest, keys) = step(pending, b & 0xff)
      (KeyDecoder(rest), keys)

  /** Feeds several bytes in order. */
  def feedAll(bytes: IterableOnce[Int]): (KeyDecoder, List[Key]) =
    var decoder = this
    val keys = List.newBuilder[Key]
    for b <- bytes.iterator do
      val (next, ks) = decoder.feed(b)
      decoder = next
      keys ++= ks
    (decoder, keys.result())

  /** Resolves the pending bytes after a pause in the input, decoding them as if they had been typed: a lone ESC becomes
    * Esc, ESC plus one byte becomes Alt with that character (`ESC [` is `Alt+[`), and the parameter bytes of an
    * incomplete sequence follow as characters. A partial UTF-8 character is dropped. A paste without its end marker
    * ends with the text so far, and the decoder drains the rest of it; a flush while draining ends the drain.
    */
  def flush: (KeyDecoder, List[Key]) = paste match
    case Some(p) if p.draining => (KeyDecoder(), Nil)
    case Some(p) => (KeyDecoder(paste = Some(PasteBuffer(matched = p.matched, draining = true))), List(pasted(p.bytes)))
    case None    => (KeyDecoder(), flushed(pending))

object KeyDecoder:
  private val Escape = 0x1b
  private val Bracket = 0x5b // '[': starts CSI after ESC
  private val Ss3 = 0x4f // 'O': starts SS3 after ESC
  private val CtrlC = 0x03

  /** The one key a draining decoder still decodes, so the user can always quit. */
  private val QuitKey = Key.Ctrl('c')

  /** Sequences longer than this are dropped at their final byte; it bounds `pending`. */
  private val MaxSequence = 32

  /** The most bytes of pasted text kept; it bounds `paste`. */
  val MaxPaste: Int = 64 * 1024

  /** `ESC [ 2 0 0`, which `~` completes to the start of a bracketed paste. */
  private val PasteStart = Vector(Escape, Bracket, '2'.toInt, '0'.toInt, '0'.toInt)

  /** `ESC [ 2 0 1 ~`, the end of a bracketed paste. */
  private val PasteEnd = Vector(Escape, Bracket, '2'.toInt, '0'.toInt, '1'.toInt, '~'.toInt)

  /** The bytes of a paste so far, and how many bytes of [[PasteEnd]] came last. A `draining` buffer keeps no bytes. */
  final case class PasteBuffer(bytes: Vector[Int] = Vector.empty, matched: Int = 0, draining: Boolean = false):
    /** Feeds a byte of the paste: Right with the pasted bytes once it completes the end marker. */
    def feed(b: Int): Either[PasteBuffer, Vector[Int]] =
      if b == PasteEnd(matched) then
        if matched + 1 == PasteEnd.size then Right(bytes) else Left(copy(matched = matched + 1))
      else
        // the end marker starts with its only ESC, so a mismatch restarts it at an ESC or not at all
        val text = PasteEnd.take(matched) ++ (if b == Escape then Nil else List(b))
        Left(
          copy(
            bytes = if !draining && bytes.size < MaxPaste then (bytes ++ text).take(MaxPaste) else bytes,
            matched = if b == Escape then 1 else 0
          )
        )

  /** The paste of `bytes`, decoded as if typed. */
  private def pasted(bytes: Vector[Int]): Key =
    val (decoder, keys) = KeyDecoder().feedAll(bytes)
    Key.Paste(keys ++ decoder.flush._2)

  /** The new pending bytes and the completed keys. */
  private type Step = (Vector[Int], List[Key])

  private def step(p: Vector[Int], b: Int): Step =
    if p.isEmpty then ground(b)
    else if p.head != Escape then utf8(Vector.empty, p, b, cp => Some(Key.Ch(cp)))
    else if p.size == 1 then afterEscape(b)
    else if p(1) == Bracket then if p.lift(2).contains(Bracket) then linuxFunctionKey(b) else csi(p, b)
    else if p(1) == Ss3 then ss3(p, b)
    else utf8(Vector(Escape), p.tail, b, cp => Option.when(cp <= 0xffff)(Key.Alt(cp.toChar)))

  /** A byte with nothing pending. */
  private def ground(b: Int): Step =
    if b == Escape || isUtf8Lead(b) then (Vector(b), Nil) else (Vector.empty, single(b).toList)

  /** The key a single byte stands for, if any. */
  private def single(b: Int): Option[Key] =
    if b == 0x0d || b == 0x0a then Some(Key.Enter)
    else if b == 0x09 then Some(Key.Tab)
    else if b == 0x7f || b == 0x08 then Some(Key.Backspace)
    else if b >= 0x01 && b <= 0x1a then Some(Key.Ctrl(('a' + b - 1).toChar))
    else if b >= 0x20 && b < 0x7f then Some(Key.Ch(b))
    else None

  private def afterEscape(b: Int): Step =
    if b == Bracket || b == Ss3 || isUtf8Lead(b) then (Vector(Escape, b), Nil)
    else if b == Escape then (Vector(Escape), List(Key.Esc))
    else if b >= 0x20 && b < 0x7f then (Vector.empty, List(Key.Alt(b.toChar)))
    else if b < 0x20 || b == 0x7f then (Vector.empty, single(b).toList)
    else (Vector.empty, List(Key.Esc)) // ESC, then a byte that is no key and is dropped

  /** Continues the CSI sequence `p` (`ESC [` and parameter bytes). */
  private def csi(p: Vector[Int], b: Int): Step =
    if p.size == 2 && b == Bracket then (p :+ b, Nil) // Linux console F1–F5: ESC [ [ A..E
    else if b >= 0x20 && b <= 0x3f then (extend(p, b), Nil)
    else if b >= 0x40 && b <= 0x7e then (Vector.empty, (if overlong(p) then None else csiKey(p.drop(2), b)).toList)
    else ground(b)

  /** Continues the SS3 sequence `p` (`ESC O` and parameter bytes, which some terminals send for modifiers). */
  private def ss3(p: Vector[Int], b: Int): Step =
    if b >= 0x30 && b <= 0x3f then (extend(p, b), Nil)
    else if b >= 0x40 && b <= 0x7e then (Vector.empty, (if overlong(p) then None else ss3Key(b)).toList)
    else ground(b)

  /** The byte after `ESC [ [`. */
  private def linuxFunctionKey(b: Int): Step =
    if b >= 'A' && b <= 'E' then (Vector.empty, List(Key.F(b - 'A' + 1)))
    else if b >= 0x40 && b <= 0x7e then (Vector.empty, Nil)
    else ground(b)

  /** Continues the UTF-8 character `seq` (lead byte first); `prefix` precedes it in `pending` (ESC for Alt). `key`
    * makes the key of the complete character's code point, if it has one.
    */
  private def utf8(prefix: Vector[Int], seq: Vector[Int], b: Int, key: Int => Option[Key]): Step =
    if b < 0x80 || b > 0xbf then ground(b)
    else
      val bytes = seq :+ b
      if bytes.size < utf8Length(bytes.head) then (prefix ++ bytes, Nil)
      else (Vector.empty, utf8Char(bytes).flatMap(key).toList)

  private def extend(p: Vector[Int], b: Int): Vector[Int] = if overlong(p) then p else p :+ b

  private def overlong(p: Vector[Int]): Boolean = p.size > MaxSequence

  private def isUtf8Lead(b: Int): Boolean = b >= 0xc2 && b <= 0xf4

  private def utf8Length(lead: Int): Int = if lead >= 0xf0 then 4 else if lead >= 0xe0 then 3 else 2

  /** The code point of a complete UTF-8 sequence, if it is printable. Overlong encodings, surrogates, C1 controls and
    * code points beyond U+10FFFF give None.
    */
  private def utf8Char(bytes: Vector[Int]): Option[Int] =
    val cp = bytes.tail.foldLeft(bytes.head & (0x7f >> bytes.size))((acc, c) => (acc << 6) | (c & 0x3f))
    val shortest = bytes.size match
      case 2 => 0x80
      case 3 => 0x800
      case _ => 0x10000
    val surrogate = cp >= 0xd800 && cp <= 0xdfff
    Option.when(cp >= shortest && cp >= 0xa0 && cp <= Character.MAX_CODE_POINT && !surrogate)(cp)

  /** The key of a complete CSI sequence with parameter bytes `params` and final byte `f`. */
  private def csiKey(params: Vector[Int], f: Int): Option[Key] =
    // private parameters (`<=>?`) and intermediate bytes mark reports and other sequences that are no keys
    if !params.forall(c => c >= '0' && c <= ';') then None
    else if f == '~' then params.takeWhile(c => c >= '0' && c <= '9').map(_.toChar).mkString.toIntOption.flatMap(tilde)
    else if f == 'Z' then Some(Key.BackTab)
    else letterKey(f)

  private def ss3Key(f: Int): Option[Key] = if f == 'M' then Some(Key.Enter) else letterKey(f)

  /** Final bytes that mean the same in CSI and SS3 form: arrows, Home, End and F1–F4. */
  private def letterKey(f: Int): Option[Key] = f.toChar match
    case 'A'                   => Some(Key.Up)
    case 'B'                   => Some(Key.Down)
    case 'C'                   => Some(Key.Right)
    case 'D'                   => Some(Key.Left)
    case 'H'                   => Some(Key.Home)
    case 'F'                   => Some(Key.End)
    case 'P' | 'Q' | 'R' | 'S' => Some(Key.F(f - 'P' + 1))
    case _                     => None

  /** The key of `ESC [ n ~`. */
  private def tilde(n: Int): Option[Key] = n match
    case 1 | 7                   => Some(Key.Home)
    case 2                       => Some(Key.Insert)
    case 3                       => Some(Key.Delete)
    case 4 | 8                   => Some(Key.End)
    case 5                       => Some(Key.PageUp)
    case 6                       => Some(Key.PageDown)
    case _ if n >= 11 && n <= 15 => Some(Key.F(n - 10))
    case _ if n >= 17 && n <= 21 => Some(Key.F(n - 11))
    case 23 | 24                 => Some(Key.F(n - 12))
    case _                       => None

  private def flushed(p: Vector[Int]): List[Key] =
    if p.isEmpty || p.head != Escape then Nil // nothing, or a partial UTF-8 character
    else if p.size == 1 then List(Key.Esc)
    else if isUtf8Lead(p(1)) then Nil // a partial UTF-8 character after ESC
    else Key.Alt(p(1).toChar) :: p.drop(2).flatMap(single).toList
