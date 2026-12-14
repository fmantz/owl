// Created by Claude Code
// Checked by Florian Mantz
package owl.ui

import java.nio.charset.StandardCharsets.UTF_8
import scala.util.Random

import Key.*

class KeyDecoderSuite extends munit.FunSuite:
  private val E = "\u001b"

  private def utf8(s: String): Vector[Int] = s.getBytes(UTF_8).toVector.map(_ & 0xff)

  /** Feeds `bytes` in one chunk and then flushes, as the runtime does when the input pauses. */
  private def decode(bytes: Seq[Int]): List[Key] =
    val (decoder, keys) = KeyDecoder().feedAll(bytes)
    keys ++ decoder.flush._2

  /** Feeds `bytes` one by one into a new decoder and returns the keys of each feed. */
  private def feedEach(bytes: Seq[Int]): (KeyDecoder, List[List[Key]]) =
    val steps = bytes.toList.scanLeft((KeyDecoder(), List.empty[Key]))((s, b) => s._1.feed(b))
    (steps.last._1, steps.tail.map(_._2))

  private val table: List[(String, Seq[Int], List[Key])] = List(
    ("printable ASCII", utf8("aZ5 ~"), List(Ch('a'), Ch('Z'), Ch('5'), Ch(' '), Ch('~'))),
    ("CR and LF are Enter", utf8("\r\n"), List(Enter, Enter)),
    ("DEL and BS are Backspace", Vector(0x7f, 0x08), List(Backspace, Backspace)),
    ("HT is Tab", utf8("\t"), List(Tab)),
    ("Ctrl+letters", Vector(0x01, 0x03, 0x13, 0x1a), List(Ctrl('a'), Ctrl('c'), Ctrl('s'), Ctrl('z'))),
    ("NUL and Ctrl+\\ are dropped", Vector(0x00, 0x1c, 0x61), List(Ch('a'))),
    ("UTF-8 two-byte character", utf8("ä"), List(Ch('ä'))),
    ("UTF-8 three-byte character", utf8("€"), List(Ch('€'))),
    ("UTF-8 mixed with ASCII", utf8("aÄß€z"), List(Ch('a'), Ch('Ä'), Ch('ß'), Ch('€'), Ch('z'))),
    ("UTF-8 beyond the BMP", utf8("a😀b𠀀"), List(Ch('a'), Ch(0x1f600), Ch('b'), Ch(0x20000))),
    ("UTF-8 beyond U+10FFFF is dropped", Vector(0xf4, 0x90, 0x80, 0x80, 0x61), List(Ch('a'))),
    ("Alt+character beyond the BMP is dropped", utf8(s"$E😀a"), List(Ch('a'))),
    ("UTF-8 lead without continuation is dropped", Vector(0xc3, 0x41), List(Ch('A'))),
    ("stray UTF-8 continuation is dropped", Vector(0x80, 0xa4, 0x61), List(Ch('a'))),
    ("overlong UTF-8 is dropped", Vector(0xe0, 0x80, 0xaf, 0xc0, 0xaf, 0x62), List(Ch('b'))),
    ("UTF-8 surrogate is dropped", Vector(0xed, 0xa0, 0x80, 0x63), List(Ch('c'))),
    ("Alt+1 to Alt+4", utf8(s"${E}1${E}2${E}3${E}4"), List(Alt('1'), Alt('2'), Alt('3'), Alt('4'))),
    ("Alt+letter", utf8(s"${E}x${E}X"), List(Alt('x'), Alt('X'))),
    ("Alt+non-ASCII", utf8(s"${E}ä"), List(Alt('ä'))),
    ("Alt+Enter ignores Alt", utf8(s"$E\r"), List(Enter)),
    ("ESC ESC is two Esc", utf8(s"$E$E"), List(Esc, Esc)),
    ("CSI arrows", utf8(s"$E[A$E[B$E[C$E[D"), List(Up, Down, Right, Left)),
    ("SS3 arrows", utf8(s"${E}OA${E}OB${E}OC${E}OD"), List(Up, Down, Right, Left)),
    ("CSI Home/End", utf8(s"$E[H$E[F"), List(Home, End)),
    ("SS3 Home/End", utf8(s"${E}OH${E}OF"), List(Home, End)),
    ("tilde Home/End", utf8(s"$E[1~$E[4~$E[7~$E[8~"), List(Home, End, Home, End)),
    ("Insert/Delete/PgUp/PgDn", utf8(s"$E[2~$E[3~$E[5~$E[6~"), List(Insert, Delete, PageUp, PageDown)),
    ("BackTab", utf8(s"$E[Z"), List(BackTab)),
    ("SS3 F1–F4", utf8(s"${E}OP${E}OQ${E}OR${E}OS"), List(F(1), F(2), F(3), F(4))),
    ("tilde F1–F5", utf8(s"$E[11~$E[12~$E[13~$E[14~$E[15~"), List(F(1), F(2), F(3), F(4), F(5))),
    ("Linux console F1–F5", utf8(s"$E[[A$E[[B$E[[C$E[[D$E[[E"), List(F(1), F(2), F(3), F(4), F(5))),
    ("F6–F10", utf8(s"$E[17~$E[18~$E[19~$E[20~$E[21~"), List(F(6), F(7), F(8), F(9), F(10))),
    ("F11 and F12", utf8(s"$E[23~$E[24~"), List(F(11), F(12))),
    ("SS3 keypad Enter", utf8(s"${E}OM"), List(Enter)),
    (
      "modifier parameters are ignored",
      utf8(s"$E[1;5A$E[1;2D$E[3;5~$E[1;5P$E[15;2~$E[1;3H$E[1;5:1B${E}O5P"),
      List(Up, Left, Delete, F(1), F(5), Home, Down, F(1))
    ),
    (
      "unknown tilde sequences are dropped",
      utf8(s"$E[99~a$E[~b$E[300~c$E[25~d"),
      List(Ch('a'), Ch('b'), Ch('c'), Ch('d'))
    ),
    ("unknown final bytes are dropped", utf8(s"$E[Ia$E[Ob${E}OXc$E[[Zd"), List(Ch('a'), Ch('b'), Ch('c'), Ch('d'))),
    (
      "reports and mouse sequences are dropped",
      utf8(s"$E[?1;2ca$E[<0;10;5Mb$E[>1;2c$E[1 qc"),
      List(Ch('a'), Ch('b'), Ch('c'))
    ),
    ("an interrupted sequence is dropped", utf8(s"$E[1$E[A$E[5\r${E}O${E}OB"), List(Up, Enter, Down)),
    ("UTF-8 interrupts a sequence", utf8(s"$E[2ä"), List(Ch('ä'))),
    ("an overlong sequence is dropped", utf8(s"$E[${"1" * 40}Ab"), List(Ch('b'))),
    (
      "several keys in one chunk",
      utf8(s"ab$E[A${E}1\rä$E[1;5C\u0003${E}OP$E[6~"),
      List(Ch('a'), Ch('b'), Up, Alt('1'), Enter, Ch('ä'), Right, Ctrl('c'), F(1), PageDown)
    )
  )

  for (name, bytes, expected) <- table do
    test(s"decodes $name"):
      assertEquals(decode(bytes), expected)

  test("a lone ESC stays pending until flush makes it Esc"):
    val (d, keys) = KeyDecoder().feed(0x1b)
    assertEquals(keys, Nil)
    assertEquals(d.pending, Vector(0x1b))
    assertEquals(d.flush, (KeyDecoder(), List(Esc)))

  test("an Esc resolved by flush and a later key are separate keys"):
    val (d1, _) = KeyDecoder().feed(0x1b)
    val (d2, esc) = d1.flush
    val (d3, x) = d2.feed('x')
    assertEquals(esc, List(Esc))
    assertEquals(x, List(Ch('x')))
    assertEquals(d3, KeyDecoder())

  test("ESC and [ in separate feeds still start a sequence"):
    val (d, keys) = feedEach(utf8(s"$E[A"))
    assertEquals(keys, List(Nil, Nil, List(Up)))
    assertEquals(d, KeyDecoder())

  test("a sequence split across chunks decodes when its end arrives"):
    val (d1, k1) = KeyDecoder().feedAll(utf8(s"x$E[1;"))
    val (d2, k2) = d1.feedAll(utf8("5Ay"))
    assertEquals(k1, List(Ch('x')))
    assertEquals(k2, List(Up, Ch('y')))
    assertEquals(d2, KeyDecoder())

  test("a UTF-8 character split across feeds completes on its last byte"):
    val (d, keys) = feedEach(utf8("€"))
    assertEquals(keys, List(Nil, Nil, List(Ch('€'))))
    assertEquals(d, KeyDecoder())

  test("sign-extended bytes are masked"):
    val (d, keys) = KeyDecoder().feedAll(utf8("ä").map(_.toByte.toInt))
    assert(utf8("ä").map(_.toByte.toInt).forall(_ < 0))
    assertEquals(keys, List(Ch('ä')))
    assertEquals(d, KeyDecoder())

  test("flush turns ESC [ and ESC O into Alt"):
    assertEquals(decode(utf8(s"$E[")), List(Alt('[')))
    assertEquals(decode(utf8(s"${E}O")), List(Alt('O')))

  test("flush emits an incomplete sequence as typed"):
    assertEquals(decode(utf8(s"$E[1;")), List(Alt('['), Ch('1'), Ch(';')))
    assertEquals(decode(utf8(s"$E[[")), List(Alt('['), Ch('[')))
    assertEquals(decode(utf8(s"${E}O5")), List(Alt('O'), Ch('5')))

  test("flush drops a partial UTF-8 character"):
    assertEquals(decode(Vector(0xe2, 0x82)), Nil)
    assertEquals(decode(Vector(0x1b, 0xc3)), Nil)

  test("flush with nothing pending is a no-op"):
    assertEquals(KeyDecoder().flush, (KeyDecoder(), Nil))

  test("after any input, CR still decodes to Enter and leaves nothing pending"):
    val rnd = Random(42)
    for _ <- 1 to 2000 do
      val noise = Vector.fill(rnd.nextInt(12))(rnd.nextInt(256))
      val (d, _) = KeyDecoder().feedAll(noise)
      val (after, keys) = d.feed(0x0d)
      assertEquals(keys.lastOption, Some(Enter), noise.map(b => f"$b%02x").mkString(" "))
      assertEquals(after, KeyDecoder(), noise)

  test("a bracketed paste is one Paste key of the keys of its text"):
    assertEquals(
      decode(utf8(s"a$E[200~dö\r$E[A$E[201~b")),
      List(Ch('a'), Paste(List(Ch('d'), Ch('ö'), Enter, Up)), Ch('b'))
    )

  test("a bracketed paste keeps characters beyond the BMP"):
    val keys = decode(utf8(s"$E[200~{\"name\": \"Rex 🐶\"}$E[201~"))
    assertEquals(keys.map { case Paste(ks) => Key.text(ks); case k => k.toString }, List("{\"name\": \"Rex 🐶\"}"))

  test("a bracketed paste fed byte by byte completes only at its end marker"):
    val bytes = utf8(s"$E[200~do$E[201~")
    val (d, steps) = feedEach(bytes)
    assertEquals(steps.flatten, List(Paste(List(Ch('d'), Ch('o')))))
    assertEquals(steps.last, steps.flatten)
    assertEquals(d, KeyDecoder())

  test("a paste ends only at its full end marker"):
    assertEquals(decode(utf8(s"$E[200~$E[2~${E}A$E$E[201~")), List(Paste(List(Insert, Alt('A'), Esc))))

  test("flush ends a paste without end marker with the text so far"):
    val (d, keys) = KeyDecoder().feedAll(utf8(s"$E[200~do"))
    assertEquals(keys, Nil)
    assert(d.waiting)
    val (drained, keys2) = d.flush
    assertEquals(keys2, List(Paste(List(Ch('d'), Ch('o')))))
    assert(drained.draining)

  test("after a paste is flushed, the rest of it up to its end marker is dropped"):
    val (d, _) = KeyDecoder().feedAll(utf8(s"$E[200~do"))
    val (drained, _) = d.flush
    val (end, keys) = drained.feedAll(utf8(s"qSr$E[2D\rok$E[201~"))
    assertEquals(keys, Nil)
    assertEquals(end, KeyDecoder())
    assertEquals(end.feedAll(utf8("q"))._2, List(Ch('q')))

  test("an end marker split by the flush still ends the drain"):
    val (d, _) = KeyDecoder().feedAll(utf8(s"$E[200~do$E[20"))
    val (drained, _) = d.flush
    assertEquals(drained.feedAll(utf8("1~q"))._2, List(Ch('q')))

  test("Ctrl+C still counts while a paste drains, and a flush ends the drain"):
    val (d, _) = KeyDecoder().feedAll(utf8(s"$E[200~do"))
    val (drained, _) = d.flush
    val (still, keys) = drained.feedAll(Vector('q'.toInt, 0x03, 'k'.toInt))
    assertEquals(keys, List(Ctrl('c')))
    assert(still.waiting)
    assertEquals(still.flush, (KeyDecoder(), Nil))

  test("a paste keeps at most MaxPaste bytes"):
    val keys = decode(utf8(s"$E[200~" + "x" * (KeyDecoder.MaxPaste + 10) + s"$E[201~o"))
    assertEquals(keys, List(Paste(List.fill(KeyDecoder.MaxPaste)(Ch('x'))), Ch('o')))
