// Created by Claude Code
// Checked by Florian Mantz
package owl.util

/** Text helpers for drawing. Widths count cells as the screen buffer does: two for a wide character (CJK, emoji), one
  * for every other code point; run untrusted text through [[sanitize]] first so that holds.
  */
object Text:
  val Ellipsis = "…"

  /** The width of `s` in cells. */
  def width(s: String): Int =
    var w = 0
    var i = 0
    while i < s.length do
      val cp = s.codePointAt(i)
      w += cellWidth(cp)
      i += Character.charCount(cp)
    w

  /** The cells that code point `cp` takes: 2 if it is wide, else 1. */
  def cellWidth(cp: Int): Int = if isWide(cp) then 2 else 1

  /** The longest start of `s` that fits in `cells` cells; a wide character that does not fit whole is left out. */
  def take(s: String, cells: Int): String =
    var w = 0
    var i = 0
    while i < s.length && w + cellWidth(s.codePointAt(i)) <= cells do
      val cp = s.codePointAt(i)
      w += cellWidth(cp)
      i += Character.charCount(cp)
    s.substring(0, i)

  /** `s` cut to at most `width` cells; a cut is marked with `…` in the last cell. */
  def fit(s: String, width: Int): String =
    if width <= 0 then ""
    else if this.width(s) <= width then s
    else take(s, width - 1) + Ellipsis

  /** `s` cut at its start to at most `width` cells, with `…` in the first cell: a path keeps its last segments. */
  def fitStart(s: String, width: Int): String =
    if width <= 0 then ""
    else if this.width(s) <= width then s
    else
      var w = 0
      var i = s.length
      while i > 0 && w + cellWidth(s.codePointBefore(i)) < width do
        val cp = s.codePointBefore(i)
        w += cellWidth(cp)
        i -= Character.charCount(cp)
      Ellipsis + s.substring(i)

  /** `s` in exactly `width` cells, left-aligned: cut as in [[fit]] or padded with spaces on the right. */
  def padRight(s: String, width: Int): String =
    val t = fit(s, width)
    t + " " * (width - this.width(t))

  /** `s` in exactly `width` cells, right-aligned: cut as in [[fit]] or padded with spaces on the left. */
  def padLeft(s: String, width: Int): String =
    val t = fit(s, width)
    " " * (width - this.width(t)) + t

  /** `s` in exactly `width` cells, centred; an odd gap leaves the extra space on the right. */
  def center(s: String, width: Int): String =
    val t = fit(s, width)
    val gap = width.max(0) - this.width(t)
    " " * (gap / 2) + t + " " * (gap - gap / 2)

  /** `s` sanitized and wrapped at spaces into lines of at most `width` cells (at least 1). Each newline starts a new
    * line, runs of spaces collapse into one, and words wider than `width` are split. An empty text gives one empty
    * line. With `keepSpaces`, for text such as a file name or a command line that must stay what it is, every space is
    * kept but the one that each break at a space replaces.
    */
  def wrap(s: String, width: Int, keepSpaces: Boolean = false): Vector[String] =
    val w = width.max(1)
    s.split("\n", -1).toVector.flatMap(p => wrapParagraph(sanitize(p), w, keepSpaces))

  /** `s` sanitized and cut into lines of at most `width` cells (at least 1), keeping every space, for text such as a
    * path that must stay what it is. A code point is never split, and an empty text gives one empty line.
    */
  def wrapCells(s: String, width: Int): Vector[String] = cutCells(sanitize(s), width.max(1))

  /** `clean` cut into parts of at most `w` cells, the last one possibly shorter. A code point is never split, so a wide
    * character that can't fit `w` gets a part of its own. An empty text gives one empty part.
    */
  private def cutCells(clean: String, w: Int): Vector[String] =
    val parts = Vector.newBuilder[String]
    var start = 0
    var cells = 0
    var i = 0
    while i < clean.length do
      val cp = clean.codePointAt(i)
      if i > start && cells + cellWidth(cp) > w then
        parts += clean.substring(start, i)
        start = i
        cells = 0
      cells += cellWidth(cp)
      i += Character.charCount(cp)
    parts += clean.substring(start)
    parts.result()

  /** Linear in the length of `p`: line widths are kept as it goes. */
  private def wrapParagraph(p: String, w: Int, keepSpaces: Boolean): Vector[String] =
    val lines = Vector.newBuilder[String]
    val line = java.lang.StringBuilder()
    var lineWidth = 0
    var started = false
    for word <- p.split(" ", -1) if keepSpaces || word.nonEmpty do
      val wordWidth = width(word)
      if started && lineWidth + 1 + wordWidth <= w then
        line.append(' ').append(word)
        lineWidth += 1 + wordWidth
      else
        if started then lines += line.toString
        started = true
        line.setLength(0)
        val parts = cutCells(word, w)
        lines ++= parts.init
        line.append(parts.last)
        lineWidth = width(parts.last)
    lines += line.toString
    lines.result()

  /** `s` made safe to draw, with the width that [[width]] gives it: a tab becomes a space, control characters and
    * zero-width characters (combining marks, format characters such as bidi overrides) are removed, and lone surrogates
    * become `?`. Wide characters (CJK, emoji) are kept and take two cells.
    */
  def sanitize(s: String): String = sanitize(s, Int.MaxValue)

  /** The start of [[sanitize]]`(s)` that covers its first `cells` cells (one more if a wide character straddles the
    * limit), made in time bounded by `cells` however long `s` is.
    */
  def sanitize(s: String, cells: Int): String =
    val prefix = if s.length > cells then s.substring(0, cells.max(0)) else s
    if prefix.forall(c => c >= ' ' && c < '\u007f') then prefix
    else
      val sb = java.lang.StringBuilder(prefix.length)
      var w = 0
      var i = 0
      while i < s.length && w < cells do
        val cp = s.codePointAt(i)
        if cp == '\t' then
          sb.append(' ')
          w += 1
        else if isDrawable(cp) then
          sb.appendCodePoint(cp)
          w += cellWidth(cp)
        else if isSurrogate(cp) then
          sb.append('?')
          w += 1
        i += Character.charCount(cp)
      sb.toString

  /** `s` as a text field draws it, one cell per char so that its cursor can count chars: a tab becomes a space, and
    * every char that [[isPrintable]] rejects, including each half of a surrogate pair, becomes `?`. The field keeps the
    * text itself unchanged.
    */
  def cells(s: String): String =
    if s.forall(c => c >= ' ' && c < '\u007f') then s
    else s.map(c => if c == '\t' then ' ' else if isPrintable(c) then c else '?')

  /** True if the code point `cp` can be typed into a text field: everything but control characters and lone surrogates.
    */
  def isTypeable(cp: Int): Boolean = !isControl(cp) && !isSurrogate(cp)

  /** `s` without the characters that [[isTypeable]] rejects. A valid surrogate pair is one character and stays. */
  def typeable(s: String): String =
    val sb = java.lang.StringBuilder(s.length)
    var i = 0
    while i < s.length do
      val cp = s.codePointAt(i)
      if isTypeable(cp) then sb.appendCodePoint(cp)
      i += Character.charCount(cp)
    sb.toString

  /** `i` moved back to the start of the surrogate pair of `s` it splits, if any. */
  def codePointStart(s: String, i: Int): Int =
    if i > 0 && i < s.length && s.charAt(i - 1).isHighSurrogate && s.charAt(i).isLowSurrogate then i - 1 else i

  /** True if `cp` can be drawn in exactly one cell: no control, zero-width or wide character, and no surrogate. */
  def isPrintable(cp: Int): Boolean = isDrawable(cp) && !isWide(cp)

  /** True if `cp` can be drawn, in one cell or as a wide character in two: no control or zero-width character, and no
    * surrogate.
    */
  private def isDrawable(cp: Int): Boolean = !isControl(cp) && !isZeroWidth(cp) && !isSurrogate(cp)

  /** True for a C0 or C1 control character, or DEL. */
  private[owl] def isControl(cp: Int): Boolean = cp < 0x20 || (cp >= 0x7f && cp < 0xa0)

  private def isSurrogate(cp: Int): Boolean = cp >= 0xd800 && cp <= 0xdfff

  private def isZeroWidth(cp: Int): Boolean =
    val t = Character.getType(cp)
    t == Character.NON_SPACING_MARK || t == Character.ENCLOSING_MARK || t == Character.FORMAT

  /** Wide ranges as (first, last) pairs, sorted for the binary search in [[isWide]]: East Asian wide and fullwidth
    * blocks, and the symbols that terminals draw as two-cell emoji.
    */
  private[util] val WideRanges: Array[Int] = Array(
    0x1100, 0x115f, 0x231a, 0x231b, 0x2329, 0x232a, 0x23e9, 0x23ec, 0x23f0, 0x23f0, 0x23f3, 0x23f3, 0x25fd, 0x25fe,
    0x2614, 0x2615, 0x2648, 0x2653, 0x267f, 0x267f, 0x2693, 0x2693, 0x26a1, 0x26a1, 0x26aa, 0x26ab, 0x26bd, 0x26be,
    0x26c4, 0x26c5, 0x26ce, 0x26ce, 0x26d4, 0x26d4, 0x26ea, 0x26ea, 0x26f2, 0x26f3, 0x26f5, 0x26f5, 0x26fa, 0x26fa,
    0x26fd, 0x26fd, 0x2705, 0x2705, 0x270a, 0x270b, 0x2728, 0x2728, 0x274c, 0x274c, 0x274e, 0x274e, 0x2753, 0x2755,
    0x2757, 0x2757, 0x2795, 0x2797, 0x27b0, 0x27b0, 0x27bf, 0x27bf, 0x2b1b, 0x2b1c, 0x2b50, 0x2b50, 0x2b55, 0x2b55,
    0x2e80, 0x303e, 0x3041, 0x33ff, 0x3400, 0x4dbf, 0x4e00, 0x9fff, 0xa000, 0xa4cf, 0xa960, 0xa97f, 0xac00, 0xd7a3,
    0xf900, 0xfaff, 0xfe10, 0xfe19, 0xfe30, 0xfe6f, 0xff00, 0xff60, 0xffe0, 0xffe6, 0x16fe0, 0x16fe4, 0x17000, 0x18cff,
    0x1b000, 0x1b2ff, 0x1f004, 0x1f004, 0x1f0cf, 0x1f0cf, 0x1f18e, 0x1f18e, 0x1f191, 0x1f19a, 0x1f200, 0x1f2ff, 0x1f300,
    0x1f64f, 0x1f680, 0x1f6ff, 0x1f7e0, 0x1f7eb, 0x1f90c, 0x1f9ff, 0x1fa70, 0x1faff, 0x20000, 0x2fffd, 0x30000, 0x3fffd
  )

  /** Runs for every drawn or measured code point, and most at or above U+1100 are box and bar characters that are not
    * wide, so this is a binary search in a plain loop.
    */
  private def isWide(cp: Int): Boolean =
    if cp < WideRanges(0) then false
    else
      var lo = 0
      var hi = WideRanges.length / 2 - 1
      var found = false
      while !found && lo <= hi do
        val mid = (lo + hi) >>> 1
        if cp < WideRanges(2 * mid) then hi = mid - 1
        else if cp > WideRanges(2 * mid + 1) then lo = mid + 1
        else found = true
      found
