package vct.parsers.transform

import org.antlr.v4.runtime.TokenStream

/** Answers "which line offset does the preprocessor line directive in effect at
  * this line introduce" for a fully lexed token stream.
  *
  * Equivalent to scanning the stream from the start for the first token at or
  * past the line, and then backwards for the closest line directive, but
  * precomputed once: the scan used to be done for every origin, which is
  * quadratic in the size of the (preprocessed) input.
  */
final class LineDirectiveIndex(stream: TokenStream, lineDirectiveChannel: Int) {
  private val size: Int = stream.size()

  /** Zero-based line of every token; non-decreasing in the token index. */
  private val tokenLineIdx: Array[Int] = {
    val lines = new Array[Int](size)
    var i = 0
    while (i < size) {
      lines(i) = stream.get(i).getLine - 1
      i += 1
    }
    lines
  }

  /** Index of the last line directive token at or before every index, or -1. */
  private val lastDirectiveAt: Array[Int] = {
    val last = new Array[Int](size)
    var current = -1
    var i = 0
    while (i < size) {
      val token = stream.get(i)
      // Other directives, such as `#pragma unroll`, share the channel
      if (
        token.getChannel == lineDirectiveChannel &&
        LineDirectiveIndex.isLineMarker(token.getText)
      )
        current = i
      last(i) = current
      i += 1
    }
    last
  }

  /** The file named by the line directive in effect at this line, e.g.
    * `/path/to/header.h` for `# 12 "/path/to/header.h" 1`.
    */
  def fileName(lineIdx: Int): Option[String] =
    directiveAt(lineIdx).flatMap { marker =>
      val text = marker.getText
      val start = text.indexOf('"')
      val end = text.lastIndexOf('"')
      if (start >= 0 && end > start)
        Some(text.substring(start + 1, end))
      else
        None
    }

  private def directiveAt(lineIdx: Int): Option[org.antlr.v4.runtime.Token] = {
    var lo = 0
    var hi = size
    while (lo < hi) {
      val mid = (lo + hi) >>> 1
      if (tokenLineIdx(mid) >= lineIdx)
        hi = mid
      else
        lo = mid + 1
    }
    if (lo == size)
      return None
    val directiveIdx = lastDirectiveAt(lo)
    if (directiveIdx < 0)
      None
    else
      Some(stream.get(directiveIdx))
  }

  def lineOffset(lineIdx: Int): Option[Int] = {
    // first token index with tokenLineIdx >= lineIdx
    var lo = 0
    var hi = size
    while (lo < hi) {
      val mid = (lo + hi) >>> 1
      if (tokenLineIdx(mid) >= lineIdx)
        hi = mid
      else
        lo = mid + 1
    }
    if (lo == size)
      return None
    val directiveIdx = lastDirectiveAt(lo)
    if (directiveIdx < 0)
      return None
    val markerToken = stream.get(directiveIdx)
    val lineDirectiveLine = Integer
      .parseInt(markerToken.getText.split("\\s+")(1))
    Some(lineDirectiveLine - markerToken.getLine - 1)
  }
}

object LineDirectiveIndex {
  private val lineMarker = "^#\\s*[0-9]+(\\s.*)?$".r

  /** Whether this is a line marker of the preprocessor, like `# 12 "file.h" 1`.
    */
  def isLineMarker(text: String): Boolean =
    lineMarker.matches(text.stripTrailing())
}
