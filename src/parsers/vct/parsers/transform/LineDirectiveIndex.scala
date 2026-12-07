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
      if (stream.get(i).getChannel == lineDirectiveChannel)
        current = i
      last(i) = current
      i += 1
    }
    last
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
    val lineDirectiveLine = Integer.parseInt(markerToken.getText.split(' ')(1))
    Some(lineDirectiveLine - markerToken.getLine - 1)
  }
}
