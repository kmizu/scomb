package com.github.kmizu.scomb

sealed abstract class Result[+T] {
  def value: Option[T]
}
object Result {
  case class Success[+T](semanticValue: T) extends Result[T] {
    override def value: Option[T] = Some(semanticValue)
  }
  case class Failure(location: Location, message: String) extends Result[Nothing] {
    override def value: Option[Nothing] = None

    /** Render this error against the original input. Lines and columns are one-based UTF-16 offsets. */
    def format(input: String): String = {
      val header = s"Line ${location.line}, column ${location.column}: $message"
      val lines = input.split("\\r\\n|\\r|\\n", -1)
      if (location.line < 1 || location.line > lines.length || location.column < 1) header
      else {
        val line = lines(location.line - 1)
        val offset = math.min(location.column - 1, line.length)
        val padding = line.take(offset).map(ch => if (ch == '\t') '\t' else ' ')
        s"$header\n$line\n$padding^"
      }
    }
  }
}

