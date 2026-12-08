package com.github.kmizu.scomb

import org.scalatest.funspec.AnyFunSpec

class DiagnosticSpec extends AnyFunSpec {
  object Grammar extends SCombinator
  import Grammar._

  describe("formatted errors") {
    it("points to a failure on a CRLF-separated line") {
      val input = "first\r\n\tbad"
      val result = parse($("first\r\n\t") ~> $("good"), input)
      val failure = result.asInstanceOf[Result.Failure]
      assert(failure.format(input) == "Line 2, column 2: expected:`good` actual:`b`\n\tbad\n\t^")
    }

    it("points at the empty final line when input ends after a newline") {
      val input = "a\n"
      val failure = parse($(input) ~> $("x"), input).asInstanceOf[Result.Failure]
      assert(failure.format(input) == "Line 2, column 1: expected:`x` actual:EOF\n\n^")
    }

    it("handles an inconsistent source without throwing") {
      assert(Result.Failure(Location(3, 1), "oops").format("one") == "Line 3, column 1: oops")
    }
  }

  describe("character sets") {
    it("supports multiple sets, non-ASCII characters and empty input") {
      val parser = set('a' to 'z', Seq('λ', '日'))
      assert(parse(parser, "λ") == Result.Success("λ"))
      assert(parse(parser, "日") == Result.Success("日"))
      assert(parse(parser, "!").isInstanceOf[Result.Failure])
      assert(parse(parser, "").isInstanceOf[Result.Failure])
    }
  }
}
