package com.github.kmizu.scomb

import org.scalatest.funspec.AnyFunSpec

class RepetitionSpec extends AnyFunSpec {
  object Grammar extends SCombinator
  import Grammar._

  describe("repetition") {
    it("handles long inputs without overflowing the stack") {
      val text = "a" * 20000
      assert(parse($("a").*, text) == Result.Success(List.fill(20000)("a")))
    }

    it("reports a parser that succeeds without consuming input") {
      assert(parse($("").*, "") == Result.Failure(Location(1, 1), "repeated parser must consume input"))
    }

    it("propagates committed and labelled failures") {
      assert(parse($("a").commit.*, "b").isInstanceOf[Result.Failure])
      assert(parse($("a").l("letter").*, "b") == Result.Failure(Location(1, 1), "expected:`a` actual:`b` in <letter>"))
    }
  }
}
