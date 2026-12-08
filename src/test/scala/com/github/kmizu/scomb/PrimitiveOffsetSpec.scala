package com.github.kmizu.scomb

import org.scalatest.funspec.AnyFunSpec

class PrimitiveOffsetSpec extends AnyFunSpec {
  object Grammar extends SCombinator
  import Grammar._

  describe("primitive parsers at a nonzero offset") {
    it("matches literals, characters, and character sets") {
      val parser = $("prefix") ~> (set('a' to 'z') ~ any ~ except('!') ~ $("end"))
      assert(parse(parser, "prefixabcend").value.nonEmpty)
      assert(parse($("prefix") ~> $("end"), "prefix!").isInstanceOf[Result.Failure])
    }

    it("matches regular expressions against the remaining input") {
      assert(parse($("prefix") ~> r("^a+$".r), "prefixaaa") == Result.Success("aaa"))
      assert(parse($("prefix") ~> r("(?<!x)a".r), "prefixa") == Result.Success("a"))
      assert(parse($("prefix") ~> r("a+".r), "prefixb").isInstanceOf[Result.Failure])
      assert(parse($("prefix") ~> r("a+".r), "prefix").isInstanceOf[Result.Failure])
      assert(parse($("prefix") ~> r("a*".r), "prefix") == Result.Success(""))
      assert(parse(r("a*".r), "") == Result.Success(""))
    }

    it("chooses predict branches and reports an unexpected character") {
      val parser = $("!") ~> predict('a' -> $("a"), 'b' -> $("b"))
      assert(parse(parser, "!b") == Result.Success("b"))
      assert(parse(parser, "!c").isInstanceOf[Result.Failure])
    }
  }
}
