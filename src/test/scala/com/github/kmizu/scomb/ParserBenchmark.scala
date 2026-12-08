package com.github.kmizu.scomb

/** A simple local benchmark; run with `sbt "Test / runMain com.github.kmizu.scomb.ParserBenchmark"`. */
object ParserBenchmark {
  object Grammar extends SCombinator
  def main(args: Array[String]): Unit = {
    val parser = Grammar.set('a' to 'z').*
    val input = "z" * 30000
    for (_ <- 1 to 3) assert(Grammar.parse(parser, input).value.exists(_.size == input.length))
    val start = System.nanoTime()
    for (_ <- 1 to 5) assert(Grammar.parse(parser, input).value.exists(_.size == input.length))
    println(f"set(a-z).*: ${(System.nanoTime() - start) / 5e6}%.2f ms/parse (30000 chars, 5 runs)")
  }
}
