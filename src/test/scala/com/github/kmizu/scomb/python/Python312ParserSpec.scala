package com.github.kmizu.scomb.python

import java.nio.charset.StandardCharsets.ISO_8859_1
import org.scalatest.funspec.AnyFunSpec

class Python312ParserSpec extends AnyFunSpec {
  import Python312Parser.*
  import Value.*

  private def tree(source: String, mode: Mode = Mode.Module, typeComments: Boolean = false): Node =
    parse(source, mode, typeComments = typeComments).fold(error => fail(error.message), identity)

  private def nodes(value: Value): Vector[Node] = value match {
    case node: Node => node +: node.fields.flatMap { case (_, field) => nodes(field) }
    case ListValue(items) => items.flatMap(nodes)
    case TupleValue(items) => items.flatMap(nodes)
    case _ => Vector.empty
  }

  private def field(node: Node, key: String): Value =
    node.fields.collectFirst { case (`key`, value) => value }.getOrElse(fail(s"${node.kind} missing $key"))

  describe("CPython 3.12 AST") {
    it("decodes 3.12 type parameters and relaxed f-strings") {
      val source = """type Pair[T] = tuple[T, T]
                     |def format[T: str](x: T) -> str:
                     |    return f"{x.removeprefix("prefix")}"
                     |""".stripMargin
      val parsed = nodes(tree(source))
      val alias = parsed.find(_.kind == "TypeAlias").get
      assert(field(alias, "type_params").asInstanceOf[ListValue].values.head.asInstanceOf[Node].kind == "TypeVar")
      assert(parsed.exists(_.kind == "FormattedValue"))
      val bound = parsed.filter(_.kind == "TypeVar").last
      assert(field(field(bound, "bound").asInstanceOf[Node], "id") == StringValue("str"))
    }

    it("keeps pattern and exception group nodes and does not run source") {
      val source = """match event:
                     |    case {"id": ident} if ident:
                     |        raise RuntimeError("must never run")
                     |try:
                     |    pass
                     |except* ValueError:
                     |    pass
                     |""".stripMargin
      val kinds = nodes(tree(source)).map(_.kind)
      assert(Set("Match", "MatchMapping", "Raise", "TryStar").subsetOf(kinds.toSet))
    }

    it("preserves all literal categories, surrogate code units and UTF-8 AST columns") {
      val parsed = nodes(tree("""é = (True, None, ..., 0xff, 1e999, 2j, b"\xff", "\ud800")"""))
      val values = parsed.filter(_.kind == "Constant").map(field(_, "value"))
      assert(values == Vector(BooleanValue(true), NoneValue, EllipsisValue, IntegerValue(255),
        FloatValue(Double.PositiveInfinity), ComplexValue(0, 2), BytesValue(Vector(-1)),
        StringValue(new String(Array(0xd800.toChar)))))
      val position = nodes(tree("é + x", Mode.Expression)).filter(_.kind == "Name").last.span
      assert(position == Span(Some(1), Some(5), Some(1), Some(6)))
      val big = nodes(tree("0x" + "f" * 5000, Mode.Expression)).find(_.kind == "Constant").get
      assert(field(big, "value") == IntegerValue((BigInt(1) << 20000) - 1))
    }

    it("covers every parser mode, raw source encodings and type comments") {
      assert(tree("1 + 2", Mode.Expression).kind == "Expression")
      assert(tree("x = 1\n", Mode.Interactive).kind == "Interactive")
      assert(tree("(int, str) -> None", Mode.FunctionType).kind == "FunctionType")
      val encoded = "# coding: latin-1\nx = 'é'\n".getBytes(ISO_8859_1)
      val decoded = parseBytes(encoded).fold(error => fail(error.message), identity)
      assert(field(nodes(decoded).find(_.kind == "Constant").get, "value") == StringValue("é"))
      val assign = nodes(tree("x = 1  # type: int\n", typeComments = true)).find(_.kind == "Assign").get
      assert(field(assign, "type_comment") == StringValue("int"))
    }

    it("returns structured syntax errors and reports a missing interpreter") {
      parse("if True:\npass\n") match {
        case Left(SyntaxError(message, span)) =>
          assert(message.contains("indented block"))
          assert(span.line.contains(2) && span.column.contains(1))
        case other => fail(s"expected syntax error, got $other")
      }
      assert(parse("pass", python = "/scomb-test-no-such-python").left.toOption.exists(_.isInstanceOf[BackendError]))
    }

    it("passes a deep tree across the process boundary without recursive decoding") {
      var node = field(tree(List.fill(1500)("x").mkString("+"), Mode.Expression), "body").asInstanceOf[Node]
      for (_ <- 1 until 1500) {
        assert(node.kind == "BinOp")
        node = field(node, "left").asInstanceOf[Node]
      }
      assert(node.kind == "Name")
    }
  }
}
