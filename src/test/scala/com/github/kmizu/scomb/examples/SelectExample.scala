package com.github.kmizu.scomb.examples

import com.github.kmizu.scomb.{Result, SCombinator}

/** A deliberately small SQL SELECT subset, suitable for studying SComb. */
object SelectExample extends SCombinator {
  sealed trait Value
  case class Text(value: String) extends Value
  case class Integer(value: BigInt) extends Value
  case class Condition(column: String, operator: String, value: Value)
  case class Ordering(column: String, descending: Boolean)
  case class Query(columns: List[String], table: String, conditions: List[Condition],
                   order: Option[Ordering], limit: Option[BigInt])

  private val whitespace: P[String] = r("[ \\t\\r\\n]*".r)
  private def token[A](p: P[A]): P[A] = p ~< whitespace
  private def keyword(word: String): P[String] =
    token(r(("(?i)" + word + "(?![a-zA-Z0-9_])").r))
  private def symbol(value: String): P[String] = token($(value))
  private val identifier: P[String] = token(r("[a-zA-Z_][a-zA-Z0-9_]*".r))
  private val integer: P[BigInt] = token(r("[0-9]+".r)).map(BigInt(_))
  private val quoted: P[String] =
    token(r("'(?:''|[^'])*'".r)).map(s => s.substring(1, s.length - 1).replace("''", "'"))
  private val value: P[Value] = quoted.map(Text(_)) | integer.map(Integer(_))
  private val operator: P[String] =
    symbol(">=") | symbol("<=") | symbol("<>") | symbol("=") | symbol(">") | symbol("<")
  private val condition: P[Condition] = for {
    name <- identifier
    op <- operator.withErrorMessage("expected a comparison operator")
    v <- value.withErrorMessage("expected an integer or single-quoted string")
  } yield Condition(name, op, v)
  private val where: P[List[Condition]] =
    keyword("WHERE") ~> (condition ~ (keyword("AND") ~> condition.commit).*).map {
      case first ~ rest => first :: rest
    }.commit
  private val orderBy: P[Ordering] = keyword("ORDER") ~> (for {
    _ <- keyword("BY").withErrorMessage("expected BY after ORDER")
    name <- identifier.withErrorMessage("expected a column after ORDER BY")
    direction <- (keyword("ASC") | keyword("DESC")).?
  } yield Ordering(name, direction.exists(_.equalsIgnoreCase("DESC"))))
  private val limit: P[BigInt] = keyword("LIMIT") ~> integer.withErrorMessage("expected a non-negative integer after LIMIT")

  val query: P[Query] = whitespace ~> (for {
    _ <- keyword("SELECT")
    columns <- (symbol("*").map(List(_)) | identifier.repeat1By(symbol(","))).withErrorMessage("expected a column list after SELECT")
    _ <- keyword("FROM").withErrorMessage("expected FROM after the column list")
    table <- identifier.withErrorMessage("expected a table after FROM")
    conditions <- where.?
    order <- orderBy.?
    count <- limit.?
    _ <- symbol(";").?
  } yield Query(columns, table, conditions.getOrElse(Nil), order, count))

  def parseQuery(input: String): Result[Query] = parse(query, input)

  def main(args: Array[String]): Unit = {
    val input = if (args.nonEmpty) args.mkString(" ") else
      "SELECT name, age FROM users WHERE age >= 18 AND name = 'O''Reilly' ORDER BY age DESC LIMIT 10;"
    parseQuery(input) match {
      case Result.Success(result) => println(result)
      case failure: Result.Failure => println(failure.format(input))
    }
  }
}
