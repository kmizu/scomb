package com.github.kmizu.scomb.examples

import com.github.kmizu.scomb.{Result, SCombinator}

/** An illustrative SELECT grammar using a documented subset of standard SQL. */
object AnsiSelectExample extends SCombinator {
  final case class Identifier(value: String, quoted: Boolean)
  sealed trait Expr
  final case class Name(parts: List[Identifier]) extends Expr
  final case class StringLiteral(value: String) extends Expr
  final case class NumberLiteral(value: BigDecimal) extends Expr
  final case class Binary(left: Expr, operator: String, right: Expr) extends Expr
  final case class Unary(operator: String, value: Expr) extends Expr
  final case class IsNull(value: Expr, negated: Boolean) extends Expr
  final case class Call(name: Identifier, arguments: List[Expr]) extends Expr
  case object Star extends Expr
  final case class Projection(expression: Expr, alias: Option[Identifier])
  final case class Table(name: List[Identifier], alias: Option[Identifier])
  final case class Join(kind: String, table: Table, on: Expr)
  final case class Order(expression: Expr, descending: Boolean)
  sealed trait Statement
  final case class Assignment(column: Identifier, value: Expr)
  final case class Insert(table: List[Identifier], columns: List[Identifier], values: List[Expr]) extends Statement
  final case class Update(table: List[Identifier], assignments: List[Assignment], where: Option[Expr]) extends Statement
  final case class Delete(table: List[Identifier], where: Option[Expr]) extends Statement
  final case class Query(distinct: Boolean, columns: List[Projection], from: Table,
                         joins: List[Join], where: Option[Expr], order: List[Order],
                         fetch: Option[BigInt], groupBy: List[Expr] = Nil, having: Option[Expr] = None) extends Statement

  private val space: P[String] = r("(?:[ \\t\\r\\n]|--[^\\r\\n]*(?:\\r\\n|\\r|\\n|$))*".r)
  private def token[A](p: P[A]): P[A] = p ~< space
  private def kw(word: String): P[String] = token(r(("(?i)" + word + "(?![a-zA-Z0-9_])").r))
  private def sym(value: String): P[String] = token($(value))
  private val quotedName: P[Identifier] = token(r("\"(?:\"\"|[^\"])+\"".r))
    .map(s => Identifier(s.substring(1, s.length - 1).replace("\"\"", "\""), true))
  private val bareName: P[Identifier] = token(r("[a-zA-Z_][a-zA-Z0-9_]*".r))
    .map(s => Identifier(s, false))
  private val identifier = quotedName | bareName
  private val qualified: P[List[Identifier]] = identifier.repeat1By(sym("."))
  private val text: P[Expr] = token(r("'(?:''|[^'])*'".r))
    .map(s => StringLiteral(s.substring(1, s.length - 1).replace("''", "'")))
  private val number: P[Expr] = token(r("[0-9]+(?:\\.[0-9]+)?".r)).map(s => NumberLiteral(BigDecimal(s)))
  private def op(symbol: String): P[(Expr, Expr) => Expr] = sym(symbol).map(_ => (a, b) => Binary(a, symbol, b))
  private def wordOp(word: String): P[(Expr, Expr) => Expr] = kw(word).map(_ => (a, b) => Binary(a, word, b))

  private lazy val call: P[Expr] = rule(for {
    name <- identifier
    _ <- sym("(")
    arguments <- (sym("*").map(_ => Star: Expr) | expression).repeat0By(sym(","))
    _ <- sym(")").withErrorMessage("expected ')' after function arguments")
  } yield Call(name, arguments))
  private lazy val primary: P[Expr] = rule(
    (sym("(") ~> expression ~< sym(")").withErrorMessage("expected ')'")) |
      text | number | call | qualified.map(Name(_)))
  private lazy val unary: P[Expr] = rule((sym("-") ~> unary).map(Unary("-", _)) | primary)
  private lazy val product: P[Expr] = rule(chainl(unary)(op("*") | op("/")))
  private lazy val sum: P[Expr] = rule(chainl(product)(op("+") | op("-")))
  private lazy val comparison: P[Expr] = rule(for {
    left <- sum
    rest <- (
      (kw("IS") ~> (for {
        negated <- kw("NOT").?
        _ <- kw("NULL").withErrorMessage("expected NULL after IS")
      } yield ((value: Expr) => IsNull(value, negated.nonEmpty): Expr))) |
      ((sym(">=") | sym("<=") | sym("<>") | sym("=") | sym(">") | sym("<")) ~ sum.commit)
        .map { case operator ~ right => (value: Expr) => Binary(value, operator, right): Expr }
    ).?
  } yield rest.fold(left)(_(left)))
  private lazy val negation: P[Expr] = rule((kw("NOT") ~> negation).map(Unary("NOT", _)) | comparison)
  private lazy val conjunction: P[Expr] = rule(chainl(negation)(wordOp("AND")))
  private lazy val expression: P[Expr] = rule(chainl(conjunction)(wordOp("OR")))
  private lazy val projection: P[Projection] = for {
    expr <- sym("*").map(_ => Star: Expr) | expression
    alias <- (kw("AS") ~> identifier.withErrorMessage("expected alias after AS")).?
  } yield Projection(expr, alias)
  private val table: P[Table] = for {
    name <- qualified
    alias <- (kw("AS") ~> identifier.withErrorMessage("expected alias after AS")).?
  } yield Table(name, alias)
  private lazy val join: P[Join] = for {
    kind <- (kw("INNER").map(_ => "INNER") | kw("LEFT").map(_ => "LEFT")).?
    _ <- kw("JOIN")
    t <- table.withErrorMessage("expected a table after JOIN")
    _ <- kw("ON").withErrorMessage("expected ON after JOIN table")
    e <- expression.withErrorMessage("expected a JOIN condition")
  } yield Join(kind.getOrElse("INNER"), t, e)
  private lazy val ordering: P[Order] = for {
    expr <- expression
    direction <- (kw("ASC") | kw("DESC")).?
  } yield Order(expr, direction.exists(_.equalsIgnoreCase("DESC")))
  private val integer: P[BigInt] = token(r("[0-9]+".r)).map(BigInt(_))
  private val fetch: P[BigInt] = kw("FETCH") ~> (for {
    _ <- kw("FIRST").withErrorMessage("expected FIRST after FETCH")
    n <- integer.withErrorMessage("expected row count after FETCH FIRST")
    _ <- (kw("ROWS") | kw("ROW")).withErrorMessage("expected ROW or ROWS")
    _ <- kw("ONLY").withErrorMessage("expected ONLY")
  } yield n)
  lazy val query: P[Query] = space ~> (for {
    _ <- kw("SELECT")
    distinct <- kw("DISTINCT").?
    columns <- projection.repeat1By(sym(",")).withErrorMessage("expected SELECT list")
    _ <- kw("FROM").withErrorMessage("expected FROM")
    from <- table.withErrorMessage("expected table after FROM")
    joins <- join.*
    where <- (kw("WHERE") ~> expression.withErrorMessage("expected expression after WHERE")).?
    group <- (kw("GROUP") ~> (kw("BY").withErrorMessage("expected BY after GROUP") ~> expression.repeat1By(sym(",")).withErrorMessage("expected grouping expression"))).?
    having <- (kw("HAVING") ~> expression.withErrorMessage("expected expression after HAVING")).?
    order <- (kw("ORDER") ~> (kw("BY").withErrorMessage("expected BY after ORDER") ~> ordering.repeat1By(sym(",")).withErrorMessage("expected ordering"))).?
    count <- fetch.?
    _ <- sym(";").?
  } yield Query(distinct.nonEmpty, columns, from, joins, where, order.getOrElse(Nil), count, group.getOrElse(Nil), having))

  private lazy val insert: P[Statement] = for {
    _ <- kw("INSERT")
    _ <- kw("INTO").withErrorMessage("expected INTO after INSERT")
    tableName <- qualified.withErrorMessage("expected table after INTO")
    columns <- (sym("(") ~> identifier.repeat1By(sym(",")) ~< sym(")").withErrorMessage("expected ')' after column list")).?
    _ <- kw("VALUES").withErrorMessage("expected VALUES after INSERT table")
    _ <- sym("(").withErrorMessage("expected '(' after VALUES")
    values <- expression.repeat1By(sym(",")).withErrorMessage("expected values")
    _ <- sym(")").withErrorMessage("expected ')' after values")
  } yield Insert(tableName, columns.getOrElse(Nil), values)

  private lazy val assignment: P[Assignment] = for {
    column <- identifier
    _ <- sym("=").withErrorMessage("expected '=' in assignment")
    value <- expression.withErrorMessage("expected assignment value")
  } yield Assignment(column, value)

  private lazy val update: P[Statement] = for {
    _ <- kw("UPDATE")
    tableName <- qualified.withErrorMessage("expected table after UPDATE")
    _ <- kw("SET").withErrorMessage("expected SET after UPDATE table")
    assignments <- assignment.repeat1By(sym(",")).withErrorMessage("expected assignments after SET")
    where <- (kw("WHERE") ~> expression.withErrorMessage("expected expression after WHERE")).?
  } yield Update(tableName, assignments, where)

  private lazy val delete: P[Statement] = for {
    _ <- kw("DELETE")
    _ <- kw("FROM").withErrorMessage("expected FROM after DELETE")
    tableName <- qualified.withErrorMessage("expected table after DELETE FROM")
    where <- (kw("WHERE") ~> expression.withErrorMessage("expected expression after WHERE")).?
  } yield Delete(tableName, where)

  private lazy val modification: P[Statement] = space ~> ((insert | update | delete) ~< sym(";").?)
  def parseStatement(input: String): Result[Statement] = parse(modification | query, input)

  def parseQuery(input: String): Result[Query] = parse(query, input)
  def main(args: Array[String]): Unit = {
    val input = if (args.nonEmpty) args.mkString(" ") else
      "SELECT u.name, o.total * 1.2 AS taxed FROM users AS u JOIN orders AS o ON u.id = o.user_id WHERE o.total >= 100 AND u.active = 1 ORDER BY o.total DESC FETCH FIRST 10 ROWS ONLY;"
    parseQuery(input) match {
      case Result.Success(value) => println(value)
      case failure: Result.Failure => println(failure.format(input))
    }
  }
}
