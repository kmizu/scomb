package com.github.kmizu.scomb.sql92

import com.github.kmizu.scomb.{Result, SCombinator}

/** SQL-92 parser for the supported subset documented in README. */
object Sql92Parser extends SCombinator {
  final case class Identifier(value: String, quoted: Boolean)
  sealed trait Expr
  final case class Name(parts: List[Identifier]) extends Expr
  final case class StringLiteral(value: String) extends Expr
  final case class NumberLiteral(value: BigDecimal) extends Expr
  final case class DateTimeLiteral(kind: String, value: String) extends Expr
  enum IntervalField {
    case Year, Month, Day, Hour, Minute, Second
  }
  final case class IntervalQualifier(start: IntervalField, end: Option[IntervalField],
                                     leadingPrecision: Option[Int], fractionalPrecision: Option[Int])
  final case class IntervalLiteral(value: String, negative: Boolean, qualifier: IntervalQualifier) extends Expr
  final case class CurrentDateTime(name: String, precision: Int) extends Expr
  sealed trait TimeZone
  case object LocalTimeZone extends TimeZone
  final case class TimeZoneOffset(value: Expr) extends TimeZone
  final case class AtTimeZone(value: Expr, zone: TimeZone) extends Expr
  final case class SetTimeZone(zone: TimeZone) extends Statement
  final case class SystemValue(name: String) extends Expr
  case object Parameter extends Expr
  final case class NamedParameter(name: Identifier, indicator: Option[Identifier]) extends Expr
  final case class Binary(left: Expr, operator: String, right: Expr) extends Expr
  final case class Unary(operator: String, value: Expr) extends Expr
  final case class IsNull(value: Expr, negated: Boolean) extends Expr
  final case class IsTruth(value: Expr, truth: String, negated: Boolean) extends Expr
  final case class QuantifiedComparison(value: Expr, operator: String, quantifier: String, query: QueryExpression) extends Expr
  final case class Between(value: Expr, lower: Expr, upper: Expr, negated: Boolean) extends Expr
  final case class InList(value: Expr, elements: List[Expr], negated: Boolean) extends Expr
  final case class InSubquery(value: Expr, query: QueryExpression, negated: Boolean) extends Expr
  final case class ScalarSubquery(query: QueryExpression) extends Expr
  final case class Exists(query: QueryExpression) extends Expr
  final case class Like(value: Expr, pattern: Expr, escape: Option[Expr], negated: Boolean) extends Expr
  final case class Call(name: Identifier, arguments: List[Expr], quantifier: Option[String] = None) extends Expr
  final case class CaseExpression(operand: Option[Expr], branches: List[(Expr, Expr)], otherwise: Option[Expr]) extends Expr
  final case class Cast(value: Expr, dataType: DataType) extends Expr
  final case class QualifiedStar(parts: List[Identifier]) extends Expr
  case object Star extends Expr
  case object NullLiteral extends Expr
  case object DefaultValue extends Expr
  final case class Projection(expression: Expr, alias: Option[Identifier])
  final case class Table(name: List[Identifier], alias: Option[Identifier], derived: Option[QueryExpression] = None)
  sealed trait JoinCondition
  final case class JoinOn(expression: Expr) extends JoinCondition
  final case class JoinUsing(columns: List[Identifier]) extends JoinCondition
  case object NoJoinCondition extends JoinCondition
  final case class Join(kind: String, table: Table, condition: JoinCondition, natural: Boolean = false)
  final case class FromItem(table: Table, joins: List[Join])
  final case class Order(expression: Expr, descending: Boolean)
  sealed trait Statement
  sealed trait QueryExpression extends Statement
  final case class Corresponding(columns: List[Identifier])
  final case class SetQuery(left: QueryExpression, operator: String, all: Boolean,
                            right: QueryExpression, corresponding: Option[Corresponding] = None) extends QueryExpression
  final case class ExplicitTable(name: List[Identifier]) extends QueryExpression
  final case class Values(rows: List[List[Expr]]) extends QueryExpression
  final case class OrderedQuery(query: QueryExpression, order: List[Order]) extends QueryExpression
  final case class DataType(name: String, precision: Option[Int], scale: Option[Int],
                            domain: Option[List[Identifier]] = None,
                            withTimeZone: Boolean = false, interval: Option[IntervalQualifier] = None,
                            characterSet: Option[List[Identifier]] = None)
  sealed trait ColumnConstraint
  case object ColumnNotNull extends ColumnConstraint
  final case class NamedColumnConstraint(name: Identifier, constraint: ColumnConstraint) extends ColumnConstraint
  case object ColumnPrimaryKey extends ColumnConstraint
  case object ColumnUnique extends ColumnConstraint
  final case class ReferentialOptions(matchType: Option[String] = None, onUpdate: Option[String] = None,
                                      onDelete: Option[String] = None)
  final case class ColumnReferences(table: List[Identifier], columns: List[Identifier],
                                    options: ReferentialOptions = ReferentialOptions()) extends ColumnConstraint
  final case class ColumnCheck(condition: Expr) extends ColumnConstraint
  final case class Column(name: Identifier, dataType: DataType, notNull: Boolean, default: Option[Expr] = None,
                          constraints: List[ColumnConstraint] = Nil, collation: Option[List[Identifier]] = None)
  sealed trait TableConstraint
  final case class PrimaryKey(name: Option[Identifier], columns: List[Identifier]) extends TableConstraint
  final case class Unique(name: Option[Identifier], columns: List[Identifier]) extends TableConstraint
  final case class ForeignKey(name: Option[Identifier], columns: List[Identifier],
                              referencedTable: List[Identifier], referencedColumns: List[Identifier],
                              options: ReferentialOptions = ReferentialOptions()) extends TableConstraint
  final case class Check(name: Option[Identifier], condition: Expr) extends TableConstraint
  final case class CreateTable(name: List[Identifier], columns: List[Column],
                               constraints: List[TableConstraint] = Nil) extends Statement
  final case class CreateView(name: List[Identifier], columns: List[Identifier], query: QueryExpression,
                              checkOption: Option[String]) extends Statement
  final case class ConstraintAttributes(initiallyDeferred: Option[Boolean], deferrable: Option[Boolean])
  final case class DomainCheck(name: Option[List[Identifier]], condition: Expr,
                               attributes: Option[ConstraintAttributes])
  final case class CreateDomain(name: List[Identifier], dataType: DataType, default: Option[Expr],
                                 checks: List[DomainCheck], collation: Option[List[Identifier]]) extends Statement
  sealed trait DomainAction
  final case class SetDomainDefault(value: Expr) extends DomainAction
  case object DropDomainDefault extends DomainAction
  final case class AddDomainCheck(check: DomainCheck) extends DomainAction
  final case class DropDomainCheck(name: List[Identifier]) extends DomainAction
  final case class AlterDomain(name: List[Identifier], action: DomainAction) extends Statement
  final case class CreateSchema(name: Option[List[Identifier]], authorization: Option[Identifier],
                                 characterSet: Option[List[Identifier]], elements: List[Statement]) extends Statement
  final case class CreateAssertion(name: List[Identifier], condition: Expr,
                                    attributes: Option[ConstraintAttributes]) extends Statement
  sealed trait CollationSource
  case object DefaultCollation extends CollationSource
  final case class ExternalCollation(name: String) extends CollationSource
  final case class NamedCollation(name: List[Identifier], descending: Boolean) extends CollationSource
  final case class TranslatedCollation(translation: List[Identifier],
                                       thenCollation: Option[List[Identifier]]) extends CollationSource
  sealed trait CharacterSetCollation
  final case class CollateUsing(name: List[Identifier]) extends CharacterSetCollation
  final case class CollationFrom(source: CollationSource) extends CharacterSetCollation
  final case class CreateCharacterSet(name: List[Identifier], source: List[Identifier],
                                       collation: Option[CharacterSetCollation]) extends Statement
  final case class CreateCollation(name: List[Identifier], characterSet: List[Identifier],
                                    source: CollationSource, padSpace: Option[Boolean]) extends Statement
  sealed trait TranslationSource
  case object IdentityTranslation extends TranslationSource
  final case class ExternalTranslation(name: String) extends TranslationSource
  final case class NamedTranslation(name: List[Identifier]) extends TranslationSource
  final case class CreateTranslation(name: List[Identifier], from: List[Identifier], to: List[Identifier],
                                      source: TranslationSource) extends Statement
  final case class DropCharacterSet(name: List[Identifier]) extends Statement
  final case class DropCollation(name: List[Identifier]) extends Statement
  final case class DropTranslation(name: List[Identifier]) extends Statement
  final case class DropAssertion(name: List[Identifier]) extends Statement
  final case class DropObject(kind: String, name: List[Identifier], behavior: String) extends Statement
  final case class Transaction(action: String) extends Statement
  sealed trait TransactionMode
  final case class TransactionIsolation(level: String) extends TransactionMode
  final case class TransactionAccess(readOnly: Boolean) extends TransactionMode
  final case class DiagnosticsSize(size: Expr) extends TransactionMode
  final case class SetTransaction(modes: List[TransactionMode]) extends Statement
  final case class SetConstraints(names: Option[List[List[Identifier]]], deferred: Boolean) extends Statement

  sealed trait ConnectionReference
  case object DefaultConnection extends ConnectionReference
  case object CurrentConnection extends ConnectionReference
  case object AllConnections extends ConnectionReference
  final case class NamedConnection(value: Expr) extends ConnectionReference
  final case class Connect(target: Option[Expr], name: Option[Expr], user: Option[Expr]) extends Statement
  final case class SetConnection(connection: ConnectionReference) extends Statement
  final case class Disconnect(connection: ConnectionReference) extends Statement

  enum SessionProperty {
    case Catalog, Schema, Names, Authorization
  }
  final case class SetSession(property: SessionProperty, value: Expr) extends Statement

  final case class StatementName(scope: Option[String], name: Expr)
  sealed trait DynamicBinding { def into: Boolean }
  final case class BindArguments(into: Boolean, arguments: List[NamedParameter]) extends DynamicBinding
  final case class BindDescriptor(into: Boolean, descriptor: StatementName) extends DynamicBinding
  final case class Prepare(name: StatementName, source: Expr) extends Statement
  final case class DeallocatePrepare(name: StatementName) extends Statement
  final case class ExecuteImmediate(source: Expr) extends Statement
  final case class Execute(name: StatementName, bindings: List[DynamicBinding]) extends Statement
  final case class Describe(name: StatementName, input: Boolean, binding: BindDescriptor) extends Statement
  final case class AllocateDescriptor(name: StatementName, maximum: Option[Expr]) extends Statement
  final case class DeallocateDescriptor(name: StatementName) extends Statement
  final case class GetDescriptor(name: StatementName, item: Option[Expr],
                                  fields: List[(NamedParameter, String)]) extends Statement
  final case class SetDescriptor(name: StatementName, item: Option[Expr],
                                  fields: List[(String, Expr)]) extends Statement
  sealed trait CursorAccess
  case object CursorReadOnly extends CursorAccess
  final case class CursorForUpdate(columns: List[Identifier]) extends CursorAccess
  final case class DeclareCursor(name: Identifier, insensitive: Boolean, scroll: Boolean,
                                 query: QueryExpression, access: Option[CursorAccess]) extends Statement
  final case class OpenCursor(name: Identifier) extends Statement
  final case class CloseCursor(name: Identifier) extends Statement
  final case class FetchOrientation(direction: String, offset: Option[Expr])
  final case class FetchCursor(name: Identifier, orientation: Option[FetchOrientation],
                               targets: List[NamedParameter]) extends Statement
  sealed trait AlterAction
  final case class AddColumn(column: Column) extends AlterAction
  final case class AddConstraint(constraint: TableConstraint) extends AlterAction
  final case class DropColumn(column: Identifier, behavior: String) extends AlterAction
  final case class DropConstraint(name: Identifier, behavior: String) extends AlterAction
  final case class SetDefault(column: Identifier, value: Expr) extends AlterAction
  final case class DropDefault(column: Identifier) extends AlterAction
  final case class AlterTable(name: List[Identifier], action: AlterAction) extends Statement
  final case class Privilege(action: String, columns: List[Identifier])
  final case class PrivilegeObject(kind: String, name: List[Identifier])
  sealed trait Grantee
  case object PublicGrantee extends Grantee
  final case class NamedGrantee(name: Identifier) extends Grantee
  final case class Grant(privileges: List[Privilege], target: PrivilegeObject, grantees: List[Grantee],
                         withGrantOption: Boolean) extends Statement
  final case class Revoke(grantOptionOnly: Boolean, privileges: List[Privilege], target: PrivilegeObject,
                          grantees: List[Grantee], behavior: String) extends Statement
  final case class Assignment(column: Identifier, value: Expr)
  final case class Insert(table: List[Identifier], columns: List[Identifier], values: List[Expr]) extends Statement
  final case class InsertDefaultValues(table: List[Identifier]) extends Statement
  final case class InsertQuery(table: List[Identifier], columns: List[Identifier], query: QueryExpression) extends Statement
  final case class Update(table: List[Identifier], assignments: List[Assignment], where: Option[Expr]) extends Statement
  final case class PositionedUpdate(table: List[Identifier], assignments: List[Assignment],
                                    cursor: Identifier) extends Statement
  final case class PositionedDelete(table: List[Identifier], cursor: Identifier) extends Statement
  final case class Delete(table: List[Identifier], where: Option[Expr]) extends Statement
  final case class Query(distinct: Boolean, columns: List[Projection], from: Table,
                         joins: List[Join], where: Option[Expr], order: List[Order],
                         fetch: Option[BigInt], groupBy: List[Expr] = Nil, having: Option[Expr] = None, additionalFrom: List[FromItem] = Nil) extends QueryExpression

  private val space: P[String] = r("(?:[ \\t\\r\\n]|--[^\\r\\n]*(?:\\r\\n|\\r|\\n|$))*".r)
  private def token[A](p: P[A]): P[A] = p ~< space
  private def kw(word: String): P[String] = token(r(("(?i)" + word + "(?![a-zA-Z0-9_])").r))
  private def sym(value: String): P[String] = token($(value))
  private val quotedName: P[Identifier] = token(r("\"(?:\"\"|[^\"])+\"".r))
    .map(s => Identifier(s.substring(1, s.length - 1).replace("\"\"", "\""), true))
  private val reservedWords: Set[String] = ("""ABSOLUTE ACTION ADD ALL ALLOCATE ALTER AND ANY ARE AS ASC ASSERTION AT AUTHORIZATION AVG
    BEGIN BETWEEN BIT BIT_LENGTH BOTH BY CASCADE CASCADED CASE CAST CATALOG CHAR CHARACTER CHAR_LENGTH CHARACTER_LENGTH CHECK CLOSE
    COALESCE COLLATE COLLATION COLUMN COMMIT CONNECT CONNECTION CONSTRAINT CONSTRAINTS CONTINUE CONVERT CORRESPONDING COUNT CREATE
    CROSS CURRENT CURRENT_DATE CURRENT_TIME CURRENT_TIMESTAMP CURRENT_USER CURSOR DATE DAY DEALLOCATE DEC DECIMAL DECLARE DEFAULT
    DEFERRABLE DEFERRED DELETE DESC DESCRIBE DESCRIPTOR DIAGNOSTICS DISCONNECT DISTINCT DOMAIN DOUBLE DROP ELSE END ESCAPE EXCEPT EXCEPTION EXEC EXECUTE
    EXISTS EXTERNAL EXTRACT FALSE FETCH FIRST FLOAT FOR FOREIGN FOUND FROM FULL GET GLOBAL GO GOTO GRANT GROUP HAVING HOUR IDENTITY
    IMMEDIATE IN INDICATOR INITIALLY INNER INPUT INSENSITIVE INSERT INT INTEGER INTERSECT INTERVAL INTO IS ISOLATION JOIN KEY LANGUAGE
    LAST LEADING LEFT LEVEL LIKE LOCAL LOWER MATCH MAX MIN MINUTE MODULE MONTH NAMES NATIONAL NATURAL NCHAR NEXT NO NOT NULL NULLIF
    NUMERIC OCTET_LENGTH OF ON ONLY OPEN OPTION OR ORDER OUTER OUTPUT OVERLAPS PAD PARTIAL POSITION PRECISION PREPARE PRESERVE PRIMARY
    PRIOR PRIVILEGES PROCEDURE PUBLIC READ REAL REFERENCES RELATIVE RESTRICT REVOKE RIGHT ROLLBACK ROWS SCHEMA SCROLL SECOND SECTION
    SELECT SESSION SESSION_USER SET SIZE SMALLINT SOME SPACE SQL SQLCODE SQLERROR SQLSTATE SUBSTRING SUM SYSTEM_USER TABLE TEMPORARY
    THEN TIME TIMESTAMP TIMEZONE_HOUR TIMEZONE_MINUTE TO TRAILING TRANSACTION TRANSLATE TRANSLATION TRIM TRUE UNION UNIQUE UNKNOWN
    UPDATE UPPER USAGE USER USING VALUE VALUES VARCHAR VARYING VIEW WHEN WHENEVER WHERE WITH WORK WRITE YEAR ZONE""").split("\\s+").toSet
  private val rawName: P[Identifier] = token(r("[a-zA-Z_][a-zA-Z0-9_]*".r))
    .map(s => Identifier(s, false))
  private val bareName: P[Identifier] = rawName.filter(id => !reservedWords.contains(id.value.toUpperCase(java.util.Locale.ROOT)))
  private val identifier = quotedName | bareName
  private val alias: P[Identifier] = (kw("AS") ~> identifier.withErrorMessage("expected alias after AS")) | identifier
  private val functionName: P[Identifier] =
    (kw("COUNT") | kw("SUM") | kw("AVG") | kw("MIN") | kw("MAX")).map(s => Identifier(s, false)) | identifier
  private val qualified: P[List[Identifier]] = identifier.repeat1By(sym("."))
  private val text: P[Expr] = token(r("'(?:''|[^'])*'".r))
    .map(s => StringLiteral(s.substring(1, s.length - 1).replace("''", "'")))
  private val number: P[Expr] = token(r("[0-9]+(?:\\.[0-9]+)?".r)).map(s => NumberLiteral(BigDecimal(s)))
  private def op(symbol: String): P[(Expr, Expr) => Expr] = sym(symbol).map(_ => (a, b) => Binary(a, symbol, b))
  private def wordOp(word: String): P[(Expr, Expr) => Expr] = kw(word).map(_ => (a, b) => Binary(a, word, b))

  private lazy val call: P[Expr] = rule(for {
    name <- functionName
    _ <- sym("(")
    quantifier <- (kw("DISTINCT") | kw("ALL")).?
    arguments <- (sym("*").map(_ => Star: Expr) | expression).repeat0By(sym(","))
    _ <- sym(")").withErrorMessage("expected ')' after function arguments")
  } yield Call(name, arguments, quantifier.map(_.toUpperCase(java.util.Locale.ROOT)))).filter { call =>
    val aggregate = Set("COUNT", "SUM", "AVG", "MIN", "MAX").contains(call.name.value.toUpperCase(java.util.Locale.ROOT)) && !call.name.quoted
    if (!aggregate) !call.arguments.contains(Star) && call.quantifier.isEmpty
    else call.arguments match {
      case List(Star) => call.name.value.equalsIgnoreCase("COUNT") && call.quantifier.isEmpty
      case List(_) => true
      case _ => false
    }
  }
  private lazy val caseExpression: P[Expr] = rule(for {
    _ <- kw("CASE")
    operand <- expression.?
    branches <- (for {
      _ <- kw("WHEN")
      condition <- expression.withErrorMessage("expected expression after WHEN")
      _ <- kw("THEN").withErrorMessage("expected THEN after WHEN")
      result <- expression.withErrorMessage("expected expression after THEN")
    } yield (condition, result)).+.withErrorMessage("expected WHEN in CASE")
    otherwise <- (kw("ELSE") ~> expression.withErrorMessage("expected expression after ELSE")).?
    _ <- kw("END").withErrorMessage("expected END after CASE")
  } yield CaseExpression(operand, branches, otherwise))
  private lazy val castExpression: P[Expr] = rule(for {
    _ <- kw("CAST")
    _ <- sym("(").withErrorMessage("expected '(' after CAST")
    value <- expression.withErrorMessage("expected expression in CAST")
    _ <- kw("AS").withErrorMessage("expected AS in CAST")
    target <- columnType.withErrorMessage("expected type in CAST")
    _ <- sym(")").withErrorMessage("expected ')' after CAST")
  } yield Cast(value, target))
  private lazy val subquery: P[QueryExpression] = rule(
    sym("(") ~> queryExpression ~< sym(")").withErrorMessage("expected ')' after subquery"))
  private val stringContents: P[String] = token(r("'(?:''|[^'])*'".r))
    .map(s => s.substring(1, s.length - 1).replace("''", "'"))
  private val dateString = "[0-9]+-[0-9]+-[0-9]+"
  private val timeString = "[0-9]+:[0-9]+:[0-9]+(?:[.][0-9]*)?(?:[+-][0-9]+:[0-9]+)?"
  private val dateTimeLiteral: P[Expr] = for {
    kind <- kw("DATE") | kw("TIME") | kw("TIMESTAMP")
    normalized = kind.toUpperCase(java.util.Locale.ROOT)
    pattern = normalized match {
      case "DATE" => dateString
      case "TIME" => timeString
      case _ => dateString + " " + timeString
    }
    value <- stringContents.filter(_.matches(pattern), s"malformed $normalized literal")
      .withErrorMessage(s"expected valid quoted $normalized literal")
  } yield DateTimeLiteral(normalized, value)
  private val systemValue: P[Expr] = (kw("CURRENT_USER") | kw("SESSION_USER") | kw("SYSTEM_USER") | kw("USER") | kw("VALUE") | kw("CURRENT_DATE"))
    .map(s => SystemValue(s.toUpperCase(java.util.Locale.ROOT)))
  private lazy val currentDateTime: P[Expr] = for {
    kind <- kw("CURRENT_TIME") | kw("CURRENT_TIMESTAMP")
    precision <- typePrecision.?
  } yield precision.fold[Expr](SystemValue(kind.toUpperCase(java.util.Locale.ROOT))) { digits =>
    CurrentDateTime(kind.toUpperCase(java.util.Locale.ROOT), digits)
  }

  private lazy val intervalLiteral: P[Expr] = for {
    _ <- kw("INTERVAL")
    negative <- (sym("-").map(_ => true) | sym("+").map(_ => false)).?
    value <- stringContents.withErrorMessage("expected quoted interval")
    qualifier <- intervalQualifier.withErrorMessage("expected interval qualifier")
    literal <- parserOf { index =>
      val fields = IntervalField.values.slice(qualifier.start.ordinal,
        qualifier.end.getOrElse(qualifier.start).ordinal + 1)
      val pattern = fields.zipWithIndex.map { case (field, pos) =>
        val separator = if (pos == 0) "" else field match {
          case IntervalField.Month => "-"
          case IntervalField.Hour => " "
          case _ => ":"
        }
        val digits = if (field == IntervalField.Second) "[0-9]+(?:[.][0-9]*)?" else "[0-9]+"
        separator + digits
      }.mkString
      if (value.matches(pattern)) Success(IntervalLiteral(value, negative.contains(true), qualifier), index)
      else Error("interval text does not match its qualifier", index)
    }
  } yield literal

  private val parameterName: P[Identifier] = sym(":") ~>
    identifier.withErrorMessage("expected parameter name after ':'")
  private val namedParameter: P[NamedParameter] = for {
    name <- parameterName
    indicator <- ((kw("INDICATOR") ~> parameterName.withErrorMessage("expected indicator parameter")) |
      parameterName).?
  } yield NamedParameter(name, indicator)

  private lazy val primary: P[Expr] = rule(
    caseExpression | castExpression |
      (kw("EXISTS") ~> subquery.withErrorMessage("expected subquery after EXISTS")).map(Exists(_)) |
      subquery.map(ScalarSubquery(_)) |
      (sym("(") ~> expression ~< sym(")").withErrorMessage("expected ')'")) |
      kw("NULL").map(_ => NullLiteral: Expr) | dateTimeLiteral | intervalLiteral | currentDateTime | systemValue |
      sym("?").map(_ => Parameter: Expr) | namedParameter | text | number | call | qualified.map(Name(_)))
  private lazy val timeZone: P[TimeZone] =
    kw("LOCAL").map(_ => LocalTimeZone) |
      (kw("TIME") ~> kw("ZONE").withErrorMessage("expected ZONE after TIME") ~>
        primary.withErrorMessage("expected time zone offset")).map(TimeZoneOffset(_))
  private lazy val datetimeFactor: P[Expr] = rule(for {
    value <- primary
    zone <- (kw("AT") ~> timeZone.withErrorMessage("expected LOCAL or TIME ZONE after AT")).?
  } yield zone.fold(value)(AtTimeZone(value, _)))
  private lazy val unary: P[Expr] = rule(
    ((sym("-") | sym("+")) ~ unary).map { case sign ~ value => Unary(sign, value) } | datetimeFactor)
  private lazy val product: P[Expr] = rule(chainl(unary)(op("*") | op("/")))
  private lazy val sum: P[Expr] = rule(chainl(product)(op("+") | op("-")))
  private lazy val predicateSuffix: P[Expr => Expr] = rule(for {
    negated <- kw("NOT").?
    suffix <- (
      (kw("BETWEEN") ~> (for {
        lower <- sum.withErrorMessage("expected lower bound after BETWEEN")
        _ <- kw("AND").withErrorMessage("expected AND in BETWEEN")
        upper <- sum.withErrorMessage("expected upper bound after AND")
      } yield (value: Expr) => Between(value, lower, upper, negated.nonEmpty): Expr)) |
      (kw("IN") ~> (
        subquery.map(q => (value: Expr) => InSubquery(value, q, negated.nonEmpty): Expr) |
        (for {
          _ <- sym("(").withErrorMessage("expected '(' after IN")
          values <- sum.repeat1By(sym(",")).withErrorMessage("expected values in IN list")
          _ <- sym(")").withErrorMessage("expected ')' after IN list")
        } yield (value: Expr) => InList(value, values, negated.nonEmpty): Expr)
      )) |
      (kw("LIKE") ~> (for {
        pattern <- sum.withErrorMessage("expected pattern after LIKE")
        escape <- (kw("ESCAPE") ~> sum.withErrorMessage("expected escape character")).?
      } yield (value: Expr) => Like(value, pattern, escape, negated.nonEmpty): Expr))
    )
  } yield suffix)
  private lazy val comparison: P[Expr] = rule(for {
    left <- sum
    rest <- (
      (kw("IS") ~> (for {
        negated <- kw("NOT").?
        truth <- (kw("NULL") | kw("TRUE") | kw("FALSE") | kw("UNKNOWN")).withErrorMessage("expected NULL, TRUE, FALSE, or UNKNOWN after IS")
      } yield ((value: Expr) => if (truth.equalsIgnoreCase("NULL")) IsNull(value, negated.nonEmpty)
                  else IsTruth(value, truth.toUpperCase(java.util.Locale.ROOT), negated.nonEmpty): Expr))) |
      predicateSuffix |
      (for {
        operator <- sym(">=") | sym("<=") | sym("<>") | sym("=") | sym(">") | sym("<")
        build <- (
          (for {
            quantifier <- kw("ALL") | kw("ANY") | kw("SOME")
            q <- subquery.withErrorMessage("expected subquery after quantifier")
          } yield (value: Expr) => QuantifiedComparison(value, operator, quantifier.toUpperCase(java.util.Locale.ROOT), q): Expr) |
          sum.map(right => (value: Expr) => Binary(value, operator, right): Expr)
        ).commit
      } yield build)
    ).?
  } yield rest.fold(left)(_(left)))
  private lazy val negation: P[Expr] = rule((kw("NOT") ~> negation).map(Unary("NOT", _)) | comparison)
  private lazy val conjunction: P[Expr] = rule(chainl(negation)(wordOp("AND")))
  private lazy val expression: P[Expr] = rule(chainl(conjunction)(wordOp("OR")))
  private lazy val projection: P[Projection] = for {
    expr <- sym("*").map(_ => Star: Expr) |
      (qualified ~< sym(".") ~< sym("*")).map(parts => QualifiedStar(parts): Expr) | expression
    alias <- alias.?
  } yield Projection(expr, alias)
  private lazy val table: P[Table] = rule(
    (for {
      nested <- subquery
      tableAlias <- alias.withErrorMessage("expected alias for derived table")
    } yield Table(Nil, Some(tableAlias), Some(nested))) |
    (for {
      name <- qualified
      tableAlias <- alias.?
    } yield Table(name, tableAlias)))
  private lazy val join: P[Join] = rule(
    (for {
      _ <- kw("CROSS")
      _ <- kw("JOIN").withErrorMessage("expected JOIN after CROSS")
      t <- table.withErrorMessage("expected a table after CROSS JOIN")
    } yield Join("CROSS", t, NoJoinCondition)) |
    (for {
      natural <- kw("NATURAL").?
      kind <- (kw("INNER").map(_ => "INNER") |
        ((kw("LEFT") | kw("RIGHT") | kw("FULL")) ~< kw("OUTER").?)
          .map(_.toUpperCase(java.util.Locale.ROOT))).?
      _ <- kw("JOIN")
      t <- table.withErrorMessage("expected a table after JOIN")
      condition <- (
        (kw("ON") ~> expression.withErrorMessage("expected a JOIN condition")).map(e => JoinOn(e): JoinCondition) |
        (kw("USING") ~> columnNames.withErrorMessage("expected column list after USING")).map(cols => JoinUsing(cols): JoinCondition)
      ).?
    } yield Join(kind.getOrElse("INNER"), t, condition.getOrElse(NoJoinCondition), natural.nonEmpty)))
  private lazy val ordering: P[Order] = for {
    expr <- expression
    direction <- (kw("ASC") | kw("DESC")).?
  } yield Order(expr, direction.exists(_.equalsIgnoreCase("DESC")))
  private lazy val queryBody: P[Query] = rule(for {
    _ <- kw("SELECT")
    quantifier <- (kw("DISTINCT") | kw("ALL")).?
    columns <- projection.repeat1By(sym(",")).withErrorMessage("expected SELECT list")
    _ <- kw("FROM").withErrorMessage("expected FROM")
    from <- table.withErrorMessage("expected table after FROM")
    joins <- join.*
    additional <- (for {
      _ <- sym(",")
      next <- table.withErrorMessage("expected table after comma")
      nextJoins <- join.*
    } yield FromItem(next, nextJoins)).*
    where <- (kw("WHERE") ~> expression.withErrorMessage("expected expression after WHERE")).?
    group <- (kw("GROUP") ~> (kw("BY").withErrorMessage("expected BY after GROUP") ~> expression.repeat1By(sym(",")).withErrorMessage("expected grouping expression"))).?
    having <- (kw("HAVING") ~> expression.withErrorMessage("expected expression after HAVING")).?
  } yield Query(quantifier.exists(_.equalsIgnoreCase("DISTINCT")), columns, from, joins, where, Nil, None, group.getOrElse(Nil), having, additional))
  private lazy val updateSource: P[Expr] = kw("DEFAULT").map(_ => DefaultValue: Expr) | expression
  private lazy val valueRow: P[List[Expr]] = rule(
    (sym("(") ~> updateSource.repeat1By(sym(",")).withErrorMessage("expected row values") ~<
      sym(")").withErrorMessage("expected ')' after row values")) |
      updateSource.map(List(_)))
  private lazy val valuesQuery: P[QueryExpression] =
    (kw("VALUES") ~> valueRow.repeat1By(sym(",")).withErrorMessage("expected row after VALUES"))
      .map(Values(_))
  private val explicitTable: P[QueryExpression] =
    (kw("TABLE") ~> qualified.withErrorMessage("expected name after TABLE")).map(ExplicitTable(_))

  // SQL-92 §7.10 gives INTERSECT higher precedence than UNION and EXCEPT.
  private lazy val queryPrimary: P[QueryExpression] = rule(
    queryBody.map(q => q: QueryExpression) | valuesQuery | explicitTable |
      (sym("(") ~> queryExpression ~< sym(")").withErrorMessage("expected ')' after query")))
  private def setOperator(word: String): P[(QueryExpression, QueryExpression) => QueryExpression] = for {
    _ <- kw(word)
    all <- kw("ALL").?
    corresponding <- (kw("CORRESPONDING") ~>
      (kw("BY") ~> columnNames.withErrorMessage("expected column list after CORRESPONDING BY")).?
        .map(cols => Corresponding(cols.getOrElse(Nil)))).?
  } yield (left, right) => SetQuery(left, word, all.nonEmpty, right, corresponding)
  private lazy val queryTerm: P[QueryExpression] = rule(chainl(queryPrimary)(setOperator("INTERSECT")))
  private lazy val queryExpression: P[QueryExpression] = rule(
    chainl(queryTerm)(setOperator("UNION") | setOperator("EXCEPT")))
  private lazy val orderClause: P[List[Order]] = kw("ORDER") ~>
    (kw("BY").withErrorMessage("expected BY after ORDER") ~> ordering.repeat1By(sym(",")).withErrorMessage("expected ordering"))
  private lazy val orderedQuery: P[QueryExpression] = for {
    body <- queryExpression
    order <- orderClause.?
  } yield (body, order) match {
    case (q: Query, Some(items)) => q.copy(order = items)
    case (q, Some(items)) => OrderedQuery(q, items)
    case (q, None) => q
  }
  lazy val query: P[Query] = space ~> (for {
    body <- queryBody
    order <- orderClause.?
    _ <- sym(";").?
  } yield body.copy(order = order.getOrElse(Nil)))
  def parseQueryExpression(input: String): Result[QueryExpression] =
    parse(space ~> (orderedQuery ~< sym(";").?), input)

  private lazy val insert: P[Statement] = for {
    _ <- kw("INSERT")
    _ <- kw("INTO").withErrorMessage("expected INTO after INSERT")
    tableName <- qualified.withErrorMessage("expected table after INTO")
    statement <- (
      (kw("DEFAULT") ~> kw("VALUES").withErrorMessage("expected VALUES after DEFAULT"))
        .map(_ => InsertDefaultValues(tableName): Statement) |
      (for {
        // A parenthesized query can also start immediately after the table name.
        columns <- (sym("(") ~> identifier.repeat1By(sym(",")) ~<
          sym(")").withErrorMessage("expected ')' after insert columns")).?
        source <- queryExpression.withErrorMessage("expected a query or VALUES after INSERT table")
      } yield source match {
        case Values(List(row)) => Insert(tableName, columns.getOrElse(Nil), row)
        case query => InsertQuery(tableName, columns.getOrElse(Nil), query)
      })
    )
  } yield statement

  private lazy val assignment: P[Assignment] = for {
    column <- identifier
    _ <- sym("=").withErrorMessage("expected '=' in assignment")
    value <- updateSource.withErrorMessage("expected assignment value")
  } yield Assignment(column, value)

  private lazy val mutationWhere: P[Either[Identifier, Expr]] = kw("WHERE") ~> (
    (kw("CURRENT") ~> kw("OF").withErrorMessage("expected OF after WHERE CURRENT") ~>
      identifier.withErrorMessage("expected cursor name after CURRENT OF")).map(Left(_)) |
      expression.withErrorMessage("expected expression after WHERE").map(Right(_)))

  private lazy val update: P[Statement] = for {
    _ <- kw("UPDATE")
    tableName <- qualified.withErrorMessage("expected table after UPDATE")
    _ <- kw("SET").withErrorMessage("expected SET after UPDATE table")
    assignments <- assignment.repeat1By(sym(",")).withErrorMessage("expected assignments after SET")
    where <- mutationWhere.?
  } yield where match {
    case Some(Left(cursor)) => PositionedUpdate(tableName, assignments, cursor)
    case Some(Right(condition)) => Update(tableName, assignments, Some(condition))
    case None => Update(tableName, assignments, None)
  }

  private lazy val delete: P[Statement] = for {
    _ <- kw("DELETE")
    _ <- kw("FROM").withErrorMessage("expected FROM after DELETE")
    tableName <- qualified.withErrorMessage("expected table after DELETE FROM")
    where <- mutationWhere.?
  } yield where match {
    case Some(Left(cursor)) => PositionedDelete(tableName, cursor)
    case Some(Right(condition)) => Delete(tableName, Some(condition))
    case None => Delete(tableName, None)
  }

  private val typeName: P[String] =
    (kw("NATIONAL") ~> (kw("CHARACTER") | kw("CHAR")) ~ kw("VARYING").?)
      .map { case base ~ varying => "NATIONAL " + base.toUpperCase(java.util.Locale.ROOT) + (if (varying.nonEmpty) " VARYING" else "") } |
    ((kw("CHARACTER") | kw("CHAR") | kw("NCHAR") | kw("BIT")) ~ kw("VARYING").?)
      .map { case base ~ varying => base.toUpperCase(java.util.Locale.ROOT) + (if (varying.nonEmpty) " VARYING" else "") } |
    (kw("DOUBLE") ~> kw("PRECISION").withErrorMessage("expected PRECISION after DOUBLE")).map(_ => "DOUBLE PRECISION") |
    (kw("VARCHAR") | kw("INTEGER") | kw("INT") | kw("SMALLINT") | kw("DECIMAL") | kw("DEC") |
      kw("NUMERIC") | kw("REAL") | kw("FLOAT"))
      .map(_.toUpperCase(java.util.Locale.ROOT))
  private val typeSize: P[Int] = token(r("[0-9]{1,9}".r)).map(_.toInt)
  private val typePrecision: P[Int] = sym("(") ~>
    typeSize.withErrorMessage("expected precision") ~< sym(")").withErrorMessage("expected ')' after precision")
  private val intervalField: P[IntervalField] = IntervalField.values.toList
    .map(field => kw(field.toString.toUpperCase(java.util.Locale.ROOT)).map(_ => field))
    .reduce(_ | _)
  private val intervalQualifier: P[IntervalQualifier] = (for {
    start <- intervalField
    precision <- (sym("(") ~> (typeSize ~ (sym(",") ~> typeSize).?) ~<
      sym(")").withErrorMessage("expected ')' after interval precision")).?
    end <- (kw("TO") ~> (intervalField.withErrorMessage("expected interval end field") ~ typePrecision.?)).?
  } yield {
    val (leading, singleFractional) = precision match {
      case Some(first ~ second) => (Some(first), second)
      case None => (None, None)
    }
    (start, leading, singleFractional, end)
  }).filter({ case (start, leading, fractional, end) =>
    leading.forall(_ > 0) && (fractional.isEmpty || (start == IntervalField.Second && end.isEmpty)) &&
      end.forall { case last ~ digits =>
        start.ordinal < last.ordinal &&
          (start.ordinal <= IntervalField.Month.ordinal) == (last.ordinal <= IntervalField.Month.ordinal) &&
          (digits.isEmpty || last == IntervalField.Second)
      }
  }, "invalid interval field range or precision").map { case (start, leading, fractional, end) =>
    end match {
      case Some(last ~ digits) => IntervalQualifier(start, Some(last), leading, digits)
      case None => IntervalQualifier(start, None, leading, fractional)
    }
  }
  private val datetimeType: P[DataType] = kw("DATE").map(_ => DataType("DATE", None, None)) | (for {
    kind <- kw("TIME") | kw("TIMESTAMP")
    precision <- typePrecision.?
    zone <- (kw("WITH") ~> kw("TIME").withErrorMessage("expected TIME after WITH") ~>
      kw("ZONE").withErrorMessage("expected ZONE after WITH TIME")).?
  } yield DataType(kind.toUpperCase(java.util.Locale.ROOT), precision, None, withTimeZone = zone.nonEmpty))
  private val intervalType: P[DataType] = (kw("INTERVAL") ~>
    intervalQualifier.withErrorMessage("expected interval type qualifier"))
      .map(qualifier => DataType("INTERVAL", None, None, interval = Some(qualifier)))
  private val ordinaryType: P[DataType] = (for {
    name <- typeName
    params <- (sym("(") ~> (typeSize ~ (sym(",") ~> typeSize).?) ~< sym(")").withErrorMessage("expected ')' after type size")).?
  } yield params match {
    case Some(precision ~ scale) => DataType(name, Some(precision), scale)
    case None => DataType(name, None, None)
  }).filter { data =>
    val varying = data.name == "VARCHAR" || data.name.endsWith(" VARYING")
    val noArguments = Set("INTEGER", "INT", "SMALLINT", "REAL", "DOUBLE PRECISION", "DATE").contains(data.name)
    val hasScale = Set("DECIMAL", "DEC", "NUMERIC").contains(data.name)
    (!varying || data.precision.nonEmpty) && (!noArguments || data.precision.isEmpty) &&
      (data.scale.isEmpty || hasScale) && data.precision.forall(_ > 0)
  }
  private val charsetTypes = Set("CHAR", "CHARACTER", "CHAR VARYING", "CHARACTER VARYING", "VARCHAR")
  private val ordinaryTypeWithCharset: P[DataType] = ordinaryType.flatMap { data =>
    if (charsetTypes.contains(data.name))
      (characterSetKeyword ~> qualified.withErrorMessage("expected character set name")).?
        .map(charset => data.copy(characterSet = charset))
    else parserOf(index => Success(data, index))
  }
  private val dataType: P[DataType] = datetimeType | intervalType | ordinaryTypeWithCharset
  private val columnNames: P[List[Identifier]] =
    sym("(") ~> identifier.repeat1By(sym(",")).withErrorMessage("expected column name") ~<
      sym(")").withErrorMessage("expected ')' after columns")
  private val referentialAction: P[String] =
    kw("CASCADE").map(_ => "CASCADE") |
      (kw("SET") ~> (kw("NULL") | kw("DEFAULT")).withErrorMessage("expected NULL or DEFAULT after SET"))
        .map(s => "SET " + s.toUpperCase(java.util.Locale.ROOT)) |
      (kw("NO") ~> kw("ACTION").withErrorMessage("expected ACTION after NO")).map(_ => "NO ACTION")
  private val referentialRule: P[(String, String)] = kw("ON") ~> (for {
    event <- (kw("UPDATE") | kw("DELETE")).withErrorMessage("expected UPDATE or DELETE after ON")
    action <- referentialAction.withErrorMessage("expected referential action")
  } yield (event.toUpperCase(java.util.Locale.ROOT), action))
  private val referentialOptions: P[ReferentialOptions] = (for {
    matchType <- (kw("MATCH") ~> (kw("FULL") | kw("PARTIAL")).withErrorMessage("expected FULL or PARTIAL after MATCH")).?
    actions <- referentialRule.*
  } yield (matchType, actions)).filter { case (_, actions) =>
    actions.size <= 2 && actions.map(_._1).distinct.size == actions.size
  }.map { case (matchType, actions) =>
    val lookup = actions.toMap
    ReferentialOptions(matchType.map(_.toUpperCase(java.util.Locale.ROOT)), lookup.get("UPDATE"), lookup.get("DELETE"))
  }
  private lazy val columnConstraintBody: P[ColumnConstraint] = rule(
    (kw("NOT") ~> kw("NULL").withErrorMessage("expected NULL after NOT")).map(_ => ColumnNotNull: ColumnConstraint) |
    (kw("PRIMARY") ~> kw("KEY").withErrorMessage("expected KEY after PRIMARY")).map(_ => ColumnPrimaryKey: ColumnConstraint) |
    kw("UNIQUE").map(_ => ColumnUnique: ColumnConstraint) |
    (kw("REFERENCES") ~> (for {
      target <- qualified.withErrorMessage("expected referenced table")
      columns <- columnNames.?
      options <- referentialOptions
    } yield ColumnReferences(target, columns.getOrElse(Nil), options): ColumnConstraint)) |
    (kw("CHECK") ~> (sym("(") ~> expression ~< sym(")").withErrorMessage("expected ')' after CHECK")))
      .map(condition => ColumnCheck(condition): ColumnConstraint))
  private lazy val columnConstraint: P[ColumnConstraint] = rule(for {
    constraintName <- (kw("CONSTRAINT") ~> identifier.withErrorMessage("expected constraint name")).?
    constraint <- columnConstraintBody
  } yield constraintName.map(name => NamedColumnConstraint(name, constraint)).getOrElse(constraint))
  private val columnType: P[DataType] = dataType |
    qualified.map(parts => DataType(parts.map(_.value).mkString("."), None, None, Some(parts)))
  private lazy val column: P[Column] = for {
    name <- identifier
    columnType <- this.columnType.withErrorMessage("expected a data type or domain name")
    default <- (kw("DEFAULT") ~> expression.withErrorMessage("expected default value")).?
    constraints <- columnConstraint.*
    collation <- (kw("COLLATE") ~> qualified.withErrorMessage("expected collation name")).?
  } yield Column(name, columnType,
    constraints.exists {
      case ColumnNotNull | NamedColumnConstraint(_, ColumnNotNull) => true
      case _ => false
    }, default, constraints.filterNot(_ == ColumnNotNull), collation)

  private lazy val tableConstraint: P[TableConstraint] = rule(for {
    constraintName <- (kw("CONSTRAINT") ~> identifier.withErrorMessage("expected constraint name")).?
    constraint <- (
      (kw("PRIMARY") ~> kw("KEY").withErrorMessage("expected KEY after PRIMARY") ~>
        columnNames).map(cols => PrimaryKey(constraintName, cols): TableConstraint) |
      (kw("UNIQUE") ~> columnNames).map(cols => Unique(constraintName, cols): TableConstraint) |
      (for {
        _ <- kw("FOREIGN")
        _ <- kw("KEY").withErrorMessage("expected KEY after FOREIGN")
        cols <- columnNames
        _ <- kw("REFERENCES").withErrorMessage("expected REFERENCES after FOREIGN KEY")
        target <- qualified.withErrorMessage("expected referenced table")
        targetCols <- columnNames.?
        options <- referentialOptions
      } yield ForeignKey(constraintName, cols, target, targetCols.getOrElse(Nil), options): TableConstraint) |
      (kw("CHECK") ~> (sym("(") ~> expression ~< sym(")").withErrorMessage("expected ')' after CHECK")))
        .map(expr => Check(constraintName, expr): TableConstraint)
    )
  } yield constraint)
  private lazy val createTable: P[Statement] = for {
    _ <- kw("TABLE")
    name <- qualified.withErrorMessage("expected table name")
    _ <- sym("(").withErrorMessage("expected '(' after table name")
    elements <- (tableConstraint.map(Right(_)) | column.map(Left(_))).repeat1By(sym(","))
      .withErrorMessage("expected column or table constraint")
    _ <- sym(")").withErrorMessage("expected ')' after table definitions")
  } yield CreateTable(name, elements.collect { case Left(c) => c }, elements.collect { case Right(c) => c })

  private lazy val createView: P[Statement] = for {
    _ <- kw("VIEW")
    name <- qualified.withErrorMessage("expected view name")
    columns <- columnNames.?
    _ <- kw("AS").withErrorMessage("expected AS in CREATE VIEW")
    q <- queryExpression.withErrorMessage("expected query after AS")
    check <- (kw("WITH") ~> (for {
      level <- (kw("CASCADED") | kw("LOCAL")).?
      _ <- kw("CHECK").withErrorMessage("expected CHECK after WITH")
      _ <- kw("OPTION").withErrorMessage("expected OPTION after CHECK")
    } yield level.map(_.toUpperCase(java.util.Locale.ROOT)).getOrElse("DEFAULT"))).?
  } yield CreateView(name, columns.getOrElse(Nil), q, check)

  private val constraintTiming: P[Boolean] = kw("INITIALLY") ~>
    (kw("DEFERRED") | kw("IMMEDIATE")).withErrorMessage("expected DEFERRED or IMMEDIATE")
      .map(_.equalsIgnoreCase("DEFERRED"))
  private val deferrability: P[Boolean] = kw("DEFERRABLE").map(_ => true) |
    (kw("NOT") ~> kw("DEFERRABLE").withErrorMessage("expected DEFERRABLE after NOT")).map(_ => false)
  private val constraintAttributes: P[ConstraintAttributes] =
    (constraintTiming ~ deferrability.?).map { case timing ~ mode => ConstraintAttributes(Some(timing), mode) } |
      (deferrability ~ constraintTiming.?).map { case mode ~ timing => ConstraintAttributes(timing, Some(mode)) }
  private lazy val checkCondition: P[Expr] = kw("CHECK") ~>
    (sym("(").withErrorMessage("expected '(' after CHECK") ~>
      expression.withErrorMessage("expected CHECK condition") ~<
      sym(")").withErrorMessage("expected ')' after CHECK condition"))
  private lazy val domainCheck: P[DomainCheck] = for {
    name <- (kw("CONSTRAINT") ~> qualified.withErrorMessage("expected constraint name")).?
    condition <- if (name.isDefined) checkCondition.withErrorMessage("expected CHECK after constraint name")
                 else checkCondition
    attributes <- constraintAttributes.?
  } yield DomainCheck(name, condition, attributes)

  private lazy val defaultClause: P[Expr] = kw("DEFAULT") ~> expression.withErrorMessage("expected default value")
  private lazy val createDomain: P[Statement] = for {
    _ <- kw("DOMAIN")
    name <- qualified.withErrorMessage("expected domain name")
    _ <- kw("AS").?
    domainType <- dataType.withErrorMessage("expected domain type")
    default <- defaultClause.?
    checks <- domainCheck.*
    collation <- (kw("COLLATE") ~> qualified.withErrorMessage("expected collation name")).?
  } yield CreateDomain(name, domainType, default, checks, collation)

  private lazy val createAssertion: P[Statement] = for {
    _ <- kw("ASSERTION")
    name <- qualified.withErrorMessage("expected assertion name")
    condition <- checkCondition.withErrorMessage("expected CHECK in assertion")
    attributes <- constraintAttributes.?
  } yield CreateAssertion(name, condition, attributes)

  private val characterSetKeyword: P[String] =
    kw("CHARACTER") ~> kw("SET").withErrorMessage("expected SET after CHARACTER")
  private val externalName: P[String] = kw("EXTERNAL") ~>
    (sym("(").withErrorMessage("expected '(' after EXTERNAL") ~>
      stringContents.withErrorMessage("expected quoted external name") ~<
      sym(")").withErrorMessage("expected ')' after external name"))
  private val collationSource: P[CollationSource] =
    externalName.map(ExternalCollation(_)) |
      (kw("DESC") ~> (sym("(").withErrorMessage("expected '(' after DESC") ~>
        qualified.withErrorMessage("expected collation name") ~<
        sym(")").withErrorMessage("expected ')' after collation name"))).map(NamedCollation(_, true)) |
      kw("DEFAULT").map(_ => DefaultCollation) |
      (for {
        _ <- kw("TRANSLATION")
        translation <- qualified.withErrorMessage("expected translation name")
        thenCollation <- (kw("THEN") ~> kw("COLLATION").withErrorMessage("expected COLLATION after THEN") ~>
          qualified.withErrorMessage("expected collation name")).?
      } yield TranslatedCollation(translation, thenCollation)) |
      qualified.map(NamedCollation(_, false))
  private val createCharacterSet: P[Statement] = for {
    _ <- characterSetKeyword
    name <- qualified.withErrorMessage("expected character set name")
    _ <- kw("AS").?
    _ <- kw("GET").withErrorMessage("expected GET after character set name")
    source <- qualified.withErrorMessage("expected source character set")
    collation <- ((kw("COLLATE") ~> qualified.withErrorMessage("expected collation name")).map(CollateUsing(_)) |
      (kw("COLLATION") ~> kw("FROM").withErrorMessage("expected FROM after COLLATION") ~>
        collationSource.withErrorMessage("expected collation source")).map(CollationFrom(_))).?
  } yield CreateCharacterSet(name, source, collation)
  private val padAttribute: P[Boolean] =
    (kw("NO") ~> kw("PAD").withErrorMessage("expected PAD after NO")).map(_ => false) |
      (kw("PAD") ~> kw("SPACE").withErrorMessage("expected SPACE after PAD")).map(_ => true)
  private val createCollation: P[Statement] = for {
    _ <- kw("COLLATION")
    name <- qualified.withErrorMessage("expected collation name")
    _ <- kw("FOR").withErrorMessage("expected FOR after collation name")
    charset <- qualified.withErrorMessage("expected character set")
    _ <- kw("FROM").withErrorMessage("expected FROM after character set")
    source <- collationSource.withErrorMessage("expected collation source")
    pad <- padAttribute.?
  } yield CreateCollation(name, charset, source, pad)
  private val translationSource: P[TranslationSource] =
    externalName.map(ExternalTranslation(_)) | kw("IDENTITY").map(_ => IdentityTranslation) |
      qualified.map(NamedTranslation(_))
  private val createTranslation: P[Statement] = for {
    _ <- kw("TRANSLATION")
    name <- qualified.withErrorMessage("expected translation name")
    _ <- kw("FOR").withErrorMessage("expected FOR after translation name")
    from <- qualified.withErrorMessage("expected source character set")
    _ <- kw("TO").withErrorMessage("expected TO after source character set")
    to <- qualified.withErrorMessage("expected target character set")
    _ <- kw("FROM").withErrorMessage("expected FROM after target character set")
    source <- translationSource.withErrorMessage("expected translation source")
  } yield CreateTranslation(name, from, to, source)
  private lazy val schemaObject: P[Statement] =
    createTable | createView | createDomain | createAssertion | createCharacterSet | createCollation | createTranslation

  private lazy val schemaElement: P[Statement] = rule(
    (kw("CREATE") ~> schemaObject
      .withErrorMessage("expected schema element after CREATE")) | grant)
  private val schemaAuthorization: P[Identifier] =
    kw("AUTHORIZATION") ~> identifier.withErrorMessage("expected authorization identifier")
  private lazy val createSchema: P[Statement] = for {
    _ <- kw("SCHEMA")
    header <- (schemaAuthorization.map(auth => (None, Some(auth))) |
      (qualified ~ schemaAuthorization.?).map { case name ~ auth => (Some(name), auth) })
      .withErrorMessage("expected schema name or AUTHORIZATION")
    charset <- (kw("DEFAULT") ~> kw("CHARACTER").withErrorMessage("expected CHARACTER") ~>
      kw("SET").withErrorMessage("expected SET") ~> qualified.withErrorMessage("expected character set name")).?
    elements <- schemaElement.*
  } yield CreateSchema(header._1, header._2, charset, elements)

  private lazy val create: P[Statement] = kw("CREATE") ~>
    (schemaObject | createSchema).withErrorMessage("expected schema definition after CREATE")
  private lazy val drop: P[Statement] = kw("DROP") ~> (
    (kw("ASSERTION") ~> qualified.withErrorMessage("expected assertion name")).map(DropAssertion(_)) |
    (characterSetKeyword ~> qualified.withErrorMessage("expected character set name")).map(DropCharacterSet(_)) |
    (kw("COLLATION") ~> qualified.withErrorMessage("expected collation name")).map(DropCollation(_)) |
    (kw("TRANSLATION") ~> qualified.withErrorMessage("expected translation name")).map(DropTranslation(_)) |
    (for {
      kind <- (kw("TABLE") | kw("VIEW") | kw("DOMAIN") | kw("SCHEMA"))
        .withErrorMessage("expected schema object after DROP")
      name <- qualified.withErrorMessage("expected object name after DROP")
      behavior <- dropBehavior.withErrorMessage("expected CASCADE or RESTRICT after DROP")
    } yield DropObject(kind.toUpperCase(java.util.Locale.ROOT), name, behavior)))
  private val dropBehavior: P[String] = (kw("CASCADE") | kw("RESTRICT"))
    .map(_.toUpperCase(java.util.Locale.ROOT))
  private lazy val alterAction: P[AlterAction] = rule(
    (kw("ADD") ~> (tableConstraint.map(AddConstraint(_): AlterAction) |
      ((kw("COLUMN").? ~> column).map(AddColumn(_): AlterAction))).withErrorMessage("expected column or constraint after ADD")) |
    (kw("DROP") ~> (
      (for {
        _ <- kw("CONSTRAINT")
        name <- identifier.withErrorMessage("expected constraint name")
        behavior <- dropBehavior.withErrorMessage("expected CASCADE or RESTRICT")
      } yield DropConstraint(name, behavior): AlterAction) |
      (for {
        _ <- kw("COLUMN").?
        name <- identifier.withErrorMessage("expected column name")
        behavior <- dropBehavior.withErrorMessage("expected CASCADE or RESTRICT")
      } yield DropColumn(name, behavior): AlterAction))) |
    (kw("ALTER") ~> (for {
      _ <- kw("COLUMN").?
      name <- identifier.withErrorMessage("expected column name")
      action <- ((kw("SET") ~> kw("DEFAULT").withErrorMessage("expected DEFAULT after SET") ~>
        expression.withErrorMessage("expected default value")).map(v => SetDefault(name, v): AlterAction) |
        (kw("DROP") ~> kw("DEFAULT").withErrorMessage("expected DEFAULT after DROP"))
          .map(_ => DropDefault(name): AlterAction))
    } yield action)))
  private lazy val domainAction: P[DomainAction] =
    (kw("SET") ~> defaultClause.withErrorMessage("expected DEFAULT after SET")).map(SetDomainDefault(_)) |
      (kw("ADD") ~> domainCheck.withErrorMessage("expected domain CHECK after ADD")).map(AddDomainCheck(_)) |
      (kw("DROP") ~> (kw("DEFAULT").map(_ => DropDomainDefault) |
        (kw("CONSTRAINT") ~> qualified.withErrorMessage("expected constraint name")).map(DropDomainCheck(_)))
        .withErrorMessage("expected DEFAULT or CONSTRAINT after DROP"))
  private lazy val alter: P[Statement] = kw("ALTER") ~> (
    (for {
      _ <- kw("TABLE")
      name <- qualified.withErrorMessage("expected table name after ALTER TABLE")
      action <- alterAction.withErrorMessage("expected ALTER TABLE action")
    } yield AlterTable(name, action)) |
    (for {
      _ <- kw("DOMAIN")
      name <- qualified.withErrorMessage("expected domain name after ALTER DOMAIN")
      action <- domainAction.withErrorMessage("expected ALTER DOMAIN action")
    } yield AlterDomain(name, action))
  ).withErrorMessage("expected TABLE or DOMAIN after ALTER")

  private val privilege: P[Privilege] = for {
    action <- (kw("SELECT") | kw("DELETE") | kw("INSERT") | kw("UPDATE") | kw("REFERENCES") | kw("USAGE"))
    name = action.toUpperCase(java.util.Locale.ROOT)
    columns <- if (Set("INSERT", "UPDATE", "REFERENCES").contains(name)) columnNames.? else parserOf(i => Success(None, i))
  } yield Privilege(name, columns.getOrElse(Nil))
  private val privileges: P[List[Privilege]] =
    (kw("ALL") ~> kw("PRIVILEGES").withErrorMessage("expected PRIVILEGES after ALL"))
      .map(_ => List(Privilege("ALL", Nil))) | privilege.repeat1By(sym(","))
  private val privilegeObject: P[PrivilegeObject] = for {
    kind <- (kw("TABLE") | kw("DOMAIN") | kw("COLLATION") | (kw("CHARACTER") ~> kw("SET")).map(_ => "CHARACTER SET") | kw("TRANSLATION")).?
    name <- qualified.withErrorMessage("expected privilege object")
  } yield PrivilegeObject(kind.map(_.toUpperCase(java.util.Locale.ROOT)).getOrElse("TABLE"), name)
  private val grantee: P[Grantee] = kw("PUBLIC").map(_ => PublicGrantee: Grantee) | identifier.map(NamedGrantee(_))
  private lazy val grant: P[Statement] = for {
    _ <- kw("GRANT")
    permissions <- privileges.withErrorMessage("expected privileges after GRANT")
    _ <- kw("ON").withErrorMessage("expected ON after privileges")
    target <- privilegeObject
    _ <- kw("TO").withErrorMessage("expected TO after privilege object")
    recipients <- grantee.repeat1By(sym(",")).withErrorMessage("expected grantee after TO")
    grantOption <- (kw("WITH") ~> kw("GRANT").withErrorMessage("expected GRANT after WITH") ~>
      kw("OPTION").withErrorMessage("expected OPTION after WITH GRANT")).?
  } yield Grant(permissions, target, recipients, grantOption.nonEmpty)
  private lazy val revoke: P[Statement] = for {
    _ <- kw("REVOKE")
    grantOnly <- (kw("GRANT") ~> kw("OPTION").withErrorMessage("expected OPTION after GRANT") ~>
      kw("FOR").withErrorMessage("expected FOR after GRANT OPTION")).?
    permissions <- privileges.withErrorMessage("expected privileges after REVOKE")
    _ <- kw("ON").withErrorMessage("expected ON after privileges")
    target <- privilegeObject
    _ <- kw("FROM").withErrorMessage("expected FROM after privilege object")
    recipients <- grantee.repeat1By(sym(",")).withErrorMessage("expected grantee after FROM")
    behavior <- dropBehavior.withErrorMessage("expected CASCADE or RESTRICT")
  } yield Revoke(grantOnly.nonEmpty, permissions, target, recipients, behavior)

  private val transaction: P[Statement] = ((kw("COMMIT") | kw("ROLLBACK")) ~< kw("WORK").?)
    .map(action => Transaction(action.toUpperCase(java.util.Locale.ROOT)))

  // Module cursor statements from SQL-92 §13.1–13.4.
  private lazy val cursorAccess: P[CursorAccess] =
    (kw("READ") ~> kw("ONLY").withErrorMessage("expected ONLY after READ")).map(_ => CursorReadOnly) |
      (kw("UPDATE") ~> (kw("OF") ~> identifier.repeat1By(sym(","))
        .withErrorMessage("expected columns after OF")).?).map(cols => CursorForUpdate(cols.getOrElse(Nil)))
  private lazy val declareCursor: P[Statement] = for {
    _ <- kw("DECLARE")
    name <- identifier.withErrorMessage("expected cursor name")
    insensitive <- kw("INSENSITIVE").?
    scroll <- kw("SCROLL").?
    _ <- kw("CURSOR").withErrorMessage("expected CURSOR")
    _ <- kw("FOR").withErrorMessage("expected FOR after CURSOR")
    source <- orderedQuery.withErrorMessage("expected cursor query")
    access <- (kw("FOR") ~> cursorAccess.withErrorMessage("expected READ ONLY or UPDATE after FOR")).?
  } yield DeclareCursor(name, insensitive.nonEmpty, scroll.nonEmpty, source, access)
  private val openCursor: P[Statement] =
    (kw("OPEN") ~> identifier.withErrorMessage("expected cursor name after OPEN")).map(OpenCursor(_))
  private val closeCursor: P[Statement] =
    (kw("CLOSE") ~> identifier.withErrorMessage("expected cursor name after CLOSE")).map(CloseCursor(_))
  private lazy val fetchOrientation: P[FetchOrientation] =
    (kw("NEXT") | kw("PRIOR") | kw("FIRST") | kw("LAST"))
      .map(word => FetchOrientation(word.toUpperCase(java.util.Locale.ROOT), None)) |
      (for {
        word <- kw("ABSOLUTE") | kw("RELATIVE")
        offset <- (namedParameter | (for {
          sign <- (sym("+") | sym("-")).?
          value <- number
        } yield sign.fold(value)(Unary(_, value)))).withErrorMessage("expected fetch offset")
      } yield FetchOrientation(word.toUpperCase(java.util.Locale.ROOT), Some(offset)))
  private lazy val fetchCursor: P[Statement] = for {
    _ <- kw("FETCH")
    orientation <- (
      (fetchOrientation ~< kw("FROM").withErrorMessage("expected FROM after orientation")).map(Some(_)) |
        kw("FROM").map(_ => None)
    ).?
    name <- identifier.withErrorMessage("expected cursor name after FETCH")
    _ <- kw("INTO").withErrorMessage("expected INTO after cursor name")
    targets <- namedParameter.repeat1By(sym(",")).withErrorMessage("expected target parameter")
  } yield FetchCursor(name, orientation.flatten, targets)

  private val simpleValue: P[Expr] = namedParameter | text | dateTimeLiteral | (for {
    sign <- (sym("+") | sym("-")).?
    value <- number
  } yield sign.fold(value)(Unary(_, value)))
  private val isolationLevel: P[String] =
    (kw("READ") ~> (kw("COMMITTED") | kw("UNCOMMITTED")).withErrorMessage("expected COMMITTED or UNCOMMITTED"))
      .map(level => "READ " + level.toUpperCase(java.util.Locale.ROOT)) |
      (kw("REPEATABLE") ~> kw("READ").withErrorMessage("expected READ after REPEATABLE")).map(_ => "REPEATABLE READ") |
      kw("SERIALIZABLE").map(_ => "SERIALIZABLE")
  private val transactionMode: P[TransactionMode] =
    (kw("ISOLATION") ~> kw("LEVEL").withErrorMessage("expected LEVEL after ISOLATION") ~>
      isolationLevel.withErrorMessage("expected isolation level")).map(TransactionIsolation(_)) |
      (kw("READ") ~> (kw("ONLY") | kw("WRITE")).withErrorMessage("expected ONLY or WRITE after READ"))
        .map(word => TransactionAccess(word.equalsIgnoreCase("ONLY"))) |
      (kw("DIAGNOSTICS") ~> kw("SIZE").withErrorMessage("expected SIZE after DIAGNOSTICS") ~>
        simpleValue.withErrorMessage("expected diagnostics size")).map(DiagnosticsSize(_))
  private val setStatement: P[Statement] = kw("SET") ~> (
    (kw("TRANSACTION") ~> transactionMode.repeat1By(sym(",")).withErrorMessage("expected transaction mode"))
      .map(SetTransaction(_)) |
    (for {
      _ <- kw("CONSTRAINTS")
      names <- (kw("ALL").map(_ => None) | qualified.repeat1By(sym(",")).map(Some(_)))
        .withErrorMessage("expected ALL or constraint names")
      mode <- (kw("DEFERRED") | kw("IMMEDIATE")).withErrorMessage("expected DEFERRED or IMMEDIATE")
    } yield SetConstraints(names, mode.equalsIgnoreCase("DEFERRED"))) |
      (kw("CONNECTION") ~> rule(connectionReference).withErrorMessage("expected connection name or DEFAULT"))
        .map(SetConnection(_)) |
      rule(sessionSetting) |
      (kw("TIME") ~> kw("ZONE").withErrorMessage("expected ZONE after SET TIME") ~>
        (kw("LOCAL").map(_ => LocalTimeZone) | rule(expression).map(TimeZoneOffset(_)))
          .withErrorMessage("expected LOCAL or interval after SET TIME ZONE")).map(SetTimeZone(_)) |
      rule(setDescriptor)
  ).withErrorMessage("expected SQL setting after SET")

  private val connectionReference: P[ConnectionReference] =
    kw("DEFAULT").map(_ => DefaultConnection) | simpleValue.map(NamedConnection(_))
  private val connect: P[Statement] =
    kw("CONNECT") ~> kw("TO").withErrorMessage("expected TO after CONNECT") ~> (
      kw("DEFAULT").map(_ => Connect(None, None, None)) |
      (for {
        server <- simpleValue.withErrorMessage("expected SQL server or DEFAULT")
        name <- (kw("AS") ~> simpleValue.withErrorMessage("expected connection name")).?
        user <- (kw("USER") ~> simpleValue.withErrorMessage("expected user name")).?
      } yield Connect(Some(server), name, user)))
  private val disconnect: P[Statement] = kw("DISCONNECT") ~>
    (kw("CURRENT").map(_ => CurrentConnection) | kw("ALL").map(_ => AllConnections) | connectionReference)
      .withErrorMessage("expected connection name, DEFAULT, CURRENT or ALL").map(Disconnect(_))
  private val sessionSetting: P[Statement] = for {
    property <- kw("CATALOG").map(_ => SessionProperty.Catalog) |
      kw("SCHEMA").map(_ => SessionProperty.Schema) |
      kw("NAMES").map(_ => SessionProperty.Names) |
      (kw("SESSION") ~> kw("AUTHORIZATION").withErrorMessage("expected AUTHORIZATION after SESSION"))
        .map(_ => SessionProperty.Authorization)
    value <- (simpleValue | systemValue | sym("?").map(_ => Parameter: Expr))
      .withErrorMessage("expected session value")
  } yield SetSession(property, value)

  private val preparedName: P[StatementName] =
    (for {
      scope <- (kw("GLOBAL") | kw("LOCAL")).?
      value <- simpleValue
    } yield StatementName(scope.map(_.toUpperCase(java.util.Locale.ROOT)), value)) |
      identifier.map(name => StatementName(None, Name(List(name))))
  private val prepare: P[Statement] = for {
    _ <- kw("PREPARE")
    name <- preparedName.withErrorMessage("expected statement name after PREPARE")
    _ <- kw("FROM").withErrorMessage("expected FROM after statement name")
    source <- simpleValue.withErrorMessage("expected SQL text or parameter after FROM")
  } yield Prepare(name, source)
  private val deallocate: P[Statement] = kw("DEALLOCATE") ~> (
    (kw("PREPARE") ~> preparedName.withErrorMessage("expected prepared statement name"))
      .map(DeallocatePrepare(_)) |
    (kw("DESCRIPTOR") ~> preparedName.withErrorMessage("expected descriptor name"))
      .map(DeallocateDescriptor(_))
  ).withErrorMessage("expected PREPARE or DESCRIPTOR after DEALLOCATE")
  private val bindingDirection: P[Boolean] = (kw("USING") | kw("INTO")).map(_.equalsIgnoreCase("INTO"))
  private val descriptor: P[StatementName] = kw("SQL") ~>
    kw("DESCRIPTOR").withErrorMessage("expected DESCRIPTOR after SQL") ~>
    preparedName.withErrorMessage("expected descriptor name")
  private val dynamicBinding: P[DynamicBinding] = for {
    into <- bindingDirection
    binding <- (descriptor.map(BindDescriptor(into, _)) |
      namedParameter.repeat1By(sym(",")).map(BindArguments(into, _)))
        .withErrorMessage("expected parameters or SQL DESCRIPTOR")
  } yield binding
  private val execute: P[Statement] = kw("EXECUTE") ~> (
    (kw("IMMEDIATE") ~> simpleValue.withErrorMessage("expected SQL text or parameter after IMMEDIATE"))
      .map(ExecuteImmediate(_)) |
    (for {
      name <- preparedName.withErrorMessage("expected prepared statement name")
      first <- dynamicBinding.?
      second <- if (first.isDefined) dynamicBinding.? else parserOf(i => Success(None, i))
    } yield Execute(name, first.toList ++ second.toList)))
  private val describe: P[Statement] = for {
    _ <- kw("DESCRIBE")
    direction <- (kw("INPUT") | kw("OUTPUT")).?
    name <- preparedName.withErrorMessage("expected statement name after DESCRIBE")
    into <- bindingDirection.withErrorMessage("expected USING or INTO after statement name")
    target <- descriptor.withErrorMessage("expected SQL DESCRIPTOR")
  } yield Describe(name, direction.exists(_.equalsIgnoreCase("INPUT")), BindDescriptor(into, target))

  private lazy val allocate: P[Statement] = for {
    _ <- kw("ALLOCATE")
    _ <- kw("DESCRIPTOR").withErrorMessage("expected DESCRIPTOR after ALLOCATE")
    name <- preparedName.withErrorMessage("expected descriptor name")
    maximum <- (kw("WITH") ~> kw("MAX").withErrorMessage("expected MAX after WITH") ~>
      simpleValue.withErrorMessage("expected maximum descriptor size")).?
  } yield AllocateDescriptor(name, maximum)
  private val descriptorFields = Set(
    "TYPE", "LENGTH", "OCTET_LENGTH", "RETURNED_LENGTH", "RETURNED_OCTET_LENGTH",
    "PRECISION", "SCALE", "DATETIME_INTERVAL_CODE", "DATETIME_INTERVAL_PRECISION",
    "NULLABLE", "INDICATOR", "DATA", "NAME", "UNNAMED", "COLLATION_CATALOG",
    "COLLATION_SCHEMA", "COLLATION_NAME", "CHARACTER_SET_CATALOG", "CHARACTER_SET_SCHEMA", "CHARACTER_SET_NAME")
  private val descriptorField: P[String] = rawName.map(_.value.toUpperCase(java.util.Locale.ROOT))
    .filter(descriptorFields.contains, "expected descriptor field")
  private def descriptorItem[A](count: P[A], field: P[A]): P[(Option[Expr], List[A])] =
    (for {
      _ <- kw("VALUE")
      item <- simpleValue.withErrorMessage("expected descriptor item number")
      fields <- field.repeat1By(sym(",")).withErrorMessage("expected descriptor fields")
    } yield (Some(item), fields)) | count.map(value => (None, List(value)))
  private def getField(field: P[String]): P[(NamedParameter, String)] = for {
    target <- namedParameter
    _ <- sym("=").withErrorMessage("expected '=' after target")
    name <- field.withErrorMessage("expected descriptor field after '='")
  } yield (target, name)
  private def setField(field: P[String]): P[(String, Expr)] = for {
    name <- field
    _ <- sym("=").withErrorMessage("expected '=' after descriptor field")
    value <- simpleValue.withErrorMessage("expected descriptor field value")
  } yield (name, value)
  private lazy val getDescriptor: P[Statement] = for {
    _ <- kw("GET")
    _ <- kw("DESCRIPTOR").withErrorMessage("expected DESCRIPTOR after GET")
    name <- preparedName.withErrorMessage("expected descriptor name")
    item <- descriptorItem(getField(kw("COUNT").map(_ => "COUNT")), getField(descriptorField))
      .withErrorMessage("expected descriptor item or COUNT assignment")
  } yield GetDescriptor(name, item._1, item._2)
  private lazy val setDescriptor: P[Statement] = for {
    _ <- kw("DESCRIPTOR")
    name <- preparedName.withErrorMessage("expected descriptor name")
    item <- descriptorItem(setField(kw("COUNT").map(_ => "COUNT")), setField(descriptorField))
      .withErrorMessage("expected descriptor item or COUNT assignment")
  } yield SetDescriptor(name, item._1, item._2)

  private lazy val statementBody: P[Statement] = rule(
    insert | update | delete | create | drop | alter | grant | revoke | transaction |
      declareCursor | openCursor | fetchCursor | closeCursor | setStatement |
      prepare | allocate | deallocate | execute | describe | getDescriptor | connect | disconnect | orderedQuery)
  def parseStatement(input: String): Result[Statement] =
    parse(space ~> (statementBody ~< sym(";").?), input)
  /** Parse one or more statements separated by semicolons, with an optional final semicolon. */
  def parseStatements(input: String): Result[List[Statement]] =
    parse(space ~> (statementBody.repeat1By(sym(";")) ~< sym(";").?), input)

  def parseQuery(input: String): Result[Query] = parse(query, input)
  def main(args: Array[String]): Unit = {
    val input = if (args.nonEmpty) args.mkString(" ") else
      "SELECT u.name, o.total * 1.2 AS taxed FROM users AS u JOIN orders AS o ON u.id = o.user_id WHERE o.total >= 100 AND u.active = 1 ORDER BY o.total DESC;"
    parseQuery(input) match {
      case Result.Success(value) => println(value)
      case failure: Result.Failure => println(failure.format(input))
    }
  }
}
