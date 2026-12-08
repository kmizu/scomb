package com.github.kmizu.scomb.sql92

import com.github.kmizu.scomb.Result
import org.scalatest.funspec.AnyFunSpec

class Sql92ParserSpec extends AnyFunSpec {
  import Sql92Parser._
  private def name(s: String): Name = Name(List(Identifier(s, false)))
  describe("SQL-92 predicate parsing") {
    it("builds BETWEEN and NOT IN nodes and preserves AND precedence") {
      val sql = "SELECT id FROM users WHERE age BETWEEN 18 AND 65 AND id NOT IN (1, 2, 3)"
      val q = parseQuery(sql).value.get
      assert(q.where.contains(Binary(Between(name("age"), NumberLiteral(18), NumberLiteral(65), false), "AND",
        InList(name("id"), List(NumberLiteral(1), NumberLiteral(2), NumberLiteral(3)), true))))
    }
    it("builds LIKE with ESCAPE and NOT BETWEEN") {
      val q = parseQuery("SELECT id FROM users WHERE name LIKE 'a!_%' ESCAPE '!' OR age NOT BETWEEN 1 AND 10").value.get
      assert(q.where.contains(Binary(Like(name("name"), StringLiteral("a!_%"), Some(StringLiteral("!")), false), "OR",
        Between(name("age"), NumberLiteral(1), NumberLiteral(10), true))))
    }
    it("rejects malformed predicates and post-SQL-92 FETCH FIRST") {
      List("SELECT id FROM t WHERE age BETWEEN 1 AND", "SELECT id FROM t WHERE x IN ()",
        "SELECT id FROM t WHERE x LIKE", "SELECT id FROM t FETCH FIRST 3 ROWS ONLY")
        .foreach(sql => assert(parseStatement(sql).isInstanceOf[Result.Failure], sql))
    }
    it("builds a CREATE TABLE AST") {
      val id = (s: String) => Identifier(s, false)
      val sql = "CREATE TABLE accounts (id INTEGER NOT NULL, name VARCHAR(40), amount DECIMAL(10, 2));"
      assert(parseStatement(sql) == Result.Success(CreateTable(List(id("accounts")), List(
        Column(id("id"), DataType("INTEGER", None, None), true),
        Column(id("name"), DataType("VARCHAR", Some(40), None), false),
        Column(id("amount"), DataType("DECIMAL", Some(10), Some(2)), false)))))
      assert(parseStatement("CREATE TABLE t (id INTEGER NOT)").isInstanceOf[Result.Failure])
    }
    it("builds nested EXISTS, IN and scalar subqueries") {
      val sql = "SELECT id FROM users WHERE EXISTS (SELECT id FROM orders WHERE orders.user_id = users.id) AND id IN (SELECT user_id FROM orders)"
      val q = parseQuery(sql).value.get
      q.where match {
        case Some(Binary(Exists(first: Query), "AND", InSubquery(value, second: Query, false))) =>
          assert(first.from.name == List(Identifier("orders", false)))
          assert(first.where.nonEmpty)
          assert(value == name("id"))
          assert(second.columns.head.expression == name("user_id"))
        case other => fail(s"unexpected AST: $other")
      }
      val scalar = parseQuery("SELECT (SELECT price FROM prices) FROM orders").value.get
      assert(scalar.columns.head.expression.isInstanceOf[ScalarSubquery])
      List("SELECT id FROM users WHERE EXISTS (SELECT id FROM orders", "SELECT id FROM users WHERE id IN (SELECT id FROM orders;)")
        .foreach(sql => assert(parseStatement(sql).isInstanceOf[Result.Failure], sql))
    }
    it("supports INSERT SELECT and NULL literals") {
      val sql = "INSERT INTO archived (id, note) SELECT id, NULL FROM users WHERE active = 0"
      parseStatement(sql) match {
        case Result.Success(InsertQuery(table, columns, source: Query)) =>
          assert(table == List(Identifier("archived", false)))
          assert(columns == List(Identifier("id", false), Identifier("note", false)))
          assert(source.columns.map(_.expression) == List(name("id"), NullLiteral))
        case other => fail(s"unexpected AST: $other")
      }
      assert(parseStatement("INSERT INTO users (id, note) VALUES (1, NULL)").value.exists {
        case Insert(_, _, List(NumberLiteral(n), NullLiteral)) => n == 1
        case _ => false
      })
      assert(parseStatement("INSERT INTO archived SELECT FROM").isInstanceOf[Result.Failure])
    }
    it("parses SQL-92 set operators with precedence and parentheses") {
      val sql = "SELECT id FROM a UNION ALL SELECT id FROM b INTERSECT SELECT id FROM c EXCEPT SELECT id FROM d"
      parseStatement(sql) match {
        case Result.Success(SetQuery(SetQuery(_: Query, "UNION", true, SetQuery(_: Query, "INTERSECT", false, _: Query, None), None), "EXCEPT", false, _: Query, None)) => succeed
        case other => fail(s"unexpected AST: $other")
      }
      val grouped = "(SELECT id FROM a UNION SELECT id FROM b) INTERSECT SELECT id FROM c"
      assert(parseQueryExpression(grouped).value.exists {
        case SetQuery(SetQuery(_: Query, "UNION", false, _: Query, None), "INTERSECT", false, _: Query, None) => true
        case _ => false
      })
      assert(parseStatement("SELECT id FROM a UNION").isInstanceOf[Result.Failure])
      assert(parseStatement("SELECT ALL id FROM a").isInstanceOf[Result.Success[?]])
    }
    it("supports derived tables, implicit aliases and comma-separated tables") {
      val sql = "SELECT x.id ident FROM (SELECT id FROM users) x, accounts a WHERE x.id = a.id"
      val query = parseQuery(sql).value.get
      assert(query.columns.head.alias.contains(Identifier("ident", false)))
      assert(query.from.alias.contains(Identifier("x", false)))
      assert(query.from.derived.exists(_.isInstanceOf[Query]))
      assert(query.additionalFrom == List(FromItem(Table(List(Identifier("accounts", false)), Some(Identifier("a", false))), Nil)))
      assert(parseQuery("SELECT x.id FROM (SELECT id FROM users)").isInstanceOf[Result.Failure])
    }
    it("rejects reserved words as unquoted identifiers and accepts quoted names") {
      List("SELECT FROM FROM users", "SELECT id FROM SELECT", "CREATE TABLE SELECT (id INTEGER)")
        .foreach(sql => assert(parseStatement(sql).isInstanceOf[Result.Failure], sql))
      val q = parseQuery("SELECT \"SELECT\" FROM \"FROM\"").value.get
      assert(q.columns.head.expression == Name(List(Identifier("SELECT", true))))
      assert(q.from.name == List(Identifier("FROM", true)))
      assert(parseQuery("SELECT COUNT(*) FROM users").value.isDefined)
      List("SELECT COUNT(DISTINCT *) FROM t", "SELECT SUM(*) FROM t", "SELECT COUNT() FROM t")
        .foreach(sql => assert(parseQuery(sql).isInstanceOf[Result.Failure], sql))
    }
    it("builds table constraints and column defaults") {
      val sql = "CREATE TABLE orders (id INTEGER NOT NULL, user_id INTEGER, amount DECIMAL(8,2) DEFAULT 0, CONSTRAINT pk PRIMARY KEY (id), FOREIGN KEY (user_id) REFERENCES users (id), UNIQUE (user_id, amount), CHECK (amount >= 0))"
      val created = parseStatement(sql).value.get.asInstanceOf[CreateTable]
      assert(created.columns.last.default.contains(NumberLiteral(0)))
      assert(created.constraints == List(
        PrimaryKey(Some(Identifier("pk", false)), List(Identifier("id", false))),
        ForeignKey(None, List(Identifier("user_id", false)), List(Identifier("users", false)), List(Identifier("id", false))),
        Unique(None, List(Identifier("user_id", false), Identifier("amount", false))),
        Check(None, Binary(name("amount"), ">=", NumberLiteral(0)))))
      assert(parseStatement("CREATE TABLE t (id INTEGER, PRIMARY KEY ())").isInstanceOf[Result.Failure])
      assert(parseStatement("CREATE TABLE t (id INTEGER DEFAULT)").isInstanceOf[Result.Failure])
    }
    it("constructs CASE, CAST and DISTINCT aggregate ASTs") {
      val sql = "SELECT CASE WHEN age >= 18 THEN 'adult' ELSE 'minor' END AS category, CAST(age AS DECIMAL(8, 2)), COUNT(DISTINCT id) FROM users"
      val q = parseQuery(sql).value.get
      assert(q.columns.head.expression == CaseExpression(None,
        List((Binary(name("age"), ">=", NumberLiteral(18)), StringLiteral("adult"))), Some(StringLiteral("minor"))))
      assert(q.columns(1).expression == Cast(name("age"), DataType("DECIMAL", Some(8), Some(2))))
      assert(q.columns(2).expression == Call(Identifier("COUNT", false), List(name("id")), Some("DISTINCT")))
      val simple = parseQuery("SELECT CASE state WHEN 1 THEN 'on' ELSE 'off' END FROM t").value.get
      assert(simple.columns.head.expression == CaseExpression(Some(name("state")), List((NumberLiteral(1), StringLiteral("on"))), Some(StringLiteral("off"))))
      List("SELECT CASE WHEN x = 1 THEN 2 FROM t", "SELECT CAST(x AS ) FROM t")
        .foreach(sql => assert(parseStatement(sql).isInstanceOf[Result.Failure], sql))
    }
    it("constructs SQL-92 joins and their specifications") {
      val sql = "SELECT a.id FROM a LEFT OUTER JOIN b ON a.id = b.id RIGHT JOIN c USING (id) CROSS JOIN d NATURAL FULL JOIN e"
      val q = parseQuery(sql).value.get
      assert(q.joins.map(_.kind) == List("LEFT", "RIGHT", "CROSS", "FULL"))
      assert(q.joins.head.condition.isInstanceOf[JoinOn])
      assert(q.joins(1).condition == JoinUsing(List(Identifier("id", false))))
      assert(q.joins(2).condition == NoJoinCondition)
      assert(q.joins(3).natural)
      assert(parseStatement("SELECT a.id FROM a JOIN b USING ()").isInstanceOf[Result.Failure])
    }
    it("parses view, drop, and transaction statements") {
      val view = "CREATE VIEW active_users (id) AS SELECT id FROM users WHERE active = 1 WITH LOCAL CHECK OPTION"
      parseStatement(view) match {
        case Result.Success(CreateView(List(Identifier("active_users", false)), List(Identifier("id", false)), _: Query, Some("LOCAL"))) => succeed
        case other => fail(s"unexpected AST: $other")
      }
      assert(parseStatement("DROP TABLE users CASCADE") == Result.Success(DropObject("TABLE", List(Identifier("users", false)), "CASCADE")))
      assert(parseStatement("DROP VIEW active_users RESTRICT") == Result.Success(DropObject("VIEW", List(Identifier("active_users", false)), "RESTRICT")))
      assert(parseStatement("COMMIT WORK") == Result.Success(Transaction("COMMIT")))
      assert(parseStatement("ROLLBACK") == Result.Success(Transaction("ROLLBACK")))
      List("DROP TABLE users", "CREATE VIEW v AS SELECT id FROM t WITH CHECK").foreach(sql => assert(parseStatement(sql).isInstanceOf[Result.Failure], sql))
    }
    it("parses qualified stars, truth tests and quantified comparisons") {
      val sql = "SELECT u.* FROM users u WHERE (u.active = 1) IS NOT FALSE AND u.score > ALL (SELECT score FROM banned)"
      val q = parseQuery(sql).value.get
      assert(q.columns.head.expression == QualifiedStar(List(Identifier("u", false))))
      q.where match {
        case Some(Binary(IsTruth(_, "FALSE", true), "AND", QuantifiedComparison(_, ">", "ALL", _: Query))) => succeed
        case other => fail(s"unexpected AST: $other")
      }
      assert(parseStatement("SELECT u.* FROM users u WHERE u.id = ANY (SELECT id FROM banned)").value.isDefined)
      assert(parseStatement("SELECT u.* FROM users u WHERE u.id = ALL ()").isInstanceOf[Result.Failure])
    }
    it("builds ALTER TABLE actions") {
      val table = List(Identifier("accounts", false))
      val col = Identifier("balance", false)
      assert(parseStatement("ALTER TABLE accounts ADD COLUMN balance INTEGER NOT NULL") == Result.Success(
        AlterTable(table, AddColumn(Column(col, DataType("INTEGER", None, None), true)))))
      assert(parseStatement("ALTER TABLE accounts ALTER balance SET DEFAULT 0") == Result.Success(AlterTable(table, SetDefault(col, NumberLiteral(0)))))
      assert(parseStatement("ALTER TABLE accounts ALTER COLUMN balance DROP DEFAULT") == Result.Success(AlterTable(table, DropDefault(col))))
      assert(parseStatement("ALTER TABLE accounts DROP COLUMN balance CASCADE") == Result.Success(AlterTable(table, DropColumn(col, "CASCADE"))))
      assert(parseStatement("ALTER TABLE accounts ADD CONSTRAINT pk PRIMARY KEY (balance)") == Result.Success(
        AlterTable(table, AddConstraint(PrimaryKey(Some(Identifier("pk", false)), List(col))))))
      assert(parseStatement("ALTER TABLE accounts DROP CONSTRAINT pk RESTRICT") == Result.Success(
        AlterTable(table, DropConstraint(Identifier("pk", false), "RESTRICT"))))
      assert(parseStatement("ALTER TABLE accounts DROP balance").isInstanceOf[Result.Failure])
    }
    it("accepts SQL-92 type forms and rejects invalid type arguments") {
      val sql = "CREATE TABLE types (a CHARACTER VARYING(20), b NATIONAL CHAR(10), c BIT VARYING(8), d DOUBLE PRECISION, e FLOAT(12), f DATE, g DEC(7,2))"
      val created = parseStatement(sql).value.get.asInstanceOf[CreateTable]
      assert(created.columns.map(_.dataType.name) == List("CHARACTER VARYING", "NATIONAL CHAR", "BIT VARYING", "DOUBLE PRECISION", "FLOAT", "DATE", "DEC"))
      List("CREATE TABLE t (c VARCHAR)", "CREATE TABLE t (c INTEGER(4))", "CREATE TABLE t (c FLOAT(4,2))", "CREATE TABLE t (c CHAR(0))")
        .foreach(sql => assert(parseStatement(sql).isInstanceOf[Result.Failure], sql))
    }
    it("constructs column constraints") {
      val sql = "CREATE TABLE orders (id INTEGER PRIMARY KEY, email VARCHAR(40) UNIQUE, owner INTEGER REFERENCES users(id), amount DECIMAL(8,2) CHECK (amount >= 0))"
      val table = parseStatement(sql).value.get.asInstanceOf[CreateTable]
      assert(table.columns.map(_.constraints) == List(
        List(ColumnPrimaryKey), List(ColumnUnique),
        List(ColumnReferences(List(Identifier("users", false)), List(Identifier("id", false)))),
        List(ColumnCheck(Binary(name("amount"), ">=", NumberLiteral(0))))))
      assert(parseStatement("CREATE TABLE t (id INTEGER REFERENCES)").isInstanceOf[Result.Failure])
      val named = parseStatement("CREATE TABLE t (id INTEGER CONSTRAINT unique_id UNIQUE NOT NULL)").value.get.asInstanceOf[CreateTable]
      assert(named.columns.head.notNull)
      assert(named.columns.head.constraints == List(NamedColumnConstraint(Identifier("unique_id", false), ColumnUnique)))
    }
    it("attaches ORDER BY to the entire set expression") {
      val sql = "SELECT id FROM a UNION SELECT id FROM b ORDER BY id DESC"
      parseStatement(sql) match {
        case Result.Success(OrderedQuery(SetQuery(left: Query, "UNION", false, right: Query, None), order)) =>
          assert(left.order.isEmpty && right.order.isEmpty)
          assert(order == List(Order(name("id"), true)))
        case other => fail(s"unexpected AST: $other")
      }
    }
    it("parses scripts without splitting semicolons inside string literals") {
      val sql = "CREATE TABLE t (id INTEGER, note VARCHAR(20)); INSERT INTO t (id, note) VALUES (1, 'a;b'); COMMIT WORK;"
      val statements = parseStatements(sql).value.get
      assert(statements.size == 3)
      assert(statements(1) == Insert(List(Identifier("t", false)), List(Identifier("id", false), Identifier("note", false)), List(NumberLiteral(1), StringLiteral("a;b"))))
      assert(statements.last == Transaction("COMMIT"))
      List("", "SELECT id FROM t SELECT id FROM u", "SELECT id FROM t;;COMMIT").foreach(sql => assert(parseStatements(sql).isInstanceOf[Result.Failure], sql))
    }
    it("preserves datetime literals, system values and dynamic parameters") {
      val sql = "SELECT DATE '1992-07-01', TIME '12:30:00', TIMESTAMP '1992-07-01 12:30:00', CURRENT_USER FROM t WHERE id = ?"
      val q = parseQuery(sql).value.get
      assert(q.columns.map(_.expression) == List(DateTimeLiteral("DATE", "1992-07-01"), DateTimeLiteral("TIME", "12:30:00"), DateTimeLiteral("TIMESTAMP", "1992-07-01 12:30:00"), SystemValue("CURRENT_USER")))
      assert(q.where.contains(Binary(name("id"), "=", Parameter)))
      assert(parseStatement("SELECT DATE FROM t").isInstanceOf[Result.Failure])
    }
    it("parses GRANT and REVOKE with column privileges") {
      val sql = "GRANT SELECT, UPDATE (name, email) ON TABLE users TO PUBLIC, analyst WITH GRANT OPTION"
      assert(parseStatement(sql) == Result.Success(Grant(
        List(Privilege("SELECT", Nil), Privilege("UPDATE", List(Identifier("name", false), Identifier("email", false)))),
        PrivilegeObject("TABLE", List(Identifier("users", false))), List(PublicGrantee, NamedGrantee(Identifier("analyst", false))), true)))
      assert(parseStatement("REVOKE GRANT OPTION FOR ALL PRIVILEGES ON users FROM analyst RESTRICT") == Result.Success(Revoke(true,
        List(Privilege("ALL", Nil)), PrivilegeObject("TABLE", List(Identifier("users", false))), List(NamedGrantee(Identifier("analyst", false))), "RESTRICT")))
      assert(parseStatement("GRANT SELECT ON users TO").isInstanceOf[Result.Failure])
      assert(parseStatement("REVOKE SELECT ON users FROM analyst").isInstanceOf[Result.Failure])
    }
    it("parses referential match and update/delete actions") {
      val sql = "CREATE TABLE orders (user_id INTEGER REFERENCES users(id) MATCH FULL ON DELETE SET NULL ON UPDATE CASCADE, FOREIGN KEY (user_id) REFERENCES users(id) ON UPDATE NO ACTION)"
      val table = parseStatement(sql).value.get.asInstanceOf[CreateTable]
      assert(table.columns.head.constraints == List(ColumnReferences(List(Identifier("users", false)), List(Identifier("id", false)), ReferentialOptions(Some("FULL"), Some("CASCADE"), Some("SET NULL")))))
      assert(table.constraints.head == ForeignKey(None, List(Identifier("user_id", false)), List(Identifier("users", false)), List(Identifier("id", false)), ReferentialOptions(onUpdate = Some("NO ACTION"))))
      assert(parseStatement("CREATE TABLE t (x INTEGER REFERENCES u ON DELETE CASCADE ON DELETE SET NULL)").isInstanceOf[Result.Failure])
    }
    it("retains joins on each comma-separated table reference") {
      val q = parseQuery("SELECT a.id FROM a, b LEFT JOIN c ON b.id = c.id, d CROSS JOIN e").value.get
      assert(q.additionalFrom.map(_.table.name.head.value) == List("b", "d"))
      assert(q.additionalFrom.map(_.joins.head.kind) == List("LEFT", "CROSS"))
    }
    it("preserves table constructors and CORRESPONDING in query expressions") {
      val id = Identifier("id", false)
      assert(parseQueryExpression("TABLE accounts UNION ALL CORRESPONDING BY (id) VALUES (1), (2)") ==
        Result.Success(SetQuery(ExplicitTable(List(Identifier("accounts", false))), "UNION", true,
          Values(List(List(NumberLiteral(1)), List(NumberLiteral(2)))), Some(Corresponding(List(id))))))
      assert(parseQueryExpression("TABLE a INTERSECT CORRESPONDING TABLE b").value.exists {
        case SetQuery(_, "INTERSECT", false, _, Some(Corresponding(Nil))) => true
        case _ => false
      })
      assert(parseStatement("TABLE a UNION CORRESPONDING BY TABLE b").isInstanceOf[Result.Failure])
    }

    it("parses multi-row INSERT, DEFAULT VALUES and UPDATE DEFAULT") {
      val table = List(Identifier("items", false))
      val column = Identifier("price", false)
      assert(parseStatement("INSERT INTO items (price) VALUES (DEFAULT), (10)") ==
        Result.Success(InsertQuery(table, List(column), Values(List(List(DefaultValue), List(NumberLiteral(10)))))))
      assert(parseStatement("INSERT INTO items (SELECT price FROM archive)").value.exists {
        case InsertQuery(`table`, Nil, _: Query) => true
        case _ => false
      })
      assert(parseStatement("INSERT INTO items DEFAULT VALUES") == Result.Success(InsertDefaultValues(table)))
      assert(parseStatement("UPDATE items SET price = DEFAULT") ==
        Result.Success(Update(table, List(Assignment(column, DefaultValue)), None)))
      List("INSERT INTO items (price) DEFAULT VALUES", "INSERT INTO items VALUES ()", "SELECT DEFAULT FROM items")
        .foreach(sql => assert(parseStatement(sql).isInstanceOf[Result.Failure], sql))
    }
    it("preserves cursor declarations, fetch positions and indicator targets in scripts") {
      val sql = """DECLARE cur INSENSITIVE SCROLL CURSOR FOR SELECT id FROM items ORDER BY id FOR READ ONLY;
                  |OPEN cur;
                  |FETCH RELATIVE -2 FROM cur INTO :id INDICATOR :flag;
                  |CLOSE cur;""".stripMargin
      val cursor = Identifier("cur", false)
      assert(parseStatements(sql).value.exists {
        case List(DeclareCursor(`cursor`, true, true, q: Query, Some(CursorReadOnly)),
                  OpenCursor(`cursor`), FetchCursor(`cursor`, Some(FetchOrientation("RELATIVE",
                    Some(Unary("-", NumberLiteral(offset))))), List(NamedParameter(id, Some(flag)))),
                  CloseCursor(`cursor`)) =>
          offset == 2 && q.order == List(Order(name("id"), false)) && id.value == "id" && flag.value == "flag"
        case _ => false
      })
      assert(parseStatement("FETCH FROM cur INTO :id") ==
        Result.Success(FetchCursor(cursor, None, List(NamedParameter(Identifier("id", false), None)))))
      List("FETCH cur INTO", "FETCH NEXT cur INTO :id", "DECLARE cur CURSOR FOR SELECT id FROM items FOR READ")
        .foreach(sql => assert(parseStatement(sql).isInstanceOf[Result.Failure], sql))
    }
    it("distinguishes positioned mutations from searched mutations") {
      val table = List(Identifier("items", false))
      val cursor = Identifier("cur", false)
      assert(parseStatement("UPDATE items SET price = 10 WHERE CURRENT OF cur") ==
        Result.Success(PositionedUpdate(table, List(Assignment(Identifier("price", false), NumberLiteral(10))), cursor)))
      assert(parseStatement("DELETE FROM items WHERE CURRENT OF cur") ==
        Result.Success(PositionedDelete(table, cursor)))
      assert(parseStatement("DELETE FROM items WHERE CURRENT OF").isInstanceOf[Result.Failure])
      assert(parseStatement("SELECT price FROM items WHERE CURRENT OF cur").isInstanceOf[Result.Failure])
    }
    it("preserves schema elements, named domains and constraint attributes") {
      val sql = """CREATE SCHEMA billing AUTHORIZATION owner DEFAULT CHARACTER SET latin
                  |CREATE DOMAIN amount AS DECIMAL(8,2) DEFAULT 0
                  |  CONSTRAINT nonnegative CHECK (VALUE >= 0) DEFERRABLE INITIALLY DEFERRED
                  |CREATE TABLE invoices (price billing.amount)
                  |CREATE ASSERTION valid_total CHECK (1 = 1) INITIALLY IMMEDIATE;""".stripMargin
      parseStatement(sql) match {
        case Result.Success(CreateSchema(Some(schema), Some(authorization), Some(charset),
            List(CreateDomain(_, _, Some(NumberLiteral(default)), List(check), None),
                 CreateTable(_, List(column), Nil), CreateAssertion(_, _, Some(attributes))))) =>
          assert(schema.map(_.value) == List("billing"))
          assert(authorization.value == "owner" && charset.map(_.value) == List("latin"))
          assert(default == 0 && check.condition == Binary(SystemValue("VALUE"), ">=", NumberLiteral(0)))
          assert(check.name.exists(_.map(_.value) == List("nonnegative")))
          assert(check.attributes.contains(ConstraintAttributes(Some(true), Some(true))))
          assert(column.dataType.domain.exists(_.map(_.value) == List("billing", "amount")))
          assert(attributes == ConstraintAttributes(Some(false), None))
        case other => fail(s"unexpected schema AST: $other")
      }
      val amount = List(Identifier("amount", false))
      val positive = List(Identifier("nonnegative", false))
      assert(parseStatement("ALTER DOMAIN amount DROP CONSTRAINT nonnegative") ==
        Result.Success(AlterDomain(amount, DropDomainCheck(positive))))
      assert(parseStatement("DROP DOMAIN amount RESTRICT") ==
        Result.Success(DropObject("DOMAIN", amount, "RESTRICT")))
      assert(parseStatement("DROP ASSERTION nonnegative") == Result.Success(DropAssertion(positive)))
      assert(parseStatement("CREATE DOMAIN amount INTEGER CONSTRAINT named").isInstanceOf[Result.Failure])
    }

    it("builds transaction modes and bindings for prepared SQL statements") {
      assert(parseStatement("SET TRANSACTION ISOLATION LEVEL READ COMMITTED, READ ONLY, DIAGNOSTICS SIZE 5") ==
        Result.Success(SetTransaction(List(TransactionIsolation("READ COMMITTED"), TransactionAccess(true),
          DiagnosticsSize(NumberLiteral(5))))))
      assert(parseStatement("SET CONSTRAINTS ALL DEFERRED") == Result.Success(SetConstraints(None, true)))
      val sql = """PREPARE p FROM 'SELECT id FROM data WHERE id = ?';
                  |DESCRIBE INPUT p USING SQL DESCRIPTOR d;
                  |EXECUTE p INTO :out USING :id INDICATOR :flag;
                  |DEALLOCATE PREPARE p;""".stripMargin
      val prepared = StatementName(None, name("p"))
      val descriptor = StatementName(None, name("d"))
      assert(parseStatements(sql) == Result.Success(List(
        Prepare(prepared, StringLiteral("SELECT id FROM data WHERE id = ?")),
        Describe(prepared, true, BindDescriptor(false, descriptor)),
        Execute(prepared, List(BindArguments(true, List(NamedParameter(Identifier("out", false), None))),
          BindArguments(false, List(NamedParameter(Identifier("id", false), Some(Identifier("flag", false))))))),
        DeallocatePrepare(prepared))))
      assert(parseStatement("EXECUTE IMMEDIATE 'COMMIT'") == Result.Success(ExecuteImmediate(StringLiteral("COMMIT"))))
      List("PREPARE p FROM", "DESCRIBE INPUT p USING :out", "SET TRANSACTION ISOLATION LEVEL READ")
        .foreach(sql => assert(parseStatement(sql).isInstanceOf[Result.Failure], sql))
    }
    it("preserves descriptor allocations, field assignments and fetch targets") {
      val descriptor = StatementName(None, name("d"))
      val length = NamedParameter(Identifier("n", false), None)
      assert(parseStatement("ALLOCATE DESCRIPTOR d WITH MAX 10") ==
        Result.Success(AllocateDescriptor(descriptor, Some(NumberLiteral(10)))))
      assert(parseStatement("SET DESCRIPTOR d VALUE 1 TYPE = 4, LENGTH = 20") ==
        Result.Success(SetDescriptor(descriptor, Some(NumberLiteral(1)), List("TYPE" -> NumberLiteral(4),
          "LENGTH" -> NumberLiteral(20)))))
      assert(parseStatement("GET DESCRIPTOR d VALUE 1 :n = RETURNED_LENGTH") ==
        Result.Success(GetDescriptor(descriptor, Some(NumberLiteral(1)), List(length -> "RETURNED_LENGTH"))))
      assert(parseStatement("GET DESCRIPTOR d :n = COUNT") ==
        Result.Success(GetDescriptor(descriptor, None, List(length -> "COUNT"))))
      assert(parseStatement("DEALLOCATE DESCRIPTOR d") == Result.Success(DeallocateDescriptor(descriptor)))
      assert(parseStatement("SET DESCRIPTOR d VALUE 1 UNKNOWN_FIELD = 2").isInstanceOf[Result.Failure])
    }
    it("builds connection and session commands in script order") {
      val sql = """CONNECT TO 'server' AS 'reporting' USER 'reader';
                  |SET CONNECTION 'reporting';
                  |SET SCHEMA :schema_name;
                  |SET SESSION AUTHORIZATION CURRENT_USER;
                  |DISCONNECT CURRENT;""".stripMargin
      assert(parseStatements(sql) == Result.Success(List(
        Connect(Some(StringLiteral("server")), Some(StringLiteral("reporting")), Some(StringLiteral("reader"))),
        SetConnection(NamedConnection(StringLiteral("reporting"))),
        SetSession(SessionProperty.Schema, NamedParameter(Identifier("schema_name", false), None)),
        SetSession(SessionProperty.Authorization, SystemValue("CURRENT_USER")),
        Disconnect(CurrentConnection))))
      assert(parseStatement("CONNECT TO DEFAULT") == Result.Success(Connect(None, None, None)))
      assert(parseStatement("SET CONNECTION CURRENT").isInstanceOf[Result.Failure])
    }
    it("preserves datetime and interval type attributes") {
      val sql = "CREATE TABLE moments (instant TIMESTAMP(0) WITH TIME ZONE, span INTERVAL DAY(3) TO SECOND(6))"
      val qualifier = IntervalQualifier(IntervalField.Day, Some(IntervalField.Second), Some(3), Some(6))
      val created = parseStatement(sql).value.get.asInstanceOf[CreateTable]
      assert(created.columns.map(_.dataType) == List(
        DataType("TIMESTAMP", Some(0), None, withTimeZone = true),
        DataType("INTERVAL", None, None, interval = Some(qualifier))))
      List("INTERVAL YEAR TO DAY", "INTERVAL SECOND TO DAY", "INTERVAL DAY TO MINUTE(2)",
        "INTERVAL MINUTE(3,2)", "DATE WITH TIME ZONE").foreach { dataType =>
        assert(parseStatement(s"CREATE TABLE t (d $dataType)").isInstanceOf[Result.Failure], dataType)
      }
    }

    it("builds signed intervals, precision calls and time zone ASTs") {
      val qualifier = IntervalQualifier(IntervalField.Hour, Some(IntervalField.Minute), None, None)
      val interval = IntervalLiteral("05:30", true, qualifier)
      val sql = "SELECT CURRENT_TIMESTAMP(3) AT TIME ZONE INTERVAL -'05:30' HOUR TO MINUTE, t AT LOCAL FROM events"
      val query = parseQuery(sql).value.get
      assert(query.columns.map(_.expression) == List(
        AtTimeZone(CurrentDateTime("CURRENT_TIMESTAMP", 3), TimeZoneOffset(interval)),
        AtTimeZone(name("t"), LocalTimeZone)))
      assert(parseStatement("SET TIME ZONE LOCAL") == Result.Success(SetTimeZone(LocalTimeZone)))
      assert(parseStatement("SET TIME ZONE INTERVAL -'05:30' HOUR TO MINUTE") ==
        Result.Success(SetTimeZone(TimeZoneOffset(interval))))
      assert(parseQuery("SELECT INTERVAL '1-2' DAY TO SECOND FROM t").isInstanceOf[Result.Failure])
    }
    it("builds character set, collation and translation definitions") {
      val sql = """CREATE SCHEMA catalog_data
                  |CREATE CHARACTER SET latin_clone AS GET latin COLLATION FROM DESC(base_sort)
                  |CREATE COLLATION display_sort FOR latin_clone FROM TRANSLATION convert_text THEN COLLATION base_sort NO PAD
                  |CREATE TRANSLATION convert_text FOR latin TO latin_clone FROM EXTERNAL('vendor.convert');""".stripMargin
      def qualifiedName(value: String): List[Identifier] = List(Identifier(value, false))
      val output = parseStatement(sql)
      assert(output == Result.Success(CreateSchema(Some(qualifiedName("catalog_data")), None, None, List(
        CreateCharacterSet(qualifiedName("latin_clone"), qualifiedName("latin"),
          Some(CollationFrom(NamedCollation(qualifiedName("base_sort"), true)))),
        CreateCollation(qualifiedName("display_sort"), qualifiedName("latin_clone"),
          TranslatedCollation(qualifiedName("convert_text"), Some(qualifiedName("base_sort"))), Some(false)),
        CreateTranslation(qualifiedName("convert_text"), qualifiedName("latin"), qualifiedName("latin_clone"),
          ExternalTranslation("vendor.convert"))))))
      assert(parseStatement("DROP CHARACTER SET latin_clone") ==
        Result.Success(DropCharacterSet(qualifiedName("latin_clone"))))
      assert(parseStatement("CREATE COLLATION c FOR latin FROM DEFAULT PAD").isInstanceOf[Result.Failure])
    }
    it("stores character set and collation on columns and validates datetime literal form") {
      val sql = "CREATE TABLE t (name VARCHAR(30) CHARACTER SET latin NOT NULL COLLATE base_sort)"
      val column = parseStatement(sql).value.get.asInstanceOf[CreateTable].columns.head
      assert(column.dataType.characterSet.exists(_.map(_.value) == List("latin")))
      assert(column.collation.exists(_.map(_.value) == List("base_sort")))
      assert(column.notNull)
      assert(parseStatement("CREATE TABLE t (id INTEGER CHARACTER SET latin)").isInstanceOf[Result.Failure])
      assert(parseQuery("SELECT TIMESTAMP '1992-07-01 12:30:00.25+05:30' FROM t").value.isDefined)
      assert(parseQuery("SELECT DATE 'not a date' FROM t").isInstanceOf[Result.Failure])
    }
    it("parses an update statement") {
      assert(parseStatement("UPDATE accounts SET balance = balance - 10 WHERE id = 4").value.exists(_.isInstanceOf[Update]))
    }
  }
}
