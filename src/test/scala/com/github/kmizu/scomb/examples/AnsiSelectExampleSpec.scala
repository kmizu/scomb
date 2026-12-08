package com.github.kmizu.scomb.examples

import com.github.kmizu.scomb.Result
import org.scalatest.funspec.AnyFunSpec

class AnsiSelectExampleSpec extends AnyFunSpec {
  import AnsiSelectExample._
  private def id(name: String): Identifier = Identifier(name, false)
  private def name(parts: String*): Name = Name(parts.toList.map(id))

  describe("standard SQL SELECT example") {
    it("builds a structured AST for joins, expressions and standard row limiting") {
      val sql = "SELECT u.name, o.total * 1.2 AS taxed FROM users AS u JOIN orders AS o ON u.id = o.user_id WHERE o.total >= 100 AND u.active = 1 ORDER BY o.total DESC FETCH FIRST 10 ROWS ONLY;"
      assert(parseQuery(sql) == Result.Success(Query(false,
        List(Projection(name("u", "name"), None), Projection(Binary(name("o", "total"), "*", NumberLiteral(BigDecimal("1.2"))), Some(id("taxed")))),
        Table(List(id("users")), Some(id("u"))),
        List(Join("INNER", Table(List(id("orders")), Some(id("o"))), Binary(name("u", "id"), "=", name("o", "user_id")))),
        Some(Binary(Binary(name("o", "total"), ">=", NumberLiteral(100)), "AND", Binary(name("u", "active"), "=", NumberLiteral(1)))),
        List(Order(name("o", "total"), true)), Some(10))))
    }
    it("preserves precedence, quoted identifiers, escapes and comments") {
      val sql = "-- report\nselect distinct \"Full Name\" as display from people where a = 1 OR b = 2 AND c = 3"
      val q = parseQuery(sql).value.get
      assert(q.distinct && q.columns.head == Projection(Name(List(Identifier("Full Name", true))), Some(id("display"))))
      assert(q.where.contains(Binary(Binary(name("a"), "=", NumberLiteral(1)), "OR", Binary(Binary(name("b"), "=", NumberLiteral(2)), "AND", Binary(name("c"), "=", NumberLiteral(3))))))
      assert(parseQuery("SELECT 'O''Brien' FROM people").value.get.columns.head.expression == StringLiteral("O'Brien"))
    }
    it("parses calls, grouping and a left join") {
      val q = parseQuery("SELECT COUNT(*) FROM t LEFT JOIN u ON t.id = u.id WHERE (t.x + 2) * 3 > 9").value.get
      assert(q.columns.head.expression == Call(id("COUNT"), List(Star)))
      assert(q.joins.head.kind == "LEFT")
      assert(q.where.contains(Binary(Binary(Binary(name("t", "x"), "+", NumberLiteral(2)), "*", NumberLiteral(3)), ">", NumberLiteral(9))))
    }
    it("builds null predicates with the right precedence") {
      val q = parseQuery("SELECT id FROM users WHERE deleted_at IS NULL OR name IS NOT NULL").value.get
      assert(q.where.contains(Binary(IsNull(name("deleted_at"), false), "OR", IsNull(name("name"), true))))
      val failure = parseQuery("SELECT id FROM users WHERE deleted_at IS NOT").asInstanceOf[Result.Failure]
      assert(failure.message == "expected NULL after IS")
    }
    it("builds grouping and HAVING ASTs") {
      val sql = "SELECT department, COUNT(*) FROM staff GROUP BY department HAVING COUNT(*) > 2 ORDER BY department"
      val q = parseQuery(sql).value.get
      assert(q.groupBy == List(name("department")))
      assert(q.having.contains(Binary(Call(id("COUNT"), List(Star)), ">", NumberLiteral(2))))
    }
    it("builds INSERT, UPDATE and DELETE statements") {
      assert(parseStatement("INSERT INTO people (id, name) VALUES (1, 'Ada');") ==
        Result.Success(Insert(List(id("people")), List(id("id"), id("name")), List(NumberLiteral(1), StringLiteral("Ada")))))
      assert(parseStatement("UPDATE people SET name = 'Ada', age = age + 1 WHERE id = 1") ==
        Result.Success(Update(List(id("people")), List(Assignment(id("name"), StringLiteral("Ada")), Assignment(id("age"), Binary(name("age"), "+", NumberLiteral(1)))), Some(Binary(name("id"), "=", NumberLiteral(1))))))
      assert(parseStatement("DELETE FROM people WHERE id = 1") ==
        Result.Success(Delete(List(id("people")), Some(Binary(name("id"), "=", NumberLiteral(1))))))
      assert(parseStatement("SELECT id FROM people").value.exists(_.isInstanceOf[Query]))
      List("INSERT INTO t VALUES (1,)", "UPDATE t SET x =", "DELETE t WHERE x = 1").foreach(sql => assert(parseStatement(sql).isInstanceOf[Result.Failure], sql))
    }
    it("rejects malformed and unsupported statements") {
      List("SELECT a FROM t WHERE x =", "SELECT a FROM t JOIN u", "SELECT a FROM t FETCH FIRST 2 ONLY", "SELECT a FROM t LIMIT 2", "SELECT a FROM t UNION SELECT b FROM u")
        .foreach(sql => assert(parseQuery(sql).isInstanceOf[Result.Failure], sql))
    }
  }
}
