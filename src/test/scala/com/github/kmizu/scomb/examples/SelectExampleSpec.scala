package com.github.kmizu.scomb.examples

import com.github.kmizu.scomb.{Location, Result}
import org.scalatest.funspec.AnyFunSpec

class SelectExampleSpec extends AnyFunSpec {
  import SelectExample._

  describe("the SELECT example") {
    it("parses a realistic query to a structured AST") {
      val sql = "SELECT name, age FROM users WHERE age >= 18 AND name = 'O''Reilly' ORDER BY age DESC LIMIT 10;"
      assert(parseQuery(sql) == Result.Success(Query(
        List("name", "age"), "users", List(Condition("age", ">=", Integer(18)),
          Condition("name", "=", Text("O'Reilly"))), Some(Ordering("age", true)), Some(10))))
    }
    it("accepts whitespace, case-insensitive keywords and unbounded integers") {
      val sql = "  select *\nfrom users\nwhere id = 999999999999999999999999 order by id asc "
      assert(parseQuery(sql) == Result.Success(Query(List("*"), "users",
        List(Condition("id", "=", Integer(BigInt("999999999999999999999999")))), Some(Ordering("id", false)), None)))
    }
    it("treats keyword prefixes as identifiers") {
      assert(parseQuery("SELECT order_count FROM users") ==
        Result.Success(Query(List("order_count"), "users", Nil, None, None)))
    }
    it("reports a missing value at its actual location") {
      val sql = "SELECT name FROM users\nWHERE age >= ;"
      val failure = parseQuery(sql).asInstanceOf[Result.Failure]
      assert(failure.location == Location(2, 14))
      assert(failure.message == "expected an integer or single-quoted string")
      assert(failure.format(sql).contains("WHERE age >= ;\n             ^"))
    }
    it("rejects missing keywords, unfinished strings and unsupported syntax") {
      val cases = List("SELECT name users", "SELECT name FROM users WHERE name = 'abc",
        "SELECT name FROM users WHERE id = 1 AND", "SELECT name FROM users JOIN roles")
      cases.foreach(sql => assert(parseQuery(sql).isInstanceOf[Result.Failure], sql))
    }
  }
}
