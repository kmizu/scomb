# SComb

SComb is a small parser combinator library for Scala 3. It combines simple parsers into parsers for structured input, while keeping failures and their locations available to the caller.

## Add the library

For an sbt project, use the latest published release (the current release is 0.9.0):

```scala
libraryDependencies += "com.github.kmizu" %% "scomb" % "0.9.0"
```

The current development version targets Scala 3.3 LTS. Published releases may support different Scala versions; check the release you use.

## A first parser

This example parses a comma-separated list of positive integers. Place it in `src/main/scala/Numbers.scala` in a Scala 3 sbt project with the dependency above.

```scala
import com.github.kmizu.scomb.{Result, SCombinator}

object Numbers extends SCombinator {
  val number: P[Int] = r("[0-9]+".r).map(_.toInt)
  val numbers: P[List[Int]] = number.repeat1By($( "," ))
}

@main def example(): Unit = {
  println(Numbers.parse(Numbers.numbers, "12,34,56"))
  // Success(List(12, 34, 56))

  Numbers.parse(Numbers.numbers, "12,x") match {
    case Result.Success(values) => println(values)
    case failure: Result.Failure =>
      println(failure.format("12,x"))
  }
}
```

Run it with `sbt run`. `parse` requires the whole input to be consumed; trailing text is reported as a failure. `parsePartial` instead returns an instance-specific `Success`, `Failure`, or `Error` with the next input index. `Result.Failure.format(input)` shows the original line and a caret; pass it the same input that was parsed. Lines and columns start at 1 and count UTF-16 code units. Numeric conversion with `toInt` can throw for values outside the `Int` range, so validate or use a wider type for untrusted input.

## Building parsers

- `$("text")`, `r("[0-9]+".r)`, `set('a' to 'z')`, and `any` match a literal, regular expression, character set, or one character.
- `a ~ b` keeps both results as `a ~ b`; `a ~> b` keeps the right result and `a ~< b` keeps the left.
- `a | b` tries the second parser when the first has an ordinary failure. `commit` turns a failure into an unrecoverable error; `labeled` and `|~` provide explicit labeled recovery.
- `p.?`, `p.*`, and `p.+` match zero or one, zero or more, and one or more occurrences. `repeat0By` and `repeat1By` accept a separator. A repeated parser must consume input whenever it succeeds; otherwise repetition reports an error.
- Use `map`, `flatMap`, or a for-comprehension to produce values. Wrap recursive parser definitions in `rule { ... }` and use `lazy val` where necessary.

Regular expressions that match an empty string also match at the end of input. Whitespace is not skipped automatically. Include it explicitly in your grammar. See [CalculatorSpec](src/test/scala/com/github/kmizu/scomb/CalculatorSpec.scala), [JsonSpec](src/test/scala/com/github/kmizu/scomb/JsonSpec.scala), and [RegularExpressionSpec](src/test/scala/com/github/kmizu/scomb/RegularExpressionSpec.scala) for larger examples.

## Example: parsing SQL SELECT queries

The runnable [SELECT example](src/test/scala/com/github/kmizu/scomb/examples/SelectExample.scala) parses a useful subset of SQL into a typed `Query` AST. It handles a column list or `*`, one table, `WHERE` comparisons joined by `AND`, optional `ORDER BY` with `ASC` or `DESC`, and `LIMIT`. Keywords are case-insensitive; string literals use single quotes and SQL's doubled-quote escape. Integers use `BigInt`.

```sh
sbt "Test / runMain com.github.kmizu.scomb.examples.SelectExample"
```

The default query contains `WHERE age >= 18 AND name = 'O''Reilly' ORDER BY age DESC LIMIT 10`. The program prints a `Query` containing its columns, table, conditions, ordering, and limit. To try another query, pass it after the class name inside the sbt command:

```sh
sbt "Test / runMain com.github.kmizu.scomb.examples.SelectExample SELECT name FROM users WHERE age >= 18"
```

For invalid input, the example prints the line, column, message, and a caret. Its [tests](src/test/scala/com/github/kmizu/scomb/examples/SelectExampleSpec.scala) cover valid queries, escaped quotes, large integers, keyword boundaries, and malformed input. This is an educational subset, not a full SQL parser: joins, aliases, quoted identifiers, `OR`, expressions, negative or decimal numbers, comments, and SQL dialect-specific syntax are not supported. The example parses only; it does not execute queries or validate database names.

## Example: a standard SQL-inspired SELECT grammar

[AnsiSelectExample](src/test/scala/com/github/kmizu/scomb/examples/AnsiSelectExample.scala) is a larger parser example using standard SQL syntax. It constructs a typed AST for `SELECT` / `DISTINCT`, `FROM`, explicit `AS` aliases, `INNER` and `LEFT JOIN ... ON`, `WHERE`, `GROUP BY`, `HAVING`, `ORDER BY`, and `FETCH FIRST n ROWS ONLY`. `parseStatement` also parses basic `INSERT ... VALUES`, `UPDATE ... SET`, and `DELETE FROM` statements into typed AST nodes. Expressions include qualified names, string and decimal literals, function calls, arithmetic, comparisons, `IS [NOT] NULL`, parentheses, and `NOT` / `AND` / `OR` with precedence. Double-quoted identifiers, doubled quotes in strings, and `--` line comments are supported.

```sh
sbt "Test / runMain com.github.kmizu.scomb.examples.AnsiSelectExample"
```

The default input joins users and orders and selects a calculated total. The output is a `Query` tree with `Projection`, `Join`, `Binary`, and other nodes; see [the tests](src/test/scala/com/github/kmizu/scomb/examples/AnsiSelectExampleSpec.scala) for complete expected ASTs and malformed input. Pass a query after the class name inside the sbt command to try your own input; parse errors show the location and a caret.

For the ongoing move toward an older standard, the reference is the publicly available [July 1992 proposed revision of ISO/IEC 9075](https://github.com/JakeWheat/sql-overview/blob/6ae8609ec03d0886db8a78a858e0782fd6ca8124/sql1992.txt), especially the query and data-manipulation grammar. It is a draft, not proof of conformance to the final standard. `FETCH FIRST` is a later SQL feature retained in this example, so this parser currently accepts a mixture of standard versions.

This is an illustrative subset inspired by standard SQL, not an ANSI/ISO SQL implementation or conformance claim. It does not cover the complete standard, validate SQL types or names, execute queries, or enforce the standard's full reserved-word rules. Features such as subqueries, set operations, implicit aliases, block comments, `NULL` as a value, `IN`, DDL, and many statement forms are outside this example. `LIMIT` is deliberately not supported here; use standard `FETCH FIRST ... ROWS ONLY`. The smaller `SelectExample` above is independent and demonstrates a `LIMIT`-style dialect.

## SQL-92 parser (work in progress)

`com.github.kmizu.scomb.sql92.Sql92Parser.parseStatement(sql)` returns a `Result[Statement]` with a typed AST; `parseStatements` parses semicolon-separated scripts. Query expressions support `SELECT`, `TABLE`, `VALUES`, and set operations with `CORRESPONDING`. Data manipulation covers `INSERT`, including multiple rows and `DEFAULT VALUES`, and searched or positioned `UPDATE` and `DELETE`. Schema definition covers tables, views, schemas, domains, assertions, character sets, collations, and translations, plus table and domain alteration. Transaction and session statements include `SET TRANSACTION`, `SET CONSTRAINTS`, connection management, and catalog, schema, character set, authorization settings, and `SET TIME ZONE`. Date and time expressions support interval qualifiers, precision, and `AT LOCAL` / `AT TIME ZONE`. Dynamic SQL covers prepared statement names, bindings, and descriptor operations in the AST.

```scala
import com.github.kmizu.scomb.sql92.Sql92Parser
val result = Sql92Parser.parseStatement("SELECT id FROM users WHERE age BETWEEN 18 AND 65")
```

This parser is incomplete and does not claim SQL-92 conformance. It omits many SQL-92 productions, including embedded SQL, modules, dynamic cursors and parts of the expression, type, and constraint grammar; it also does not enforce all standard lexical or semantic rules. The current AST and API are experimental and may change as coverage expands. Its reference is the July 1992 draft linked above. The separate SQL-inspired examples are not its implementation or conformance suite.

## Python 3.12 parser

`Python312Parser` uses CPython 3.12's `ast.parse` to parse the same grammar and return its AST as Scala values. Install CPython 3.12 and make `python3.12` available on your path, or supply the executable path with the `python` argument.

```scala
import com.github.kmizu.scomb.python.Python312Parser

val ast = Python312Parser.parse("type Pair[T] = tuple[T, T]")
```

A successful result contains a `Value.Node` with its CPython node name, ordered fields, and source span. Field values distinguish nodes, lists, tuples, strings, bytes, arbitrary-size integers, floats, complex numbers, booleans, `None`, and `Ellipsis`. AST lines are one-based, and AST columns are zero-based UTF-8 byte offsets. Syntax failures expose CPython's message and character positions. Backend failures include an unavailable interpreter or a version outside CPython 3.12.

The default mode parses a module. Use `Mode.Expression`, `Mode.Interactive`, or `Mode.FunctionType` for the other CPython parsing modes, and set `typeComments = true` to collect type comments. Use `parseBytes` for source files with an encoding declaration or BOM. Each parse starts an isolated CPython subprocess and parses the input without running it. The subsequent compiler stages perform additional scope and context checks.

## Development

Install JDK 21, sbt 2.1.2 (the version in `project/build.properties`), and CPython 3.12 for the Python parser tests. Then run:

```sh
sbt test
sbt doc
sbt "Test / runMain com.github.kmizu.scomb.ParserBenchmark" # optional local timing
```

The tests run against Scala 3.3 LTS only.

## Publishing

The [Maven Central workflow](.github/workflows/publish.yml) uploads a signed release bundle to Central Portal for manual review and publication. Create a `v`-prefixed Git tag for the release commit, then run **Publish to Maven Central** in GitHub Actions with the matching version (for example tag `v0.9.1` and version `0.9.1`). The workflow checks out that tag, runs the tests, signs the artifacts, and submits the signed bundle through the Central Portal API; publish the validated deployment in Central Portal. Enable the automatic publication option when starting the workflow to publish as soon as Central validates the bundle. It does not publish snapshots. GitHub Actions requires the `CENTRAL_USERNAME`, `CENTRAL_PASSWORD`, `PGP_SECRET`, and `PGP_PASSPHRASE` secrets in the `maven-central` environment or repository. `PGP_SECRET` must contain the ASCII-armored signing secret key or a base64-encoded export, and its public key must be available to Central Portal. The `release` sbt command remains disabled; use the workflow instead.
