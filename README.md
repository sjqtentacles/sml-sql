# sml-sql

[![CI](https://github.com/sjqtentacles/sml-sql/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-sql/actions/workflows/ci.yml)

A pure, in-memory relational query engine for a small SQL subset, written in
Standard ML with **no external dependencies**. It ships a hand-rolled tokenizer,
a recursive-descent parser, and an evaluator over in-memory tables. It is **not**
a binding to SQLite or any C library.

Builds and tests pass on both **MLton** and **Poly/ML**.

## Installation

```
smlpkg add github.com/sjqtentacles/sml-sql
smlpkg sync
```

Then add the library to your MLB file:

```
$(SML_LIB)/basis/basis.mlb
lib/github.com/sjqtentacles/sml-sql/sources.mlb
```

## Overview

Everything is exposed through the `SQL` signature and the
`structure Sql :> SQL`. The two entry points are:

- `Sql.exec : database -> string -> result` — run any statement. `CREATE` and
  `INSERT` return `Updated db'`; `SELECT` returns `Rows {columns, rows}`.
- `Sql.query : database -> string -> {columns, rows}` — run a `SELECT` and get
  its result set directly (raises if the statement was not a query).

Values are a single datatype:

```sml
datatype value = Int of IntInf.int | Real of real | Text of string | Bool of bool | Null
```

**Breaking change:** `Int` carries an `IntInf.int`, not a machine `int`. SQL
integers are 64-bit (and occasionally larger) on the wire, while MLton's default
`int` is only 32-bit — parsing a literal past 2^31 with `Int.fromString` raises
`Overflow` on MLton yet succeeds on Poly/ML (63-bit `int`). Arbitrary-precision
`IntInf.int` makes every magnitude parse, store, compare, sum, and render
losslessly and byte-identically on both compilers. Integer literals you build
with `Int` still work unchanged; convert with `IntInf.toInt` if you need a
machine `int`. (Row-count fields such as `LIMIT` stay a machine `int`, bounds-
checked so an oversized `LIMIT` is a clean parse error rather than a crash.)

## Supported SQL grammar

The engine understands the following subset (keywords are case-insensitive):

```
statement   ::= create | insert | select

create      ::= "CREATE" "TABLE" ident "(" coldef ("," coldef)* ")"
coldef      ::= ident type
type        ::= "INT" | "INTEGER" | "REAL" | "FLOAT" | "TEXT" | "BOOL" | "BOOLEAN"

insert      ::= "INSERT" "INTO" ident ["(" ident ("," ident)* ")"]
                "VALUES" "(" literal ("," literal)* ")"

select      ::= "SELECT" selitems
                "FROM" ident
                ["JOIN" ident "ON" expr]
                ["WHERE" expr]
                ["ORDER" "BY" colref ["ASC" | "DESC"]]
                ["LIMIT" integer]

selitems    ::= "*" | selitem ("," selitem)*
selitem     ::= colref | aggregate
aggregate   ::= ("COUNT" "(" ("*" | colref) ")")
              | (("SUM" | "MIN" | "MAX") "(" colref ")")

expr        ::= orExpr
orExpr      ::= andExpr ("OR" andExpr)*
andExpr     ::= notExpr ("AND" notExpr)*
notExpr     ::= "NOT" notExpr | cmpExpr
cmpExpr     ::= primary [ ("=" | "<>" | "<" | "<=" | ">" | ">=") primary ]
primary     ::= literal | colref
colref      ::= ident | ident "." ident
literal     ::= integer | real | string | "TRUE" | "FALSE" | "NULL"
```

Notes and limitations (it is a deliberate subset):

- Inner `JOIN ... ON` only (no outer joins). At most one join per query.
- `WHERE` predicates compose comparisons with `AND`/`OR`/`NOT`. `AND` binds
  tighter than `OR`; `NOT` binds tightest. Comparisons against `NULL` are false.
  A `WHERE` or `ON` predicate that is not boolean is a `TypeError`.
- Aggregates (`COUNT(*)`, `COUNT(col)`, `SUM`, `MIN`, `MAX`) operate over the
  whole (optionally filtered) result. There is no `GROUP BY`.
  All but `COUNT` are `NULL` when there is no non-`NULL` input.
- String literals use single quotes; `''` is an escaped quote. The renderers
  double quotes the same way.
- `ORDER BY` keeps rows with equal keys in insertion order.
- An integer literal inserted into a `REAL` column is widened automatically.

## Usage example

```sml
val db0 = Sql.empty

(* thread statements through exec *)
fun run db sql = case Sql.exec db sql of Sql.Updated db' => db' | _ => db

val db =
  List.foldl (fn (s, d) => run d s) db0
    [ "CREATE TABLE users (id INT, name TEXT, age INT, active BOOL)"
    , "INSERT INTO users VALUES (1, 'alice', 30, true)"
    , "INSERT INTO users VALUES (2, 'bob', 25, false)"
    , "INSERT INTO users VALUES (3, 'carol', 40, true)" ]

(* projection + filter + order + limit *)
val res = Sql.query db
  "SELECT name, age FROM users WHERE age >= 30 ORDER BY age DESC LIMIT 1"
(* res = { columns = ["name","age"], rows = [[Text "carol", Int 40]] } *)

(* aggregates *)
val total = Sql.query db "SELECT COUNT(*), SUM(age) FROM users"
(* total.rows = [[Int 3, Int 95]] *)

(* inner join *)
val db2 = run (run db "CREATE TABLE orders (uid INT, item TEXT)")
              "INSERT INTO orders VALUES (1, 'book')"
val joined = Sql.query db2
  "SELECT users.name, orders.item FROM users JOIN orders ON users.id = orders.uid"
```

`Sql.valueToString` and `Sql.rowToString` render values and rows for display.
The tokenizer is also exposed as `Sql.tokenize : string -> token list`.

Errors are raised as `Sql.ParseError`, `Sql.TypeError`, or `Sql.RuntimeError`
(e.g. unknown table/column, arity or type mismatch, malformed SQL).

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
builds an in-memory `users` table via `CREATE`/`INSERT`, runs a filtered
`SELECT`, and exercises the tokenizer and the value/row renderers directly
(output is byte-identical under MLton and Poly/ML):

```
sml-sql demo: in-memory users table

SELECT name, active, score FROM users WHERE active = true:
  columns = [name, active, score]
  row     = ('alice', true, 3.5)
  row     = ('carol', true, 100)

Tokenizing "SELECT id, name FROM users WHERE id >= 2":
  TKeyword SELECT
  TIdent id
  TSymbol ,
  TIdent name
  TKeyword FROM
  TIdent users
  TKeyword WHERE
  TIdent id
  TSymbol >=
  TNum 2

Direct value/row rendering:
  valueToString (Int 42)                    = 42
  valueToString (Text "hi")                 = 'hi'
  valueToString (Bool false)                = false
  valueToString (Real 0.001)                = 0.001
  rowToString [Int 7, Text "x", Bool true]  = (7, 'x', true)
```

## Testing

```
make test       # MLton
make test-poly  # Poly/ML
```

Both run the same suite (103 checks) covering the tokenizer, CREATE/INSERT/SELECT,
projection, every comparison operator, AND/OR/NOT, ORDER BY ASC/DESC, LIMIT,
inner JOIN, aggregates, large integer literals (20-digit values round-trip and
sum losslessly, identically on both compilers; oversized LIMIT fails
gracefully), and error cases.

## License

MIT
