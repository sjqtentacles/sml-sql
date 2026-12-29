(* sql.sig - a pure in-memory relational query engine over a small SQL subset *)

signature SQL =
sig
  (* ---- Values and types ----

     BREAKING CHANGE: `Int` carries an `IntInf.int`, not a machine `int`. SQL
     integers are 64-bit (and occasionally larger) on the wire, whereas MLton's
     default `int` is only 32-bit -- parsing a literal past 2^31 with
     `Int.fromString` raises `Overflow` on MLton while Poly/ML's 63-bit `int`
     accepts it. Using arbitrary-precision `IntInf.int` makes every magnitude
     parse, store, compare, sum, and render losslessly and byte-identically on
     both compilers. Integer *literals* you build with `Int` still work
     unchanged; if you match an `Int` value and need a machine `int`, convert
     with `IntInf.toInt`. (Row-count fields such as LIMIT remain a machine
     `int`.) *)

  datatype value =
      Int  of IntInf.int
    | Real of real
    | Text of string
    | Bool of bool
    | Null

  datatype colType = TInt | TReal | TText | TBool

  (* ---- Schema, tables, database ---- *)

  type column = { name : string, ty : colType }
  type row    = value list

  type table  = { name : string, columns : column list, rows : row list }
  type database

  (* ---- Errors ---- *)

  exception ParseError of string
  exception TypeError  of string
  exception RuntimeError of string

  (* ---- Constructor API (for tests / programmatic use) ---- *)

  val empty   : database
  val tables  : database -> table list
  val getTable : database -> string -> table

  (* ---- Tokenizer (exposed for testing) ---- *)

  datatype token =
      TIdent   of string
    | TNum     of string         (* raw numeric lexeme, e.g. "42" or "3.14" *)
    | TStr     of string         (* string literal contents, unescaped *)
    | TSymbol  of string         (* punctuation/operators: ( ) , * = <> < <= > >= . *)
    | TKeyword of string         (* upper-cased SQL keyword *)

  val tokenize : string -> token list

  (* ---- Execution ---- *)

  (* A statement either updates the database (CREATE/INSERT) or produces a
     result set (SELECT). *)
  datatype result =
      Updated of database
    | Rows of { columns : string list, rows : row list }

  val exec  : database -> string -> result

  (* Convenience: run a SELECT and return its rows, raising if the
     statement was not a query. *)
  val query : database -> string -> { columns : string list, rows : row list }

  (* ---- Rendering helpers ----
     Text is quoted, with a quote inside it doubled as in a SQL literal. *)

  val valueToString : value -> string
  val rowToString   : row -> string
end
