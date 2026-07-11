(* demo.sml - build an in-memory users table with CREATE/INSERT, run a
   filtered SELECT, and show the tokenizer plus the value/row renderers,
   including a REAL column (Sql.valueToString formats reals via a
   shortest-round-trip fixed-decimal search, not the Basis Real.toString,
   so it stays byte-identical across compilers). Deterministic: everything
   is literal SQL text against in-memory tables, no real database
   connection. *)

fun asUpdated (Sql.Updated db) = db
  | asUpdated _ = raise Fail "expected an Updated database"

fun tokenToString t =
  case t of
      Sql.TIdent s   => "TIdent "   ^ s
    | Sql.TNum s     => "TNum "     ^ s
    | Sql.TStr s     => "TStr "     ^ s
    | Sql.TSymbol s  => "TSymbol "  ^ s
    | Sql.TKeyword s => "TKeyword " ^ s

val () = print "sml-sql demo: in-memory users table\n\n"

val db0 = Sql.empty
val db1 = asUpdated (Sql.exec db0 "CREATE TABLE users (id INT, name TEXT, active BOOL, score REAL)")
val db2 = asUpdated (Sql.exec db1 "INSERT INTO users VALUES (1, 'alice', true, 3.5)")
val db3 = asUpdated (Sql.exec db2 "INSERT INTO users VALUES (2, 'bob', false, 0.001)")
val db4 = asUpdated (Sql.exec db3 "INSERT INTO users VALUES (3, 'carol', true, 100.0)")

val () = print "SELECT name, active, score FROM users WHERE active = true:\n"
val res = Sql.query db4 "SELECT name, active, score FROM users WHERE active = true"
val () = print ("  columns = [" ^ String.concatWith ", " (#columns res) ^ "]\n")
val () = List.app (fn r => print ("  row     = " ^ Sql.rowToString r ^ "\n")) (#rows res)

val () = print "\nTokenizing \"SELECT id, name FROM users WHERE id >= 2\":\n"
val toks = Sql.tokenize "SELECT id, name FROM users WHERE id >= 2"
val () = List.app (fn t => print ("  " ^ tokenToString t ^ "\n")) toks

val () = print "\nDirect value/row rendering:\n"
val () = print ("  valueToString (Int 42)                    = " ^ Sql.valueToString (Sql.Int 42) ^ "\n")
val () = print ("  valueToString (Text \"hi\")                 = " ^ Sql.valueToString (Sql.Text "hi") ^ "\n")
val () = print ("  valueToString (Bool false)                = " ^ Sql.valueToString (Sql.Bool false) ^ "\n")
val () = print ("  valueToString (Real 0.001)                = " ^ Sql.valueToString (Sql.Real 0.001) ^ "\n")
val () = print ("  rowToString [Int 7, Text \"x\", Bool true]  = "
                ^ Sql.rowToString [Sql.Int 7, Sql.Text "x", Sql.Bool true] ^ "\n")
