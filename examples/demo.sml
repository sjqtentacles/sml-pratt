(* demo.sml - tokenizes, parses, and evaluates a handful of expressions
   that exercise precedence, associativity, unary minus, ternary, and
   function calls, plus one error case. Deterministic: identical output
   on every run and both compilers. *)

structure P = Pratt

(* Never rely on SML's "~" negative-int rendering in printed output; use a
   leading "-" instead, per house style for readable deterministic demos. *)
fun intStr n = if n < 0 then "-" ^ Int.toString (~n) else Int.toString n

fun binopStr b =
  case b of P.Add => "+" | P.Sub => "-" | P.Mul => "*" | P.Div => "/" | P.Pow => "^"

fun showAst a =
  case a of
      P.Num n => intStr n
    | P.Var x => x
    | P.Neg e => "(-" ^ showAst e ^ ")"
    | P.Bin (b, l, r) => "(" ^ showAst l ^ " " ^ binopStr b ^ " " ^ showAst r ^ ")"
    | P.Ternary (c, t, f) => "(" ^ showAst c ^ " ? " ^ showAst t ^ " : " ^ showAst f ^ ")"
    | P.Call (name, args) => name ^ "(" ^ String.concatWith ", " (List.map showAst args) ^ ")"

fun demo expr =
  let
    val ast = P.parseString expr
    val v = P.eval ast
  in
    print ("  " ^ expr ^ "\n" ^
           "    ast = " ^ showAst ast ^ "\n" ^
           "    val = " ^ intStr v ^ "\n")
  end

val () = print "Precedence and associativity:\n"
val () = List.app demo
  [ "1 + 2 * 3"
  , "2 ^ 3 ^ 2"
  , "1 - 2 - 3"
  , "(1 + 2) * 3"
  ]

val () = print "\nUnary minus vs ^ and * / (documented convention):\n"
val () = List.app demo
  [ "-2 ^ 2"
  , "-2 * 3"
  ]

val () = print "\nTernary (?:), lowest binding power, right-associative:\n"
val () = List.app demo
  [ "1 ? 2 : 3"
  , "0 ? 2 : 3"
  ]

val () = print "\nFunction calls:\n"
val () = List.app demo
  [ "max(3, 5)"
  , "min(1 + 2, 2 * 2)"
  , "abs(-7)"
  ]

val () = print "\nError handling (parseString \"1 +\"):\n"
val () =
  (P.parseString "1 +"; print "  (unexpectedly succeeded)\n")
  handle P.ParseError msg => print ("  ParseError: " ^ msg ^ "\n")
