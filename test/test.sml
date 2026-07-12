(* Tests for sml-pratt.

   Precedence/associativity vectors are hand-derived from standard
   arithmetic convention (the same convention taught in any algebra
   course and implemented by e.g. Python: `**` right-associative and
   binding tighter than unary minus, `*` `/` binding tighter than
   `+` `-`, all of `+ - * /` left-associative). The unary-minus-vs-`^`
   convention this library picks (documented in pratt.sig) is checked
   both by evaluation (`-2 ^ 2 = ~4`) and by exact AST shape.

   AST-shape checks use `checkEq`, which works here because `Pratt.ast`
   is an equality type (all constructor fields are ints/strings/lists of
   the same). This directly demonstrates "hand-derived expected ASTs" for
   the precedence/associativity cases, on top of the evaluation-based
   cross-checks. *)

structure Tests =
struct
  open Harness
  structure P = Pratt

  fun runAll () =
    let
      val () = section "precedence/associativity via evaluation"
      val () = checkInt "1 + 2 * 3 = 7 (not 9: * binds tighter than +)"
                 (7, P.evalString "1 + 2 * 3")
      val () = checkInt "2 ^ 3 ^ 2 = 512 (right-assoc: 2^(3^2), not (2^3)^2=64)"
                 (512, P.evalString "2 ^ 3 ^ 2")
      val () = checkInt "1 - 2 - 3 = -4 (left-assoc: (1-2)-3)"
                 (~4, P.evalString "1 - 2 - 3")
      val () = checkInt "1 + 2 + 3 = 6 (left-assoc chain of +)"
                 (6, P.evalString "1 + 2 + 3")
      val () = checkInt "10 / 2 / 5 = 1 (left-assoc: (10/2)/5, not 10/(2/5))"
                 (1, P.evalString "10 / 2 / 5")
      val () = checkInt "2 * 3 ^ 2 = 18 (^ binds tighter than *: 2*(3^2))"
                 (18, P.evalString "2 * 3 ^ 2")
      val () = checkInt "2 ^ 2 ^ 3 = 256 (right-assoc: 2^(2^3)=256, not (2^2)^3=64)"
                 (256, P.evalString "2 ^ 2 ^ 3")
      val () = checkInt "(1 + 2) * 3 = 9 (parens override precedence)"
                 (9, P.evalString "(1 + 2) * 3")

      val () = section "unary minus: documented convention vs ^ and * /"
      val () = checkInt "-2 ^ 2 = -4 (unary minus binds looser than ^)"
                 (~4, P.evalString "-2 ^ 2")
      val () = checkInt "-2 * 3 = -6 (unary minus binds tighter than *)"
                 (~6, P.evalString "-2 * 3")
      val () = checkInt "-(2 + 3) = -5 (parens around unary operand)"
                 (~5, P.evalString "-(2 + 3)")
      val () = checkInt "- -5 = 5 (double unary minus)"
                 (5, P.evalString "- -5")
      val () = checkInt "4 - -3 = 7 (binary minus then unary minus)"
                 (7, P.evalString "4 - -3")

      val () = section "precedence/associativity: exact AST shape"
      val () = checkEq "1 + 2 * 3 AST"
                 (P.Bin (P.Add, P.Num 1, P.Bin (P.Mul, P.Num 2, P.Num 3)),
                  P.parseString "1 + 2 * 3")
      val () = checkEq "2 ^ 3 ^ 2 AST (right-assoc nesting)"
                 (P.Bin (P.Pow, P.Num 2, P.Bin (P.Pow, P.Num 3, P.Num 2)),
                  P.parseString "2 ^ 3 ^ 2")
      val () = checkEq "1 - 2 - 3 AST (left-assoc nesting)"
                 (P.Bin (P.Sub, P.Bin (P.Sub, P.Num 1, P.Num 2), P.Num 3),
                  P.parseString "1 - 2 - 3")
      val () = checkEq "-2 ^ 2 AST (Neg wraps the whole Bin, i.e. -(2^2))"
                 (P.Neg (P.Bin (P.Pow, P.Num 2, P.Num 2)), P.parseString "-2 ^ 2")
      val () = checkEq "-2 * 3 AST (Neg applies to just 2, i.e. (-2)*3)"
                 (P.Bin (P.Mul, P.Neg (P.Num 2), P.Num 3), P.parseString "-2 * 3")

      val () = section "ternary: low binding power, right-associative"
      val () = checkInt "1 ? 2 : 3 = 2 (nonzero condition -> then-branch)"
                 (2, P.evalString "1 ? 2 : 3")
      val () = checkInt "0 ? 2 : 3 = 3 (zero condition -> else-branch)"
                 (3, P.evalString "0 ? 2 : 3")
      val () = checkInt "1 + 1 ? 2 : 3 = 2 (? binds looser than +: (1+1)?2:3)"
                 (2, P.evalString "1 + 1 ? 2 : 3")
      val () = checkEq "a ? b : c ? d : e AST (right-assoc: a?b:(c?d:e))"
                 (P.Ternary (P.Var "a", P.Var "b",
                             P.Ternary (P.Var "c", P.Var "d", P.Var "e")),
                  P.parseString "a ? b : c ? d : e")

      val () = section "grouping and function calls"
      val () = checkEq "f(1, 2) AST" (P.Call ("f", [P.Num 1, P.Num 2]), P.parseString "f(1, 2)")
      val () = checkInt "f(1,2) + 3 = f(1,2)+3, call binds tighter than +: max(1,2)+3=5"
                 (5, P.evalString "max(1,2) + 3")
      val () = checkInt "max(3, 5) = 5" (5, P.evalString "max(3, 5)")
      val () = checkInt "min(3, 5) = 3" (3, P.evalString "min(3, 5)")
      val () = checkInt "abs(-7) = 7 (unary minus inside a call argument)"
                 (7, P.evalString "abs(-7)")
      val () = checkInt "max(1 + 2, 2 * 2) = 4 (full expressions as call args)"
                 (4, P.evalString "max(1 + 2, 2 * 2)")

      val () = section "variables and evalWith"
      val envX10 = fn "x" => 10 | v => raise Fail ("unexpected var " ^ v)
      val () = checkInt "evalWith env: x + 1 = 11" (11, P.evalWith envX10 (P.parseString "x + 1"))
      val () = checkRaises "eval on a free variable raises EvalError"
                 (fn () => P.eval (P.parseString "x + 1"))

      val () = section "lexer"
      val () = checkEq "tokenize \"12 + 345\""
                 ([P.NUM 12, P.PLUS, P.NUM 345], P.tokenize "12 + 345")
      val () = checkEq "tokenize \"f(x, 2)\""
                 ([P.IDENT "f", P.LPAREN, P.IDENT "x", P.COMMA, P.NUM 2, P.RPAREN],
                  P.tokenize "f(x, 2)")
      val () = checkEq "tokenize skips whitespace incl. tabs/newlines"
                 ([P.NUM 1, P.PLUS, P.NUM 2], P.tokenize "  1\t+\n2 ")
      val () = checkRaises "tokenize raises LexError on unrecognized character"
                 (fn () => P.tokenize "1 & 2")

      val () = section "error handling"
      val () = checkRaises "parse \"1 +\" raises ParseError (dangling operator)"
                 (fn () => P.parseString "1 +")
      val () = checkRaises "parse \"1 2\" raises ParseError (trailing tokens)"
                 (fn () => P.parseString "1 2")
      val () = checkRaises "parse \"(1 + 2\" raises ParseError (unclosed paren)"
                 (fn () => P.parseString "(1 + 2")
      val () = checkRaises "parse \"1 ? 2\" raises ParseError (missing ':')"
                 (fn () => P.parseString "1 ? 2")
      val () = checkRaises "call target must be an identifier: (1)(2)"
                 (fn () => P.parseString "(1)(2)")
      val () = checkRaises "evalString on unknown function raises EvalError"
                 (fn () => P.evalString "foo(1)")
      val () = checkRaises "evalString on wrong arity raises EvalError"
                 (fn () => P.evalString "max(1)")
      val () = checkRaises "evalString: negative exponent raises EvalError"
                 (fn () => P.evalString "2 ^ -1")

      val () = section "division truncates toward zero (Int.quot, not SML div)"
      val () = checkInt "7 / 2 = 3" (3, P.evalString "7 / 2")
      val () = checkInt "-7 / 2 = -3 (truncation toward zero, not floor -4)"
                 (~3, P.evalString "-7 / 2")
    in
      Harness.run ()
    end

  val run = runAll
end
