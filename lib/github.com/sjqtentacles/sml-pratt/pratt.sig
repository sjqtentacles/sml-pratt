(* pratt.sig

   A Pratt parser (aka "top down operator precedence" / TDOP) core, per
   Vaughan R. Pratt, "Top Down Operator Precedence", ACM Symposium on
   Principles of Programming Languages, 1973, and Douglas Crockford's
   well-known exposition "Top Down Operator Precedence"
   (https://crockford.com/javascript/tdop/tdop.html), which is the more
   commonly-read restatement of Pratt's algorithm and the terminology
   ("nud"/"led"/binding power) followed here.

   ---- Generic engine -----------------------------------------------

   The core idea: every token can have a "null denotation" (nud) -- what
   it means when it starts an expression (numbers, identifiers, prefix
   operators, opening parens) -- and/or a "left denotation" (led) -- what
   it means when it appears after an already-parsed left operand (infix
   and postfix operators, function-call parens). Each infix/postfix token
   also carries a left binding power (lbp); parsing an expression means
   repeatedly asking "is the next token's lbp greater than my caller's
   requested minimum (rbp)? If so, consume it and fold it into what I've
   parsed so far; otherwise stop and hand control back."

   This is expressed here with ordinary SML parametric polymorphism (no
   functors needed): a `('tok, 'ast) grammar` is a record of the
   eof/isEOF/lbp/nud/led parselet table, and `parseWith` is a single
   polymorphic engine that drives ANY such grammar. This is the "reusable
   core" the arithmetic grammar below is one instantiation of -- nothing
   about `parseWith` is specific to arithmetic.

   ---- Arithmetic grammar: one concrete instantiation ----------------

   `+ - * / ^`, standard precedence, `^` right-associative and the rest
   left-associative; unary minus; parenthesized grouping; `f(x, y, ...)`
   function calls; and a very-low-binding-power `c ? t : f` ternary (a
   deliberately good stress test of the binding-power mechanism, since it
   has the lowest precedence of everything and is itself right-associative
   so that `a ? b : c ? d : e` reads as `a ? b : (c ? d : e)`).

   Associativity/precedence convention for unary minus vs `^` (this is a
   genuine design choice different languages make differently, so it is
   documented and tested explicitly): unary minus binds LOOSER than `^`
   but TIGHTER than `* /`. So `-2 ^ 2` parses as `-(2 ^ 2)` = -4 (matching
   Python's `-2 ** 2 == -4` and most graphing calculators), while
   `-2 * 3` parses as `(-2) * 3` = -6 (unary minus applies before `*`,
   matching ordinary arithmetic reading and most programming languages). *)

signature PRATT =
sig
  (* A cursor threaded through parselets while parsing: `peek`/`advance`
     inspect/consume the token stream one token at a time without
     rewinding; `expr rbp` recursively parses a subexpression, consuming
     everything whose left binding power is greater than `rbp` -- this is
     how a parselet says "give me everything that binds tighter than my
     own rbp" (used for a prefix operator's operand, an infix operator's
     right operand, a parenthesized group's interior, a call's arguments,
     a ternary's branches, ...). *)
  type ('tok, 'ast) cursor =
    { peek : unit -> 'tok, advance : unit -> 'tok, expr : int -> 'ast }

  (* A parselet table. `eof` is the sentinel token synthesized once the
     real token stream is exhausted (so grammars need not append an
     explicit end marker to their own token lists); `isEOF` recognizes it
     (and would also recognize any other tokens the grammar wants treated
     as "end of input", e.g. a lexer-produced EOF token). `isEOF eof` must
     be true: running off the end of the token list with a grammar where it
     is not raises ParseError. `lbp` gives an
     infix/postfix token's left binding power; 0 means "this token is
     never infix, stop parsing here". `nud` is the prefix parselet invoked
     on the token that starts an expression; `led` is the infix/postfix
     parselet invoked with the already-parsed left operand and the token
     that continues the expression. *)
  type ('tok, 'ast) grammar =
    { eof   : 'tok,
      isEOF : 'tok -> bool,
      lbp   : 'tok -> int,
      nud   : ('tok, 'ast) cursor -> 'tok -> 'ast,
      led   : ('tok, 'ast) cursor -> 'ast -> 'tok -> 'ast }

  (* Raised by the engine itself (unexpected trailing tokens after a
     complete expression) and, by convention, by grammars' own nud/led
     when they hit a token with no sensible prefix/infix meaning or a
     malformed construct (a missing closing paren, etc). *)
  exception ParseError of string

  (* parseWith grammar tokens: run Pratt's algorithm over `tokens` using
     `grammar`, requiring the WHOLE input to be consumed as one
     expression (raises ParseError if trailing tokens remain; tokens that
     satisfy `isEOF` may follow it, but nothing after them). This is
     the entire generic engine; everything below is arithmetic-specific
     scaffolding built on top of it. *)
  val parseWith : ('tok, 'ast) grammar -> 'tok list -> 'ast

  (* ---- Arithmetic instantiation -------------------------------- *)

  datatype token =
      NUM of int
    | IDENT of string
    | PLUS | MINUS | STAR | SLASH | CARET
    | LPAREN | RPAREN | COMMA
    | QUESTION | COLON
    | EOF

  datatype binop = Add | Sub | Mul | Div | Pow

  datatype ast =
      Num of int
    | Var of string
    | Neg of ast
    | Bin of binop * ast * ast
    | Ternary of ast * ast * ast
    | Call of string * ast list

  (* Raised by `tokenize` on an unrecognized character or a numeric
     literal above 2147483647 (2^31 - 1, under every compiler). *)
  exception LexError of string

  (* Raised by `eval`/`evalWith`/`evalString` on an unbound variable (only
     `eval`/`evalString`, which use an empty environment), a call to an
     unknown function or with the wrong number of arguments, `^` with
     a negative exponent (integer exponentiation only), division by zero,
     or any value outside the 32-bit signed range [-2^31, 2^31 - 1]
     ("integer overflow", under every compiler). *)
  exception EvalError of string

  (* The arithmetic grammar as a first-class `grammar` value -- literally
     the "arithmetic grammar as one instantiation" of the generic engine.
     `parse`/`parseString` below are just `parseWith arithGrammar`. *)
  val arithGrammar : (token, ast) grammar

  (* tokenize s: lex `s` into a token list (no trailing EOF token --
     `parseWith` synthesizes one from running off the end of the list).
     Skips ASCII whitespace (space, tab, CR, LF). Multi-digit integer
     literals; identifiers are `[A-Za-z_][A-Za-z0-9_]*`. Raises LexError
     on any other character or an out-of-range literal. *)
  val tokenize : string -> token list

  (* parse tokens = parseWith arithGrammar tokens. *)
  val parse : token list -> ast

  (* parseString s = parse (tokenize s). *)
  val parseString : string -> ast

  (* evalWith env ast: evaluate `ast` to an int, resolving free variables
     (`Var x`) via `env x` and function calls (`Call (name, args)`) via a
     small fixed builtin table (`max`, `min`, `abs`; EvalError on any
     other name or wrong arity). Integer division (`Bin (Div, _, _)`)
     truncates toward zero (SML's `Int.quot`, i.e. C-like truncation --
     NOT SML's own `div`, which floors toward negative infinity for
     mixed-sign operands: `~7 div 2 = ~4` but `~7 / 2` here evaluates to
     ~3). `^` (`Bin (Pow, _, _)`) requires a non-negative integer
     exponent. *)
  val evalWith : (string -> int) -> ast -> int

  (* eval ast = evalWith env ast with an environment that raises
     EvalError on every variable (i.e. `ast` must be a closed/ground
     expression with no free variables). *)
  val eval : ast -> int

  (* evalString s = eval (parseString s). *)
  val evalString : string -> int
end
