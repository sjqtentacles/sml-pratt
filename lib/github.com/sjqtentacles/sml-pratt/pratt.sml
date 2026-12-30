(* pratt.sml

   Generic Pratt/TDOP engine (`parseWith`) plus the arithmetic grammar
   instantiation. See pratt.sig for the algorithm references and the full
   documentation of every value; comments here are implementation notes. *)

structure Pratt :> PRATT =
struct
  type ('tok, 'ast) cursor =
    { peek : unit -> 'tok, advance : unit -> 'tok, expr : int -> 'ast }

  type ('tok, 'ast) grammar =
    { eof   : 'tok,
      isEOF : 'tok -> bool,
      lbp   : 'tok -> int,
      nud   : ('tok, 'ast) cursor -> 'tok -> 'ast,
      led   : ('tok, 'ast) cursor -> 'ast -> 'tok -> 'ast }

  exception ParseError of string

  (* The engine: a single polymorphic `expr` recursion threading a
     mutable ref-cell token-list cursor. Consuming past the end of the
     token list yields `#eof g` forever (so grammars' token lists need no
     explicit terminator). That only terminates if `isEOF` recognizes
     `#eof g`, so a grammar where it does not is rejected at that point. *)
  fun parseWith (g : ('tok, 'ast) grammar) (tokens : 'tok list) : 'ast =
    let
      val toks = ref tokens

      fun endToken () =
        if #isEOF g (#eof g) then #eof g
        else raise ParseError "bad grammar: isEOF does not recognize eof"

      fun rawPeek () = case !toks of [] => endToken () | t :: _ => t
      fun rawAdvance () =
        case !toks of
            [] => endToken ()
          | t :: rest => (toks := rest; t)

      fun expr rbp =
        let
          val t0 = rawAdvance ()
          val cur = { peek = rawPeek, advance = rawAdvance, expr = expr }
          val left0 = #nud g cur t0
          fun loop left =
            let val t = rawPeek ()
            in
              if not (#isEOF g t) andalso #lbp g t > rbp
              then (ignore (rawAdvance ()); loop (#led g cur left t))
              else left
            end
        in
          loop left0
        end

      val result = expr 0
    in
      if List.all (#isEOF g) (!toks) then result
      else raise ParseError "unexpected trailing tokens after a complete expression"
    end

  (* ---- Arithmetic instantiation ------------------------------------ *)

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

  exception LexError of string
  exception EvalError of string

  (* Binding powers (arbitrary but ordered scale, multiples of 10 with
     unary minus wedged between * / and ^):
       ternary ?:      5   (lowest; right-assoc via rbp = lbp - 1 = 4)
       + -             20  (left-assoc via rbp = lbp)
       * /             30  (left-assoc via rbp = lbp)
       unary minus     35  (rbp used to parse its own operand)
       ^               40  (right-assoc via rbp = lbp - 1 = 39)
       f( ) call       50  (highest -- binds tighter than everything) *)
  fun lbp t =
    case t of
        QUESTION => 5
      | PLUS => 20 | MINUS => 20
      | STAR => 30 | SLASH => 30
      | CARET => 40
      | LPAREN => 50
      | _ => 0

  val unaryRbp = 35

  fun nud (cur : (token, ast) cursor) t =
    case t of
        NUM n => Num n
      | IDENT name => Var name
      | MINUS => Neg (#expr cur unaryRbp)
      | LPAREN =>
          let
            val e = #expr cur 0
          in
            case #advance cur () of
                RPAREN => e
              | _ => raise ParseError "expected ')' to close a parenthesized group"
          end
      | _ => raise ParseError "unexpected token in prefix (nud) position"

  fun led (cur : (token, ast) cursor) left t =
    case t of
        PLUS  => Bin (Add, left, #expr cur 20)
      | MINUS => Bin (Sub, left, #expr cur 20)
      | STAR  => Bin (Mul, left, #expr cur 30)
      | SLASH => Bin (Div, left, #expr cur 30)
      | CARET => Bin (Pow, left, #expr cur 39)
      | QUESTION =>
          let
            val thenBranch = #expr cur 0
            val () =
              case #advance cur () of
                  COLON => ()
                | _ => raise ParseError "expected ':' in a '?:' ternary"
            val elseBranch = #expr cur 4
          in
            Ternary (left, thenBranch, elseBranch)
          end
      | LPAREN =>
          let
            val name =
              case left of
                  Var n => n
                | _ => raise ParseError "call target must be an identifier"
            fun args1 () =
              let
                val a = #expr cur 0
              in
                case #advance cur () of
                    COMMA => a :: args1 ()
                  | RPAREN => [a]
                  | _ => raise ParseError "expected ',' or ')' in call argument list"
              end
            fun args () =
              case #peek cur () of
                  RPAREN => (ignore (#advance cur ()); [])
                | _ => args1 ()
          in
            Call (name, args ())
          end
      | _ => raise ParseError "unexpected token in infix (led) position"

  val arithGrammar : (token, ast) grammar =
    { eof = EOF, isEOF = (fn t => t = EOF), lbp = lbp, nud = nud, led = led }

  fun parse tokens = parseWith arithGrammar tokens

  (* ---- lexer --------------------------------------------------------- *)

  fun isDigit c = #"0" <= c andalso c <= #"9"
  fun isAlpha c =
    (#"a" <= c andalso c <= #"z") orelse (#"A" <= c andalso c <= #"Z") orelse c = #"_"
  fun isAlnum c = isAlpha c orelse isDigit c
  fun isSpace c = c = #" " orelse c = #"\t" orelse c = #"\n" orelse c = #"\r"

  (* Literals are limited to 2^31 - 1 whatever the compiler's `int` width,
     so that MLton and Poly/ML accept the same inputs. *)
  fun literal digits =
    let
      val sig0 = Substring.string (Substring.dropl (fn c => c = #"0") (Substring.full digits))
      val fits = size sig0 < 10 orelse (size sig0 = 10 andalso sig0 <= "2147483647")
      fun tooBig () = raise LexError ("numeric literal out of range: " ^ digits)
    in
      if not fits then tooBig ()
      else case Int.fromString digits of SOME v => v | NONE => tooBig ()
    end

  fun tokenize s =
    let
      val n = size s
      fun scanWhile pred j = if j < n andalso pred (String.sub (s, j)) then scanWhile pred (j + 1) else j
      fun go i =
        if i >= n then []
        else
          let val c = String.sub (s, i) in
            if isSpace c then go (i + 1)
            else if isDigit c then
              let
                val j = scanWhile isDigit (i + 1)
                val numStr = String.substring (s, i, j - i)
              in
                NUM (literal numStr) :: go j
              end
            else if isAlpha c then
              let val j = scanWhile isAlnum (i + 1)
              in IDENT (String.substring (s, i, j - i)) :: go j end
            else
              case c of
                  #"+" => PLUS :: go (i + 1)
                | #"-" => MINUS :: go (i + 1)
                | #"*" => STAR :: go (i + 1)
                | #"/" => SLASH :: go (i + 1)
                | #"^" => CARET :: go (i + 1)
                | #"(" => LPAREN :: go (i + 1)
                | #")" => RPAREN :: go (i + 1)
                | #"," => COMMA :: go (i + 1)
                | #"?" => QUESTION :: go (i + 1)
                | #":" => COLON :: go (i + 1)
                | _ => raise LexError ("unexpected character: " ^ String.str c)
          end
    in
      go 0
    end

  fun parseString s = parse (tokenize s)

  (* ---- evaluator ------------------------------------------------------ *)

  (* Every intermediate value is an IntInf checked against the 32-bit
     signed range, so results (and failures) do not depend on the
     compiler's `int` width. *)
  val maxVal = IntInf.fromInt 2147483647
  val minVal = IntInf.- (IntInf.~ maxVal, IntInf.fromInt 1)
  val zero = IntInf.fromInt 0

  fun check (v : IntInf.int) =
    if IntInf.< (v, minVal) orelse IntInf.> (v, maxVal)
    then raise EvalError "integer overflow"
    else v

  (* Square-and-multiply: at most 31 checked squarings, so a power that
     overflows is detected at once however large its exponent. *)
  fun intPow base exp =
    if exp < 0 then raise EvalError "negative exponent"
    else if exp = 0 then IntInf.fromInt 1
    else
      let
        val half = intPow base (exp div 2)
        val sq = check (IntInf.* (half, half))
      in
        if exp mod 2 = 1 then check (IntInf.* (sq, base)) else sq
      end

  fun quot (a, b) =
    if b = zero then raise EvalError "division by zero"
    else check (IntInf.quot (a, b))

  fun builtin name args =
    case (name, args) of
        ("max", [a, b]) => IntInf.max (a, b)
      | ("min", [a, b]) => IntInf.min (a, b)
      | ("abs", [a]) => check (IntInf.abs a)
      | _ => raise EvalError ("unknown function or wrong arity: " ^ name)

  fun evalWith env a =
    let
      fun ev a =
        case a of
            Num n => check (IntInf.fromInt n)
          | Var x => check (IntInf.fromInt (env x))
          | Neg e => check (IntInf.~ (ev e))
          | Bin (Add, l, r) => check (IntInf.+ (ev l, ev r))
          | Bin (Sub, l, r) => check (IntInf.- (ev l, ev r))
          | Bin (Mul, l, r) => check (IntInf.* (ev l, ev r))
          | Bin (Div, l, r) => quot (ev l, ev r)
          | Bin (Pow, l, r) =>
              let val b = ev l in intPow b (IntInf.toInt (ev r)) end
          | Ternary (c, t, f) => if ev c <> zero then ev t else ev f
          | Call (name, callArgs) => builtin name (List.map ev callArgs)
    in
      IntInf.toInt (ev a)
    end

  fun eval a = evalWith (fn x => raise EvalError ("unbound variable: " ^ x)) a

  fun evalString s = eval (parseString s)
end
