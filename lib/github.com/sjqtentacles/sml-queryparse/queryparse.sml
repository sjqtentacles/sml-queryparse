structure QueryParse :> QUERYPARSE =
struct
  datatype ast =
      Term   of string
    | Phrase of string
    | Field  of string * ast
    | And    of ast * ast
    | Or     of ast * ast
    | Not    of ast

  datatype token =
      TTERM of string
    | TPHRASE of string
    | TAND | TOR | TNOT
    | TCOLON
    | TLPAREN | TRPAREN
    | TEOF

  datatype 'a result = Ok of 'a | Err of string

  exception ParseError of string

  (* ---- lexer ---- *)

  (* Anything without a meaning of its own belongs to a word, so the lexer
     always consumes at least one character. *)
  val isSpecial = Char.contains "+|~():\""
  fun isWordChar c = not (Char.isSpace c orelse isSpecial c)

  fun tokenize s =
    let
      val chars = String.explode s

      fun readWord ([], acc) = (String.implode (List.rev acc), [])
        | readWord (c :: cs, acc) =
            if isWordChar c then readWord (cs, c :: acc)
            else (String.implode (List.rev acc), c :: cs)

      fun readPhrase ([], acc) = (String.implode (List.rev acc), [])
        | readPhrase (#"\"" :: cs, acc) = (String.implode (List.rev acc), cs)
        | readPhrase (c :: cs, acc) = readPhrase (cs, c :: acc)

      (* map a bare word to a keyword token or a term token *)
      fun classify w =
        case String.map Char.toLower w of
            "and" => TAND
          | "or"  => TOR
          | "not" => TNOT
          | _     => TTERM w

      fun toks [] = [TEOF]
        | toks (c :: cs) =
            if Char.isSpace c then toks cs
            else case c of
                #"+" => TAND :: toks cs
              | #"|" => TOR  :: toks cs
              | #"~" => TNOT :: toks cs
              | #"(" => TLPAREN :: toks cs
              | #")" => TRPAREN :: toks cs
              | #":" => TCOLON :: toks cs
              | #"\"" =>
                  let val (w, rest) = readPhrase (cs, [])
                  in TPHRASE w :: toks rest end
              | _ =>
                  let val (w, rest) = readWord (c :: cs, [])
                  in classify w :: toks rest end
    in
      toks chars
    end

  (* ---- parser ----
       expr    ::= orExpr
       orExpr  ::= andExpr (OR andExpr)*
       andExpr ::= unary (AND? unary)*        (* AND optional => implicit AND *)
       unary   ::= NOT unary | atom
       atom    ::= '(' expr ')' | field | TPHRASE | TTERM
       field   ::= TTERM ':' atom
  *)

  fun isAtomStart toks =
    case toks of
        TTERM _ :: _ => true
      | TPHRASE _ :: _ => true
      | TLPAREN :: _ => true
      | TNOT :: _ => true
      | _ => false

  fun parseExpr toks = parseOr toks

  and parseOr toks =
        let val (left, rest) = parseAnd toks
        in parseOrRest (left, rest) end

  and parseOrRest (left, TOR :: rest) =
        let val (right, rest') = parseAnd rest
        in parseOrRest (Or (left, right), rest') end
    | parseOrRest (left, rest) = (left, rest)

  and parseAnd toks =
        let val (left, rest) = parseUnary toks
        in parseAndRest (left, rest) end

  (* explicit AND, or implicit AND when the next token starts an operand *)
  and parseAndRest (left, TAND :: rest) =
        let val (right, rest') = parseUnary rest
        in parseAndRest (And (left, right), rest') end
    | parseAndRest (left, rest) =
        if isAtomStart rest then
          let val (right, rest') = parseUnary rest
          in parseAndRest (And (left, right), rest') end
        else (left, rest)

  and parseUnary (TNOT :: rest) =
        let val (a, rest') = parseUnary rest
        in (Not a, rest') end
    | parseUnary toks = parseAtom toks

  and parseAtom (TLPAREN :: rest) =
        let
          val (a, rest') = parseExpr rest
        in
          case rest' of
              TRPAREN :: r => (a, r)
            | _ => raise ParseError "expected ')'"
        end
    | parseAtom (TTERM w :: TCOLON :: rest) =
        let val (a, rest') = parseAtom rest
        in (Field (w, a), rest') end
    | parseAtom (TTERM w :: rest) = (Term w, rest)
    | parseAtom (TPHRASE w :: rest) = (Phrase w, rest)
    | parseAtom (TAND :: _) = raise ParseError "unexpected AND"
    | parseAtom (TOR :: _) = raise ParseError "unexpected OR"
    | parseAtom (TNOT :: _) = raise ParseError "unexpected NOT"
    | parseAtom (TCOLON :: _) = raise ParseError "unexpected ':'"
    | parseAtom (TRPAREN :: _) = raise ParseError "unexpected ')'"
    | parseAtom (TEOF :: _) = raise ParseError "unexpected end of input"
    | parseAtom [] = raise ParseError "unexpected end of input"

  fun parse s =
    let
      val tokens = tokenize s
      val (ast, rest) = parseExpr tokens
    in
      case rest of
          [TEOF] => ast
        | TEOF :: _ => ast
        | _ => raise ParseError "trailing tokens"
    end

  fun parseOpt s = SOME (parse s) handle ParseError _ => NONE

  fun parseResult s = Ok (parse s) handle ParseError m => Err m

  (* ---- toString ---- *)
  (* Precedence: OR (loosest) < AND < unary/atom.  We parenthesize a child only
     when its precedence is looser than the context requires. The parser is
     left-associative, so a right operand with the same operator needs them, and
     so does a NOT under a field, whose value must be an atom. *)

  fun toString ast =
    let
      (* prec: Or=1, And=2, Not=3, atom=4 *)
      fun prec (Or _) = 1
        | prec (And _) = 2
        | prec (Not _) = 3
        | prec _ = 4
      fun atom (Term w) = w
        | atom (Phrase w) = "\"" ^ w ^ "\""
        | atom (Field (f, a)) = f ^ ":" ^ paren 4 a
        | atom (Not a) = "NOT " ^ paren 3 a
        | atom other = paren 3 other
      and paren ctx a =
            let val s = go a
            in if prec a < ctx then "(" ^ s ^ ")" else s end
      and go (Or (a, b)) = paren 1 a ^ " OR " ^ paren 2 b
        | go (And (a, b)) = paren 2 a ^ " AND " ^ paren 3 b
        | go other = atom other
    in
      go ast
    end

  (* ---- eval ---- *)

  fun eval matches ast =
    let
      fun go (Term w) = matches w
        | go (Phrase w) = matches w
        | go (Field (_, a)) = go a
        | go (And (a, b)) = go a andalso go b
        | go (Or (a, b)) = go a orelse go b
        | go (Not a) = not (go a)
    in
      go ast
    end

  (* ---- terms ---- *)

  fun terms ast =
    let
      fun go (Term w) = [w]
        | go (Phrase w) = [w]
        | go (Field (_, a)) = go a
        | go (And (a, b)) = go a @ go b
        | go (Or (a, b)) = go a @ go b
        | go (Not a) = go a
    in
      go ast
    end

  (* ---- simplify: push NOT inward (De Morgan), drop double negation ---- *)

  fun simplify ast =
    let
      fun pushNot (And (a, b)) = Or (pushNot a, pushNot b)
        | pushNot (Or (a, b)) = And (pushNot a, pushNot b)
        | pushNot (Not a) = simp a                     (* NOT NOT a = a *)
        | pushNot other = Not (simp other)
      and simp (And (a, b)) = And (simp a, simp b)
        | simp (Or (a, b)) = Or (simp a, simp b)
        | simp (Not a) = pushNot a
        | simp (Field (f, a)) = Field (f, simp a)
        | simp leaf = leaf
    in
      simp ast
    end
end
