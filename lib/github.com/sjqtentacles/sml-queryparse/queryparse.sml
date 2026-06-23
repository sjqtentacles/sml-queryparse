structure QueryParse :> QUERYPARSE =
struct
  datatype ast = Term of string | And of ast * ast | Or of ast * ast | Not of ast

  datatype token = TTERM of string | TAND | TOR | TNOT | TLPAREN | TRPAREN | TEOF

  fun tokenize s =
    let
      val chars = String.explode s

      fun skipWs [] = []
        | skipWs (c :: cs) = if Char.isSpace c then skipWs cs else c :: cs

      (* Collect word chars: alphanumeric, underscore, colon, star, dash *)
      fun readWord ([], acc) = (String.implode (List.rev acc), [])
        | readWord (c :: cs, acc) =
            if Char.isAlphaNum c orelse c = #"_" orelse c = #":" orelse c = #"*" orelse c = #"-"
            then readWord (cs, c :: acc)
            else (String.implode (List.rev acc), c :: cs)

      (* Collect up to closing quote *)
      fun readPhrase ([], acc) = (String.implode (List.rev acc), [])
        | readPhrase (#"\"" :: cs, acc) = (String.implode (List.rev acc), cs)
        | readPhrase (c :: cs, acc) = readPhrase (cs, c :: acc)

      fun toks [] = [TEOF]
        | toks (c :: cs) =
            if Char.isSpace c then toks cs
            else case c of
              #"+" => TAND :: toks (skipWs cs)
            | #"|" => TOR  :: toks (skipWs cs)
            | #"~" => TNOT :: toks cs
            | #"(" => TLPAREN :: toks cs
            | #")" => TRPAREN :: toks cs
            | #"\"" =>
                let val (w, rest) = readPhrase (cs, [])
                in TTERM w :: toks (skipWs rest) end
            | _ =>
                let val (w, rest) = readWord (c :: cs, [])
                in TTERM w :: toks (skipWs rest) end
    in
      toks chars
    end

  (* Recursive-descent parser
       expr   ::= andExpr ('|' andExpr)*
       andExpr ::= atom    ('+' atom)*
       atom   ::= '~' atom | '(' expr ')' | TTERM
  *)

  fun parseExpr toks = parseOr toks

  and parseOr toks =
        let val (left, rest) = parseAnd toks
        in  parseOrRest (left, rest)
        end

  and parseOrRest (left, TOR :: rest) =
        let val (right, rest') = parseAnd rest
        in  parseOrRest (Or (left, right), rest')
        end
    | parseOrRest (left, rest) = (left, rest)

  and parseAnd toks =
        let val (left, rest) = parseAtom toks
        in  parseAndRest (left, rest)
        end

  and parseAndRest (left, TAND :: rest) =
        let val (right, rest') = parseAtom rest
        in  parseAndRest (And (left, right), rest')
        end
    | parseAndRest (left, rest) = (left, rest)

  and parseAtom (TNOT :: rest) =
        let val (a, rest') = parseAtom rest
        in  (Not a, rest')
        end
    | parseAtom (TLPAREN :: rest) =
        let val (a, rest') = parseExpr rest
            val rest'' = case rest' of TRPAREN :: r => r | r => r
        in  (a, rest'')
        end
    | parseAtom (TTERM w :: rest) = (Term w, rest)
    | parseAtom rest = (Term "", rest)

  fun parse s =
    let val tokens = tokenize s
        val (ast, _) = parseExpr tokens
    in  ast
    end
end
