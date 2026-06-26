signature QUERYPARSE =
sig
  datatype ast =
      Term   of string                 (* a bare word *)
    | Phrase of string                 (* a "quoted phrase" *)
    | Field  of string * ast           (* field:value, e.g. title:foo *)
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

  (* Lexer: turns a query string into a token list (terminated by TEOF).
     Recognizes the operator symbols (+ | ~) AND the keywords AND/OR/NOT
     (case-insensitive). A ':' becomes TCOLON for field queries. *)
  val tokenize : string -> token list

  (* Parser. Adjacent atoms with no operator are an implicit AND.
     parse raises Fail on malformed input (e.g. unbalanced parens, dangling op).
     parseOpt returns NONE instead of raising. parseResult returns Ok/Err. *)
  val parse       : string -> ast
  val parseOpt    : string -> ast option
  datatype 'a result = Ok of 'a | Err of string
  val parseResult : string -> ast result

  (* Render an AST back to a canonical query string (round-trips through parse). *)
  val toString : ast -> string

  (* Evaluate an AST against a predicate `matches term` (Phrase/Field also pass
     through to the predicate via their textual form). *)
  val eval : (string -> bool) -> ast -> bool

  (* All Term/Phrase leaf strings in left-to-right order. *)
  val terms : ast -> string list

  (* Push negations inward (De Morgan) and drop double negation. *)
  val simplify : ast -> ast
end
