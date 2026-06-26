structure Tests = struct open Harness structure Q = QueryParse

fun run () = let
  (* ---- basic AST cases (operator spellings) ---- *)
  val () = section "operator-symbol AST cases"
  val () = checkEq "term" (Q.Term "foo", Q.parse "foo")
  val () = checkEq "and +" (Q.And (Q.Term "a", Q.Term "b"), Q.parse "a + b")
  val () = checkEq "or |" (Q.Or (Q.Term "a", Q.Term "b"), Q.parse "a | b")
  val () = checkEq "not ~" (Q.Not (Q.Term "x"), Q.parse "~x")

  (* ---- keyword spellings equal operator spellings ---- *)
  val () = section "keyword == operator equivalence"
  val () = checkEq "AND == +" (Q.parse "a + b", Q.parse "a AND b")
  val () = checkEq "OR == |"  (Q.parse "a | b", Q.parse "a OR b")
  val () = checkEq "NOT == ~" (Q.parse "~x",    Q.parse "NOT x")
  val () = checkEq "case-insensitive" (Q.parse "a AND b", Q.parse "a and b")

  (* ---- implicit AND ---- *)
  val () = section "implicit AND"
  val () = checkEq "two adjacent terms" (Q.And (Q.Term "a", Q.Term "b"), Q.parse "a b")
  val () = checkEq "three adjacent (left assoc)"
             (Q.And (Q.And (Q.Term "a", Q.Term "b"), Q.Term "c"), Q.parse "a b c")

  (* ---- precedence: AND binds tighter than OR ---- *)
  val () = section "precedence"
  val () = checkEq "a OR b AND c == a OR (b AND c)"
             (Q.Or (Q.Term "a", Q.And (Q.Term "b", Q.Term "c")),
              Q.parse "a | b + c")
  val () = checkEq "parens override"
             (Q.And (Q.Or (Q.Term "a", Q.Term "b"), Q.Term "c"),
              Q.parse "(a | b) + c")

  (* ---- phrases ---- *)
  val () = section "phrases"
  val () = checkEq "quoted phrase" (Q.Phrase "hello world", Q.parse "\"hello world\"")
  val () = checkEq "phrase in AND"
             (Q.And (Q.Term "a", Q.Phrase "b c"), Q.parse "a \"b c\"")

  (* ---- field queries ---- *)
  val () = section "field queries"
  val () = checkEq "field:term" (Q.Field ("title", Q.Term "foo"), Q.parse "title:foo")
  val () = checkEq "field:phrase"
             (Q.Field ("title", Q.Phrase "two words"), Q.parse "title:\"two words\"")
  val () = checkEq "field with paren value"
             (Q.Field ("k", Q.Or (Q.Term "a", Q.Term "b")), Q.parse "k:(a | b)")

  (* ---- toString round-trip ---- *)
  val () = section "toString / round-trip"
  val () = checkString "and toString" ("a AND b", Q.toString (Q.parse "a + b"))
  val () = checkString "or toString" ("a OR b", Q.toString (Q.parse "a | b"))
  val () = checkString "not toString" ("NOT x", Q.toString (Q.parse "~x"))
  val () = checkString "precedence parens"
             ("(a OR b) AND c", Q.toString (Q.parse "(a | b) + c"))
  fun roundtrips s = Q.parse s = Q.parse (Q.toString (Q.parse s))
  val () = check "roundtrip 1" (roundtrips "a | b + ~c")
  val () = check "roundtrip 2" (roundtrips "title:foo (bar | baz)")
  val () = check "roundtrip phrase" (roundtrips "\"new york\" + state")

  (* ---- eval ---- *)
  val () = section "eval"
  val present = fn t => List.exists (fn x => x = t) ["cat", "dog"]
  val () = checkBool "cat AND dog" (true, Q.eval present (Q.parse "cat + dog"))
  val () = checkBool "cat AND fish" (false, Q.eval present (Q.parse "cat + fish"))
  val () = checkBool "cat OR fish" (true, Q.eval present (Q.parse "cat | fish"))
  val () = checkBool "NOT fish" (true, Q.eval present (Q.parse "~fish"))
  val () = checkBool "NOT cat" (false, Q.eval present (Q.parse "~cat"))

  (* ---- terms ---- *)
  val () = section "terms"
  val () = checkStringList "leaf order"
             (["a","b","c"], Q.terms (Q.parse "a + (b | ~c)"))

  (* ---- simplify (De Morgan) ---- *)
  val () = section "simplify / De Morgan"
  val () = checkEq "NOT(a AND b) -> NOTa OR NOTb"
             (Q.Or (Q.Not (Q.Term "a"), Q.Not (Q.Term "b")),
              Q.simplify (Q.parse "~(a + b)"))
  val () = checkEq "NOT(a OR b) -> NOTa AND NOTb"
             (Q.And (Q.Not (Q.Term "a"), Q.Not (Q.Term "b")),
              Q.simplify (Q.parse "~(a | b)"))
  val () = checkEq "double negation" (Q.Term "x", Q.simplify (Q.parse "~~x"))
  (* simplify preserves eval semantics *)
  val () = checkBool "simplify preserves eval"
             (Q.eval present (Q.parse "~(cat + fish)"),
              Q.eval present (Q.simplify (Q.parse "~(cat + fish)")))

  (* ---- malformed input ---- *)
  val () = section "malformed input"
  val () = checkBool "unbalanced paren -> NONE"
             (true, case Q.parseOpt "(a + b" of NONE => true | _ => false)
  val () = checkBool "dangling AND -> NONE"
             (true, case Q.parseOpt "a +" of NONE => true | _ => false)
  val () = checkBool "valid -> SOME"
             (true, case Q.parseOpt "a + b" of SOME _ => true | _ => false)
  val () = checkBool "parseResult Err"
             (true, case Q.parseResult ")" of Q.Err _ => true | _ => false)
  val () = checkBool "parseResult Ok"
             (true, case Q.parseResult "a" of Q.Ok _ => true | _ => false)
  val () = checkRaises "parse raises on malformed" (fn () => Q.parse "(a")

in Harness.run () end end
