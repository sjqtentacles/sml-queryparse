structure Tests = struct open Harness structure Q = QueryParse
fun run () = let
  val () = section "AST cases"
  val () = checkEq "term" (Q.Term "foo", Q.parse "foo")
  val () = checkEq "and" (Q.And (Q.Term "a", Q.Term "b"), Q.parse "a + b")
  val () = checkEq "or" (Q.Or (Q.Term "a", Q.Term "b"), Q.parse "a | b")
  val () = checkEq "not" (Q.Not (Q.Term "x"), Q.parse "~x")
in Harness.run () end end
