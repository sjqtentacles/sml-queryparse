(* demo.sml - tokenizing, parsing, rendering, evaluating, and simplifying
   Boolean full-text search queries. Deterministic: identical output on
   every run and both compilers. *)

structure Q = QueryParse

fun tokToString Q.TAND = "AND"
  | tokToString Q.TOR = "OR"
  | tokToString Q.TNOT = "NOT"
  | tokToString Q.TCOLON = ":"
  | tokToString Q.TLPAREN = "("
  | tokToString Q.TRPAREN = ")"
  | tokToString Q.TEOF = "<eof>"
  | tokToString (Q.TTERM s) = "TERM(" ^ s ^ ")"
  | tokToString (Q.TPHRASE s) = "PHRASE(" ^ s ^ ")"

val q1 = "cat + (dog | bird)"
val () = print ("Tokenizing: " ^ q1 ^ "\n")
val () = print ("  " ^ String.concatWith " " (List.map tokToString (Q.tokenize q1)) ^ "\n")

val ast1 = Q.parse q1
val () = print ("\nParsing: " ^ q1 ^ "\n")
val () = print ("  toString -> " ^ Q.toString ast1 ^ "\n")
val () = print ("  terms    -> [" ^ String.concatWith "," (Q.terms ast1) ^ "]\n")

val present = fn t => List.exists (fn x => x = t) ["cat", "dog"]
val () = print ("  eval against {cat,dog} -> " ^ Bool.toString (Q.eval present ast1) ^ "\n")

val q2 = "title:foo"
val ast2 = Q.parse q2
val () = print ("\nField query: " ^ q2 ^ "\n")
val () = print ("  toString -> " ^ Q.toString ast2 ^ "\n")

val q3 = "~(a + b)"
val simplified = Q.simplify (Q.parse q3)
val () = print ("\nDe Morgan simplify of: " ^ q3 ^ "\n")
val () = print ("  -> " ^ Q.toString simplified ^ "\n")

val () = print "\nRobust parsing:\n"
val () = print ("  parseOpt \"a + b\"   -> "
                ^ (case Q.parseOpt "a + b" of
                     SOME a => "SOME (" ^ Q.toString a ^ ")"
                   | NONE => "NONE")
                ^ "\n")
val () = print ("  parseOpt \"(a + b\"  -> "
                ^ (case Q.parseOpt "(a + b" of
                     SOME a => "SOME (" ^ Q.toString a ^ ")"
                   | NONE => "NONE")
                ^ "\n")
val () = print ("  parseResult \"(a + b\" -> "
                ^ (case Q.parseResult "(a + b" of
                     Q.Ok _ => "Ok"
                   | Q.Err msg => "Err \"" ^ msg ^ "\"")
                ^ "\n")
