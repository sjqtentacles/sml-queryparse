signature QUERYPARSE =
sig
  datatype ast = Term of string | And of ast * ast | Or of ast * ast | Not of ast
  val parse : string -> ast
end
