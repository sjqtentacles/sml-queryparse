# sml-queryparse

[![CI](https://github.com/sjqtentacles/sml-queryparse/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-queryparse/actions/workflows/ci.yml)

Full-text search query parser for Standard ML. Tokenizes and parses Boolean
search expressions into an AST with a recursive-descent parser, then lets you
render (`toString`), evaluate (`eval`), collect leaves (`terms`), and normalize
(`simplify`/De Morgan) the result.

## Supported syntax

| Input | AST |
|---|---|
| `foo` | `Term "foo"` |
| `a + b` or `a AND b` or `a b` | `And (Term "a", Term "b")` |
| `a \| b` or `a OR b` | `Or (Term "a", Term "b")` |
| `~x` or `NOT x` | `Not (Term "x")` |
| `(a + b) \| c` | `Or (And (...), Term "c")` |
| `"hello world"` | `Phrase "hello world"` |
| `title:foo` | `Field ("title", Term "foo")` |
| `k:(a \| b)` | `Field ("k", Or (...))` |

- Adjacent atoms with no operator are an **implicit AND** (`a b` == `a AND b`,
  `a NOT b` == `a AND NOT b`).
- A word is any run of characters other than whitespace and `+ | ~ ( ) : "`,
  so `user@example.com` and `it's` are single terms.
- Keywords `AND`/`OR`/`NOT` are **case-insensitive** and equivalent to `+`/`|`/`~`.
- Operator precedence (high to low): `NOT` > `AND` > `OR`. Parentheses override.

## API

```sml
datatype ast =
    Term   of string
  | Phrase of string
  | Field  of string * ast
  | And    of ast * ast
  | Or     of ast * ast
  | Not    of ast

exception ParseError of string

val tokenize    : string -> token list
val parse       : string -> ast              (* raises ParseError on malformed input *)
val parseOpt    : string -> ast option       (* NONE on malformed input *)
datatype 'a result = Ok of 'a | Err of string
val parseResult : string -> ast result

val toString : ast -> string                 (* canonical, round-trips *)
val eval     : (string -> bool) -> ast -> bool
val terms    : ast -> string list
val simplify : ast -> ast                    (* push NOT inward, drop NOT NOT *)
```

## Examples

```sml
val q = QueryParse.parse "cat + (dog | bird)"
(* And (Term "cat", Or (Term "dog", Term "bird")) *)

(* canonical rendering (round-trips through parse) *)
val s = QueryParse.toString q              (* "cat AND (dog OR bird)" *)

(* run the query against a membership predicate *)
val present = fn t => List.exists (fn x => x = t) ["cat", "dog"]
val hit = QueryParse.eval present q        (* true *)

(* De Morgan normalization *)
val n = QueryParse.simplify (QueryParse.parse "~(a + b)")
(* Or (Not (Term "a"), Not (Term "b")) *)

(* robust parsing *)
val ok  = QueryParse.parseOpt "a + b"      (* SOME _ *)
val bad = QueryParse.parseOpt "(a + b"     (* NONE  *)
```

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
tokenizes and parses a compound query, renders and evaluates its AST, parses
a field query, applies De Morgan simplification, and exercises the robust
`parseOpt`/`parseResult` entry points on malformed input (output is
byte-identical under MLton and Poly/ML):

```
Tokenizing: cat + (dog | bird)
  TERM(cat) AND ( TERM(dog) OR TERM(bird) ) <eof>

Parsing: cat + (dog | bird)
  toString -> cat AND (dog OR bird)
  terms    -> [cat,dog,bird]
  eval against {cat,dog} -> true

Field query: title:foo
  toString -> title:foo

De Morgan simplify of: ~(a + b)
  -> NOT a OR NOT b

Robust parsing:
  parseOpt "a + b"   -> SOME (a AND b)
  parseOpt "(a + b"  -> NONE
  parseResult "(a + b" -> Err "expected ')'"
```

## Notes and limitations

- `eval` evaluates `Phrase` and `Field` by passing their textual value to the
  predicate (it does not implement positional phrase matching or per-field
  indexes — that is the caller's job).
- `simplify` only applies De Morgan / double-negation. It does not perform
  distribution, absorption, or constant folding.
- No proximity operators (`NEAR`, `WITHIN`, `ADJ`).
- Malformed input (unbalanced parens, dangling operators, trailing tokens)
  raises `ParseError` from `parse`; use `parseOpt`/`parseResult` to handle it
  gracefully.

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-queryparse
smlpkg sync
```

Reference from your `.mlb`:

```
lib/github.com/sjqtentacles/sml-queryparse/queryparse.mlb
```

## Building and testing

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make clean
```

## Project layout

```
sml.pkg
Makefile
lib/github.com/sjqtentacles/sml-queryparse/
  queryparse.sig     QUERYPARSE signature
  queryparse.sml     tokenizer + recursive-descent parser + toString/eval/simplify
  queryparse.mlb
test/
  test.sml           precedence, implicit AND, phrases, fields, round-trip, eval, De Morgan
```

## License

MIT. See [LICENSE](LICENSE).
