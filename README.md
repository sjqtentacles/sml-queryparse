# sml-queryparse

[![CI](https://github.com/sjqtentacles/sml-queryparse/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-queryparse/actions/workflows/ci.yml)

Full-text search query parser for Standard ML. Tokenizes and parses Boolean
search expressions into an abstract syntax tree (AST) using a recursive-descent
parser.

## Supported syntax

| Input | AST |
|---|---|
| `foo` | `Term "foo"` |
| `a + b` or `a AND b` | `And (Term "a", Term "b")` |
| `a \| b` or `a OR b` | `Or (Term "a", Term "b")` |
| `~x` or `NOT x` | `Not (Term "x")` |
| `(a + b) \| c` | `Or (And (...), Term "c")` |
| `"hello world"` | `Term "hello world"` (phrase) |
| `title:foo` | `Term "title:foo"` (field-qualified) |

Operator precedence (high to low): `NOT` > `AND`/`+` > `OR`/`|`.

## API sketch

```sml
(* Parse a query string into an AST *)
val ast = QueryParse.parse "cat + (dog | bird)"
(* And (Term "cat", Or (Term "dog", Term "bird")) *)

(* Pattern match on the result *)
fun describeAst (QueryParse.Term w)      = "word: " ^ w
  | describeAst (QueryParse.And (a, b))  = "both: " ^ describeAst a ^ ", " ^ describeAst b
  | describeAst (QueryParse.Or  (a, b))  = "either: " ^ describeAst a ^ ", " ^ describeAst b
  | describeAst (QueryParse.Not a)       = "not: " ^ describeAst a
```

## AST type

```sml
datatype ast
  = Term of string
  | And  of ast * ast
  | Or   of ast * ast
  | Not  of ast
```

## Known limitations

- **No field-query semantics**: `title:foo` parses as `Term "title:foo"` — the
  caller must split on `:` to extract field and value.
- **No proximity operators**: `NEAR`, `WITHIN`, `ADJ` are not supported.
- **Unbalanced parentheses**: malformed input produces a best-effort partial
  parse rather than raising an exception.
- **Case sensitivity**: terms are case-preserved; `AND`/`OR`/`NOT` are the only
  recognised uppercase keywords.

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
  queryparse.sml     tokenizer + recursive-descent parser
  queryparse.mlb
test/
  test.sml           AST equality tests for all operators
```

## License

MIT. See [LICENSE](LICENSE).
