# sml-sheet

[![CI](https://github.com/sjqtentacles/sml-sheet/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-sheet/actions/workflows/ci.yml)

A small, pure **spreadsheet engine** in Standard ML: A1-style addressing, a
recursive-descent formula parser with correct operator precedence, a library of
spreadsheet functions, and dependency-ordered recalculation with cycle
detection.

No dependencies, no FFI, no threads, no clock, no randomness: the same inputs
always produce the same outputs under **MLton** and **Poly/ML**. Numbers are
IEEE doubles printed to 15 significant digits (with an exponent below 1e-9 and
from 1e15 up), so rendered output is byte-identical across compilers. The formula parser is hand-written (no
parser-combinator/parsec dependency) and the topological recalc uses a
dependency-free Kahn-style ordering.

- **`Sheet.Addr`** — A1 addressing: bijective base-26 column letters
  (`0↔A`, `26↔AA`, `701↔ZZ`, `702↔AAA`), address/range parse + format, range
  enumeration in row-major order. A row or column number outside the fixed 32-bit `int`
  range parses to `NONE` (never raising `Overflow`), so `parseAddr` behaves
  identically under MLton (32-bit `int`) and Poly/ML (63-bit `int`).
- **`Sheet.value`** — the value a cell holds: `Num`, `Str`, `Bool`, `Empty`, or
  `Error` (`#DIV/0!`, `#REF!`, `#CYCLE!`, `#NAME?`, `#VALUE!`, `#NUM!`).
- **`Sheet.parse` / `Sheet.eval`** — parse a formula to an AST and evaluate it
  against a caller-supplied reference environment (pure).
- **`Sheet.empty` / `setNumber` / `setString` / `setBool` / `setFormula` /
  `get` / `recalc` / `dump`** — the engine; every mutation recalculates in
  dependency order, marking cells in a reference cycle `#CYCLE!`.

## Formula language

Literals (numbers, `"strings"`, `TRUE`/`FALSE`), cell references (`A1`), ranges
(`A1:B3`), parentheses, unary `-`/`+`, and these operators, lowest precedence
first:

| Precedence | Operators            | Associativity |
|-----------:|----------------------|---------------|
| 1 (lowest) | `=` `<>` `<` `<=` `>` `>=` | left      |
| 2          | `&` (string concat)  | left          |
| 3          | `+` `-`              | left          |
| 4          | `*` `/`              | left          |
| 5          | unary `-` `+`        | —             |
| 6 (highest)| `^` (power)          | **right**     |

`^` is **right-associative**, so `2^3^2 = 2^(3^2) = 512`. Unary minus binds
looser than `^`, so `-2^2 = -(2^2) = -4`.

Number literals take an optional exponent (`1.5E-3`). Comparisons treat numbers
that agree to 15 significant digits as equal, an empty cell as `""` next to
text, and text sorts after numbers and before booleans. A result that is infinite or
not a number is `#NUM!`. `ROUND` rounds halves away from zero.

Functions: `SUM`, `AVERAGE`/`AVG`, `MIN`, `MAX`, `COUNT`, `IF`, `ABS`, `ROUND`,
`AND`, `OR`, `NOT`, `SQRT`, `MOD`, `CONCAT`. Aggregations (`SUM`, `AVERAGE`,
`MIN`, `MAX`, `COUNT`) flatten range arguments and operate on the numeric values
they contain (text and blanks are ignored); any error in scope propagates.

## API

```sml
structure Sheet : sig
  structure Addr : sig
    type addr  = { col : int, row : int }   (* both 0-based *)
    type range = { lo : addr, hi : addr }
    val colToLetters : int -> string         (* 0 -> "A", 26 -> "AA" *)
    val lettersToCol : string -> int
    val parseAddr    : string -> addr option
    val formatAddr   : addr -> string
    val parseRange   : string -> range option
    val formatRange  : range -> string
    val cellsInRange : range -> addr list    (* row-major *)
  end

  datatype value = Num of real | Str of string | Bool of bool
                 | Empty | Error of string
  val showValue : value -> string

  datatype expr = ENum of real | EStr of string | EBool of bool
                | ERef of Addr.addr | ERange of Addr.range
                | EUnary of string * expr | EBinary of string * expr * expr
                | ECall of string * expr list
  val parse : string -> expr option
  val eval  : (Addr.addr -> value) -> expr -> value

  type sheet
  val empty      : sheet
  val setNumber  : sheet -> string -> real -> sheet
  val setString  : sheet -> string -> string -> sheet
  val setBool    : sheet -> string -> bool -> sheet
  val setFormula : sheet -> string -> string -> sheet
  val clear      : sheet -> string -> sheet
  val get        : sheet -> string -> value
  val getStr     : sheet -> string -> string
  val recalc     : sheet -> sheet
  val dump       : sheet -> string -> string
end
```

## Example

```sml
val s = Sheet.setNumber Sheet.empty "B1" 800.0
val s = Sheet.setFormula s "B4" "=SUM(B1:B3)"
val s = Sheet.setFormula s "B5" "=IF(B4>1000,\"over budget\",\"ok\")"

val "7"   = Sheet.showValue (Sheet.eval (fn _ => Sheet.Empty) (valOf (Sheet.parse "=1+2*3")))
val "512" = Sheet.showValue (Sheet.eval (fn _ => Sheet.Empty) (valOf (Sheet.parse "=2^3^2")))
```

Running [`examples/demo.sml`](examples/demo.sml) with `make example` prints:

```
Budget sheet:
  | A       | B
1 | Rent    | 800
2 | Food    | 100
3 | Transit | 80
4 | Total   | 980
5 | Status  | ok

Total B4         = 980
Status B5        = ok

After Food 100 -> 400:
Total B4         = 980 -> 1280
Status B5        = ok -> over budget

Recalculated grid:
  | A       | B
1 | Rent    | 800
2 | Food    | 400
3 | Transit | 80
4 | Total   | 1280
5 | Status  | over budget

Formula evaluations:
  =1+2*3 = 7
  =2^3^2 = 512
  =AVERAGE(2,4,6) = 4
  =IF(5>3,"y","n") = y
  =10/0 = #DIV/0!
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-sheet
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-sheet/sheet.mlb` from your own `.mlb`
(MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                     smlpkg manifest
Makefile                                    MLton + Poly/ML targets
.github/workflows/ci.yml                    CI: MLton + Poly/ML
lib/github.com/sjqtentacles/sml-sheet/
  sheet.sig    SHEET signature
  sheet.sml    Addr + value + parser + evaluator + engine
  sources.mlb  ordered source list
  sheet.mlb    public basis
examples/
  demo.sml     budget-sheet walkthrough
test/
  harness.sml  shared assertion harness
  test.sml     addressing, precedence, functions, recalc, cycles (175 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

175 deterministic checks: bijective column/letter round trips over `0..1000`,
address/range parse + format (including out-of-range rows that parse to `NONE`
rather than raising `Overflow`), operator precedence (`1+2*3=7`, `2^3^2=512`,
`-2^2=-4`), comparisons and string concat, every built-in function, range
aggregations on a live sheet, a recalculation chain (`A1→B1→C1`) with downstream
propagation, cycle detection (`A1=B1, B1=A1 ⇒ #CYCLE!` plus self-reference and
error inheritance), `#DIV/0!`/`#REF!`/`#NAME?`, and exact region rendering. Run
`make all-tests` to verify identical output under both compilers.

## License

MIT. See [LICENSE](LICENSE).
