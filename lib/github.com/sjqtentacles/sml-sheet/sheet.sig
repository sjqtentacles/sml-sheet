(* sheet.sig

   A small, pure spreadsheet engine in Standard ML.

   Everything is dependency-free and deterministic: no FFI, threads, clock,
   or randomness. The same inputs always produce the same outputs under both
   MLton and Poly/ML. Numbers are IEEE doubles printed to 15 significant
   digits, so rendered output is byte-identical across compilers.

   The library has four layers:

     - `Addr`    A1-style cell addressing: column letters <-> 0-based index,
                 address and range parsing/formatting, range enumeration.
     - `value`   the value a cell can hold: number, string, boolean, empty,
                 or an error (e.g. "#DIV/0!", "#CYCLE!").
     - `expr` / `parse` / `eval`
                 a recursive-descent formula parser and a pure evaluator that
                 resolves cell references through a caller-supplied environment.
     - `sheet`   the engine: set numbers/strings/booleans/formulas at named
                 addresses, recalculate in dependency (topological) order with
                 cycle detection, read computed values, and render a region. *)

signature SHEET =
sig
  (* ---- A1-style addressing ---- *)
  structure Addr :
  sig
    type addr  = { col : int, row : int }   (* both 0-based *)
    type range = { lo : addr, hi : addr }    (* inclusive corners *)

    val colToLetters : int -> string          (* 0 -> "A", 26 -> "AA"  *)
    val lettersToCol : string -> int          (* "A" -> 0, "AA" -> 26; Subscript
                                                 if malformed or out of range *)

    (* "A1" -> SOME {col=0,row=0}; NONE if malformed or the row or column is
       outside the fixed 32-bit `int` range (total on both MLton and Poly/ML). *)
    val parseAddr  : string -> addr option
    val formatAddr : addr -> string            (* {col=0,row=0} -> "A1" *)

    val parseRange  : string -> range option   (* "A1:B3" *)
    val formatRange : range -> string

    (* cells of a range in row-major order (row by row, left to right) *)
    val cellsInRange : range -> addr list
  end

  (* ---- cell values ---- *)
  datatype value =
      Num of real
    | Str of string
    | Bool of bool
    | Empty
    | Error of string          (* e.g. "#DIV/0!", "#REF!", "#CYCLE!" *)

  (* general-format rendering: integral reals show without a decimal point,
     others to 15 significant digits, with an exponent ("4E-12") for magnitudes
     below 1e-9 or from 1e15 up; non-finite reals show as "#NUM!". Booleans as TRUE/FALSE, Empty as "", errors verbatim. *)
  val showValue : value -> string

  (* ---- formula AST ---- *)
  datatype expr =
      ENum    of real
    | EStr    of string
    | EBool   of bool
    | ERef    of Addr.addr
    | ERange  of Addr.range
    | EUnary  of string * expr            (* "-" or "+" *)
    | EBinary of string * expr * expr     (* + - * / ^ & = <> < <= > >= *)
    | ECall   of string * expr list       (* SUM, IF, ABS, ... *)

  (* parse a formula, with or without a leading '='. NONE on syntax error. *)
  val parse : string -> expr option

  (* evaluate an expression, resolving references through `env`. Pure. *)
  val eval : (Addr.addr -> value) -> expr -> value

  (* ---- engine ---- *)
  type sheet

  val empty : sheet

  (* set operations take an A1 address string; they raise Subscript on a
     malformed address (a true precondition violation). Each returns a fully
     recalculated sheet. *)
  val setNumber  : sheet -> string -> real -> sheet
  val setString  : sheet -> string -> string -> sheet
  val setBool    : sheet -> string -> bool -> sheet
  val setFormula : sheet -> string -> string -> sheet
  val clear      : sheet -> string -> sheet

  (* read a computed value; a malformed address yields Error "#REF!". *)
  val get    : sheet -> string -> value
  val getStr : sheet -> string -> string      (* = showValue o get *)

  (* force a full dependency-ordered recalculation. *)
  val recalc : sheet -> sheet

  (* render a region ("A1:C3" or a single "A1") as an aligned text grid. *)
  val dump : sheet -> string -> string
end
