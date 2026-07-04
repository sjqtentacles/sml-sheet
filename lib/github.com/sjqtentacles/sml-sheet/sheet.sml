(* sheet.sml - a pure spreadsheet engine.

   Pure and deterministic: no FFI, threads, clock or randomness. Cells live in
   an ordered association list keyed by (col,row); every mutation triggers a
   full recalculation in topological order with cycle detection, so reads are
   O(1) and results are reproducible across MLton and Poly/ML. *)

structure Sheet :> SHEET =
struct

  (* ----- real formatting (forced decimal, '-' not '~') ----- *)
  fun fmtReal n r =
    let val s = Real.fmt (StringCvt.FIX (SOME n)) r
    in if String.isPrefix "~" s then "-" ^ String.extract (s, 1, NONE) else s end

  fun largeStr (i : LargeInt.int) =
    let val s = LargeInt.toString i
    in if String.isPrefix "~" s then "-" ^ String.extract (s, 1, NONE) else s end

  (* trim trailing zeros (and a trailing dot) from a fixed-decimal string *)
  fun trimZeros s =
    if not (CharVector.exists (fn c => c = #".") s) then s
    else
      let
        fun dropTrailing cs =
          case cs of
              #"0" :: rest => dropTrailing rest
            | #"." :: rest => rest
            | _ => cs
        val rev = List.rev (String.explode s)
      in String.implode (List.rev (dropTrailing rev)) end

  (* render a real in "general" format: integral -> no decimals. *)
  fun showNum r =
    if not (Real.isFinite r) then "#NUM!"
    else if Real.== (r, Real.realRound r) andalso Real.abs r < 1e15 then
      largeStr (Real.toLargeInt IEEEReal.TO_NEAREST r)
    else trimZeros (fmtReal 10 r)

  (* ============================================================ *)
  (*  Addressing                                                  *)
  (* ============================================================ *)
  structure Addr =
  struct
    type addr  = { col : int, row : int }
    type range = { lo : addr, hi : addr }

    (* bijective base-26: 0->A .. 25->Z, 26->AA, 701->ZZ, 702->AAA *)
    fun colToLetters c =
      if c < 0 then raise Subscript
      else
        let
          fun go (n, acc) =
            let
              val r = n mod 26
              val ch = Char.chr (Char.ord #"A" + r)
              val q = n div 26
            in if q = 0 then String.str ch :: acc
               else go (q - 1, String.str ch :: acc)
            end
        in String.concat (go (c, [])) end

    fun isUpper ch = Char.ord ch >= Char.ord #"A" andalso Char.ord ch <= Char.ord #"Z"

    fun lettersToCol s =
      let
        val cs = String.explode s
        val () = if null cs orelse not (List.all isUpper cs) then raise Subscript else ()
        fun go ([], acc) = acc
          | go (ch :: rest, acc) =
              go (rest, acc * 26 + (Char.ord ch - Char.ord #"A" + 1))
      in go (cs, 0) - 1 end

    (* split "AB12" into its leading letters and trailing digits *)
    fun split s =
      let
        val cs = String.explode s
        fun grab (c :: rest, letters) =
              if isUpper c then grab (rest, c :: letters)
              else (List.rev letters, c :: rest)
          | grab ([], letters) = (List.rev letters, [])
        val (letters, digits) = grab (cs, [])
      in (letters, digits) end

    fun parseAddr s =
      let val (letters, digits) = split s
      in
        if null letters orelse null digits then NONE
        else if not (List.all Char.isDigit digits) then NONE
        else
          (* Parse via `IntInf` and bounds-check into the fixed 32-bit range.
             `Int.fromString` raises `Overflow` past 2^31 on MLton (32-bit int)
             but not on Poly/ML (63-bit int); routing through `IntInf` and
             rejecting out-of-range rows keeps `parseAddr` total and identical
             on both compilers. *)
          case IntInf.fromString (String.implode digits) of
              SOME r =>
                if r >= 1 andalso r <= 2147483647
                then SOME { col = lettersToCol (String.implode letters),
                            row = IntInf.toInt r - 1 }
                else NONE
            | NONE => NONE
      end handle _ => NONE

    fun formatAddr ({ col, row } : addr) =
      colToLetters col ^ Int.toString (row + 1)

    fun parseRange s =
      case String.fields (fn c => c = #":") s of
          [a, b] =>
            (case (parseAddr a, parseAddr b) of
                 (SOME lo, SOME hi) => SOME { lo = lo, hi = hi }
               | _ => NONE)
        | [a] => (case parseAddr a of
                      SOME x => SOME { lo = x, hi = x }
                    | NONE => NONE)
        | _ => NONE

    fun formatRange ({ lo, hi } : range) =
      formatAddr lo ^ ":" ^ formatAddr hi

    fun cellsInRange ({ lo, hi } : range) =
      let
        val c0 = Int.min (#col lo, #col hi)
        val c1 = Int.max (#col lo, #col hi)
        val r0 = Int.min (#row lo, #row hi)
        val r1 = Int.max (#row lo, #row hi)
        fun rows r =
          if r > r1 then []
          else
            let
              fun cols c = if c > c1 then [] else { col = c, row = r } :: cols (c + 1)
            in cols c0 @ rows (r + 1) end
      in rows r0 end
  end

  (* ============================================================ *)
  (*  Values                                                      *)
  (* ============================================================ *)
  datatype value =
      Num of real
    | Str of string
    | Bool of bool
    | Empty
    | Error of string

  fun showValue v =
    case v of
        Num r => showNum r
      | Str s => s
      | Bool b => if b then "TRUE" else "FALSE"
      | Empty => ""
      | Error e => e

  (* ============================================================ *)
  (*  Formula AST                                                 *)
  (* ============================================================ *)
  datatype expr =
      ENum    of real
    | EStr    of string
    | EBool   of bool
    | ERef    of Addr.addr
    | ERange  of Addr.range
    | EUnary  of string * expr
    | EBinary of string * expr * expr
    | ECall   of string * expr list

  (* ============================================================ *)
  (*  Lexer                                                       *)
  (* ============================================================ *)
  datatype tok =
      TNUM of real
    | TSTR of string
    | TIDENT of string
    | TOP of string
    | TLP | TRP | TCOMMA | TCOLON

  exception LexError
  exception ParseError

  fun isIdentStart c = Char.isAlpha c
  fun isIdentChar  c = Char.isAlphaNum c

  fun lex s =
    let
      fun go [] acc = List.rev acc
        | go (c :: cs) acc =
            if c = #" " orelse c = #"\t" orelse c = #"\n" orelse c = #"\r"
            then go cs acc
            else if c = #"(" then go cs (TLP :: acc)
            else if c = #")" then go cs (TRP :: acc)
            else if c = #"," then go cs (TCOMMA :: acc)
            else if c = #":" then go cs (TCOLON :: acc)
            else if c = #"\"" then lexStr cs [] acc
            else if Char.isDigit c orelse (c = #"." andalso hasDigit cs)
            then lexNum (c :: cs) acc
            else if isIdentStart c then lexIdent (c :: cs) acc
            else lexOp (c :: cs) acc
      and hasDigit (d :: _) = Char.isDigit d
        | hasDigit [] = false
      and lexStr [] _ _ = raise LexError       (* unterminated *)
        | lexStr (#"\"" :: #"\"" :: cs) buf acc = lexStr cs (#"\"" :: buf) acc
        | lexStr (#"\"" :: cs) buf acc = go cs (TSTR (String.implode (List.rev buf)) :: acc)
        | lexStr (c :: cs) buf acc = lexStr cs (c :: buf) acc
      and lexNum cs acc =
            let
              fun grab (c :: rest, buf) =
                    if Char.isDigit c orelse c = #"." then grab (rest, c :: buf)
                    else (List.rev buf, c :: rest)
                | grab ([], buf) = (List.rev buf, [])
              val (digs, rest) = grab (cs, [])
              val str = String.implode digs
            in case Real.fromString str of
                   SOME r => go rest (TNUM r :: acc)
                 | NONE => raise LexError
            end
      and lexIdent cs acc =
            let
              fun grab (c :: rest, buf) =
                    if isIdentChar c then grab (rest, c :: buf) else (List.rev buf, c :: rest)
                | grab ([], buf) = (List.rev buf, [])
              val (ds, rest) = grab (cs, [])
            in go rest (TIDENT (String.implode ds) :: acc) end
      and lexOp cs acc =
            case cs of
                #"<" :: #"=" :: rest => go rest (TOP "<=" :: acc)
              | #">" :: #"=" :: rest => go rest (TOP ">=" :: acc)
              | #"<" :: #">" :: rest => go rest (TOP "<>" :: acc)
              | #"=" :: rest => go rest (TOP "=" :: acc)
              | #"<" :: rest => go rest (TOP "<" :: acc)
              | #">" :: rest => go rest (TOP ">" :: acc)
              | #"+" :: rest => go rest (TOP "+" :: acc)
              | #"-" :: rest => go rest (TOP "-" :: acc)
              | #"*" :: rest => go rest (TOP "*" :: acc)
              | #"/" :: rest => go rest (TOP "/" :: acc)
              | #"^" :: rest => go rest (TOP "^" :: acc)
              | #"&" :: rest => go rest (TOP "&" :: acc)
              | _ => raise LexError
    in go (String.explode s) [] end

  (* ============================================================ *)
  (*  Recursive-descent parser                                    *)
  (*                                                              *)
  (*  precedence (low -> high):                                   *)
  (*    comparison  = <> < <= > >=   (left)                       *)
  (*    concat      &                (left)                       *)
  (*    additive    + -              (left)                       *)
  (*    multiply    * /              (left)                       *)
  (*    unary       -                                             *)
  (*    power       ^                (RIGHT associative)          *)
  (* ============================================================ *)

  fun upper s = String.map Char.toUpper s

  (* returns (expr, remaining-tokens) *)
  fun pCompare ts =
        let
          val (lhs, ts) = pConcat ts
          fun loop (lhs, TOP oper :: rest) =
                if oper = "=" orelse oper = "<>" orelse oper = "<"
                   orelse oper = "<=" orelse oper = ">" orelse oper = ">="
                then let val (rhs, rest') = pConcat rest
                     in loop (EBinary (oper, lhs, rhs), rest') end
                else (lhs, TOP oper :: rest)
            | loop (lhs, rest) = (lhs, rest)
        in loop (lhs, ts) end

  and pConcat ts =
        let
          val (lhs, ts) = pAdd ts
          fun loop (lhs, TOP "&" :: rest) =
                let val (rhs, rest') = pAdd rest
                in loop (EBinary ("&", lhs, rhs), rest') end
            | loop (lhs, rest) = (lhs, rest)
        in loop (lhs, ts) end

  and pAdd ts =
        let
          val (lhs, ts) = pMul ts
          fun loop (lhs, TOP oper :: rest) =
                if oper = "+" orelse oper = "-"
                then let val (rhs, rest') = pMul rest
                     in loop (EBinary (oper, lhs, rhs), rest') end
                else (lhs, TOP oper :: rest)
            | loop (lhs, rest) = (lhs, rest)
        in loop (lhs, ts) end

  and pMul ts =
        let
          val (lhs, ts) = pUnary ts
          fun loop (lhs, TOP oper :: rest) =
                if oper = "*" orelse oper = "/"
                then let val (rhs, rest') = pUnary rest
                     in loop (EBinary (oper, lhs, rhs), rest') end
                else (lhs, TOP oper :: rest)
            | loop (lhs, rest) = (lhs, rest)
        in loop (lhs, ts) end

  and pUnary ts =
        case ts of
            TOP "-" :: rest => let val (e, rest') = pUnary rest in (EUnary ("-", e), rest') end
          | TOP "+" :: rest => let val (e, rest') = pUnary rest in (EUnary ("+", e), rest') end
          | _ => pPow ts

  and pPow ts =
        let
          val (base, ts) = pAtom ts
        in
          case ts of
              TOP "^" :: rest =>
                let val (exp, rest') = pUnary rest    (* right-assoc: 2^3^2 = 2^(3^2) *)
                in (EBinary ("^", base, exp), rest') end
            | _ => (base, ts)
        end

  and pAtom ts =
        case ts of
            TNUM r :: rest => (ENum r, rest)
          | TSTR s :: rest => (EStr s, rest)
          | TLP :: rest =>
              let val (e, rest') = pCompare rest
              in case rest' of
                     TRP :: rest'' => (e, rest'')
                   | _ => raise ParseError
              end
          | TIDENT name :: TLP :: rest => pCall name rest
          | TIDENT name :: rest => pNameOrRef name rest
          | _ => raise ParseError

  and pCall name ts =
        (* ts is positioned just after '(' *)
        let
          fun args acc ts =
            case ts of
                TRP :: rest => (List.rev acc, rest)
              | _ =>
                  let val (e, ts') = pCompare ts
                  in case ts' of
                         TCOMMA :: rest => args (e :: acc) rest
                       | TRP :: rest => (List.rev (e :: acc), rest)
                       | _ => raise ParseError
                  end
          (* an empty arg list: NAME() *)
          val (es, rest) =
            case ts of TRP :: rest => ([], rest) | _ => args [] ts
        in (ECall (upper name, es), rest) end

  and pNameOrRef name ts =
        let val u = upper name
        in
          if u = "TRUE" then (EBool true, ts)
          else if u = "FALSE" then (EBool false, ts)
          else
            case Addr.parseAddr u of
                SOME a =>
                  (case ts of
                       TCOLON :: TIDENT n2 :: rest =>
                         (case Addr.parseAddr (upper n2) of
                              SOME b => (ERange { lo = a, hi = b }, rest)
                            | NONE => raise ParseError)
                     | _ => (ERef a, ts))
              | NONE => raise ParseError
        end

  fun stripEq s =
    let val t = StringCvt.skipWS Substring.getc (Substring.full s)
    in case Substring.getc t of
           SOME (#"=", rest) => Substring.string rest
         | _ => s
    end

  fun parse s =
    (let
       val toks = lex (stripEq s)
       val (e, rest) = pCompare toks
     in case rest of [] => SOME e | _ => NONE end)
    handle LexError => NONE | ParseError => NONE | _ => NONE

  (* ============================================================ *)
  (*  Evaluation                                                  *)
  (* ============================================================ *)
  val eps = 1E~9

  (* coerce a value to a number for arithmetic; NONE means "not numeric" *)
  fun asNum v =
    case v of
        Num r => SOME r
      | Bool b => SOME (if b then 1.0 else 0.0)
      | Empty => SOME 0.0
      | Str _ => NONE
      | Error _ => NONE

  fun asBool v =
    case v of
        Bool b => SOME b
      | Num r => SOME (Real.abs r > eps)
      | Empty => SOME false
      | _ => NONE

  (* first error appearing in a list, if any *)
  fun firstError [] = NONE
    | firstError (Error e :: _) = SOME (Error e)
    | firstError (_ :: rest) = firstError rest

  (* result of collecting the numeric values from an argument list *)
  datatype numresult = NErr of value | NOk of real list

  fun eval env e =
    let
      fun ev e =
        case e of
            ENum r => Num r
          | EStr s => Str s
          | EBool b => Bool b
          | ERef a => env a
          | ERange _ => Error "#VALUE!"      (* a bare range is not a scalar *)
          | EUnary (oper, x) => evUnary oper (ev x)
          | EBinary (oper, a, b) => evBinary oper (ev a) (ev b)
          | ECall (name, args) => evCall name args

      and evUnary oper v =
            case v of
                Error _ => v
              | _ =>
                  (case asNum v of
                       SOME r => if oper = "-" then Num (~ r) else Num r
                     | NONE => Error "#VALUE!")

      and evBinary oper a b =
            (case (a, b) of
                 (Error _, _) => a
               | (_, Error _) => b
               | _ =>
                   if oper = "&" then Str (showValue a ^ showValue b)
                   else if oper = "=" orelse oper = "<>" orelse oper = "<"
                        orelse oper = "<=" orelse oper = ">" orelse oper = ">="
                   then evCompare oper a b
                   else evArith oper a b)

      and evArith oper a b =
            (case (asNum a, asNum b) of
                 (SOME x, SOME y) =>
                   (case oper of
                        "+" => Num (x + y)
                      | "-" => Num (x - y)
                      | "*" => Num (x * y)
                      | "/" => if Real.abs y <= eps then Error "#DIV/0!" else Num (x / y)
                      | "^" => Num (Math.pow (x, y))
                      | _ => Error "#VALUE!")
               | _ => Error "#VALUE!")

      and evCompare oper a b =
            let
              fun rel c = Bool (case oper of
                                    "<" => c = LESS
                                  | "<=" => c <> GREATER
                                  | ">" => c = GREATER
                                  | ">=" => c <> LESS
                                  | "=" => c = EQUAL
                                  | "<>" => c <> EQUAL
                                  | _ => false)
            in
              case (a, b) of
                  (Str s1, Str s2) => rel (String.compare (s1, s2))
                | _ =>
                    (case (asNum a, asNum b) of
                         (SOME x, SOME y) =>
                           let val c = if Real.abs (x - y) <= eps then EQUAL
                                       else if x < y then LESS else GREATER
                           in rel c end
                       | _ => Error "#VALUE!")
            end

      (* flatten an argument into a list of values (ranges expand) *)
      and argValues e =
            case e of
                ERange r => List.map env (Addr.cellsInRange r)
              | _ => [ev e]

      and gather args = List.concat (List.map argValues args)

      (* numeric values present (ignoring blanks/text/booleans), or an error *)
      and numbersOf args =
            let
              val vs = gather args
            in case firstError vs of
                   SOME err => NErr err
                 | NONE => NOk (List.mapPartial (fn Num r => SOME r | _ => NONE) vs)
            end

      and evCall name args =
            case name of
                "SUM" => aggregate (fn rs => Num (List.foldl op+ 0.0 rs)) args
              | "AVERAGE" => average args
              | "AVG" => average args
              | "MIN" => aggregate (fn rs => case rs of [] => Num 0.0
                                                      | x::xs => Num (List.foldl Real.min x xs)) args
              | "MAX" => aggregate (fn rs => case rs of [] => Num 0.0
                                                      | x::xs => Num (List.foldl Real.max x xs)) args
              | "COUNT" => count args
              | "ABS" => unaryNum (fn r => Num (Real.abs r)) args
              | "SQRT" => unaryNum (fn r => if r < 0.0 then Error "#NUM!" else Num (Math.sqrt r)) args
              | "ROUND" => roundFn args
              | "MOD" => modFn args
              | "IF" => ifFn args
              | "AND" => boolAgg (List.all (fn b => b)) args
              | "OR" => boolAgg (List.exists (fn b => b)) args
              | "NOT" => notFn args
              | "CONCAT" => Str (String.concat (List.map showValue (gather args)))
              | _ => Error "#NAME?"

      and aggregate f args =
            (case numbersOf args of NErr err => err | NOk rs => f rs)

      and average args =
            (case numbersOf args of
                 NErr err => err
               | NOk [] => Error "#DIV/0!"
               | NOk rs => Num (List.foldl op+ 0.0 rs / Real.fromInt (List.length rs)))

      and count args =
            (case numbersOf args of NErr err => err | NOk rs => Num (Real.fromInt (List.length rs)))

      and unaryNum f args =
            (case args of
                 [a] => let val v = ev a
                        in case v of Error _ => v
                                   | _ => (case asNum v of SOME r => f r | NONE => Error "#VALUE!")
                        end
               | _ => Error "#VALUE!")

      and roundFn args =
            (case args of
                 [a, b] =>
                   let val va = ev a and vb = ev b
                   in case (va, vb) of
                          (Error _, _) => va
                        | (_, Error _) => vb
                        | _ =>
                            (case (asNum va, asNum vb) of
                                 (SOME x, SOME n) =>
                                   let
                                     val k = Real.fromInt (Real.round n)
                                     val f = Math.pow (10.0, k)
                                     val scaled = x * f
                                     val rounded = Real.realRound scaled
                                   in Num (rounded / f) end
                               | _ => Error "#VALUE!")
                   end
               | _ => Error "#VALUE!")

      and modFn args =
            (case args of
                 [a, b] =>
                   let val va = ev a and vb = ev b
                   in case (va, vb) of
                          (Error _, _) => va
                        | (_, Error _) => vb
                        | _ =>
                            (case (asNum va, asNum vb) of
                                 (SOME x, SOME y) =>
                                   if Real.abs y <= eps then Error "#DIV/0!"
                                   else Num (x - y * Real.realFloor (x / y))
                               | _ => Error "#VALUE!")
                   end
               | _ => Error "#VALUE!")

      and ifFn args =
            (case args of
                 [c, t, f] =>
                   let val vc = ev c
                   in case vc of
                          Error _ => vc
                        | _ => (case asBool vc of
                                    SOME true => ev t
                                  | SOME false => ev f
                                  | NONE => Error "#VALUE!")
                   end
               | [c, t] =>
                   let val vc = ev c
                   in case vc of
                          Error _ => vc
                        | _ => (case asBool vc of
                                    SOME true => ev t
                                  | SOME false => Bool false
                                  | NONE => Error "#VALUE!")
                   end
               | _ => Error "#VALUE!")

      and boolAgg f args =
            let
              val vs = List.filter (fn Empty => false | _ => true) (gather args)
            in case firstError vs of
                   SOME err => err
                 | NONE =>
                     if List.exists (fn v => not (Option.isSome (asBool v))) vs
                     then Error "#VALUE!"
                     else Bool (f (List.mapPartial asBool vs))
            end

      and notFn args =
            (case args of
                 [a] => let val v = ev a
                        in case v of Error _ => v
                                   | _ => (case asBool v of SOME b => Bool (not b) | NONE => Error "#VALUE!")
                        end
               | _ => Error "#VALUE!")
    in ev e end

  (* ============================================================ *)
  (*  Engine                                                      *)
  (* ============================================================ *)
  (* raw cell content *)
  datatype raw =
      RNum of real
    | RStr of string
    | RBool of bool
    | RFormula of string * expr      (* original text, parsed AST *)
    | RBadFormula of string          (* unparsable text *)

  (* sheet: ordered assoc list of (key, raw) plus a computed cache.
     key is (col,row); ordering is by (row,col) for display. *)
  type key = int * int
  type sheet = { cells : (key * raw) list, cache : (key * value) list }

  val empty : sheet = { cells = [], cache = [] }

  fun keyOf ({ col, row } : Addr.addr) = (col, row)
  fun addrOf ((col, row) : key) : Addr.addr = { col = col, row = row }

  fun keyLess ((c1, r1), (c2, r2)) =
    r1 < r2 orelse (r1 = r2 andalso c1 < c2)

  fun insertSorted (k, v) [] = [(k, v)]
    | insertSorted (k, v) ((k', v') :: rest) =
        if k = k' then (k, v) :: rest
        else if keyLess (k, k') then (k, v) :: (k', v') :: rest
        else (k', v') :: insertSorted (k, v) rest

  fun removeKey k xs = List.filter (fn (k', _) => k' <> k) xs

  fun lookupRaw (sh : sheet) k =
    Option.map #2 (List.find (fn (k', _) => k' = k) (#cells sh))

  fun lookupCache (sh : sheet) k =
    case List.find (fn (k', _) => k' = k) (#cache sh) of
        SOME (_, v) => v
      | NONE => Empty

  (* references a formula makes (dedup), as keys *)
  fun refsOf e =
    let
      fun go (e, acc) =
        case e of
            ERef a => keyOf a :: acc
          | ERange r => List.map keyOf (Addr.cellsInRange r) @ acc
          | EUnary (_, x) => go (x, acc)
          | EBinary (_, a, b) => go (a, go (b, acc))
          | ECall (_, args) => List.foldl go acc args
          | _ => acc
    in go (e, []) end

  (* topological recalculation with cycle detection.
     Returns the new cache. *)
  fun recompute (cells : (key * raw) list) : (key * value) list =
    let
      (* formula nodes and their dependency keys (only deps that are formula
         cells matter for ordering; others are leaves) *)
      val formulaKeys =
        List.mapPartial
          (fn (k, RFormula _) => SOME k | _ => NONE) cells
      fun isFormula k = List.exists (fn k' => k' = k) formulaKeys

      val deps =   (* key -> formula-cell deps *)
        List.mapPartial
          (fn (k, RFormula (_, e)) =>
                 SOME (k, List.filter isFormula (refsOf e))
            | _ => NONE)
          cells

      fun depsOf k =
        case List.find (fn (k', _) => k' = k) deps of
            SOME (_, ds) => ds
          | NONE => []

      (* Kahn over formula nodes: an edge dep(k) -> k. indegree(k) = #deps. *)
      fun indeg k = List.length (depsOf k)

      fun kahn (pending, order) =
        let
          val ready =
            List.filter
              (fn k => List.all (fn d => List.exists (fn x => x = d) order) (depsOf k))
              pending
        in
          case ready of
              [] => List.rev order   (* remaining `pending` are cyclic *)
            | _ =>
                let val pending' = List.filter (fn k => not (List.exists (fn r => r = k) ready)) pending
                in kahn (pending', List.rev ready @ order) end
        end

      val ordered = kahn (formulaKeys, [])
      val cyclic = List.filter (fn k => not (List.exists (fn o' => o' = k) ordered)) formulaKeys

      (* base cache: literal cells *)
      val base =
        List.mapPartial
          (fn (k, RNum r) => SOME (k, Num r)
            | (k, RStr s) => SOME (k, Str s)
            | (k, RBool b) => SOME (k, Bool b)
            | (k, RBadFormula _) => SOME (k, Error "#ERROR!")
            | _ => NONE)
          cells

      (* seed cyclic cells with #CYCLE! so dependents propagate the error *)
      val withCycles =
        List.foldl (fn (k, acc) => (k, Error "#CYCLE!") :: acc) base cyclic

      fun cacheGet cache k =
        case List.find (fn (k', _) => k' = k) cache of
            SOME (_, v) => v
          | NONE => Empty

      (* evaluate formula cells in topo order, threading the cache *)
      val finalCache =
        List.foldl
          (fn (k, cache) =>
             case List.find (fn (k', _) => k' = k) cells of
                 SOME (_, RFormula (_, e)) =>
                   let val v = eval (fn a => cacheGet cache (keyOf a)) e
                   in (k, v) :: cache end
               | _ => cache)
          withCycles
          ordered
    in finalCache end

  fun reseat (cells : (key * raw) list) : sheet =
    { cells = cells, cache = recompute cells }

  fun parseAddrOrRaise s =
    case Addr.parseAddr s of
        SOME a => a
      | NONE => raise Subscript

  fun setRaw (sh : sheet) addrStr r =
    let val k = keyOf (parseAddrOrRaise addrStr)
    in reseat (insertSorted (k, r) (#cells sh)) end

  fun setNumber sh a r = setRaw sh a (RNum r)
  fun setString sh a s = setRaw sh a (RStr s)
  fun setBool sh a b = setRaw sh a (RBool b)

  fun setFormula sh a text =
    let
      val r = case parse text of
                  SOME e => RFormula (text, e)
                | NONE => RBadFormula text
    in setRaw sh a r end

  fun clear (sh : sheet) a =
    let val k = keyOf (parseAddrOrRaise a)
    in reseat (removeKey k (#cells sh)) end

  fun get sh a =
    case Addr.parseAddr a of
        SOME addr => lookupCache sh (keyOf addr)
      | NONE => Error "#REF!"

  fun getStr sh a = showValue (get sh a)

  fun recalc (sh : sheet) = reseat (#cells sh)

  (* ----- region rendering ----- *)
  fun pad w s =
    if String.size s >= w then s
    else s ^ String.implode (List.tabulate (w - String.size s, fn _ => #" "))

  fun rtrim s =
    let
      val rev = List.rev (String.explode s)
      fun drop (#" " :: r) = drop r
        | drop r = r
    in String.implode (List.rev (drop rev)) end

  fun dump sh regionStr =
    case Addr.parseRange regionStr of
        NONE => "#REF!\n"
      | SOME { lo, hi } =>
          let
            val c0 = Int.min (#col lo, #col hi)
            val c1 = Int.max (#col lo, #col hi)
            val r0 = Int.min (#row lo, #row hi)
            val r1 = Int.max (#row lo, #row hi)
            val cols = List.tabulate (c1 - c0 + 1, fn i => c0 + i)
            val rows = List.tabulate (r1 - r0 + 1, fn i => r0 + i)
            fun cellStr (c, r) = getStr sh (Addr.formatAddr { col = c, row = r })
            val rowLabelW =
              List.foldl Int.max 0 (List.map (fn r => String.size (Int.toString (r + 1))) rows)
            fun colW c =
              List.foldl Int.max (String.size (Addr.colToLetters c))
                (List.map (fn r => String.size (cellStr (c, r))) rows)
            val widths = List.map (fn c => (c, colW c)) cols
            fun wOf c = case List.find (fn (c', _) => c' = c) widths of SOME (_, w) => w | NONE => 0
            val header =
              pad rowLabelW "" ^ " | " ^
              String.concatWith " | " (List.map (fn c => pad (wOf c) (Addr.colToLetters c)) cols)
            fun rowLine r =
              pad rowLabelW (Int.toString (r + 1)) ^ " | " ^
              String.concatWith " | " (List.map (fn c => pad (wOf c) (cellStr (c, r))) cols)
            val lines = rtrim header :: List.map (fn r => rtrim (rowLine r)) rows
          in String.concatWith "\n" lines ^ "\n" end
end
