(* Tests for sml-sheet: A1 addressing, formula parsing/evaluation with correct
   operator precedence, spreadsheet functions, dependency-ordered recalc with
   cycle detection, and region rendering. Reference values are by hand. *)

structure Tests =
struct
  open Harness
  structure S = Sheet
  structure A = Sheet.Addr

  (* evaluate a closed formula (no live references) to its rendered string *)
  fun ev s =
    case S.parse s of
        SOME e => S.showValue (S.eval (fn _ => S.Empty) e)
      | NONE => "#SYNTAX!"

  fun runAll () =
    let
      (* -------------------- addressing -------------------- *)
      val () = section "Addr: column <-> letters"
      val () = checkString "0 -> A"   ("A", A.colToLetters 0)
      val () = checkString "25 -> Z"  ("Z", A.colToLetters 25)
      val () = checkString "26 -> AA" ("AA", A.colToLetters 26)
      val () = checkString "27 -> AB" ("AB", A.colToLetters 27)
      val () = checkString "701 -> ZZ" ("ZZ", A.colToLetters 701)
      val () = checkString "702 -> AAA" ("AAA", A.colToLetters 702)
      val () = checkInt "A -> 0"   (0, A.lettersToCol "A")
      val () = checkInt "AA -> 26" (26, A.lettersToCol "AA")
      val () = checkInt "ZZ -> 701" (701, A.lettersToCol "ZZ")
      val () = checkInt "AAA -> 702" (702, A.lettersToCol "AAA")
      val () = check "round trip 0..1000"
                 (List.all (fn c => A.lettersToCol (A.colToLetters c) = c)
                           (List.tabulate (1001, fn i => i)))

      val () = section "Addr: parse / format address"
      val () = checkString "format A1" ("A1", A.formatAddr { col = 0, row = 0 })
      val () = checkString "format B3" ("B3", A.formatAddr { col = 1, row = 2 })
      val () = checkString "format AA10" ("AA10", A.formatAddr { col = 26, row = 9 })
      val () = check "parse A1"
                 (A.parseAddr "A1" = SOME { col = 0, row = 0 })
      val () = check "parse B3"
                 (A.parseAddr "B3" = SOME { col = 1, row = 2 })
      val () = check "parse AA10"
                 (A.parseAddr "AA10" = SOME { col = 26, row = 9 })
      val () = check "parse bad (no digits)" (A.parseAddr "ZZ" = NONE)
      val () = check "parse bad (no letters)" (A.parseAddr "12" = NONE)
      val () = check "parse bad (row 0)" (A.parseAddr "A0" = NONE)
      (* A row number outside the fixed 32-bit `int` range must parse to
         `NONE` on every compiler -- never raise `Overflow`.  MLton's 32-bit
         `Int.fromString` raises past 2^31 while Poly/ML's 63-bit int silently
         accepts it, so without a bounds check the two compilers disagree.
         `parseAddr` is already declared total (returns `addr option`). *)
      val () = check "parse bad (12-digit row)" (A.parseAddr "A999999999999" = NONE)
      val () = check "parse bad (row 2147483648)" (A.parseAddr "A2147483648" = NONE)
      val () = check "parse ok (max in-range row)"
                 (A.parseAddr "A2147483647" = SOME { col = 0, row = 2147483646 })

      val () = section "Addr: ranges"
      val () = check "parse range A1:B3"
                 (A.parseRange "A1:B3" = SOME { lo = { col = 0, row = 0 },
                                                hi = { col = 1, row = 2 } })
      val () = checkString "format range" ("A1:B3",
                 A.formatRange { lo = { col = 0, row = 0 }, hi = { col = 1, row = 2 } })
      val () = checkInt "cellsInRange count (2x3)"
                 (6, List.length (A.cellsInRange { lo = { col = 0, row = 0 },
                                                   hi = { col = 1, row = 2 } }))
      val () = checkStringList "cellsInRange order (row-major)"
                 (["A1","B1","A2","B2","A3","B3"],
                  List.map A.formatAddr (A.cellsInRange
                    { lo = { col = 0, row = 0 }, hi = { col = 1, row = 2 } }))

      (* -------------------- arithmetic & precedence -------------------- *)
      val () = section "eval: arithmetic precedence"
      val () = checkString "1+2*3 = 7"        ("7", ev "=1+2*3")
      val () = checkString "(1+2)*3 = 9"      ("9", ev "=(1+2)*3")
      val () = checkString "10/2-3 = 2"       ("2", ev "=10/2-3")
      val () = checkString "2^3^2 = 512 (right-assoc)" ("512", ev "=2^3^2")
      val () = checkString "-2^2 = -4"        ("-4", ev "=-2^2")
      val () = checkString "2*-3 = -6"        ("-6", ev "=2*-3")
      val () = checkString "no leading = ok"  ("7", ev "1+2*3")
      val () = checkString "decimals 0.5+0.25" ("0.75", ev "=0.5+0.25")

      val () = section "eval: comparison & concat"
      val () = checkString "1<2"   ("TRUE", ev "=1<2")
      val () = checkString "2<=2"  ("TRUE", ev "=2<=2")
      val () = checkString "3<>3"  ("FALSE", ev "=3<>3")
      val () = checkString "2=2"   ("TRUE", ev "=2=2")
      val () = checkString "5>=6"  ("FALSE", ev "=5>=6")
      val () = checkString "string concat" ("ab", ev "=\"a\"&\"b\"")
      val () = checkString "num concat"    ("12", ev "=1&2")
      val () = checkString "mixed concat"  ("Total: 3", ev "=\"Total: \"&(1+2)")
      val () = checkString "string compare" ("TRUE", ev "=\"abc\"<\"abd\"")

      (* -------------------- functions -------------------- *)
      val () = section "eval: functions (literal args)"
      val () = checkString "SUM(1,2,3)"     ("6", ev "=SUM(1,2,3)")
      val () = checkString "AVERAGE(2,4,6)" ("4", ev "=AVERAGE(2,4,6)")
      val () = checkString "AVG synonym"    ("4", ev "=AVG(2,4,6)")
      val () = checkString "MIN(3,1,2)"     ("1", ev "=MIN(3,1,2)")
      val () = checkString "MAX(3,1,2)"     ("3", ev "=MAX(3,1,2)")
      val () = checkString "COUNT(1,2,3)"   ("3", ev "=COUNT(1,2,3)")
      val () = checkString "ABS(-5)"        ("5", ev "=ABS(-5)")
      val () = checkString "SQRT(16)"       ("4", ev "=SQRT(16)")
      val () = checkString "SQRT(-1)"       ("#NUM!", ev "=SQRT(-1)")
      val () = checkString "ROUND(3.14159,2)" ("3.14", ev "=ROUND(3.14159,2)")
      val () = checkString "ROUND(2.71828,3)" ("2.718", ev "=ROUND(2.71828,3)")
      val () = checkString "MOD(7,3)"       ("1", ev "=MOD(7,3)")
      val () = checkString "MOD(-1,3)"      ("2", ev "=MOD(-1,3)")
      val () = checkString "IF(1<2,...)"    ("yes", ev "=IF(1<2,\"yes\",\"no\")")
      val () = checkString "IF false branch" ("no", ev "=IF(1>2,\"yes\",\"no\")")
      val () = checkString "AND TRUE"       ("TRUE", ev "=AND(TRUE,1<2)")
      val () = checkString "AND FALSE"      ("FALSE", ev "=AND(TRUE,1>2)")
      val () = checkString "OR TRUE"        ("TRUE", ev "=OR(FALSE,1<2)")
      val () = checkString "OR FALSE"       ("FALSE", ev "=OR(FALSE,1>2)")
      val () = checkString "NOT"            ("FALSE", ev "=NOT(TRUE)")
      val () = checkString "CONCAT"         ("abc", ev "=CONCAT(\"a\",\"b\",\"c\")")
      val () = checkString "nested funcs"   ("12", ev "=SUM(MAX(1,2),AVERAGE(6,10),IF(TRUE,2,9))")

      val () = section "eval: errors"
      val () = checkString "div by zero"    ("#DIV/0!", ev "=1/0")
      val () = checkString "div by zero expr" ("#DIV/0!", ev "=5/(2-2)")
      val () = checkString "unknown fn"      ("#NAME?", ev "=FOO(1)")
      val () = checkString "error propagates" ("#DIV/0!", ev "=1+(1/0)")
      val () = check "syntax error" (not (Option.isSome (S.parse "=1+")))
      val () = check "syntax error 2" (not (Option.isSome (S.parse "=(1+2")))

      (* -------------------- range-based functions on a sheet -------------- *)
      val () = section "engine: SUM/AVERAGE over a range"
      val sh0 = S.setNumber (S.setNumber (S.setNumber S.empty "A1" 1.0) "A2" 2.0) "A3" 3.0
      val sh0 = S.setFormula sh0 "A4" "=SUM(A1:A3)"
      val sh0 = S.setFormula sh0 "A5" "=AVERAGE(A1:A3)"
      val sh0 = S.setFormula sh0 "A6" "=MIN(A1:A3)"
      val sh0 = S.setFormula sh0 "A7" "=MAX(A1:A3)"
      val sh0 = S.setFormula sh0 "A8" "=COUNT(A1:A3)"
      val () = checkString "SUM(A1:A3)" ("6", S.getStr sh0 "A4")
      val () = checkString "AVERAGE(A1:A3)" ("2", S.getStr sh0 "A5")
      val () = checkString "MIN(A1:A3)" ("1", S.getStr sh0 "A6")
      val () = checkString "MAX(A1:A3)" ("3", S.getStr sh0 "A7")
      val () = checkString "COUNT(A1:A3)" ("3", S.getStr sh0 "A8")

      (* -------------------- recalc chain & propagation -------------------- *)
      val () = section "engine: recalc chain propagation"
      val c0 = S.setNumber S.empty "A1" 1.0
      val c0 = S.setFormula c0 "B1" "=A1+1"
      val c0 = S.setFormula c0 "C1" "=B1*2"
      val () = checkString "B1 = 2" ("2", S.getStr c0 "B1")
      val () = checkString "C1 = 4" ("4", S.getStr c0 "C1")
      val c1 = S.setNumber c0 "A1" 10.0
      val () = checkString "after A1:=10, B1 = 11" ("11", S.getStr c1 "B1")
      val () = checkString "after A1:=10, C1 = 22" ("22", S.getStr c1 "C1")
      val () = checkString "original sheet C1 still 4" ("4", S.getStr c0 "C1")

      val () = section "engine: IF / comparison on the sheet"
      val ic = S.setNumber S.empty "A1" 7.0
      val ic = S.setFormula ic "B1" "=IF(A1>5,\"big\",\"small\")"
      val () = checkString "IF big" ("big", S.getStr ic "B1")
      val ic2 = S.setNumber ic "A1" 3.0
      val () = checkString "IF small after change" ("small", S.getStr ic2 "B1")

      (* -------------------- cycle detection -------------------- *)
      val () = section "engine: cycle detection"
      val cy = S.setFormula (S.setFormula S.empty "A1" "=B1") "B1" "=A1"
      val () = checkString "A1 #CYCLE!" ("#CYCLE!", S.getStr cy "A1")
      val () = checkString "B1 #CYCLE!" ("#CYCLE!", S.getStr cy "B1")
      val cy2 = S.setFormula cy "C1" "=A1+1"
      val () = checkString "C1 inherits cycle error" ("#CYCLE!", S.getStr cy2 "C1")
      (* self reference *)
      val sc = S.setFormula S.empty "A1" "=A1+1"
      val () = checkString "self cycle" ("#CYCLE!", S.getStr sc "A1")
      (* breaking the cycle recovers *)
      val fixed = S.setNumber cy "A1" 5.0
      val () = checkString "fixed A1" ("5", S.getStr fixed "A1")
      val () = checkString "fixed B1" ("5", S.getStr fixed "B1")

      val () = section "engine: empty cell & #REF!"
      val () = checkString "empty cell" ("", S.getStr S.empty "Z9")
      val () = checkString "bad address ref" ("#REF!", S.getStr S.empty "NOTACELL")
      val () = checkString "ref to empty is 0" ("1", ev "=Z99+1")

      (* -------------------- region dump -------------------- *)
      val () = section "engine: dump region"
      val d = S.setNumber S.empty "A1" 1.0
      val d = S.setNumber d "B1" 2.0
      val d = S.setString d "A2" "x"
      val d = S.setFormula d "B2" "=A1+B1"
      val () = checkString "dump A1:B2"
                 ("  | A | B\n1 | 1 | 2\n2 | x | 3\n", S.dump d "A1:B2")
    in
      Harness.run ()
    end

  val run = runAll
end
