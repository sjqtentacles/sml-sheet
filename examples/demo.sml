(* demo.sml - a tiny budget sheet built with sml-sheet: numbers, SUM, IF and a
   recalculation chain. Deterministic: identical output on every run and on
   both compilers. *)

structure S = Sheet

(* A : item, B : amount.  Rows 1..3 are line items, row 4 is the total,
   row 5 flags whether we are over a 1000 budget. *)
val sheet =
  let
    val s = S.empty
    val s = S.setString s "A1" "Rent"
    val s = S.setNumber s "B1" 800.0
    val s = S.setString s "A2" "Food"
    val s = S.setNumber s "B2" 100.0
    val s = S.setString s "A3" "Transit"
    val s = S.setNumber s "B3" 80.0
    val s = S.setString s "A4" "Total"
    val s = S.setFormula s "B4" "=SUM(B1:B3)"
    val s = S.setString s "A5" "Status"
    val s = S.setFormula s "B5" "=IF(B4>1000,\"over budget\",\"ok\")"
  in s end

val () = print "Budget sheet:\n"
val () = print (S.dump sheet "A1:B5")

val () = print ("\nTotal B4         = " ^ S.getStr sheet "B4" ^ "\n")
val () = print ("Status B5        = " ^ S.getStr sheet "B5" ^ "\n")

(* bump Food from 100 to 400; total and status recalculate downstream. *)
val sheet2 = S.setNumber sheet "B2" 400.0
val () = print ("\nAfter Food 100 -> 400:\n")
val () = print ("Total B4         = " ^ S.getStr sheet "B4" ^ " -> "
                ^ S.getStr sheet2 "B4" ^ "\n")
val () = print ("Status B5        = " ^ S.getStr sheet "B5" ^ " -> "
                ^ S.getStr sheet2 "B5" ^ "\n")
val () = print "\nRecalculated grid:\n"
val () = print (S.dump sheet2 "A1:B5")

(* a few standalone formula evaluations *)
val () = print "\nFormula evaluations:\n"
val () =
  List.app
    (fn f =>
       case S.parse f of
           SOME e => print ("  " ^ f ^ " = " ^ S.showValue (S.eval (fn _ => S.Empty) e) ^ "\n")
         | NONE => print ("  " ^ f ^ " = #SYNTAX!\n"))
    ["=1+2*3", "=2^3^2", "=AVERAGE(2,4,6)", "=IF(5>3,\"y\",\"n\")", "=10/0"]
