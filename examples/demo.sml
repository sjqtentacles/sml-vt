(* demo.sml - write text and ANSI escapes into a terminal grid, then read
   back plain text, re-colored ANSI, and individual cell attributes.
   Deterministic: identical output on every run and both compilers. *)

structure V = Vt

val () = print "Blank 12x3 grid:\n"
val g0 = V.empty (12, 3)
val () = print (V.toString g0 ^ "\n")

val () = print "\nAfter writing bold-red \"Hello\" then green \", world\":\n"
val g1 = V.render g0 "\027[1;31mHello\027[0m\027[32m, world\027[0m"
val () = print (V.toString g1 ^ "\n")

val (cols, rows) = V.dims g1
val (col, row) = V.cursor g1
val () =
  print ("\ndims=(" ^ Int.toString cols ^ "," ^ Int.toString rows
         ^ ")  cursor=(" ^ Int.toString col ^ "," ^ Int.toString row ^ ")\n")

val cell = V.cellAt g1 (0, 0)
val () =
  print ("cell at (0,0): ch=" ^ Char.toString (#ch cell)
         ^ " bold=" ^ Bool.toString (#bold cell) ^ "\n")

val () = print "\nRe-emitted as ANSI (SGR runs around each cell):\n"
val () = print (V.toAnsi g1 ^ "\n")

val () = print "\nCursor positioning (CUP) + erase-to-end-of-line, on a fresh grid:\n"
val g2 = V.render (V.empty (10, 2)) "abcdefghij\027[1;6H\027[K"
val () = print (V.toString g2 ^ "\n")

val () = print "\nLine wrap onto a narrow grid:\n"
val g3 = V.render (V.empty (5, 2)) "abcdefgh"
val () = print (V.toString g3 ^ "\n")
