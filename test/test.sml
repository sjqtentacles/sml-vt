structure Tests = struct
  open Harness
  structure V = Vt
  fun run () = let
    val g0 = V.empty (10, 3)
    val g1 = V.render g0 "ab\ncd"
    val s = V.toString g1
    val () = section "render text to grid"
            val () = checkString "row0" ("ab        ", String.substring (s, 0, 10))
            val () = checkString "row1 prefix" ("cd", String.substring (s, 11, 2))
  in Harness.run () end
end
