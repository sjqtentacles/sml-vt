structure Tests = struct
  open Harness
  structure V = Vt
  structure A = Ansi
  fun run () = let
    val () = section "render text to grid"
    val g0 = V.empty (10, 3)
    val g1 = V.render g0 "ab\ncd"
    val s = V.toString g1
    val () = checkString "row0" ("ab        ", String.substring (s, 0, 10))
    val () = checkString "row1 prefix" ("cd", String.substring (s, 11, 2))

    val () = section "cursor positioning (CUP, 1-based)"
    val gC = V.render (V.empty (10, 3)) "\027[2;3HX"
    val sC = V.toString gC
    (* row 2 (index 1) starts after row0(10)+newline(1) = index 11; col 3 (index 2) -> 13 *)
    val () = checkString "X at row2 col3" ("X", String.substring (sC, 13, 1))

    val () = section "line wrap"
    val gW = V.render (V.empty (3, 3)) "abcd"
    val sW = V.toString gW
    val () = checkString "row0 = abc" ("abc", String.substring (sW, 0, 3))
    val () = checkString "row1 starts d" ("d", String.substring (sW, 4, 1))

    val () = section "scrolling"
    val gS = V.render (V.empty (2, 2)) "ab\ncd\nef"
    val sS = V.toString gS
    (* top line 'ab' scrolled off; now cd / ef *)
    val () = checkString "row0 after scroll = cd" ("cd", String.substring (sS, 0, 2))
    val () = checkString "row1 after scroll = ef" ("ef", String.substring (sS, 3, 2))

    val () = section "erase line"
    val gE = V.render (V.empty (5, 1)) "hello\027[1;1H\027[2K"
    val () = checkString "line erased" ("     ", V.toString gE)

    val () = section "colors / toAnsi"
    val gR = V.render (V.empty (3, 1)) "\027[31mred"
    val () = check "cell0 fg red" (#fg (V.cellAt gR (0,0)) = A.Idx 1)
    val () = check "toString ignores color" (V.toString gR = "red")
    val ansiOut = V.toAnsi gR
    val () = check "toAnsi has red sgr" (String.isSubstring "31" ansiOut)
    val () = check "toAnsi has reset" (String.isSubstring "\027[0m" ansiOut)

    val () = section "bold + dims + cursor"
    val gB = V.render (V.empty (4, 2)) "\027[1mAB"
    val () = check "cell bold" (#bold (V.cellAt gB (0,0)))
    val () = check "dims" (V.dims gB = (4, 2))
    val () = check "cursor advanced" (V.cursor gB = (2, 0))
  in Harness.run () end
end
