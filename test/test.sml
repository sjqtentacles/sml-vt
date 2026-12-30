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

    (* render each chunk in turn into a fresh grid *)
    fun go dims chunks = List.foldl (fn (s, g) => V.render g s) (V.empty dims) chunks
    fun screen name dims chunks expected =
      checkString name (expected, V.toString (go dims chunks))
    fun cursorAt name dims chunks expected =
      check name (V.cursor (go dims chunks) = expected)
    fun plain (c : V.cell) =
      not (#bold c) andalso not (#underline c) andalso not (#reverse c)
      andalso #fg c = A.Default andalso #bg c = A.Default

    val () = section "erase in display modes"
    val abc = "abc\ndef\nghi\027[2;2H"
    val () = screen "ED default = cursor to end" (3,3) [abc ^ "\027[J"] "abc\nd  \n   "
    val () = screen "ED 0" (3,3) [abc ^ "\027[0J"] "abc\nd  \n   "
    val () = screen "ED 1 = start to cursor" (3,3) [abc ^ "\027[1J"] "   \n  f\nghi"
    val () = screen "ED 2" (3,3) [abc ^ "\027[2J"] "   \n   \n   "
    val () = screen "ED 3" (3,3) [abc ^ "\027[3J"] "   \n   \n   "
    val () = screen "unknown ED mode is ignored" (3,3) [abc ^ "\027[9J"] "abc\ndef\nghi"
    val () = screen "ED ? 2" (3,3) [abc ^ "\027[?2J"] "   \n   \n   "

    val () = section "sequences split across render calls"
    val redX = "\027[31mX"
    fun splitAt k =
      let val g = go (3,1) [String.substring (redX, 0, k), String.extract (redX, k, NONE)]
      in V.toString g = "X  " andalso #fg (V.cellAt g (0,0)) = A.Idx 1 end
    val () = check "CSI split at every position"
                   (List.all splitAt (List.tabulate (String.size redX + 1, fn k => k)))
    val () = check "CSI one byte at a time"
                   (V.toString (go (3,1) (List.map String.str (String.explode redX))) = "X  ")
    val () = screen "OSC one byte at a time" (3,1)
               (List.map String.str (String.explode "\027]0;title\027\\ok")) "ok "
    val () = check "unfinished CSI leaves the pen alone"
                   (#bold (V.cellAt (go (3,1) ["\027[1mA\027[", "4mB"]) (1,0)))

    val () = section "SGR reset and malformed colours"
    val () = check "ESC[m resets the pen"
                   (plain (V.cellAt (go (2,1) ["\027[1;4;31mA\027[mB"]) (1,0)))
    fun pen name sgr =
      check name (plain (V.cellAt (go (2,1) ["\027[" ^ sgr ^ "mX"]) (0,0)))
    val () = pen "truncated 38;2" "38;2;1;4"
    val () = pen "truncated 48;5" "48;5"
    val () = pen "unknown colour space" "38;7;1;4"
    val () = pen "index 256" "38;5;256"
    val () = pen "index -1" "48;5;-1"
    val () = pen "RGB component 256" "48;2;0;256;0"
    val () = pen "RGB component -1" "38;2;-1;0;0"
    val () = check "indices 0 and 255 are valid"
                   (let val c = V.cellAt (go (2,1) ["\027[38;5;255;48;5;0mX"]) (0,0)
                    in #fg c = A.Idx 255 andalso #bg c = A.Idx 0 end)
    val () = check "codes after a bad colour still apply"
                   (#bold (V.cellAt (go (2,1) ["\027[38;5;300;1mX"]) (0,0)))
    val () = check "private and oversized SGR do not reset"
                   (#bold (V.cellAt (go (2,1) ["\027[1m\027[>4m\027[99999999999mX"]) (0,0)))

    val () = section "colon-form colours are ignored on their own"
    fun attrs sgr =
      let val c = V.cellAt (go (2,1) ["\027[" ^ sgr ^ "mX"]) (0,0)
      in (#bold c, #underline c, #fg c = A.Default andalso #bg c = A.Default) end
    val () = check "38:5:n;1 is bold" (attrs "38:5:196;1" = (true, false, true))
    val () = check "38:2::r:g:b;4 is underlined" (attrs "38:2::1:2:3;4" = (false, true, true))
    val () = check "1;48:5:n;4 is both" (attrs "1;48:5:7;4" = (true, true, true))
    val () = check "a colon colour alone does not reset"
                   (attrs "1m\027[38:5:196" = (true, false, true))

    val () = section "grids with no cells"
    val () = List.app
      (fn (c, r) =>
         check (Int.toString c ^ "x" ^ Int.toString r ^ " accepts erase and moves")
           (List.all
              (fn s => (V.dims (go (c, r) [s, s]) = (c, r)) handle _ => false)
              ["\027[H\027[J", "\027[J", "\027[1J", "\027[2J", "\027[H\027[1J",
               "\027[5;5H\027[J", "\027[C\027[1J", "\r\027[B\027[J"]))
      [(0, 0), (0, 3), (3, 0)]

    val () = section "control characters and non-CSI escapes"
    val () = screen "BS moves left" (3,1) ["a\bb"] "b  "
    val () = screen "BS stops at column 0" (3,1) ["\b\ba"] "a  "
    val () = screen "HT moves to the next multiple of 8" (12,1) ["a\tb"] "a       b   "
    val () = screen "HT stops at the last column" (4,1) ["a\tb"] "a  b"
    val () = screen "VT and FF act as LF" (1,3) ["a\vb\fc"] "a\nb\nc"
    val () = screen "NUL, BEL and DEL are dropped" (3,1) ["\000a\007b\127c"] "abc"
    val () = screen "OSC ended by BEL" (4,1) ["\027]0;t\007ls"] "ls  "
    val () = screen "OSC ended by ST" (4,1) ["\027]0;t\027\\ls"] "ls  "
    val () = screen "DCS, APC and PM" (4,1)
               ["\027Pq\027\\a\027_x\027\\b\027^y\027\\c"] "abc "
    val () = screen "two- and three-byte escapes" (4,1)
               ["\0277a\027(Bb\027)0c\027#8d"] "abcd"
    val () = screen "private mode" (4,1) ["\027[?25la"] "a   "
    val () = screen "non-letter final byte" (4,1) ["\027[3~abc"] "abc "

    val () = section "huge parameters"
    val () = cursorAt "CUD 2^31-1" (3,3) ["\n\027[2147483647B"] (0,2)
    val () = cursorAt "CUF 2^31-1" (3,3) ["a\027[2147483647C"] (2,0)
    val () = cursorAt "CUU 2^31-1" (3,3) ["\n\n\027[2147483647A"] (0,0)
    val () = cursorAt "CUP -2^31" (3,3) ["\027[-2147483648;-2147483648H"] (0,0)
    val () = cursorAt "CHA -2^31" (3,3) ["\027[-2147483648G"] (0,0)
    val () = screen "SD 2^31-1" (2,2) ["ab\ncd\027[2147483647T"] "  \n  "

    val () = section "deferred wrap"
    val () = cursorAt "cursor stays on the last column" (3,2) ["abc"] (2,0)
    val () = cursorAt "next character wraps" (3,2) ["abc", "d"] (1,1)
    val () = screen "CUB from the last column" (3,1) ["abc\027[DX"] "aXc"
    val () = screen "EL at the last column" (3,1) ["abc\027[K"] "ab "
    val () = screen "BS at the last column" (3,1) ["abc\bX"] "aXc"
    val () = screen "CR cancels the wrap" (3,2) ["abc\rX"] "Xbc\n   "
    val () = screen "LF after a full line moves one row" (3,3) ["abc\nd"] "abc\nd  \n   "
    val () = screen "SGR keeps the wrap" (3,2) ["abc\027[1md"] "abc\nd  "

    val () = section "omitted and zero parameters"
    val () = cursorAt "CUP with no row" (10,10) ["\n\027[;5H"] (4,0)
    val () = cursorAt "CUP with no column" (10,10) ["\027[5;H"] (0,4)
    val () = cursorAt "HVP with no row" (10,10) ["\n\027[;5f"] (4,0)
    val () = cursorAt "CUP with neither" (10,10) ["ab\n\027[;H"] (0,0)
    val () = cursorAt "CUP 0;0" (10,10) ["ab\n\027[0;0H"] (0,0)
    val () = cursorAt "CUP with a huge row keeps the column" (10,10) ["\027[99999999999;5H"] (4,9)
    val () = check "an empty SGR code is a reset"
                   (let val c = V.cellAt (go (2,1) ["\027[1mA\027[;4mB"]) (1,0)
                    in not (#bold c) andalso #underline c end)
    val () = check "a trailing empty SGR code is a reset"
                   (plain (V.cellAt (go (2,1) ["\027[1;mA"]) (0,0)))
    val () = check "an empty colour index is 0"
                   (let val c = V.cellAt (go (2,1) ["\027[38;5;;1mA"]) (0,0)
                    in #fg c = A.Idx 0 andalso #bold c end)
    val () = check "a huge colour index does not shift the next code"
                   (let val c = V.cellAt (go (2,1) ["\027[38;5;99999999999;1;4mA"]) (0,0)
                    in #fg c = A.Default andalso #bold c andalso #underline c end)
    val () = screen "ED with an empty first parameter is ED 0" (3,1) ["abc\027[;2J"] "ab "
    val () = cursorAt "CUU 0" (3,3) ["\n\n\027[0A"] (0,1)
    val () = cursorAt "CUD 0" (3,3) ["\027[0B"] (0,1)
    val () = screen "CUF 0" (3,1) ["\027[0CX"] " X "
    val () = screen "CUB 0" (4,1) ["abc\027[0DX"] "abX "
    val () = cursorAt "CNL 0" (3,3) ["a\027[0E"] (0,1)
    val () = cursorAt "CPL 0" (3,3) ["\n\na\027[0F"] (0,1)
    val () = cursorAt "CHA 0" (3,3) ["ab\027[0G"] (0,0)
    val () = screen "SU 0" (1,3) ["a\nb\nc\027[0S"] "b\nc\n "
    val () = screen "SD 0" (1,3) ["a\nb\nc\027[0T"] " \na\nb"

    val () = section "grid dimensions"
    fun dimensions name d =
      check name ((ignore (V.empty d); false) handle V.Dimensions => true | _ => false)
    val () = dimensions "negative columns" (~1, 1)
    val () = dimensions "negative rows" (1, ~1)
    val () = dimensions "both negative" (~1, ~1)
    val () = dimensions "2^32 cells" (65536, 65536)
    val () = List.app
      (fn (c, r) =>
         check (Int.toString c ^ "x" ^ Int.toString r ^ " ignores text, controls and sequences")
           (List.all
              (fn s => (V.cursor (go (c, r) [s, s]) = (0, 0)) handle _ => false)
              ["a", "ab\ncd\n", "\t\b\r\v", "\027[K", "\027[1K", "\027[2K",
               "\027[S", "\027[T", "\027[3;3H", "\027[C", "\027[31mX\027[m"]))
      [(0, 0), (0, 3), (3, 0)]

    val () = section "scroll up and down"
    val () = screen "SD 1" (1,3) ["a\nb\nc\027[T"] " \na\nb"
    val () = screen "SD 2" (1,3) ["a\nb\nc\027[2T"] " \n \na"
    val () = screen "SU 1" (1,3) ["a\nb\nc\027[S"] "b\nc\n "
    val () = screen "SU 2^31-1" (2,2) ["ab\ncd\027[2147483647S"] "  \n  "
  in Harness.run () end
end
