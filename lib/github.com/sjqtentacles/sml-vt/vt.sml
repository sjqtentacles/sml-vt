structure Vt :> VT =
struct
  type grid = { cols : int, rows : int, cells : char array }
  fun empty (cols, rows) =
    { cols = cols, rows = rows
    , cells = Array.array (cols * rows, #" ") }
  fun idx (g as {cols,...}, col, row) = row * cols + col
  fun put (g as {cols, rows, cells}, col, row, c) =
    if col >= 0 andalso col < cols andalso row >= 0 andalso row < rows
    then Array.update (cells, idx (g, col, row), c) else ()
  fun render g s =
    let
      val frags = Ansi.parse s
      val row = ref 0 and col = ref 0
      fun loop [] = g
        | loop (Ansi.Text t :: rest) =
            let fun putChars [] = loop rest
                  | putChars (c::cs) =
                    if c = #"\n" then (row := !row + 1; col := 0; putChars cs)
                    else (put (g, !col, !row, c); col := !col + 1; putChars cs)
            in putChars (String.explode t) end
          | loop (Ansi.Cursor {row=r,col=c} :: rest) =
            (case r of SOME rv => row := rv | NONE => ();
             case c of SOME cv => col := cv | NONE => (); loop rest)
          | loop (_ :: rest) = loop rest
    in loop frags end
  fun toString (g as {cols, rows, cells}) =
    let fun rowStr r =
          if r >= rows then ""
          else String.implode (List.tabulate (cols, fn c => Array.sub (cells, idx (g,c,r))))
               ^ (if r + 1 < rows then "\n" else "")
    in String.concat (List.tabulate (rows, rowStr)) end
end
