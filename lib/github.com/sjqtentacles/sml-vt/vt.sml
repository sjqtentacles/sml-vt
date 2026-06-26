structure Vt :> VT =
struct
  type cell = { ch : char, fg : Ansi.color, bg : Ansi.color,
                bold : bool, underline : bool, reverse : bool }

  type pen = { fg : Ansi.color, bg : Ansi.color,
               bold : bool, underline : bool, reverse : bool }

  type grid = { cols : int, rows : int, cells : cell array,
                row : int ref, col : int ref, pen : pen ref }

  val defaultPen : pen =
    { fg = Ansi.Default, bg = Ansi.Default, bold = false, underline = false, reverse = false }

  fun blankCell () : cell =
    { ch = #" ", fg = Ansi.Default, bg = Ansi.Default,
      bold = false, underline = false, reverse = false }

  fun penToCell (ch, p : pen) : cell =
    { ch = ch, fg = #fg p, bg = #bg p, bold = #bold p,
      underline = #underline p, reverse = #reverse p }

  fun empty (cols, rows) : grid =
    { cols = cols, rows = rows,
      cells = Array.array (cols * rows, blankCell ()),
      row = ref 0, col = ref 0, pen = ref defaultPen }

  fun dims ({ cols, rows, ... } : grid) = (cols, rows)
  fun cursor ({ row, col, ... } : grid) = (!col, !row)

  fun idx (cols, c, r) = r * cols + c

  fun cellAt ({ cols, rows, cells, ... } : grid) (c, r) =
    if c >= 0 andalso c < cols andalso r >= 0 andalso r < rows
    then Array.sub (cells, idx (cols, c, r)) else blankCell ()

  (* scroll the screen up by one line: copy rows 1..rows-1 to 0..rows-2, blank last *)
  fun scrollUp ({ cols, rows, cells, ... } : grid) =
    let
      val () =
        List.app
          (fn r =>
             List.app
               (fn c => Array.update (cells, idx (cols, c, r), Array.sub (cells, idx (cols, c, r + 1))))
               (List.tabulate (cols, fn c => c)))
          (List.tabulate (rows - 1, fn r => r))
      val () =
        List.app (fn c => Array.update (cells, idx (cols, c, rows - 1), blankCell ()))
          (List.tabulate (cols, fn c => c))
    in () end

  (* apply a single SGR parameter to the active pen *)
  fun applySgr (p : pen, codes) =
    let
      fun step (p : pen, cs) =
        case cs of
            [] => p
          | 0 :: rest => step (defaultPen, rest)
          | 1 :: rest => step ({ fg = #fg p, bg = #bg p, bold = true, underline = #underline p, reverse = #reverse p }, rest)
          | 4 :: rest => step ({ fg = #fg p, bg = #bg p, bold = #bold p, underline = true, reverse = #reverse p }, rest)
          | 7 :: rest => step ({ fg = #fg p, bg = #bg p, bold = #bold p, underline = #underline p, reverse = true }, rest)
          | 22 :: rest => step ({ fg = #fg p, bg = #bg p, bold = false, underline = #underline p, reverse = #reverse p }, rest)
          | 24 :: rest => step ({ fg = #fg p, bg = #bg p, bold = #bold p, underline = false, reverse = #reverse p }, rest)
          | 27 :: rest => step ({ fg = #fg p, bg = #bg p, bold = #bold p, underline = #underline p, reverse = false }, rest)
          | 39 :: rest => step ({ fg = Ansi.Default, bg = #bg p, bold = #bold p, underline = #underline p, reverse = #reverse p }, rest)
          | 49 :: rest => step ({ fg = #fg p, bg = Ansi.Default, bold = #bold p, underline = #underline p, reverse = #reverse p }, rest)
          | 38 :: 5 :: k :: rest => step ({ fg = Ansi.Idx k, bg = #bg p, bold = #bold p, underline = #underline p, reverse = #reverse p }, rest)
          | 38 :: 2 :: r :: g :: b :: rest => step ({ fg = Ansi.Rgb (r,g,b), bg = #bg p, bold = #bold p, underline = #underline p, reverse = #reverse p }, rest)
          | 48 :: 5 :: k :: rest => step ({ fg = #fg p, bg = Ansi.Idx k, bold = #bold p, underline = #underline p, reverse = #reverse p }, rest)
          | 48 :: 2 :: r :: g :: b :: rest => step ({ fg = #fg p, bg = Ansi.Rgb (r,g,b), bold = #bold p, underline = #underline p, reverse = #reverse p }, rest)
          | code :: rest =>
              if code >= 30 andalso code <= 37
              then step ({ fg = Ansi.Idx (code - 30), bg = #bg p, bold = #bold p, underline = #underline p, reverse = #reverse p }, rest)
              else if code >= 40 andalso code <= 47
              then step ({ fg = #fg p, bg = Ansi.Idx (code - 40), bold = #bold p, underline = #underline p, reverse = #reverse p }, rest)
              else if code >= 90 andalso code <= 97
              then step ({ fg = Ansi.Idx (code - 90 + 8), bg = #bg p, bold = #bold p, underline = #underline p, reverse = #reverse p }, rest)
              else if code >= 100 andalso code <= 107
              then step ({ fg = #fg p, bg = Ansi.Idx (code - 100 + 8), bold = #bold p, underline = #underline p, reverse = #reverse p }, rest)
              else step (p, rest)  (* unhandled code ignored *)
    in step (p, codes) end

  fun render (g : grid) s =
    let
      val { cols, rows, cells, row, col, pen } = g
      fun clampCursor () =
        (if !col < 0 then col := 0 else ();
         if !row < 0 then row := 0 else ();
         if !col >= cols then col := cols - 1 else ();
         if !row >= rows then row := rows - 1 else ())
      fun writeChar c =
        if c = #"\n" then (row := !row + 1; col := 0;
                           if !row >= rows then (scrollUp g; row := rows - 1) else ())
        else if c = #"\r" then col := 0
        else
          (* wrap to next line if at right edge *)
          (if !col >= cols then
             (col := 0; row := !row + 1;
              if !row >= rows then (scrollUp g; row := rows - 1) else ())
           else ();
           Array.update (cells, idx (cols, !col, !row), penToCell (c, !pen));
           col := !col + 1)
      fun eraseScreen mode =
        (* mode 2 (or default here): clear entire screen *)
        List.app (fn i => Array.update (cells, i, blankCell ()))
          (List.tabulate (cols * rows, fn i => i))
      fun eraseLine mode =
        (* mode 0: cursor to end; 1: start to cursor; 2: whole line *)
        let
          val r = !row
          val (lo, hi) =
            case mode of
                1 => (0, !col)
              | 2 => (0, cols - 1)
              | _ => (!col, cols - 1)
        in
          List.app
            (fn c => if c >= 0 andalso c < cols then Array.update (cells, idx (cols, c, r), blankCell ()) else ())
            (List.tabulate (Int.max (hi - lo + 1, 0), fn k => lo + k))
        end
      fun handle_ fr =
        case fr of
            Ansi.Text t => List.app writeChar (String.explode t)
          | Ansi.Sgr codes => pen := applySgr (!pen, codes)
          | Ansi.Cursor { row = r, col = c } =>
              (* CUP is 1-based; ESC[H homes to (0,0) *)
              (case r of SOME rv => row := rv - 1 | NONE => row := 0;
               case c of SOME cv => col := cv - 1 | NONE => col := 0;
               clampCursor ())
          | Ansi.CursorMove { dir, n } =>
              (case dir of
                   #"A" => row := !row - n
                 | #"B" => row := !row + n
                 | #"C" => col := !col + n
                 | #"D" => col := !col - n
                 | #"E" => (row := !row + n; col := 0)
                 | #"F" => (row := !row - n; col := 0)
                 | #"G" => col := n - 1
                 | _ => ();
               clampCursor ())
          | Ansi.Erase { what, n } =>
              (case what of #"J" => eraseScreen n | #"K" => eraseLine n | _ => ())
          | Ansi.Scroll { up, n } =>
              List.app (fn _ => if up then scrollUp g else ()) (List.tabulate (Int.max (n,0), fn k => k))
          | Ansi.Save => ()
          | Ansi.Restore => ()
          | Ansi.Unknown _ => ()
    in
      List.app handle_ (Ansi.parse s); g
    end

  fun toString ({ cols, rows, cells, ... } : grid) =
    let
      fun rowStr r =
        String.implode (List.tabulate (cols, fn c => #ch (Array.sub (cells, idx (cols, c, r)))))
        ^ (if r + 1 < rows then "\n" else "")
    in String.concat (List.tabulate (rows, rowStr)) end

  (* emit colored cells: write an SGR run whenever the attribute set changes *)
  fun toAnsi ({ cols, rows, cells, ... } : grid) =
    let
      fun cellSgr (c : cell) =
        let
          val codes =
            (if #bold c then [1] else [])
            @ (if #underline c then [4] else [])
            @ (if #reverse c then [7] else [])
            @ (case #fg c of Ansi.Default => [] | col => sgrFg col)
            @ (case #bg c of Ansi.Default => [] | col => sgrBg col)
        in codes end
      and sgrFg col = codesFrom (30, col)
      and sgrBg col = codesFrom (40, col)
      and codesFrom (base, col) =
        case col of
            Ansi.Default => [base + 9]
          | Ansi.Idx k => if k <= 7 then [base + k]
                          else if k <= 15 then [base + 60 + (k - 8)]
                          else [base + 8, 5, k]
          | Ansi.Rgb (r,g,b) => [base + 8, 2, r, g, b]
      fun rowStr r =
        let
          fun cellStr c =
            let
              val cl = Array.sub (cells, idx (cols, c, r))
              val codes = cellSgr cl
              val prefix = if null codes then "" else Ansi.sgr codes
              val suffix = if null codes then "" else Ansi.reset
            in prefix ^ String.str (#ch cl) ^ suffix end
          val line = String.concat (List.tabulate (cols, cellStr))
        in line ^ (if r + 1 < rows then "\n" else "") end
    in String.concat (List.tabulate (rows, rowStr)) end
end
