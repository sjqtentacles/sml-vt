structure Vt :> VT =
struct
  type cell = { ch : char, fg : Ansi.color, bg : Ansi.color,
                bold : bool, underline : bool, reverse : bool }

  type pen = { fg : Ansi.color, bg : Ansi.color,
               bold : bool, underline : bool, reverse : bool }

  type grid = { cols : int, rows : int, cells : cell array,
                row : int ref, col : int ref, pen : pen ref,
                wrap : bool ref,        (* last column written, wrap deferred *)
                pending : string ref }  (* unfinished escape sequence *)

  val defaultPen : pen =
    { fg = Ansi.Default, bg = Ansi.Default, bold = false, underline = false, reverse = false }

  fun blankCell () : cell =
    { ch = #" ", fg = Ansi.Default, bg = Ansi.Default,
      bold = false, underline = false, reverse = false }

  fun penToCell (ch, p : pen) : cell =
    { ch = ch, fg = #fg p, bg = #bg p, bold = #bold p,
      underline = #underline p, reverse = #reverse p }

  exception Dimensions

  (* A size of 0 is allowed: such a grid has no cells and ignores input. *)
  fun empty (cols, rows) : grid =
    if cols < 0 orelse rows < 0
       orelse IntInf.fromInt cols * IntInf.fromInt rows > 2147483647
    then raise Dimensions
    else
      { cols = cols, rows = rows,
        cells = Array.array (cols * rows, blankCell ()),
        row = ref 0, col = ref 0, pen = ref defaultPen,
        wrap = ref false, pending = ref "" }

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

  (* scroll the screen down by one line: copy rows 0..rows-2 to 1..rows-1, blank first *)
  fun scrollDown ({ cols, rows, cells, ... } : grid) =
    let
      fun copy r =
        if r < 1 then ()
        else
          (List.app
             (fn c => Array.update (cells, idx (cols, c, r), Array.sub (cells, idx (cols, c, r - 1))))
             (List.tabulate (cols, fn c => c));
           copy (r - 1))
      val () = copy (rows - 1)
    in
      List.app (fn c => Array.update (cells, idx (cols, c, 0), blankCell ()))
        (List.tabulate (cols, fn c => c))
    end

  fun isByte k = k >= 0 andalso k <= 255

  (* apply a list of SGR parameters to the active pen; ESC[m is ESC[0m *)
  fun applySgr (_ : pen, []) = defaultPen
    | applySgr (p, codes) =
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
          | 38 :: 5 :: k :: rest =>
              step (if isByte k
                    then { fg = Ansi.Idx k, bg = #bg p, bold = #bold p, underline = #underline p, reverse = #reverse p }
                    else p, rest)
          | 38 :: 2 :: r :: g :: b :: rest =>
              step (if isByte r andalso isByte g andalso isByte b
                    then { fg = Ansi.Rgb (r,g,b), bg = #bg p, bold = #bold p, underline = #underline p, reverse = #reverse p }
                    else p, rest)
          | 48 :: 5 :: k :: rest =>
              step (if isByte k
                    then { fg = #fg p, bg = Ansi.Idx k, bold = #bold p, underline = #underline p, reverse = #reverse p }
                    else p, rest)
          | 48 :: 2 :: r :: g :: b :: rest =>
              step (if isByte r andalso isByte g andalso isByte b
                    then { fg = #fg p, bg = Ansi.Rgb (r,g,b), bold = #bold p, underline = #underline p, reverse = #reverse p }
                    else p, rest)
          | 38 :: _ => p  (* malformed colour: its operands are not codes *)
          | 48 :: _ => p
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
      val { cols, rows, cells, row, col, pen, wrap, pending } = g
      val noCells = cols = 0 orelse rows = 0
      fun clampCursor () =
        (if !col < 0 then col := 0 else ();
         if !row < 0 then row := 0 else ();
         if !col >= cols then col := cols - 1 else ();
         if !row >= rows then row := rows - 1 else ())
      (* No parameter needs to exceed the grid; clamping first keeps the
         cursor arithmetic below from overflowing. *)
      val limit = Int.max (cols, rows)
      fun clampParam n = Int.max (~limit, Int.min (n, limit))
      fun newline () =
        (wrap := false; row := !row + 1; col := 0;
         if !row >= rows then (scrollUp g; row := rows - 1) else ())
      fun writeChar c =
        if noCells then () else
        case Char.ord c of
            8 => (wrap := false; col := Int.max (!col - 1, 0))
          | 9 => (wrap := false; col := Int.min ((!col div 8 + 1) * 8, cols - 1))
          | 10 => newline ()
          | 11 => newline ()
          | 12 => newline ()
          | 13 => (wrap := false; col := 0)
          | 127 => ()
          | k =>
              if k < 32 then ()
              else
                (* The cursor stays on the last column once it is written; the
                   next printable character is what wraps. *)
                (if !wrap then newline () else ();
                 Array.update (cells, idx (cols, !col, !row), penToCell (c, !pen));
                 if !col >= cols - 1 then wrap := true else col := !col + 1)
      fun eraseScreen mode =
        (* mode 0: cursor to end; 1: start to cursor; 2, 3: whole screen *)
        let
          val last = cols * rows - 1
          val here = idx (cols, !col, !row)
          val (lo, hi) =
            case mode of
                0 => (here, last)
              | 1 => (0, here)
              | 2 => (0, last)
              | 3 => (0, last)
              | _ => (0, ~1)
        in
          List.app (fn i => Array.update (cells, i, blankCell ()))
            (List.tabulate (Int.max (hi - lo + 1, 0), fn k => lo + k))
        end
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
        if noCells then () else
        case fr of
            Ansi.Text _ => ()  (* only control sequences are handed to Ansi *)
          | Ansi.Sgr codes => pen := applySgr (!pen, codes)
          | Ansi.Cursor { row = r, col = c } =>
              (* CUP is 1-based; ESC[H homes to (0,0) *)
              (wrap := false;
               case r of SOME rv => row := clampParam rv - 1 | NONE => row := 0;
               case c of SOME cv => col := clampParam cv - 1 | NONE => col := 0;
               clampCursor ())
          | Ansi.CursorMove { dir, n = param } =>
              (* 0 means the default, 1; a CHA of 0 is column 1 as well *)
              let val n = Int.max (clampParam param, 1) in
              (wrap := false;
               case dir of
                   #"A" => row := !row - n
                 | #"B" => row := !row + n
                 | #"C" => col := !col + n
                 | #"D" => col := !col - n
                 | #"E" => (row := !row + n; col := 0)
                 | #"F" => (row := !row - n; col := 0)
                 | #"G" => col := n - 1
                 | _ => ();
               clampCursor ())
              end
          | Ansi.Erase { what, n } =>
              (wrap := false;
               case what of #"J" => eraseScreen n | #"K" => eraseLine n | _ => ())
          | Ansi.Scroll { up, n } =>
              List.app (fn _ => if up then scrollUp g else scrollDown g)
                (List.tabulate (Int.max (Int.min (n, rows), 1), fn k => k))
          | Ansi.Save => ()
          | Ansi.Restore => ()
          | Ansi.Unknown _ => ()

      (* One complete control sequence ESC [ body final. Private sequences
         (body starting with one of < = > ?) are not the standard ones with the
         same final byte, so they are ignored; the exception is ESC[?J and
         ESC[?K, which erase like ESC[J and ESC[K on a grid without protected
         cells. *)
      fun csi (body, final) =
        let
          val private = body <> "" andalso Char.contains "<=>?" (String.sub (body, 0))
          (* Colon-form colours (38:5:n, 38:2:...) are not supported. Ansi
             would reduce one to a bare 38, which takes the codes after it for
             operands, so they are taken out here. *)
          fun colonColour f =
            String.isPrefix "38:" f orelse String.isPrefix "48:" f
          (* Ansi deletes parameters that are empty or too large for it, which
             moves the later ones up, so write out the default for an empty one
             and cap a large one. *)
          val default =
            if Char.contains "mJK" final then "0" else "1"
          fun param f =
            if f = "" then default
            else if CharVector.all Char.isDigit f
                    andalso (case IntInf.fromString f of
                                 SOME n => n > 2147483647 | NONE => false)
            then "2147483647"
            else f
          fun params b =
            let val fs = String.fields (fn c => c = #";") b
            in
              String.concatWith ";"
                (List.map param
                   (if final = #"m" then List.filter (not o colonColour) fs else fs))
            end
          fun run b =
            case Ansi.parse ("\027[" ^ params b ^ String.str final) of
                (* what is left was not numbers, or was taken out here *)
                [Ansi.Sgr []] => if CharVector.exists Char.isDigit b then ()
                                 else handle_ (Ansi.Sgr [])
              | frs => List.app handle_ frs
        in
          if not (Char.isAlpha final) then ()
          else if private then
            if String.sub (body, 0) = #"?" andalso (final = #"J" orelse final = #"K")
            then run (String.extract (body, 1, NONE)) else ()
          else run body
        end

      val s = !pending ^ s
      val () = pending := ""
      val n = String.size s
      fun byte i = Char.ord (String.sub (s, i))

      (* Text, controls and escape sequences from i on. A sequence cut off by
         the end of the input is kept in `pending` for the next render. *)
      fun ground i =
        if i >= n then ()
        else if byte i = 27 then escape (i + 1)
        else (writeChar (String.sub (s, i)); ground (i + 1))
      and escape i =
        if i >= n then pending := "\027"
        else
          case String.sub (s, i) of
              #"[" => control (i + 1, i + 1)
            | #"]" => skipString (i, i + 1)   (* OSC *)
            | #"P" => skipString (i, i + 1)   (* DCS *)
            | #"_" => skipString (i, i + 1)   (* APC *)
            | #"^" => skipString (i, i + 1)   (* PM *)
            | #"X" => skipString (i, i + 1)   (* SOS *)
            | _ => skipShort (i, i)
      (* ESC, any intermediates 0x20-0x2F, one final byte: ignored *)
      and skipShort (start, i) =
        if i >= n then pending := "\027" ^ String.extract (s, start, NONE)
        else if byte i < 32 then ground i
        else if byte i < 48 then skipShort (start, i + 1)
        else ground (i + 1)
      and control (start, i) =
        if i >= n then pending := "\027[" ^ String.extract (s, start, NONE)
        else if byte i < 32 orelse byte i > 126 then ground i  (* aborted *)
        else if byte i < 64 then control (start, i + 1)
        else (csi (String.substring (s, start, i - start), String.sub (s, i));
              ground (i + 1))
      (* A string runs to BEL or ESC \; CAN, SUB or another escape sequence
         abort it. Its text is dropped, so only its introducer is pending. *)
      and skipString (start, i) =
        if i >= n then pending := "\027" ^ String.str (String.sub (s, start))
        else
          case byte i of
              7 => ground (i + 1)
            | 24 => ground (i + 1)
            | 26 => ground (i + 1)
            | 27 =>
                if i + 1 >= n
                then pending := "\027" ^ String.str (String.sub (s, start)) ^ "\027"
                else if String.sub (s, i + 1) = #"\\" then ground (i + 2)
                else ground i
            | _ => skipString (start, i + 1)
    in
      ground 0; g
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
