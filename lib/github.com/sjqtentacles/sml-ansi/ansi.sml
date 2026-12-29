(* ansi.sml — ANSI/VT escape sequence parser, renderer, and SGR builders. *)

structure Ansi :> ANSI =
struct
  datatype color = Default | Idx of int | Rgb of int * int * int

  datatype fragment =
      Text of string
    | Sgr of int list
    | Cursor of { row : int option, col : int option }
    | CursorMove of { dir : char, n : int }
    | Erase of { what : char, n : int }
    | Scroll of { up : bool, n : int }
    | Save | Restore
    | Unknown of string

  (* One parameter field.  An empty field stands for the function's default. *)
  datatype param = Empty | Num of int | TooBig

  (* `f` is all digits.  Int.fromString RAISES Overflow past the fixed Int width
     (32-bit on MLton, 63-bit on Poly/ML), which would crash the parser on MLton
     and diverge from Poly/ML; parsing via IntInf with a range check keeps it
     total and byte-identical. *)
  fun parseParam "" = Empty
    | parseParam f =
        case IntInf.fromString f of
            SOME n => if n <= 2147483647 then Num (IntInf.toInt n) else TooBig
          | NONE => Empty

  (* The fields of a ';'-separated parameter list, in place; "" has none. *)
  fun parseParams "" = []
    | parseParams s = List.map parseParam (String.fields (fn c => c = #";") s)

  (* Plain ECMA-48 parameters.  Private markers (< = > ?), ':' sub-parameters
     and intermediate bytes all select a different function. *)
  fun isPlain body = CharVector.all (fn c => Char.isDigit c orelse c = #";") body

  (* A position or count: empty and oversized both mean "use the default". *)
  fun numOpt (Num n) = SOME n
    | numOpt _ = NONE

  (* An empty SGR parameter is 0; an oversized one selects nothing: dropped. *)
  fun sgrParam (Num n) = SOME n
    | sgrParam Empty = SOME 0
    | sgrParam TooBig = NONE

  fun parse s =
    let
      val n = String.size s
      fun loop (i, textAcc, acc) =
        if i >= n then (case textAcc of "" => rev acc | t => rev (Text t :: acc))
        else if String.sub (s, i) = #"\027" andalso i + 1 < n andalso String.sub (s, i + 1) = #"[" then
          let
            (* parameter and intermediate bytes, 0x20-0x3F *)
            fun scan j =
              if j < n andalso String.sub (s, j) >= #" " andalso String.sub (s, j) <= #"?"
              then scan (j + 1) else j
            val j = scan (i + 2)
            (* A final byte is 0x40-0x7E.  Anything else (or the end of input)
               cuts the sequence short: keep it verbatim, up to that byte. *)
            val final =
              if j < n andalso String.sub (s, j) >= #"@" andalso String.sub (s, j) <= #"~"
              then SOME (String.sub (s, j)) else NONE
            val next = if isSome final then j + 1 else j
            val body = String.substring (s, i + 2, j - i - 2)
            val raw = String.substring (s, i, next - i)
            val params = if isPlain body then parseParams body else []
            fun nth k = if k < List.length params then numOpt (List.nth (params, k)) else NONE
            val firstOr1 = getOpt (nth 0, 1)
            val firstOr0 = getOpt (nth 0, 0)
            val fr =
              if not (isPlain body) then Unknown raw else
              case getOpt (final, #"\000") of
                  #"m" => Sgr (List.mapPartial sgrParam params)
                | #"H" => Cursor { row = nth 0, col = nth 1 }
                | #"f" => Cursor { row = nth 0, col = nth 1 }
                | #"A" => CursorMove { dir = #"A", n = firstOr1 }
                | #"B" => CursorMove { dir = #"B", n = firstOr1 }
                | #"C" => CursorMove { dir = #"C", n = firstOr1 }
                | #"D" => CursorMove { dir = #"D", n = firstOr1 }
                | #"E" => CursorMove { dir = #"E", n = firstOr1 }
                | #"F" => CursorMove { dir = #"F", n = firstOr1 }
                | #"G" => CursorMove { dir = #"G", n = firstOr1 }
                | #"J" => Erase { what = #"J", n = firstOr0 }
                | #"K" => Erase { what = #"K", n = firstOr0 }
                | #"S" => Scroll { up = true,  n = firstOr1 }
                | #"T" => Scroll { up = false, n = firstOr1 }
                | #"s" => Save
                | #"u" => Restore
                | _ => Unknown raw
            val textFrag = case textAcc of "" => [] | t => [Text t]
          in loop (next, "", fr :: textFrag @ acc) end
        else loop (i + 1, textAcc ^ str (String.sub (s, i)), acc)
    in loop (0, "", []) end

  (* An ESC left in Text could join with what follows it into a new sequence
     once the fragments between them are gone, so none is kept. *)
  fun strip s =
    let
      fun noEsc t = String.translate (fn #"\027" => "" | c => str c) t
      fun onlyText (Text t, acc) = noEsc t ^ acc | onlyText (_, acc) = acc
    in List.foldr onlyText "" (parse s) end

  val esc = "\027["

  (* A parameter is written in digits only, so a negative one is sent as 0
     (Int.toString would write '~', which ends a control sequence). *)
  fun param n = if n < 0 then "0" else Int.toString n

  fun sgr nums = esc ^ String.concatWith ";" (List.map param nums) ^ "m"

  fun renderFragment fr =
    case fr of
        Text t => t
      | Sgr nums => sgr nums
      | Cursor { row = NONE, col = NONE } => esc ^ "H"
      | Cursor { row = SOME r, col = NONE } => esc ^ param r ^ "H"
      | Cursor { row = NONE, col = SOME c } => esc ^ ";" ^ param c ^ "H"
      | Cursor { row = SOME r, col = SOME c } => esc ^ param r ^ ";" ^ param c ^ "H"
      | CursorMove { dir, n } => esc ^ param n ^ String.str dir
      | Erase { what, n } => esc ^ param n ^ String.str what
      | Scroll { up, n } => esc ^ param n ^ (if up then "S" else "T")
      | Save => esc ^ "s"
      | Restore => esc ^ "u"
      | Unknown raw => raw

  fun render frags = String.concat (List.map renderFragment frags)

  (* ---- SGR builders ---- *)
  fun byte k = if k < 0 then 0 else if k > 255 then 255 else k

  (* base = 30 (fg) or 40 (bg); colorParams maps a color to its SGR params *)
  fun colorParams (base, color) =
    case color of
        Default => [base + 9]                                  (* 39 / 49 *)
      | Idx i =>
          let val k = byte i in
            if k <= 7 then [base + k]                          (* standard 30-37 / 40-47 *)
            else if k <= 15 then [base + 60 + (k - 8)]         (* bright 90-97 / 100-107 *)
            else [base + 8, 5, k]                              (* 256-color: 38;5;n / 48;5;n *)
          end
      | Rgb (r, g, b) => [base + 8, 2, byte r, byte g, byte b]

  fun fg color = sgr (colorParams (30, color))
  fun bg color = sgr (colorParams (40, color))

  val reset = sgr [0]
end
