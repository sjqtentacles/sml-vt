(* ansi.sig — ANSI/VT escape sequence parser and builders. *)

signature ANSI =
sig
  datatype color = Default | Idx of int | Rgb of int * int * int

  datatype fragment =
      Text of string
    | Sgr of int list
    | Cursor of { row : int option, col : int option }  (* CUP 'H' *)
    | CursorMove of { dir : char, n : int }              (* A/B/C/D/E/F/G *)
    | Erase of { what : char, n : int }                  (* J / K *)
    | Scroll of { up : bool, n : int }                   (* S / T *)
    | Save | Restore                                      (* s / u *)
    | Unknown of string     (* any other or incomplete CSI sequence, verbatim *)

  val parse  : string -> fragment list
  (* text only; no ESC byte is ever left in the result *)
  val strip  : string -> string
  val render : fragment list -> string

  (* SGR builders.  Negative parameters are written as 0; Idx and Rgb
     components are clamped to 0..255. *)
  val sgr   : int list -> string
  val fg    : color -> string
  val bg    : color -> string
  val reset : string
end
