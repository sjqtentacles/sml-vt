signature VT =
sig
  type cell = { ch : char, fg : Ansi.color, bg : Ansi.color,
                bold : bool, underline : bool, reverse : bool }
  type grid
  (* Raised by `empty` for a negative size or more than 2^31-1 cells. *)
  exception Dimensions
  val empty    : int * int -> grid            (* (cols, rows) *)
  val dims     : grid -> int * int            (* (cols, rows) *)
  val cursor   : grid -> int * int            (* (col, row), 0-based *)
  val cellAt   : grid -> int * int -> cell    (* (col, row) *)
  val render   : grid -> string -> grid
  val toString : grid -> string               (* plain text, rows joined by '\n' *)
  val toAnsi   : grid -> string               (* colored cells with SGR runs *)
end
