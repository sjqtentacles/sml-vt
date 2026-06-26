signature VT =
sig
  type cell = { ch : char, fg : Ansi.color, bg : Ansi.color,
                bold : bool, underline : bool, reverse : bool }
  type grid
  val empty    : int * int -> grid
  val dims     : grid -> int * int            (* (cols, rows) *)
  val cursor   : grid -> int * int            (* (col, row), 0-based *)
  val cellAt   : grid -> int * int -> cell    (* (col, row) *)
  val render   : grid -> string -> grid
  val toString : grid -> string               (* plain text, rows joined by '\n' *)
  val toAnsi   : grid -> string               (* colored cells with SGR runs *)
end
