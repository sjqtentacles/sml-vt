signature VT =
sig
  type grid = { cols : int, rows : int, cells : char array }
  val empty : int * int -> grid
  val render : grid -> string -> grid
  val toString : grid -> string
end
