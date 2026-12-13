module Pair = struct
  type t = int * int

  let compare (x1, y1) (x2, y2) =
    match Int.compare x1 x2 with 0 -> Int.compare y1 y2 | by_x -> by_x
end

module PairMap = Map.Make (Pair)

type t = bool PairMap.t

let width = 64
let height = 32
let make () = PairMap.empty
let set (x, y) value display = PairMap.add (x, y) value display

let get (x, y) display =
  Option.value ~default:false (PairMap.find_opt (x, y) display)

let flip position display = set position (not (get position display)) display
let clear _display = PairMap.empty
