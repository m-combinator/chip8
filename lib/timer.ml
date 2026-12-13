open Unsigned
open Uint

type t = uint8

let make seed = seed
let decrement timer = if U8.is_zero timer then timer else U8.pred timer
let get_value timer = timer
let set_value _timer value = value
