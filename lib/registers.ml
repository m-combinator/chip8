open Unsigned
open Uint
module RegMap = Map.Make (U8)

type t = uint8 RegMap.t

let index register = U8.Ops.(register land of_int 0xF)
let make () = RegMap.empty

let get register regs =
  Option.value ~default:U8.zero (RegMap.find_opt (index register) regs)

let set register value regs = RegMap.add (index register) value regs
