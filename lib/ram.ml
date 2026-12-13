open Unsigned
open Uint
module AddrMap = Map.Make (U16)

type t = uint8 AddrMap.t

let make () = AddrMap.empty
let mask_12 addr = U16.Ops.(addr land of_int 0xFFF)

let get addr ram =
  Option.value ~default:U8.zero (AddrMap.find_opt (mask_12 addr) ram)

let set addr value ram = AddrMap.add (mask_12 addr) value ram
