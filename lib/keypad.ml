open Unsigned
open Uint

type t = uint16

let key_mask key =
  let index = key land 0xF in
  U16.Ops.(one lsl index)

let empty = U16.zero

let of_list keys =
  List.fold_left
    (fun keypad key -> U16.Ops.(keypad lor key_mask key))
    empty keys

let is_down key keypad = U16.Ops.(keypad land key_mask key <> zero)

let first_down keypad =
  List.find_opt (fun key -> is_down key keypad) (List.init 16 Fun.id)
