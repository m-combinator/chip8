open Unsigned
open Uint

type t =
  | Sys_call of uint16
  | Clear_screen
  | Return
  | Jump_nnn of uint16
  | Call of uint16
  | Skip_if_eq_reg_nn of uint8 * uint8
  | Skip_if_ne_reg_nn of uint8 * uint8
  | Skip_if_eq_reg_reg of uint8 * uint8
  | Set_reg_nn of uint8 * uint8
  | Add_reg_nn of uint8 * uint8
  | Set_reg_reg of uint8 * uint8
  | Or_reg_reg of uint8 * uint8
  | And_reg_reg of uint8 * uint8
  | Xor_reg_reg of uint8 * uint8
  | Add_reg_reg of uint8 * uint8
  | Sub_reg_reg of uint8 * uint8
  | Shift_right_reg of uint8
  | Reverse_sub_reg_reg of uint8 * uint8
  | Shift_left_reg of uint8
  | Skip_if_ne_reg_reg of uint8 * uint8
  | Set_i_nnn of uint16
  | Jump_nnn_plus_v0 of uint16
  | Rand_reg_nn of uint8 * uint8
  | Draw of uint8 * uint8 * uint8
  | Skip_if_key_down_reg of uint8
  | Skip_if_key_up_reg of uint8
  | Set_reg_delay_timer of uint8
  | Wait_key_reg of uint8
  | Set_delay_timer_reg of uint8
  | Set_sound_timer_reg of uint8
  | Add_i_reg of uint8
  | Set_i_font_reg of uint8
  | Store_bcd_reg of uint8
  | Store_v0_to_reg of uint8
  | Load_v0_to_reg of uint8
  | Unhandled of uint16

let nibbles opcode =
  let nibble shift = U16.to_int U16.Ops.((opcode lsr shift) land of_int 0xF) in
  (nibble 12, nibble 8, nibble 4, nibble 0)

let decode opcode =
  let nn = U8.of_u16 opcode in
  let nnn = U16.Ops.(opcode land of_int 0xFFF) in
  match nibbles opcode with
  | 0, 0, 0xE, 0 -> Clear_screen
  | 0, 0, 0xE, 0xE -> Return
  | 0, _, _, _ -> Sys_call nnn
  | 1, _, _, _ -> Jump_nnn nnn
  | 2, _, _, _ -> Call nnn
  | 3, x, _, _ -> Skip_if_eq_reg_nn (U8.of_int x, nn)
  | 4, x, _, _ -> Skip_if_ne_reg_nn (U8.of_int x, nn)
  | 5, x, y, 0 -> Skip_if_eq_reg_reg (U8.of_int x, U8.of_int y)
  | 6, x, _, _ -> Set_reg_nn (U8.of_int x, nn)
  | 7, x, _, _ -> Add_reg_nn (U8.of_int x, nn)
  | 8, x, y, 0 -> Set_reg_reg (U8.of_int x, U8.of_int y)
  | 8, x, y, 1 -> Or_reg_reg (U8.of_int x, U8.of_int y)
  | 8, x, y, 2 -> And_reg_reg (U8.of_int x, U8.of_int y)
  | 8, x, y, 3 -> Xor_reg_reg (U8.of_int x, U8.of_int y)
  | 8, x, y, 4 -> Add_reg_reg (U8.of_int x, U8.of_int y)
  | 8, x, y, 5 -> Sub_reg_reg (U8.of_int x, U8.of_int y)
  | 8, x, _, 6 -> Shift_right_reg (U8.of_int x)
  | 8, x, y, 7 -> Reverse_sub_reg_reg (U8.of_int x, U8.of_int y)
  | 8, x, _, 0xE -> Shift_left_reg (U8.of_int x)
  | 9, x, y, 0 -> Skip_if_ne_reg_reg (U8.of_int x, U8.of_int y)
  | 0xA, _, _, _ -> Set_i_nnn nnn
  | 0xB, _, _, _ -> Jump_nnn_plus_v0 nnn
  | 0xC, x, _, _ -> Rand_reg_nn (U8.of_int x, nn)
  | 0xD, x, y, n -> Draw (U8.of_int x, U8.of_int y, U8.of_int n)
  | 0xE, x, 9, 0xE -> Skip_if_key_down_reg (U8.of_int x)
  | 0xE, x, 0xA, 1 -> Skip_if_key_up_reg (U8.of_int x)
  | 0xF, x, 0, 7 -> Set_reg_delay_timer (U8.of_int x)
  | 0xF, x, 0, 0xA -> Wait_key_reg (U8.of_int x)
  | 0xF, x, 1, 5 -> Set_delay_timer_reg (U8.of_int x)
  | 0xF, x, 1, 8 -> Set_sound_timer_reg (U8.of_int x)
  | 0xF, x, 1, 0xE -> Add_i_reg (U8.of_int x)
  | 0xF, x, 2, 9 -> Set_i_font_reg (U8.of_int x)
  | 0xF, x, 3, 3 -> Store_bcd_reg (U8.of_int x)
  | 0xF, x, 5, 5 -> Store_v0_to_reg (U8.of_int x)
  | 0xF, x, 6, 5 -> Load_v0_to_reg (U8.of_int x)
  | _ -> Unhandled opcode

let of_nibbles a x y n =
  U16.of_int
    ((a lsl 12)
    lor ((x land 0xF) lsl 8)
    lor ((y land 0xF) lsl 4)
    lor (n land 0xF))

let encode opcode =
  let int_of = U8.to_int in
  let with_nnn a nnn =
    U16.of_int ((a lsl 12) lor (U16.to_int nnn land 0xFFF))
  in
  let with_nn a x nn = of_nibbles a (int_of x) (int_of nn lsr 4) (int_of nn) in
  match opcode with
  | Clear_screen -> U16.of_int 0x00E0
  | Return -> U16.of_int 0x00EE
  | Sys_call nnn -> with_nnn 0 nnn
  | Jump_nnn nnn -> with_nnn 1 nnn
  | Call nnn -> with_nnn 2 nnn
  | Skip_if_eq_reg_nn (x, nn) -> with_nn 3 x nn
  | Skip_if_ne_reg_nn (x, nn) -> with_nn 4 x nn
  | Skip_if_eq_reg_reg (x, y) -> of_nibbles 5 (int_of x) (int_of y) 0
  | Set_reg_nn (x, nn) -> with_nn 6 x nn
  | Add_reg_nn (x, nn) -> with_nn 7 x nn
  | Set_reg_reg (x, y) -> of_nibbles 8 (int_of x) (int_of y) 0
  | Or_reg_reg (x, y) -> of_nibbles 8 (int_of x) (int_of y) 1
  | And_reg_reg (x, y) -> of_nibbles 8 (int_of x) (int_of y) 2
  | Xor_reg_reg (x, y) -> of_nibbles 8 (int_of x) (int_of y) 3
  | Add_reg_reg (x, y) -> of_nibbles 8 (int_of x) (int_of y) 4
  | Sub_reg_reg (x, y) -> of_nibbles 8 (int_of x) (int_of y) 5
  | Shift_right_reg x -> of_nibbles 8 (int_of x) 0 6
  | Reverse_sub_reg_reg (x, y) -> of_nibbles 8 (int_of x) (int_of y) 7
  | Shift_left_reg x -> of_nibbles 8 (int_of x) 0 0xE
  | Skip_if_ne_reg_reg (x, y) -> of_nibbles 9 (int_of x) (int_of y) 0
  | Set_i_nnn nnn -> with_nnn 0xA nnn
  | Jump_nnn_plus_v0 nnn -> with_nnn 0xB nnn
  | Rand_reg_nn (x, nn) -> with_nn 0xC x nn
  | Draw (x, y, n) -> of_nibbles 0xD (int_of x) (int_of y) (int_of n)
  | Skip_if_key_down_reg x -> of_nibbles 0xE (int_of x) 9 0xE
  | Skip_if_key_up_reg x -> of_nibbles 0xE (int_of x) 0xA 1
  | Set_reg_delay_timer x -> of_nibbles 0xF (int_of x) 0 7
  | Wait_key_reg x -> of_nibbles 0xF (int_of x) 0 0xA
  | Set_delay_timer_reg x -> of_nibbles 0xF (int_of x) 1 5
  | Set_sound_timer_reg x -> of_nibbles 0xF (int_of x) 1 8
  | Add_i_reg x -> of_nibbles 0xF (int_of x) 1 0xE
  | Set_i_font_reg x -> of_nibbles 0xF (int_of x) 2 9
  | Store_bcd_reg x -> of_nibbles 0xF (int_of x) 3 3
  | Store_v0_to_reg x -> of_nibbles 0xF (int_of x) 5 5
  | Load_v0_to_reg x -> of_nibbles 0xF (int_of x) 6 5
  | Unhandled code -> code
