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
