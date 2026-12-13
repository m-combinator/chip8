open Unsigned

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

val decode : uint16 -> t
val encode : t -> uint16
