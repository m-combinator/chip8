open Opcode
open Uint

let with_pc addr (state : State.t) = { state with pc = addr }

let advance_pc bytes (state : State.t) =
  with_pc (U16.add_int state.pc bytes) state

let i_plus (state : State.t) offset = U16.add_int state.i offset

let clear_screen (state : State.t) =
  { state with display = Display.clear state.display }

let return (state : State.t) =
  match Stack.pop state.stack with
  | Some (new_stack, top) -> with_pc top { state with stack = new_stack }
  | None ->
      let address = U16.to_int (U16.add_int state.pc (-2)) in
      failwith
        (Printf.sprintf "Return (00EE) with an empty stack at 0x%03X" address)

let call (state : State.t) addr =
  let new_stack = Stack.push state.pc state.stack in
  with_pc addr { state with stack = new_stack }

let jump state addr = with_pc addr state
let get_reg reg (state : State.t) = Registers.get reg state.v

let set_reg reg value (state : State.t) =
  { state with v = Registers.set reg value state.v }

let vf = U8.of_int 0xF

let set_reg_with_flag reg result flag state =
  set_reg vf (U8.of_bool flag) (set_reg reg result state)

let skip_next state = advance_pc 2 state
let skip_if cond state = if cond then skip_next state else state

let skip_if_eq_reg_nn reg nn state =
  skip_if U8.Ops.(get_reg reg state = nn) state

let skip_if_ne_reg_nn reg nn state =
  skip_if U8.Ops.(get_reg reg state <> nn) state

let skip_if_eq_reg_reg reg_x reg_y state =
  skip_if U8.Ops.(get_reg reg_x state = get_reg reg_y state) state

let skip_if_ne_reg_reg reg_x reg_y state =
  skip_if U8.Ops.(get_reg reg_x state <> get_reg reg_y state) state

let add_reg_nn reg nn state = set_reg reg U8.Ops.(get_reg reg state + nn) state
let set_reg_reg reg_x reg_y state = set_reg reg_x (get_reg reg_y state) state

let bitwise op reg_x reg_y state =
  set_reg reg_x (op (get_reg reg_x state) (get_reg reg_y state)) state

let add_reg_reg reg_x reg_y state =
  let sum = U8.to_int (get_reg reg_x state) + U8.to_int (get_reg reg_y state) in
  set_reg_with_flag reg_x (U8.of_int (sum land 0xFF)) (sum > 0xFF) state

let sub_into reg minuend subtrahend state =
  let minuend = U8.to_int minuend and subtrahend = U8.to_int subtrahend in
  set_reg_with_flag reg
    (U8.of_int ((minuend - subtrahend) land 0xFF))
    (minuend >= subtrahend) state

let sub_reg_reg reg_x reg_y state =
  sub_into reg_x (get_reg reg_x state) (get_reg reg_y state) state

let reverse_sub_reg_reg reg_x reg_y state =
  sub_into reg_x (get_reg reg_y state) (get_reg reg_x state) state

let shift_right_reg reg state =
  let value = U8.to_int (get_reg reg state) in
  set_reg_with_flag reg (U8.of_int (value lsr 1)) (value land 1 = 1) state

let shift_left_reg reg state =
  let value = U8.to_int (get_reg reg state) in
  set_reg_with_flag reg
    (U8.of_int ((value lsl 1) land 0xFF))
    (value land 0x80 <> 0)
    state

let set_i_nnn nnn (state : State.t) = { state with i = nnn }

let jump_nnn_plus_v0 nnn state =
  jump state U16.Ops.(nnn + of_u8 (get_reg U8.zero state))

let rand_reg_nn reg nn state =
  set_reg reg U8.Ops.(of_int (Random.int 256) land nn) state

let draw reg_x reg_y rows (state : State.t) =
  let start_x = U8.to_int (get_reg reg_x state) mod Display.width in
  let start_y = U8.to_int (get_reg reg_y state) mod Display.height in
  let pixels =
    List.init (U8.to_int rows) Fun.id
    |> List.concat_map (fun row ->
        let byte = U8.to_int (Ram.get (i_plus state row) state.ram) in
        List.init 8 Fun.id
        |> List.filter_map (fun col ->
            let px = start_x + col and py = start_y + row in
            if
              byte land (0x80 lsr col) <> 0
              && px < Display.width && py < Display.height
            then Some (px, py)
            else None))
  in
  let collided =
    List.exists (fun pixel -> Display.get pixel state.display) pixels
  in
  let display = List.fold_left (Fun.flip Display.flip) state.display pixels in
  set_reg vf (U8.of_bool collided) { state with display }

let key_down reg (state : State.t) =
  Keypad.is_down (U8.to_int (get_reg reg state)) state.keys

let skip_if_key_down_reg reg state = skip_if (key_down reg state) state
let skip_if_key_up_reg reg state = skip_if (not (key_down reg state)) state

let wait_key_reg reg (state : State.t) =
  match Keypad.first_down state.keys with
  | Some key -> set_reg reg (U8.of_int key) state
  | None -> advance_pc (-2) state

let set_reg_delay_timer reg (state : State.t) =
  set_reg reg (Timer.get_value state.delay_timer) state

let set_delay_timer_reg reg (state : State.t) =
  {
    state with
    delay_timer = Timer.set_value state.delay_timer (get_reg reg state);
  }

let set_sound_timer_reg reg (state : State.t) =
  {
    state with
    sound_timer = Timer.set_value state.sound_timer (get_reg reg state);
  }

let add_i_reg reg (state : State.t) =
  { state with i = U16.Ops.(state.i + of_u8 (get_reg reg state)) }

let set_i_font_reg reg (state : State.t) =
  let digit = U8.to_int (get_reg reg state) land 0xF in
  { state with i = U16.of_int (State.font_address + (5 * digit)) }

let write_from_i bytes (state : State.t) =
  let ram, _ =
    List.fold_left
      (fun (ram, offset) byte ->
        (Ram.set (i_plus state offset) byte ram, offset + 1))
      (state.ram, 0) bytes
  in
  { state with ram }

let store_bcd_reg reg state =
  let value = U8.to_int (get_reg reg state) in
  write_from_i
    (List.map U8.of_int [ value / 100; value / 10 mod 10; value mod 10 ])
    state

let regs_up_to last_reg = List.init (U8.to_int last_reg + 1) U8.of_int

let store_v0_to_reg last_reg state =
  write_from_i
    (List.map (fun reg -> get_reg reg state) (regs_up_to last_reg))
    state

let load_v0_to_reg last_reg (state : State.t) =
  List.fold_left
    (fun acc reg ->
      set_reg reg (Ram.get (i_plus state (U8.to_int reg)) state.ram) acc)
    state (regs_up_to last_reg)

let fetch (state : State.t) =
  let byte offset =
    U16.of_u8 (Ram.get (U16.add_int state.pc offset) state.ram)
  in
  let opcode = U16.Ops.((byte 0 lsl 8) lor byte 1) in
  (advance_pc 2 state, Opcode.decode opcode)

let execute state opcode =
  match opcode with
  | Sys_call _ -> state
  | Clear_screen -> clear_screen state
  | Return -> return state
  | Jump_nnn addr -> jump state addr
  | Call addr -> call state addr
  | Skip_if_eq_reg_nn (reg, nn) -> skip_if_eq_reg_nn reg nn state
  | Skip_if_ne_reg_nn (reg, nn) -> skip_if_ne_reg_nn reg nn state
  | Skip_if_eq_reg_reg (reg_x, reg_y) -> skip_if_eq_reg_reg reg_x reg_y state
  | Set_reg_nn (reg, nn) -> set_reg reg nn state
  | Add_reg_nn (reg, nn) -> add_reg_nn reg nn state
  | Set_reg_reg (reg_x, reg_y) -> set_reg_reg reg_x reg_y state
  | Or_reg_reg (reg_x, reg_y) -> bitwise U8.logor reg_x reg_y state
  | And_reg_reg (reg_x, reg_y) -> bitwise U8.logand reg_x reg_y state
  | Xor_reg_reg (reg_x, reg_y) -> bitwise U8.logxor reg_x reg_y state
  | Add_reg_reg (reg_x, reg_y) -> add_reg_reg reg_x reg_y state
  | Sub_reg_reg (reg_x, reg_y) -> sub_reg_reg reg_x reg_y state
  | Shift_right_reg reg -> shift_right_reg reg state
  | Reverse_sub_reg_reg (reg_x, reg_y) -> reverse_sub_reg_reg reg_x reg_y state
  | Shift_left_reg reg -> shift_left_reg reg state
  | Skip_if_ne_reg_reg (reg_x, reg_y) -> skip_if_ne_reg_reg reg_x reg_y state
  | Set_i_nnn nnn -> set_i_nnn nnn state
  | Jump_nnn_plus_v0 nnn -> jump_nnn_plus_v0 nnn state
  | Rand_reg_nn (reg, nn) -> rand_reg_nn reg nn state
  | Draw (reg_x, reg_y, rows) -> draw reg_x reg_y rows state
  | Skip_if_key_down_reg reg -> skip_if_key_down_reg reg state
  | Skip_if_key_up_reg reg -> skip_if_key_up_reg reg state
  | Set_reg_delay_timer reg -> set_reg_delay_timer reg state
  | Wait_key_reg reg -> wait_key_reg reg state
  | Set_delay_timer_reg reg -> set_delay_timer_reg reg state
  | Set_sound_timer_reg reg -> set_sound_timer_reg reg state
  | Add_i_reg reg -> add_i_reg reg state
  | Set_i_font_reg reg -> set_i_font_reg reg state
  | Store_bcd_reg reg -> store_bcd_reg reg state
  | Store_v0_to_reg last_reg -> store_v0_to_reg last_reg state
  | Load_v0_to_reg last_reg -> load_v0_to_reg last_reg state
  | Unhandled raw ->
      failwith (Printf.sprintf "Unhandled opcode 0x%04X" (U16.to_int raw))

let step state =
  let new_state, opcode = fetch state in
  execute new_state opcode

let run_steps_per_frame steps state =
  let rec go remaining state =
    if remaining = 0 then state else go (remaining - 1) (step state)
  in
  go steps state

let tick_timers (state : State.t) =
  {
    state with
    delay_timer = Timer.decrement state.delay_timer;
    sound_timer = Timer.decrement state.sound_timer;
  }
