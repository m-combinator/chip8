open Chip8
open Unsigned

(* --- Alcotest helpers --------------------------------------------------- *)

let test name body = Alcotest.test_case name `Quick body
let check_int = Alcotest.(check int)
let check_bool = Alcotest.(check bool)

(* Like [int], but failures print values in hex (addresses, bytes, PC). *)
let hex =
  Alcotest.testable (fun ppf value -> Format.fprintf ppf "0x%X" value) ( = )

let check_hex = Alcotest.check hex

(* Opcode.t has no printer, so failures show a placeholder; equality is structural. *)
let opcode =
  Alcotest.testable (fun ppf _ -> Format.pp_print_string ppf "<opcode>") ( = )

let expect_failure name run =
  match run () with
  | _ -> Alcotest.failf "%s: expected a Failure exception" name
  | exception Failure _ -> ()

(* --- Emulator helpers ---------------------------------------------------- *)

let u8 = UInt8.of_int
let u16 = UInt16.of_int
let execute = Cpu.execute
let initial = State.make ()

let reg index (state : State.t) =
  UInt8.to_int (Registers.get (u8 index) state.v)

let pc (state : State.t) = UInt16.to_int state.pc
let i_reg (state : State.t) = UInt16.to_int state.i
let mem addr (state : State.t) = UInt8.to_int (Ram.get (u16 addr) state.ram)
let set reg value state = execute state (Opcode.Set_reg_nn (u8 reg, u8 value))

let poke addr bytes (state : State.t) =
  let ram, _ =
    List.fold_left
      (fun (ram, address) byte ->
        (Ram.set (u16 address) (u8 byte) ram, address + 1))
      (state.ram, addr) bytes
  in
  { state with ram }

let lit_pixels (state : State.t) =
  let count = ref 0 in
  for x = 0 to Display.width - 1 do
    for y = 0 to Display.height - 1 do
      if Display.get (x, y) state.display then incr count
    done
  done;
  !count

let load_rom path (state : State.t) =
  In_channel.with_open_bin path In_channel.input_all
  |> String.to_seq |> List.of_seq |> List.map Char.code
  |> fun bytes -> poke 0x200 bytes state

(* --- Data structures ----------------------------------------------------- *)

let uint_tests =
  let open Uint in
  [
    test "U8.of_bool" (fun () ->
        check_int "true" 1 (U8.to_int (U8.of_bool true));
        check_int "false" 0 (U8.to_int (U8.of_bool false)));
    test "U8.is_zero" (fun () ->
        check_bool "zero" true (U8.is_zero U8.zero);
        check_bool "one" false (U8.is_zero U8.one));
    test "U8.of_u16 keeps the low byte" (fun () ->
        check_hex "0x1234" 0x34 (U8.to_int (U8.of_u16 (u16 0x1234))));
    test "U16.of_u8" (fun () ->
        check_int "200" 200 (U16.to_int (U16.of_u8 (u8 200))));
    test "U16.add_int" (fun () ->
        check_hex "forward" 0x202 (U16.to_int (U16.add_int (u16 0x200) 2));
        check_hex "backward" 0x1FE (U16.to_int (U16.add_int (u16 0x200) (-2)));
        check_hex "wraps at 16 bits" 0 (U16.to_int (U16.add_int (u16 0xFFFF) 1)));
    test "U16.is_zero" (fun () ->
        check_bool "zero" true (U16.is_zero U16.zero);
        check_bool "one" false (U16.is_zero U16.one));
    test "U8.Ops arithmetic wraps (250 + 10 = 4)" (fun () ->
        check_int "sum" 4 (U8.to_int U8.Ops.(of_int 250 + of_int 10)));
    test "U8.Ops comparisons" (fun () ->
        check_bool "one > zero" true U8.Ops.(one > zero);
        check_bool "zero < one" true U8.Ops.(zero < one);
        check_bool "one = one" true U8.Ops.(one = one);
        check_bool "one <> zero" true U8.Ops.(one <> zero));
    test "U16.Ops bitwise" (fun () ->
        check_hex "0x12 lsl 8 lor 0x34" 0x1234
          (U16.to_int U16.Ops.((of_int 0x12 lsl 8) lor of_int 0x34)));
  ]

let stack_tests =
  let pushed = Stack.make () |> Stack.push "a" |> Stack.push "b" in
  [
    test "is polymorphic (strings)" (fun () ->
        match Stack.pop pushed with
        | Some (_, top) -> Alcotest.(check string) "top" "b" top
        | None -> Alcotest.fail "pop returned None");
    test "pop on empty is None" (fun () ->
        check_bool "None" true (Stack.pop (Stack.make () : int Stack.t) = None));
    test "is_empty" (fun () ->
        check_bool "new stack" true (Stack.is_empty (Stack.make ()));
        check_bool "after push" false (Stack.is_empty pushed));
  ]

let ram_tests =
  let state = poke 0x300 [ 0xAB ] initial in
  [
    test "unwritten memory reads 0" (fun () ->
        check_hex "0x300" 0 (mem 0x300 initial));
    test "set then get" (fun () -> check_hex "0x300" 0xAB (mem 0x300 state));
    test "addresses wrap at 12 bits (0x1300 = 0x300)" (fun () ->
        check_hex "0x1300" 0xAB (mem 0x1300 state));
  ]

let register_tests =
  [
    test "all start at 0" (fun () ->
        List.iter
          (fun number ->
            check_int (Printf.sprintf "V%X" number) 0 (reg number initial))
          (List.init 16 Fun.id));
    test "set then get" (fun () ->
        let state = set 3 42 initial in
        check_int "V3" 42 (reg 3 state);
        check_int "V4 untouched" 0 (reg 4 state));
    test "all 16 registers are independent" (fun () ->
        let numbered =
          List.fold_left
            (fun state number -> set number (number + 1) state)
            initial (List.init 16 Fun.id)
        in
        List.iter
          (fun number ->
            check_int
              (Printf.sprintf "V%X" number)
              (number + 1) (reg number numbered))
          (List.init 16 Fun.id));
    test "register numbers are masked (0x13 = V3)" (fun () ->
        check_int "V3 via 0x13" 9 (reg 0x13 (set 3 9 initial)));
  ]

let timer_tests =
  let value timer = UInt8.to_int (Timer.get_value timer) in
  [
    test "decrement" (fun () ->
        check_int "2 - 1" 1 (value (Timer.decrement (Timer.make (u8 2)))));
    test "decrement stops at 0 (no wrap to 255)" (fun () ->
        check_int "0 - 1" 0 (value (Timer.decrement (Timer.make UInt8.zero))));
  ]

let keypad_tests =
  let keys = Keypad.of_list [ 7; 3; 7 ] in
  [
    test "is_down" (fun () ->
        check_bool "key 3" true (Keypad.is_down 3 keys);
        check_bool "key 5" false (Keypad.is_down 5 keys));
    test "first_down is the lowest key" (fun () ->
        Alcotest.(check (option int)) "first" (Some 3) (Keypad.first_down keys));
    test "empty has no keys" (fun () ->
        Alcotest.(check (option int))
          "first" None
          (Keypad.first_down Keypad.empty));
    test "key numbers are masked (0x17 = 7)" (fun () ->
        check_bool "0x17" true (Keypad.is_down 0x17 (Keypad.of_list [ 7 ])));
  ]

let display_tests =
  let lit = Display.flip (5, 6) (Display.make ()) in
  [
    test "starts blank" (fun () ->
        check_bool "(0, 0)" false (Display.get (0, 0) (Display.make ())));
    test "flip turns a pixel on" (fun () ->
        check_bool "(5, 6)" true (Display.get (5, 6) lit));
    test "flip again turns it off" (fun () ->
        check_bool "(5, 6)" false (Display.get (5, 6) (Display.flip (5, 6) lit)));
    test "clear" (fun () ->
        check_bool "(5, 6)" false (Display.get (5, 6) (Display.clear lit)));
  ]

let state_tests =
  [
    test "PC starts at 0x200" (fun () -> check_hex "PC" 0x200 (pc initial));
    test "font is loaded" (fun () ->
        check_hex "'0' first byte" 0xF0 (mem State.font_address initial);
        check_hex "'F' last byte" 0x80
          (mem (State.font_address + (15 * 5) + 4) initial));
  ]

(* --- Decoding and the CPU ------------------------------------------------- *)

let decode_tests =
  let decodes code expected =
    test (Printf.sprintf "%04X" code) (fun () ->
        Alcotest.check opcode "decoded" expected (Opcode.decode (u16 code)))
  in
  [
    decodes 0x00E0 Opcode.Clear_screen;
    decodes 0x00EE Opcode.Return;
    decodes 0x0123 (Opcode.Sys_call (u16 0x123));
    decodes 0x1ABC (Opcode.Jump_nnn (u16 0xABC));
    decodes 0x3A42 (Opcode.Skip_if_eq_reg_nn (u8 0xA, u8 0x42));
    decodes 0x8127 (Opcode.Reverse_sub_reg_reg (u8 1, u8 2));
    decodes 0xD125 (Opcode.Draw (u8 1, u8 2, u8 5));
    decodes 0xE19E (Opcode.Skip_if_key_down_reg (u8 1));
    decodes 0xF233 (Opcode.Store_bcd_reg (u8 2));
    decodes 0xF0FF (Opcode.Unhandled (u16 0xF0FF));
  ]

let encode_tests =
  let encodes op expected =
    test (Printf.sprintf "%04X" expected) (fun () ->
        check_hex "encoded" expected (UInt16.to_int (Opcode.encode op)))
  in
  [
    encodes Opcode.Clear_screen 0x00E0;
    encodes (Opcode.Jump_nnn (u16 0xABC)) 0x1ABC;
    encodes (Opcode.Skip_if_eq_reg_nn (u8 0xA, u8 0x42)) 0x3A42;
    encodes (Opcode.Draw (u8 1, u8 2, u8 5)) 0xD125;
    encodes (Opcode.Load_v0_to_reg (u8 7)) 0xF765;
    test "encode (decode c) = c for every code" (fun () ->
        for code = 0 to 0xFFFF do
          (* decode ignores Vy in 8XY6 and 8XYE, so encode writes it as 0. *)
          let expected =
            match Opcode.decode (u16 code) with
            | Opcode.Shift_right_reg _ | Opcode.Shift_left_reg _ ->
                code land 0xFF0F
            | _ -> code
          in
          check_hex
            (Printf.sprintf "%04X" code)
            expected
            (UInt16.to_int (Opcode.encode (Opcode.decode (u16 code))))
        done);
  ]

let fetch_tests =
  let state, fetched = Cpu.fetch (poke 0x200 [ 0x12; 0x34 ] initial) in
  [
    test "combines two bytes big-endian" (fun () ->
        Alcotest.check opcode "opcode" (Opcode.Jump_nnn (u16 0x234)) fetched);
    test "advances PC by 2" (fun () -> check_hex "PC" 0x202 (pc state));
  ]

let arithmetic_tests =
  let run setup opcode = execute setup opcode in
  [
    test "8XY4 wraps and sets VF on carry" (fun () ->
        let state =
          run (set 0 200 initial |> set 1 100) (Opcode.Add_reg_reg (u8 0, u8 1))
        in
        check_int "V0 = 200 + 100 wrapped" 44 (reg 0 state);
        check_int "VF" 1 (reg 15 state));
    test "8XY5 without borrow" (fun () ->
        let state =
          run (set 0 5 initial |> set 1 3) (Opcode.Sub_reg_reg (u8 0, u8 1))
        in
        check_int "V0 = 5 - 3" 2 (reg 0 state);
        check_int "VF" 1 (reg 15 state));
    test "8XY5 with borrow" (fun () ->
        let state =
          run (set 0 3 initial |> set 1 5) (Opcode.Sub_reg_reg (u8 0, u8 1))
        in
        check_int "V0 = 3 - 5 wrapped" 254 (reg 0 state);
        check_int "VF" 0 (reg 15 state));
    test "8XY7 VY - VX" (fun () ->
        let state =
          run
            (set 0 3 initial |> set 1 5)
            (Opcode.Reverse_sub_reg_reg (u8 0, u8 1))
        in
        check_int "V0 = 5 - 3" 2 (reg 0 state);
        check_int "VF" 1 (reg 15 state));
    test "8XY6 shifts right, VF = old lsb" (fun () ->
        let state = run (set 0 0x81 initial) (Opcode.Shift_right_reg (u8 0)) in
        check_hex "V0" 0x40 (reg 0 state);
        check_int "VF" 1 (reg 15 state));
    test "8XYE shifts left, VF = old msb" (fun () ->
        let state = run (set 0 0x81 initial) (Opcode.Shift_left_reg (u8 0)) in
        check_hex "V0" 0x02 (reg 0 state);
        check_int "VF" 1 (reg 15 state));
    test "7XNN wraps and leaves VF alone" (fun () ->
        let state = run (set 0 250 initial) (Opcode.Add_reg_nn (u8 0, u8 10)) in
        check_int "V0 = 250 + 10 wrapped" 4 (reg 0 state);
        check_int "VF" 0 (reg 15 state));
    test "VF as destination: the flag wins" (fun () ->
        let state =
          run (set 15 9 initial |> set 1 1) (Opcode.Add_reg_reg (u8 15, u8 1))
        in
        check_int "VF" 0 (reg 15 state));
    test "8XY3 xor" (fun () ->
        let state =
          run
            (set 0 0xF0 initial |> set 1 0x3C)
            (Opcode.Xor_reg_reg (u8 0, u8 1))
        in
        check_hex "V0" 0xCC (reg 0 state));
  ]

let control_flow_tests =
  let called = execute initial (Opcode.Call (u16 0x400)) in
  [
    test "3XNN skips when equal" (fun () ->
        check_hex "PC" 0x202
          (pc
             (execute (set 0 7 initial) (Opcode.Skip_if_eq_reg_nn (u8 0, u8 7)))));
    test "4XNN does not skip when equal" (fun () ->
        check_hex "PC" 0x200
          (pc
             (execute (set 0 7 initial) (Opcode.Skip_if_ne_reg_nn (u8 0, u8 7)))));
    test "5XY0 skips when registers are equal" (fun () ->
        check_hex "PC" 0x202
          (pc
             (execute
                (set 0 7 initial |> set 1 7)
                (Opcode.Skip_if_eq_reg_reg (u8 0, u8 1)))));
    test "BNNN jumps to NNN + V0" (fun () ->
        check_hex "PC" 0x304
          (pc (execute (set 0 4 initial) (Opcode.Jump_nnn_plus_v0 (u16 0x300)))));
    test "2NNN jumps" (fun () -> check_hex "PC" 0x400 (pc called));
    test "00EE returns to the pushed address" (fun () ->
        check_hex "PC" 0x200 (pc (execute called Opcode.Return)));
    test "00EE on an empty stack fails loudly" (fun () ->
        expect_failure "Return" (fun () -> execute initial Opcode.Return));
    test "unhandled opcode fails loudly" (fun () ->
        expect_failure "Unhandled" (fun () ->
            execute initial (Opcode.Unhandled (u16 0xF0FF))));
  ]

let memory_tests =
  let with_i_300 = execute initial (Opcode.Set_i_nnn (u16 0x300)) in
  let bcd = execute (set 0 234 with_i_300) (Opcode.Store_bcd_reg (u8 0)) in
  let stored =
    execute
      (set 0 11 bcd |> set 1 22 |> set 2 33)
      (Opcode.Store_v0_to_reg (u8 2))
  in
  let delay_60 =
    execute (set 0 60 initial) (Opcode.Set_delay_timer_reg (u8 0))
  in
  let read_delay state =
    reg 1 (execute state (Opcode.Set_reg_delay_timer (u8 1)))
  in
  [
    test "FX33 stores the BCD digits of 234" (fun () ->
        check_int "hundreds" 2 (mem 0x300 bcd);
        check_int "tens" 3 (mem 0x301 bcd);
        check_int "ones" 4 (mem 0x302 bcd));
    test "FX55 stores V0..V2 at I" (fun () ->
        check_int "V0" 11 (mem 0x300 stored);
        check_int "V2" 33 (mem 0x302 stored);
        check_hex "I unchanged" 0x300 (i_reg stored));
    test "FX65 loads V0..V1 only" (fun () ->
        let state =
          execute
            (set 0 0 stored |> set 1 0 |> set 2 0)
            (Opcode.Load_v0_to_reg (u8 1))
        in
        check_int "V1" 22 (reg 1 state);
        check_int "V2 untouched" 0 (reg 2 state));
    test "FX29 points I at the 'A' sprite" (fun () ->
        check_hex "I" (State.font_address + 50)
          (i_reg (execute (set 3 0xA initial) (Opcode.Set_i_font_reg (u8 3)))));
    test "FX1E adds VX to I" (fun () ->
        let state =
          execute
            (execute (set 0 5 initial) (Opcode.Set_i_nnn (u16 0x100)))
            (Opcode.Add_i_reg (u8 0))
        in
        check_hex "I" 0x105 (i_reg state));
    test "FX15 then FX07 reads the delay timer" (fun () ->
        check_int "delay" 60 (read_delay delay_60));
    test "tick_timers decrements" (fun () ->
        check_int "delay" 59 (read_delay (Cpu.tick_timers delay_60)));
  ]

let key_tests =
  let held = Keypad.of_list [ 7 ] in
  [
    test "EX9E skips when the key is held" (fun () ->
        check_hex "PC" 0x202
          (pc
             (execute
                { (set 0 7 initial) with keys = held }
                (Opcode.Skip_if_key_down_reg (u8 0)))));
    test "EXA1 skips when the key is not held" (fun () ->
        check_hex "PC" 0x202
          (pc (execute (set 0 7 initial) (Opcode.Skip_if_key_up_reg (u8 0)))));
    test "FX0A stores the held key" (fun () ->
        check_int "V0" 7
          (reg 0
             (execute { initial with keys = held } (Opcode.Wait_key_reg (u8 0)))));
    test "FX0A with no key repeats (PC rewinds by 2)" (fun () ->
        check_hex "PC" 0x1FE (pc (execute initial (Opcode.Wait_key_reg (u8 0)))));
  ]

let draw_tests =
  (* A one-row sprite at 0x300, drawn at (V0, V1) = (x, y). *)
  let sprite ?(row = 0xFF) x y =
    { (poke 0x300 [ row ] initial) with i = u16 0x300 } |> set 0 x |> set 1 y
  in
  let draw state = execute state (Opcode.Draw (u8 0, u8 1, u8 1)) in
  [
    test "draws 8 pixels, VF = 0" (fun () ->
        let drawn = draw (sprite 0 0) in
        check_int "lit pixels" 8 (lit_pixels drawn);
        check_int "VF" 0 (reg 15 drawn));
    test "drawing again erases (XOR), VF = 1" (fun () ->
        let redrawn = draw (draw (sprite 0 0)) in
        check_int "lit pixels" 0 (lit_pixels redrawn);
        check_int "VF (collision)" 1 (reg 15 redrawn));
    test "clips at the right edge" (fun () ->
        let state = draw (sprite 60 0) in
        check_int "lit pixels" 4 (lit_pixels state);
        check_bool "(0, 0) not wrapped" false (Display.get (0, 0) state.display));
    test "start position wraps (X 64 = 0)" (fun () ->
        let state = draw (sprite 64 0) in
        check_int "lit pixels" 8 (lit_pixels state);
        check_bool "(0, 0)" true (Display.get (0, 0) state.display));
    test "bit 7 is the leftmost pixel" (fun () ->
        let state = draw (sprite ~row:0x81 0 0) in
        check_int "lit pixels" 2 (lit_pixels state);
        check_bool "(0, 0)" true (Display.get (0, 0) state.display);
        check_bool "(7, 0)" true (Display.get (7, 0) state.display));
  ]

(* --- Whole ROM ------------------------------------------------------------ *)

let ibm_rom_tests =
  let rendered () =
    Cpu.run_steps_per_frame 200 (load_rom "../roms/ibm_logo.ch8" initial)
  in
  [
    test "renders 208 pixels" (fun () ->
        check_int "lit pixels" 208 (lit_pixels (rendered ())));
    test "row 8: columns 12-19 lit, 20 dark, 21 lit" (fun () ->
        let state = rendered () in
        List.iter
          (fun x ->
            check_bool
              (Printf.sprintf "(%d, 8)" x)
              true
              (Display.get (x, 8) state.display))
          (List.init 8 (fun offset -> 12 + offset));
        check_bool "(20, 8)" false (Display.get (20, 8) state.display);
        check_bool "(21, 8)" true (Display.get (21, 8) state.display));
    test "ends in its jump-to-self loop" (fun () ->
        let state = rendered () in
        check_hex "PC after one more step" (pc state) (pc (Cpu.step state)));
  ]

let () =
  Alcotest.run "chip8"
    [
      ("Uint", uint_tests);
      ("Stack", stack_tests);
      ("Ram", ram_tests);
      ("Registers", register_tests);
      ("Timer", timer_tests);
      ("Keypad", keypad_tests);
      ("Display", display_tests);
      ("State", state_tests);
      ("Opcode.decode", decode_tests);
      ("Opcode.encode", encode_tests);
      ("Cpu.fetch", fetch_tests);
      ("Arithmetic and flags", arithmetic_tests);
      ("Control flow", control_flow_tests);
      ("Memory, I and timers", memory_tests);
      ("Keys", key_tests);
      ("Draw (DXYN)", draw_tests);
      ("IBM logo ROM", ibm_rom_tests);
    ]
