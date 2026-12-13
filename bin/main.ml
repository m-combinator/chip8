open Chip8
open Uint

let load_rom rom_path ram =
  In_channel.with_open_bin rom_path (fun channel ->
      let rec read_byte addr ram =
        match In_channel.input_byte channel with
        | Some byte ->
            read_byte (addr + 1)
              (Ram.set (U16.of_int addr) (U8.of_int byte) ram)
        | None -> ram
      in
      read_byte 0x200 ram)

let scale = 20

let setup_graphics () =
  Raylib.init_window (Display.width * scale) (Display.height * scale) "chip8";
  Raylib.init_audio_device ();
  Raylib.set_target_fps 60

let render_display (display : Display.t) =
  for x = 0 to Display.width - 1 do
    for y = 0 to Display.height - 1 do
      if Display.get (x, y) display then
        Raylib.draw_rectangle (x * scale) (y * scale) scale scale
          Raylib.Color.white
    done
  done

let steps_per_frame = 10

let keymap =
  Raylib.Key.
    [
      (0x1, One);
      (0x2, Two);
      (0x3, Three);
      (0xC, Four);
      (0x4, Q);
      (0x5, W);
      (0x6, E);
      (0xD, R);
      (0x7, A);
      (0x8, S);
      (0x9, D);
      (0xE, F);
      (0xA, Z);
      (0x0, X);
      (0xB, C);
      (0xF, V);
    ]

let read_keys () =
  List.filter_map
    (fun (chip8_key, key) ->
      if Raylib.is_key_down key then Some chip8_key else None)
    keymap

let rom_path () =
  match Sys.argv with
  | [| _; path |] -> path
  | _ ->
      Printf.eprintf "usage: %s <rom.ch8>\n" Sys.executable_name;
      exit 1

let loop rom_path =
  let init_state = State.make () in
  let init_ram = init_state.State.ram in
  let rom_loaded = load_rom rom_path init_ram in
  let state = { init_state with ram = rom_loaded } in
  let beep = Beep.make () in
  let rec go state =
    if Raylib.window_should_close () then ()
    else begin
      let new_state =
        { state with keys = Keypad.of_list (read_keys ()) }
        |> Cpu.run_steps_per_frame steps_per_frame
        |> Cpu.tick_timers
      in
      Beep.update beep
        ~on:(not (U8.is_zero (Timer.get_value new_state.sound_timer)));
      Raylib.begin_drawing ();
      Raylib.clear_background Raylib.Color.black;
      render_display new_state.display;
      Raylib.end_drawing ();
      go new_state
    end
  in
  go state;
  Beep.unload beep;
  Raylib.close_audio_device ();
  Raylib.close_window ()

let () =
  let rom = rom_path () in
  setup_graphics ();
  loop rom
