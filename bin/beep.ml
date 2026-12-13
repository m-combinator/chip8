type t = Raylib.Sound.t

let sample_rate = 44100
let frequency = 440 (* Hz *)
let seconds = 1.0 (* longer than a typical beep; update restarts it if needed *)
let volume = 40 (* amplitude around the 8-bit midpoint 128; max 127 *)

(* A mono, 8-bit PCM WAV file containing a square wave, built as a string. *)
let square_wave_wav () =
  let sample_count = int_of_float (float sample_rate *. seconds) in
  let buffer = Buffer.create (44 + sample_count) in
  let add_text = Buffer.add_string buffer in
  let add_u32 value = Buffer.add_int32_le buffer (Int32.of_int value) in
  let add_u16 = Buffer.add_uint16_le buffer in
  (* RIFF header *)
  add_text "RIFF";
  add_u32 (36 + sample_count);
  add_text "WAVE";
  (* format: PCM, 1 channel, sample rate, byte rate, block align 1, 8 bits *)
  add_text "fmt ";
  add_u32 16;
  add_u16 1;
  add_u16 1;
  add_u32 sample_rate;
  add_u32 sample_rate;
  add_u16 1;
  add_u16 8;
  (* samples: alternate high/low every half period *)
  add_text "data";
  add_u32 sample_count;
  let half_period = sample_rate / (2 * frequency) in
  for sample = 0 to sample_count - 1 do
    Buffer.add_uint8 buffer
      (if sample / half_period mod 2 = 0 then 128 + volume else 128 - volume)
  done;
  Buffer.contents buffer

let make () =
  let data = square_wave_wav () in
  let wave = Raylib.load_wave_from_memory ".wav" data (String.length data) in
  let sound = Raylib.load_sound_from_wave wave in
  Raylib.unload_wave wave;
  sound

let update sound ~on =
  match (on, Raylib.is_sound_playing sound) with
  | true, false -> Raylib.play_sound sound
  | false, true -> Raylib.stop_sound sound
  | _ -> ()

let unload = Raylib.unload_sound
