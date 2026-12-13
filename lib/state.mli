open Unsigned

type t = {
  ram : Ram.t;
  stack : uint16 Stack.t;
  pc : uint16;
  i : uint16;
  v : Registers.t;
  delay_timer : Timer.t;
  sound_timer : Timer.t;
  display : Display.t;
  keys : Keypad.t;
}

val font_address : int
val make : unit -> t
