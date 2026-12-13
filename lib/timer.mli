open Unsigned

type t

val make : uint8 -> t
val decrement : t -> t
val get_value : t -> uint8
val set_value : t -> uint8 -> t
