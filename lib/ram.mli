open Unsigned

type t

val make : unit -> t
val get : uint16 -> t -> uint8
val set : uint16 -> uint8 -> t -> t
