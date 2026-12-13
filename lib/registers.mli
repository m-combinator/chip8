open Unsigned

type t

val make : unit -> t
val get : uint8 -> t -> uint8
val set : uint8 -> uint8 -> t -> t
