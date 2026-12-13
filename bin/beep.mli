type t

val make : unit -> t
val update : t -> on:bool -> unit
val unload : t -> unit
