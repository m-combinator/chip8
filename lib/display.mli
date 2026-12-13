type t

val width : int
val height : int
val make : unit -> t
val set : int * int -> bool -> t -> t
val get : int * int -> t -> bool
val flip : int * int -> t -> t
val clear : t -> t
