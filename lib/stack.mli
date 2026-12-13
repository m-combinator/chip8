type 'a t

val make : unit -> 'a t
val push : 'a -> 'a t -> 'a t
val pop : 'a t -> ('a t * 'a) option
val is_empty : 'a t -> bool
