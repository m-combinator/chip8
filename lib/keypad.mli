type t

val empty : t
val of_list : int list -> t
val is_down : int -> t -> bool
val first_down : t -> int option
