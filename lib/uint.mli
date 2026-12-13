open Unsigned

module U8 : sig
  include module type of struct
    include UInt8
  end

  val of_bool : bool -> t
  val is_zero : t -> bool
  val of_u16 : uint16 -> t

  module Ops : sig
    include module type of struct
      include UInt8
    end

    val of_bool : bool -> t
    val is_zero : t -> bool
    val of_u16 : uint16 -> t

    include module type of Infix

    val ( = ) : t -> t -> bool
    val ( <> ) : t -> t -> bool
    val ( < ) : t -> t -> bool
    val ( > ) : t -> t -> bool
  end
end

module U16 : sig
  include module type of struct
    include UInt16
  end

  val of_u8 : uint8 -> t
  val add_int : t -> int -> t
  val is_zero : t -> bool

  module Ops : sig
    include module type of struct
      include UInt16
    end

    val of_u8 : uint8 -> t
    val add_int : t -> int -> t
    val is_zero : t -> bool

    include module type of Infix

    val ( = ) : t -> t -> bool
    val ( <> ) : t -> t -> bool
    val ( < ) : t -> t -> bool
    val ( > ) : t -> t -> bool
  end
end
