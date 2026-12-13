open Unsigned

module U8 = struct
  module Base = struct
    include UInt8

    let of_bool flag = if flag then one else zero
    let is_zero value = equal value zero
    let of_u16 value = of_int (UInt16.to_int value)
  end

  include Base

  module Ops = struct
    include Base
    include Infix

    let ( = ) = equal
    let ( <> ) left right = not (equal left right)
    let ( < ) left right = compare left right < 0
    let ( > ) left right = compare left right > 0
  end
end

module U16 = struct
  module Base = struct
    include UInt16

    let of_u8 value = of_int (UInt8.to_int value)
    let add_int value offset = of_int (to_int value + offset)
    let is_zero value = equal value zero
  end

  include Base

  module Ops = struct
    include Base
    include Infix

    let ( = ) = equal
    let ( <> ) left right = not (equal left right)
    let ( < ) left right = compare left right < 0
    let ( > ) left right = compare left right > 0
  end
end
