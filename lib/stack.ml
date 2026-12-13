type 'a t = 'a list

let make () = []
let push value stack = value :: stack
let pop stack = match stack with [] -> None | top :: rest -> Some (rest, top)
let is_empty stack = stack = []
