type t = int

let none = -1
let of_position position = position
let equal left right = left = right
let is_none index = index < 0
let position_exn index = if index < 0 then invalid_arg "Token_index.position_exn: none" else index
let fold index ~none:when_none ~some:when_some = if index < 0 then when_none else when_some index
