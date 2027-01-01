type t [@@immediate]

val none : t
val of_position : int -> t
val is_none : t -> bool
val equal : t -> t -> bool
val position_exn : t -> int
val fold : t -> none:'a -> some:(int -> 'a) -> 'a
