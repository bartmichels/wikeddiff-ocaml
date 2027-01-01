type t

val of_string : string -> t
val length : t -> int
val codepoint_at : t -> int -> int
val sub : t -> start:int -> stop:int -> string
