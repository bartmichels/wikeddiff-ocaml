type token = {
  text : string;
  mutable previous : Token_index.t;
  mutable next : Token_index.t;
  mutable link : Token_index.t;
  mutable number : int;
  mutable unique : bool;
}

type t

val create : unit -> t
val token_at : t -> int -> token
val token_count : t -> int
val first : t -> Token_index.t
val last : t -> Token_index.t
val append_whole_text_pieces : t -> string list -> unit
val replace_token_with_pieces : t -> position:int -> pieces:string list -> unit
val enumerate_linked_tokens : t -> unit
val iterate_linked_tokens : t -> f:(int -> token -> unit) -> unit
