type t

val create : string -> t
val text : t -> string
val token_store : t -> Token_store.t
val word_occurrence_count : t -> string -> int
val split_whole_text : t -> Split_level.t -> unit
val refine_unlinked_tokens : t -> Split_level.t -> unit
val split_token_into_characters : t -> int -> unit
val enumerate_tokens : t -> unit
