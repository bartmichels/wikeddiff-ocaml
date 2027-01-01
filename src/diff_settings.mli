type detail_level = Character | Word
type scope = Whole_document | Changed_sections

type t = private {
  detail_level : detail_level;
  scope : scope;
  block_minimum_length : int;
  recursive_diff : bool;
  repeated_diff : bool;
  unlink_blocks : bool;
  colored_blocks : bool;
  show_block_moves : bool;
}

val create : detail_level:detail_level -> scope:scope -> block_minimum_length:int -> t
val default : t
