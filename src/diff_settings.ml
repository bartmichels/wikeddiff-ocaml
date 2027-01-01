type detail_level = Character | Word
type scope = Whole_document | Changed_sections

type t = {
  detail_level : detail_level;
  scope : scope;
  block_minimum_length : int;
  recursive_diff : bool;
  repeated_diff : bool;
  unlink_blocks : bool;
  colored_blocks : bool;
  show_block_moves : bool;
}

let create ~detail_level ~scope ~block_minimum_length =
  {
    detail_level;
    scope;
    block_minimum_length = max 1 block_minimum_length;
    recursive_diff = true;
    repeated_diff = true;
    unlink_blocks = true;
    colored_blocks = true;
    show_block_moves = true;
  }

let default =
  {
    detail_level = Character;
    scope = Whole_document;
    block_minimum_length = 3;
    recursive_diff = true;
    repeated_diff = true;
    unlink_blocks = true;
    colored_blocks = true;
    show_block_moves = true;
  }
