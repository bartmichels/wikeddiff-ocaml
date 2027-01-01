type kind =
  | Same
  | Deletion
  | Insertion
  | Mark_left
  | Mark_right
  | Moved_block_start_left
  | Moved_block_start_right
  | Moved_block_end
  | Omission
  | Omission_with_leading_space
  | Omission_with_trailing_space
  | Fragment_start
  | Fragment_end
  | Fragment_separator
  | Container_start
  | Container_end

type t = { mutable text : string; mutable kind : kind; mutable color : int option }
