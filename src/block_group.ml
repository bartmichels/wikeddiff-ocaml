type t = {
  mutable old_number : int option;
  mutable block_start : int;
  mutable block_end : int;
  mutable unique : bool;
  mutable maximum_words : int;
  mutable words : int;
  mutable characters : int;
  mutable fixed : bool option;
  mutable moved_from : int option;
  mutable color : int option;
}
