type kind = Same | Deletion | Insertion | Mark

type t = {
  mutable old_block : int option;
  mutable new_block : int option;
  mutable old_number : int option;
  mutable new_number : int option;
  mutable old_start : Token_index.t;
  mutable count : int;
  mutable unique : bool;
  mutable words : int;
  mutable characters : int;
  mutable kind : kind;
  mutable section : int option;
  mutable group : int option;
  mutable fixed : bool option;
  mutable moved : int option;
  mutable text : string;
}
