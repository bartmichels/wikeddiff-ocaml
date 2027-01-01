type t = {
  blocks : Block.t Dynarray.t;
  sections : Block_section.t Dynarray.t;
  groups : Block_group.t Dynarray.t;
  mutable maximum_words : int;
}

let create () =
  {
    blocks = Dynarray.create ();
    sections = Dynarray.create ();
    groups = Dynarray.create ();
    maximum_words = 0;
  }
