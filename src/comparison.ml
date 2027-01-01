type t =
  | Unchanged
  | Whole_text_inserted of string
  | Whole_text_deleted of string
  | Changed of Diff_fragment.t Dynarray.t
