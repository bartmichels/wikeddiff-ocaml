val collect_deletion_blocks :
  tables:Block_tables.t -> new_text:Diff_text.t -> old_text:Diff_text.t -> unit

val position_deletion_blocks : tables:Block_tables.t -> unit
val collect_insertion_blocks : tables:Block_tables.t -> new_text:Diff_text.t -> unit
val set_insertion_groups : tables:Block_tables.t -> unit
val insert_marks : tables:Block_tables.t -> unit
