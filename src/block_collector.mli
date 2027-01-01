val collect_same_blocks :
  tables:Block_tables.t -> new_text:Diff_text.t -> old_text:Diff_text.t -> unit

val collect_sections : tables:Block_tables.t -> unit
val collect_groups : tables:Block_tables.t -> unit
val mark_fixed_groups : tables:Block_tables.t -> unit

val unlink_short_blocks :
  tables:Block_tables.t ->
  settings:Diff_settings.t ->
  new_text:Diff_text.t ->
  old_text:Diff_text.t ->
  bool
