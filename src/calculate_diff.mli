type t

val create : unit -> t

val run :
  t ->
  settings:Diff_settings.t ->
  new_text:Diff_text.t ->
  old_text:Diff_text.t ->
  level:Split_level.t ->
  recurse:bool ->
  unit
