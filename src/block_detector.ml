let unlink_limit = 5

let detect_blocks ~tables ~settings ~new_text ~old_text =
  let collect_blocks_sections_and_groups () =
    Block_collector.collect_same_blocks ~tables ~new_text ~old_text;
    Block_collector.collect_sections ~tables;
    Block_collector.collect_groups ~tables;
    Block_collector.mark_fixed_groups ~tables
  in

  collect_blocks_sections_and_groups ();

  if
    settings.Diff_settings.unlink_blocks
    && settings.Diff_settings.block_minimum_length > 0
    && tables.Block_tables.maximum_words >= settings.Diff_settings.block_minimum_length
  then (
    let unlink_count = ref 0 in
    let unlinked_something = ref true in
    while !unlinked_something && !unlink_count < unlink_limit do
      unlinked_something := Block_collector.unlink_short_blocks ~tables ~settings ~new_text ~old_text;
      if !unlinked_something then (
        incr unlink_count;
        Gap_slider.slide_gaps ~text:new_text ~linked_text:old_text;
        Gap_slider.slide_gaps ~text:old_text ~linked_text:new_text;
        tables.Block_tables.maximum_words <- 0;
        collect_blocks_sections_and_groups ())
    done);

  Block_positioner.collect_deletion_blocks ~tables ~new_text ~old_text;
  Block_positioner.position_deletion_blocks ~tables;
  Block_positioner.collect_insertion_blocks ~tables ~new_text;
  Block_positioner.set_insertion_groups ~tables;
  Block_positioner.insert_marks ~tables
