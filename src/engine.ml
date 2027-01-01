let no_change_html =
  Html_template.container_start ^ Html_template.no_change_start
  ^ Html_text.escape Html_template.empty_difference_message
  ^ Html_template.no_change_end ^ Html_template.container_end

let whole_text_inserted_html text =
  Html_template.container_start ^ Html_template.fragment_start ^ Html_template.insert_start
  ^ Html_text.escape text ^ Html_template.insert_end ^ Html_template.fragment_end
  ^ Html_template.container_end

let whole_text_deleted_html text =
  Html_template.container_start ^ Html_template.fragment_start ^ Html_template.delete_start
  ^ Html_text.escape text ^ Html_template.delete_end ^ Html_template.fragment_end
  ^ Html_template.container_end

let ends_with_newline text =
  String.length text > 0 && Char.equal text.[String.length text - 1] '\n'

let without_last_code_unit text =
  let view = Utf16_view.of_string text in
  Utf16_view.sub view ~start:0 ~stop:(Utf16_view.length view - 1)

let strip_shared_trailing_newline ~old_text ~new_text =
  if ends_with_newline new_text && String.length old_text > 0 then
    (without_last_code_unit old_text, without_last_code_unit new_text)
  else (old_text, new_text)

let refine_both ~new_text ~old_text level =
  Diff_text.refine_unlinked_tokens new_text level;
  Diff_text.refine_unlinked_tokens old_text level

let slide_gaps_both_ways ~new_text ~old_text =
  Gap_slider.slide_gaps ~text:new_text ~linked_text:old_text;
  Gap_slider.slide_gaps ~text:old_text ~linked_text:new_text

let markup_for ~settings ~new_text ~old_text =
  Diff_text.split_whole_text new_text Split_level.Paragraph;
  Diff_text.split_whole_text old_text Split_level.Paragraph;

  let state = Calculate_diff.create () in
  let calculate ~level ~recurse =
    Calculate_diff.run state ~settings ~new_text ~old_text ~level ~recurse
  in
  calculate ~level:Split_level.Line ~recurse:false;
  refine_both ~new_text ~old_text Split_level.Line;
  calculate ~level:Split_level.Line ~recurse:false;
  refine_both ~new_text ~old_text Split_level.Sentence;
  calculate ~level:Split_level.Sentence ~recurse:false;
  refine_both ~new_text ~old_text Split_level.Chunk;
  calculate ~level:Split_level.Chunk ~recurse:false;
  refine_both ~new_text ~old_text Split_level.Word;
  calculate ~level:Split_level.Word ~recurse:true;
  slide_gaps_both_ways ~new_text ~old_text;

  (match settings.Diff_settings.detail_level with
  | Diff_settings.Character ->
    Character_refiner.split_refine_characters ~new_text ~old_text;
    calculate ~level:Split_level.Character ~recurse:true;
    slide_gaps_both_ways ~new_text ~old_text
  | Diff_settings.Word -> ());

  Diff_text.enumerate_tokens new_text;
  Diff_text.enumerate_tokens old_text;

  let tables = Block_tables.create () in
  Block_detector.detect_blocks ~tables ~settings ~new_text ~old_text;

  let fragments = Fragment_builder.build_fragments ~tables in
  let fragments =
    match settings.Diff_settings.scope with
    | Diff_settings.Changed_sections -> Fragment_clipper.clip_fragments ~fragments
    | Diff_settings.Whole_document -> fragments
  in
  Diff_html.render ~settings ~fragments

let diff ~settings ~old_text:old_raw_text ~new_text:new_raw_text =
  let old_raw_text, new_raw_text =
    strip_shared_trailing_newline ~old_text:old_raw_text ~new_text:new_raw_text
  in
  let new_text = Diff_text.create new_raw_text in
  let old_text = Diff_text.create old_raw_text in
  let new_string = Diff_text.text new_text in
  let old_string = Diff_text.text old_text in
  if String.equal new_string old_string then no_change_html
  else if String.equal old_string "" || (String.equal old_string "\n" && ends_with_newline new_string)
  then whole_text_inserted_html new_string
  else if String.equal new_string "" || (String.equal new_string "\n" && ends_with_newline old_string)
  then whole_text_deleted_html old_string
  else
    let markup = markup_for ~settings ~new_text ~old_text in
    if String.equal markup "" then no_change_html else markup
