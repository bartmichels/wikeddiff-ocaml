let number_or_zero = function None -> 0 | Some number -> number

let is_unchanged_single_fragment fragments =
  Dynarray.length fragments = 5
  && (Dynarray.get fragments 2).Diff_fragment.kind = Diff_fragment.Same

let render_fragment ~settings (fragment : Diff_fragment.t) =
  let colored = settings.Diff_settings.colored_blocks in
  let text = fragment.text in
  let color = fragment.color in
  let blank = if String.equal text "" then false else Text_metrics.is_blank_block text in
  match fragment.kind with
  | Diff_fragment.Container_start -> Html_template.container_start
  | Diff_fragment.Container_end -> Html_template.container_end
  | Diff_fragment.Fragment_start -> Html_template.fragment_start
  | Diff_fragment.Fragment_end -> Html_template.fragment_end
  | Diff_fragment.Fragment_separator -> Html_template.separator
  | Diff_fragment.Omission -> Html_template.omitted_characters
  | Diff_fragment.Omission_with_leading_space -> " " ^ Html_template.omitted_characters
  | Diff_fragment.Omission_with_trailing_space -> Html_template.omitted_characters ^ " "
  | Diff_fragment.Moved_block_start_left ->
    Html_template.block_start ~colored ~number:(number_or_zero color)
      ~title:Html_template.block_left_symbol
  | Diff_fragment.Moved_block_start_right ->
    Html_template.block_start ~colored ~number:(number_or_zero color)
      ~title:Html_template.block_right_symbol
  | Diff_fragment.Moved_block_end -> Html_template.block_end
  | Diff_fragment.Same ->
    let escaped = Html_text.escape text in
    Html_text.mark_up_blanks ~highlight:(color <> None) escaped
  | Diff_fragment.Deletion ->
    let marked = Html_text.mark_up_blanks ~highlight:true (Html_text.escape text) in
    let opening = if blank then Html_template.delete_start_blank else Html_template.delete_start in
    opening ^ marked ^ Html_template.delete_end
  | Diff_fragment.Insertion ->
    let marked = Html_text.mark_up_blanks ~highlight:true (Html_text.escape text) in
    let opening = if blank then Html_template.insert_start_blank else Html_template.insert_start in
    opening ^ marked ^ Html_template.insert_end
  | Diff_fragment.Mark_left | Diff_fragment.Mark_right ->
    if settings.Diff_settings.show_block_moves then
      let mark =
        match fragment.kind with
        | Diff_fragment.Mark_left -> Html_template.mark_left
        | _ -> Html_template.mark_right
      in
      mark ~colored ~number:(number_or_zero color) ~title:text
    else
      let marked = Html_text.mark_up_blanks ~highlight:true (Html_text.escape text) in
      let opening = if blank then Html_template.delete_start_blank else Html_template.delete_start in
      opening ^ marked ^ Html_template.delete_end

let render ~settings ~fragments =
  if is_unchanged_single_fragment fragments then ""
  else (
    let html = Buffer.create 4096 in
    Dynarray.iter
      (fun fragment -> Buffer.add_string html (render_fragment ~settings fragment))
      fragments;
    Buffer.contents html)
