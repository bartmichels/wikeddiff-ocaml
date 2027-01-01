let clip_heading_left = 1500
let clip_paragraph_left_max = 1500
let clip_paragraph_left_min = 500
let clip_line_left_max = 1000
let clip_line_left_min = 500
let clip_blank_left_max = 1000
let clip_blank_left_min = 500
let clip_characters_left = 500
let clip_heading_right = 1500
let clip_paragraph_right_max = 1500
let clip_paragraph_right_min = 500
let clip_line_right_max = 1000
let clip_line_right_min = 500
let clip_blank_right_max = 1000
let clip_blank_right_min = 500
let clip_characters_right = 500
let clip_lines_right_max = 10
let clip_lines_left_max = 10
let clip_skip_lines = 5
let clip_skip_characters = 1000

let minimum_left_clip_length =
  List.fold_left Int.min clip_heading_left
    [ clip_paragraph_left_min; clip_line_left_min; clip_blank_left_min; clip_characters_left ]

let minimum_right_clip_length =
  List.fold_left Int.min clip_heading_right
    [ clip_paragraph_right_min; clip_line_right_min; clip_blank_right_min; clip_characters_right ]

type clip_kind = Heading | Paragraph | Line | Blank | Characters | Fixed

let line_feed = 0x0A
let carriage_return = 0x0D
let line_separator = 0x2028
let paragraph_separator = 0x2029
let space = Char.code ' '
let equals_sign = Char.code '='
let left_brace = Char.code '{'
let right_brace = Char.code '}'
let vertical_bar = Char.code '|'

let is_line_break codepoint =
  Character_class.is_newline codepoint || Character_class.is_new_paragraph codepoint

let first_candidate candidates =
  List.fold_left
    (fun already_found candidate ->
      match already_found with Some _ -> already_found | None -> candidate ())
    None candidates

let positions_with_bounds view ~match_end_at =
  let text_length = Utf16_view.length view in
  let starts = Dynarray.create () in
  let last_match_end = ref None in
  let rec scan position =
    if position <= text_length then
      match match_end_at position with
      | Some stop ->
        Dynarray.add_last starts position;
        last_match_end := Some stop;
        scan stop
      | None -> scan (position + 1)
  in
  scan 0;
  let positions = Dynarray.create () in
  if Dynarray.length starts = 0 || Dynarray.get starts 0 <> 0 then Dynarray.add_last positions 0;
  Dynarray.append positions starts;
  if !last_match_end <> Some text_length then Dynarray.add_last positions text_length;
  Dynarray.to_array positions

let line_break_run_end view position =
  let text_length = Utf16_view.length view in
  let rec walk index =
    if index < text_length && is_line_break (Utf16_view.codepoint_at view index) then walk (index + 1)
    else index
  in
  let stop = walk position in
  if stop > position then Some stop else None

let line_positions_with_bounds view =
  positions_with_bounds view ~match_end_at:(line_break_run_end view)

let line_break_sequence view position =
  let text_length = Utf16_view.length view in
  let rec consume index count =
    if index >= text_length then (index, count)
    else
      let codepoint = Utf16_view.codepoint_at view index in
      if
        codepoint = carriage_return
        && index + 1 < text_length
        && Utf16_view.codepoint_at view (index + 1) = line_feed
      then consume (index + 2) (count + 1)
      else if codepoint = line_feed || codepoint = carriage_return then consume (index + 1) (count + 1)
      else (index, count)
  in
  consume position 0

let paragraph_unit_end view position =
  let text_length = Utf16_view.length view in
  if position >= text_length then None
  else
    let codepoint = Utf16_view.codepoint_at view position in
    if codepoint = space then (
      let sequence_end, break_count = line_break_sequence view (position + 1) in
      if break_count >= 2 then Some sequence_end else None)
    else if Character_class.is_new_paragraph codepoint then Some (position + 1)
    else None

let paragraph_match_end view position =
  let rec repeat index matched_any =
    match paragraph_unit_end view index with
    | Some next -> repeat next true
    | None -> if matched_any then Some index else None
  in
  repeat position false

let paragraph_positions_with_bounds view =
  positions_with_bounds view ~match_end_at:(paragraph_match_end view)

let starts_with_heading_token view ~segment_start ~segment_end =
  let codepoint_at index = Utf16_view.codepoint_at view index in
  let available = segment_end - segment_start in
  let is_table_delimiter =
    available >= 2
    && ((codepoint_at segment_start = left_brace && codepoint_at (segment_start + 1) = vertical_bar)
       || (codepoint_at segment_start = vertical_bar
          && codepoint_at (segment_start + 1) = right_brace))
  in
  let is_equals_sign offset = codepoint_at (segment_start + offset) = equals_sign in
  let rec has_closing_equals_run offset =
    offset + 2 <= available
    && ((is_equals_sign offset && is_equals_sign (offset + 1)) || has_closing_equals_run (offset + 1))
  in
  let is_equals_heading =
    available >= 5 && is_equals_sign 0 && is_equals_sign 1 && has_closing_equals_run 3
  in
  is_table_delimiter || is_equals_heading

let heading_spans view =
  let text_length = Utf16_view.length view in
  let starts = Dynarray.create () in
  let ends = Dynarray.create () in
  let rec line_end_from index =
    if index >= text_length || Utf16_view.codepoint_at view index = line_feed then index
    else line_end_from (index + 1)
  in
  let rec all_match_any_character index ~segment_end =
    index >= segment_end
    ||
    let codepoint = Utf16_view.codepoint_at view index in
    codepoint <> carriage_return
    && codepoint <> line_separator
    && codepoint <> paragraph_separator
    && all_match_any_character (index + 1) ~segment_end
  in
  let rec scan position =
    if position < text_length then
      if Utf16_view.codepoint_at view position <> line_feed then scan (position + 1)
      else
        let segment_start = position + 1 in
        let segment_end = line_end_from segment_start in
        if
          all_match_any_character segment_start ~segment_end
          && starts_with_heading_token view ~segment_start ~segment_end
        then (
          Dynarray.add_last starts position;
          Dynarray.add_last ends segment_end;
          scan segment_end)
        else scan (position + 1)
  in
  scan 0;
  (Dynarray.to_array starts, Dynarray.to_array ends)

let blank_run_at view position =
  let text_length = Utf16_view.length view in
  let rec run_end index =
    if index < text_length && Character_class.is_blank (Utf16_view.codepoint_at view index) then
      run_end (index + 1)
    else index
  in
  let rec find index =
    if index >= text_length then None
    else if Character_class.is_blank (Utf16_view.codepoint_at view index) then
      Some (index, run_end index)
    else find (index + 1)
  in
  if position > text_length then None else find position

let find_left_range view ~lines ~heading_ends ~paragraphs =
  let text_length = Utf16_view.length view in
  let range_left_max =
    if clip_lines_left_max < Array.length lines then lines.(clip_lines_left_max) else text_length
  in
  let first_heading () =
    if Array.length heading_ends = 0 then None
    else
      let heading_end = heading_ends.(0) in
      if heading_end > clip_heading_left || heading_end > range_left_max then None
      else Some (heading_end, Heading)
  in
  let first_position_beyond positions ~maximum ~minimum ~kind =
    let rec scan index =
      if index >= Array.length positions then None
      else
        let position = positions.(index) in
        if position > maximum || position > range_left_max then None
        else if position > minimum then Some (position, kind)
        else scan (index + 1)
    in
    scan 0
  in
  let first_paragraph () =
    first_position_beyond paragraphs ~maximum:clip_paragraph_left_max ~minimum:clip_paragraph_left_min
      ~kind:Paragraph
  in
  let first_line () =
    first_position_beyond lines ~maximum:clip_line_left_max ~minimum:clip_line_left_min ~kind:Line
  in
  let first_blank () =
    match blank_run_at view clip_blank_left_min with
    | Some (start, _) when start < clip_blank_left_max && start < range_left_max ->
      Some (start, Blank)
    | _ -> None
  in
  let fixed_characters () =
    if clip_characters_left < range_left_max then Some (clip_characters_left, Characters) else None
  in
  first_candidate
    [ first_heading
    ; first_paragraph
    ; first_line
    ; first_blank
    ; fixed_characters
    ; (fun () -> Some (range_left_max, Fixed))
    ]

let find_right_range view ~lines ~heading_starts ~paragraphs =
  let text_length = Utf16_view.length view in
  let line_count = Array.length lines in
  let range_right_min =
    if line_count >= clip_lines_right_max then lines.(line_count - clip_lines_right_max) else 0
  in
  let last_heading () =
    let heading_count = Array.length heading_starts in
    if heading_count = 0 then None
    else
      let position = heading_starts.(heading_count - 1) in
      if position < text_length - clip_heading_right || position < range_right_min then None
      else Some (position, Heading)
  in
  let last_position_before positions ~maximum ~minimum ~kind =
    let rec scan index =
      if index < 0 then None
      else
        let position = positions.(index) in
        if position < text_length - maximum || position < range_right_min then None
        else if position < text_length - minimum then Some (position, kind)
        else scan (index - 1)
    in
    scan (Array.length positions - 1)
  in
  let last_paragraph () =
    last_position_before paragraphs ~maximum:clip_paragraph_right_max
      ~minimum:clip_paragraph_right_min ~kind:Paragraph
  in
  let last_line () =
    last_position_before lines ~maximum:clip_line_right_max ~minimum:clip_line_right_min ~kind:Line
  in
  let last_blank () =
    let search_start = Int.max (text_length - clip_blank_right_max) range_right_min in
    let rec scan position previous_start =
      match blank_run_at view position with
      | None -> None
      | Some (start, stop) ->
        if start > text_length - clip_blank_right_min then
          match previous_start with Some position -> Some (position, Blank) | None -> None
        else scan stop (Some start)
    in
    scan search_start None
  in
  let fixed_characters () =
    if text_length - clip_characters_right > range_right_min then
      Some (text_length - clip_characters_right, Characters)
    else None
  in
  first_candidate
    [ last_heading
    ; last_paragraph
    ; last_line
    ; last_blank
    ; fixed_characters
    ; (fun () -> Some (range_right_min, Fixed))
    ]

let trims_blanks = function Characters | Blank -> true | Heading | Paragraph | Line | Fixed -> false

let trim_trailing view ~stop ~kind =
  let in_trim_class codepoint =
    is_line_break codepoint || (trims_blanks kind && Character_class.is_blank codepoint)
  in
  let rec walk index =
    if index > 0 && in_trim_class (Utf16_view.codepoint_at view (index - 1)) then walk (index - 1)
    else index
  in
  walk stop

let trim_leading view ~start ~kind =
  let text_length = Utf16_view.length view in
  let in_trim_class codepoint =
    is_line_break codepoint || (trims_blanks kind && Character_class.is_blank codepoint)
  in
  let rec walk index =
    if index < text_length && in_trim_class (Utf16_view.codepoint_at view index) then walk (index + 1)
    else index
  in
  walk start

let ranges_are_too_close ~lines ~range_left ~range_right =
  match (range_left, range_right) with
  | Some (left, _), Some (right, _) ->
    let rec count_skipped_lines index skipped =
      if index >= Array.length lines then skipped
      else
        let position = lines.(index) in
        if position > right || skipped > clip_skip_lines then skipped
        else if position > left then count_skipped_lines (index + 1) (skipped + 1)
        else count_skipped_lines (index + 1) skipped
    in
    left > right
    || right - left < clip_skip_characters
    || count_skipped_lines 0 0 < clip_skip_lines
  | _ -> false

let clip_fragment ~clipped ~view ~range_left ~range_right =
  let text_length = Utf16_view.length view in
  let add text kind = Dynarray.add_last clipped { Diff_fragment.text; kind; color = None } in
  (match range_left with
  | None -> ()
  | Some (left, kind) ->
    let trimmed_end = trim_trailing view ~stop:left ~kind in
    add (Utf16_view.sub view ~start:0 ~stop:trimmed_end) Diff_fragment.Same;
    (match kind with
    | Characters -> add "" Diff_fragment.Omission
    | Blank -> add "" Diff_fragment.Omission_with_leading_space
    | Heading | Paragraph | Line | Fixed -> ()));
  (match (range_left, range_right) with
  | Some _, Some _ ->
    add "" Diff_fragment.Fragment_end;
    add "" Diff_fragment.Fragment_separator;
    add "" Diff_fragment.Fragment_start
  | _ -> ());
  match range_right with
  | None -> ()
  | Some (right, kind) ->
    (match kind with
    | Characters -> add "" Diff_fragment.Omission
    | Blank -> add "" Diff_fragment.Omission_with_trailing_space
    | Heading | Paragraph | Line | Fixed -> ());
    let trimmed_start = trim_leading view ~start:right ~kind in
    add (Utf16_view.sub view ~start:trimmed_start ~stop:text_length) Diff_fragment.Same

let clip_fragments ~fragments =
  let fragment_count = Dynarray.length fragments in
  if fragment_count = 5 then fragments
  else (
    let clipped = Dynarray.create () in
    let last_content_index = fragment_count - 3 in
    for index = 0 to fragment_count - 1 do
      let fragment = Dynarray.get fragments index in
      let keep_unclipped () = Dynarray.add_last clipped fragment in
      if fragment.Diff_fragment.kind <> Diff_fragment.Same || fragment.Diff_fragment.color <> None
      then keep_unclipped ()
      else
        let view = Utf16_view.of_string fragment.Diff_fragment.text in
        let text_length = Utf16_view.length view in
        if text_length < minimum_right_clip_length && text_length < minimum_left_clip_length then
          keep_unclipped ()
        else
          let lines = line_positions_with_bounds view in
          let heading_starts, heading_ends = heading_spans view in
          let paragraphs = paragraph_positions_with_bounds view in
          let range_left =
            if index = 2 then None else find_left_range view ~lines ~heading_ends ~paragraphs
          in
          let range_right =
            if index = last_content_index then None
            else find_right_range view ~lines ~heading_starts ~paragraphs
          in
          if
            ranges_are_too_close ~lines ~range_left ~range_right
            || (range_left = None && range_right = None)
          then keep_unclipped ()
          else clip_fragment ~clipped ~view ~range_left ~range_right
    done;
    clipped)
