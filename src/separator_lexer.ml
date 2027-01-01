let paragraph_separator_spans text =
  let text_length = String.length text in

  let rec scan_maximal_line_break_run position characters_scanned =
    if position >= text_length then (position, characters_scanned)
    else
      let byte_value = Char.code text.[position] in
      if byte_value = 13 || byte_value = 10 then
        scan_maximal_line_break_run (position + 1) (characters_scanned + 1)
      else (position, characters_scanned)
  in

  let rec scan position collected_spans =
    if position >= text_length then List.rev collected_spans
    else
      let line_break_run_end, characters_in_run = scan_maximal_line_break_run position 0 in
      if characters_in_run >= 2 then
        scan line_break_run_end ((position, line_break_run_end - position) :: collected_spans)
      else
        match Utf8.decode_at text ~position with
        | Some (codepoint, byte_length) ->
            if Char.code text.[position] = 12 || Character_class.is_new_paragraph codepoint then
              scan (position + byte_length) ((position, byte_length) :: collected_spans)
            else scan (position + byte_length) collected_spans
        | None -> List.rev collected_spans
  in

  scan 0 []

let line_separator_spans text =
  let text_length = String.length text in

  let rec scan position collected_spans =
    if position >= text_length then List.rev collected_spans
    else if
      position + 1 < text_length
      && Char.code text.[position] = 13
      && Char.code text.[position + 1] = 10
    then scan (position + 2) ((position, 2) :: collected_spans)
    else if Char.code text.[position] = 10 then
      scan (position + 1) ((position, 1) :: collected_spans)
    else if Char.code text.[position] = 13 then
      scan (position + 1) ((position, 1) :: collected_spans)
    else
      match Utf8.decode_at text ~position with
      | Some (codepoint, byte_length) ->
          if Character_class.is_newline codepoint then
            scan (position + byte_length) ((position, byte_length) :: collected_spans)
          else scan (position + byte_length) collected_spans
      | None -> List.rev collected_spans
  in

  scan 0 []

let character_spans text =
  let result = ref [] in
  let offset = ref 0 in

  while !offset < String.length text do
    match Utf8.decode_at text ~position:!offset with
    | Some (codepoint, byte_length) ->
        if not (Character_class.is_excluded_from_any_character_pattern codepoint) then
          result := (!offset, byte_length) :: !result;
        offset := !offset + byte_length
    | None -> offset := String.length text
  done;

  List.rev !result
