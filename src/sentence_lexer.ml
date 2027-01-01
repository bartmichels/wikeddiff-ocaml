let sentence_spans text =
  let text_length = String.length text in

  let rec scan_match start accumulated =
    if start >= text_length then List.rev accumulated
    else
      match try_match_at start with
      | Some end_offset ->
          let span = (start, end_offset - start) in
          scan_match end_offset (span :: accumulated)
      | None -> (
          match Utf8.decode_at text ~position:start with
          | Some (_, byte_length) -> scan_match (start + byte_length) accumulated
          | None -> List.rev accumulated)
  and try_match_at start =
    match Utf8.decode_at text ~position:start with
    | None -> None
    | Some (codepoint, start_byte_length) ->
        if Character_class.is_blank codepoint then None
        else find_first_terminator (start + start_byte_length)
  and find_first_terminator scan_position =
    if scan_position >= text_length then None
    else
      match Utf8.decode_at text ~position:scan_position with
      | None -> None
      | Some (codepoint, byte_length) ->
          if Character_class.is_excluded_from_any_character_pattern codepoint then None
          else if Character_class.is_sentence_terminator codepoint then
            let term_end = scan_position + byte_length in
            consume_all_terminators term_end
          else find_first_terminator (scan_position + byte_length)
  and consume_all_terminators term_position =
    if term_position >= text_length then Some term_position
    else
      match Utf8.decode_at text ~position:term_position with
      | None -> Some term_position
      | Some (codepoint, byte_length) ->
          if Character_class.is_sentence_terminator codepoint then
            consume_all_terminators (term_position + byte_length)
          else check_lookahead term_position
  and check_lookahead after_terminators =
    if after_terminators >= text_length then Some after_terminators
    else
      match Utf8.decode_at text ~position:after_terminators with
      | None -> Some after_terminators
      | Some (codepoint, _) ->
          if Character_class.is_blank codepoint then Some after_terminators
          else find_first_terminator after_terminators
  in
  scan_match 0 []
