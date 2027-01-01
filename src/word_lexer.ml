let is_word_character codepoint =
  Character_class.is_ascii_word_character codepoint
  || Character_class.is_letter_or_digit codepoint
  || codepoint = Char.code '_'

let is_apostrophe codepoint = codepoint = Char.code '\'' || codepoint = 0x2019

let scan_word_run text start_position =
  let text_length = String.length text in
  let rec scan_first_part position found_any =
    if position >= text_length then if found_any then Some position else None
    else
      match Utf8.decode_at text ~position with
      | None -> if found_any then Some position else None
      | Some (codepoint, byte_length) ->
          if is_word_character codepoint then scan_first_part (position + byte_length) true
          else if found_any then Some position
          else None
  in
  match scan_first_part start_position false with
  | None -> None
  | Some first_end ->
      let rec scan_second_part position =
        if position >= text_length then position
        else
          match Utf8.decode_at text ~position with
          | None -> position
          | Some (codepoint, byte_length) ->
              if is_apostrophe codepoint then
                let after_apostrophe = position + byte_length in
                let rec skip_letters letter_position =
                  if letter_position >= text_length then letter_position
                  else
                    match Utf8.decode_at text ~position:letter_position with
                    | None -> letter_position
                    | Some (letter_codepoint, letter_byte_length) ->
                        if is_word_character letter_codepoint then
                          skip_letters (letter_position + letter_byte_length)
                        else letter_position
                in
                let after_letters = skip_letters after_apostrophe in
                scan_second_part after_letters
              else position
      in
      Some (scan_second_part first_end)

let word_run_spans text =
  let text_length = String.length text in
  let rec scan_runs_from position accumulator =
    if position >= text_length then List.rev accumulator
    else
      match scan_word_run text position with
      | Some end_position ->
          scan_runs_from end_position ((position, end_position - position) :: accumulator)
      | None -> (
          match Utf8.decode_at text ~position with
          | None -> List.rev accumulator
          | Some (_, byte_length) -> scan_runs_from (position + byte_length) accumulator)
  in
  scan_runs_from 0 []

let word_token_spans text =
  let text_length = String.length text in

  let try_character_pair position first_character second_character =
    if
      position + 1 < text_length
      && text.[position] = first_character
      && text.[position + 1] = second_character
    then Some 2
    else None
  in

  let try_entity position =
    if position < text_length && text.[position] = '&' then
      let rec find_semicolon scan_position =
        if scan_position >= text_length then None
        else if text.[scan_position] = ';' then
          if scan_position > position + 1 then Some (scan_position - position + 1) else None
        else
          match Utf8.decode_at text ~position:scan_position with
          | None -> None
          | Some (codepoint, byte_length) ->
              if is_word_character codepoint then find_semicolon (scan_position + byte_length)
              else None
      in
      find_semicolon (position + 1)
    else None
  in

  let try_triple_apostrophe position =
    if
      position + 2 < text_length
      && text.[position] = '\''
      && text.[position + 1] = '\''
      && text.[position + 2] = '\''
    then Some 3
    else None
  in

  let try_double_apostrophe position =
    if position + 1 < text_length && text.[position] = '\'' && text.[position + 1] = '\'' then
      Some 2
    else None
  in

  let try_equals position =
    if position < text_length && text.[position] = '=' then
      let rec end_of_equals_run scan_position =
        if scan_position >= text_length || text.[scan_position] <> '=' then scan_position
        else end_of_equals_run (scan_position + 1)
      in
      let equals_count = end_of_equals_run position - position in
      if equals_count >= 2 then Some equals_count else None
    else None
  in

  let try_any_character position =
    if position >= text_length then None
    else
      match Utf8.decode_at text ~position with
      | None -> None
      | Some (codepoint, byte_length) ->
          if Character_class.is_excluded_from_any_character_pattern codepoint then None
          else Some byte_length
  in

  let span_matchers =
    [
      (fun position ->
        match scan_word_run text position with
        | Some end_position -> Some (end_position - position)
        | None -> None);
      (fun position -> try_character_pair position '[' '[');
      (fun position -> try_character_pair position ']' ']');
      (fun position -> try_character_pair position '{' '{');
      (fun position -> try_character_pair position '}' '}');
      try_entity;
      try_triple_apostrophe;
      try_double_apostrophe;
      try_equals;
      (fun position -> try_character_pair position '{' '|');
      (fun position -> try_character_pair position '|' '}');
      (fun position -> try_character_pair position '|' '-');
      try_any_character;
    ]
  in

  let first_matching_span_length position =
    List.fold_left
      (fun already_found matcher ->
        match already_found with Some _ -> already_found | None -> matcher position)
      None span_matchers
  in

  let rec scan_spans_from position accumulator =
    if position >= text_length then List.rev accumulator
    else
      match first_matching_span_length position with
      | Some span_length ->
          scan_spans_from (position + span_length) ((position, span_length) :: accumulator)
      | None -> (
          match Utf8.decode_at text ~position with
          | None -> List.rev accumulator
          | Some (_, byte_length) -> scan_spans_from (position + byte_length) accumulator)
  in
  scan_spans_from 0 []
