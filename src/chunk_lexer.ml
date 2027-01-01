let chunk_spans text =
  let text_length = String.length text in
  let result = ref [] in
  let offset = ref 0 in

  let try_match_bracketed_link start_offset =
    if
      start_offset + 3 < text_length
      && Char.code text.[start_offset] = 0x5B
      && Char.code text.[start_offset + 1] = 0x5B
    then (
      let current = ref (start_offset + 2) in
      let characters_seen = ref 0 in
      let matched = ref false in
      while !current + 1 < text_length && not !matched do
        let byte_value = Char.code text.[!current] in
        if byte_value = 0x5D && Char.code text.[!current + 1] = 0x5D && !characters_seen > 0 then
          matched := true
        else if byte_value = 0x5B || byte_value = 0x5D || byte_value = 0x0A then
          current := text_length
        else
          match Utf8.decode_at text ~position:!current with
          | Some (_, byte_length) ->
              incr characters_seen;
              current := !current + byte_length
          | None -> current := text_length
      done;
      if !matched then Some (!current + 2 - start_offset) else None)
    else None
  in

  let try_match_braced_template start_offset =
    if
      start_offset + 3 < text_length
      && Char.code text.[start_offset] = 0x7B
      && Char.code text.[start_offset + 1] = 0x7B
    then (
      let current = ref (start_offset + 2) in
      let characters_seen = ref 0 in
      let matched = ref false in
      while !current + 1 < text_length && not !matched do
        let byte_value = Char.code text.[!current] in
        if byte_value = 0x7D && Char.code text.[!current + 1] = 0x7D && !characters_seen > 0 then
          matched := true
        else if byte_value = 0x7B || byte_value = 0x7D || byte_value = 0x0A then
          current := text_length
        else
          match Utf8.decode_at text ~position:!current with
          | Some (_, byte_length) ->
              incr characters_seen;
              current := !current + byte_length
          | None -> current := text_length
      done;
      if !matched then Some (!current + 2 - start_offset) else None)
    else None
  in

  let try_match_single_bracket_link start_offset =
    if start_offset + 2 < text_length && Char.code text.[start_offset] = 0x5B then (
      let current = ref (start_offset + 1) in
      let characters_seen = ref 0 in
      let matched = ref false in
      while !current < text_length && not !matched do
        let byte_value = Char.code text.[!current] in
        if byte_value = 0x5D && !characters_seen > 0 then matched := true
        else if byte_value = 0x5B || byte_value = 0x5D || byte_value = 0x0A then
          current := text_length
        else
          match Utf8.decode_at text ~position:!current with
          | Some (_, byte_length) ->
              incr characters_seen;
              current := !current + byte_length
          | None -> current := text_length
      done;
      if !matched then Some (!current + 1 - start_offset) else None)
    else None
  in

  let try_match_markup_tag start_offset =
    if start_offset + 2 < text_length && Char.code text.[start_offset] = 0x3C then (
      let has_slash = start_offset + 1 < text_length && Char.code text.[start_offset + 1] = 0x2F in
      let content_start = if has_slash then start_offset + 2 else start_offset + 1 in
      let current = ref content_start in
      let characters_seen = ref 0 in
      let matched = ref false in
      while !current < text_length && not !matched do
        let byte_value = Char.code text.[!current] in
        if byte_value = 0x3E && !characters_seen > 0 then matched := true
        else if
          byte_value = 0x3C
          || byte_value = 0x3E
          || byte_value = 0x5B
          || byte_value = 0x5D
          || byte_value = 0x7B
          || byte_value = 0x7D
          || byte_value = 0x0A
        then current := text_length
        else
          match Utf8.decode_at text ~position:!current with
          | Some (_, byte_length) ->
              incr characters_seen;
              current := !current + byte_length
          | None -> current := text_length
      done;
      if !matched then Some (!current + 1 - start_offset) else None)
    else None
  in

  let try_match_bracketed_link_with_trailing_pipe start_offset =
    if
      start_offset + 3 < text_length
      && Char.code text.[start_offset] = 0x5B
      && Char.code text.[start_offset + 1] = 0x5B
    then (
      let current = ref (start_offset + 2) in
      let characters_seen = ref 0 in
      let matched = ref false in
      while !current + 2 < text_length && not !matched do
        let byte_value = Char.code text.[!current] in
        if
          byte_value = 0x5D
          && Char.code text.[!current + 1] = 0x5D
          && Char.code text.[!current + 2] = 0x7C
          && !characters_seen > 0
        then matched := true
        else if byte_value = 0x5B || byte_value = 0x5D || byte_value = 0x7C || byte_value = 0x0A
        then current := text_length
        else
          match Utf8.decode_at text ~position:!current with
          | Some (_, byte_length) ->
              incr characters_seen;
              current := !current + byte_length
          | None -> current := text_length
      done;
      if !matched then Some (!current + 3 - start_offset) else None)
    else None
  in

  let try_match_template_parameter_start start_offset =
    if
      start_offset + 3 < text_length
      && Char.code text.[start_offset] = 0x7B
      && Char.code text.[start_offset + 1] = 0x7B
    then (
      let current = ref (start_offset + 2) in
      let characters_seen = ref 0 in
      let matched = ref false in
      while !current < text_length && not !matched do
        let byte_value = Char.code text.[!current] in
        if byte_value = 0x7C && !characters_seen > 0 then matched := true
        else if byte_value = 0x7B || byte_value = 0x7D || byte_value = 0x7C || byte_value = 0x0A
        then current := text_length
        else
          match Utf8.decode_at text ~position:!current with
          | Some (_, byte_length) ->
              incr characters_seen;
              current := !current + byte_length
          | None -> current := text_length
      done;
      if !matched then Some (!current + 1 - start_offset) else None)
    else None
  in

  let try_match_url start_offset =
    let left_is_word_char =
      if start_offset = 0 then false
      else
        match Utf8.decode_at text ~position:(start_offset - 1) with
        | Some (codepoint, _) -> Character_class.is_ascii_word_character codepoint
        | None -> false
    in

    let right_is_word_char =
      match Utf8.decode_at text ~position:start_offset with
      | Some (codepoint, _) -> Character_class.is_ascii_word_character codepoint
      | None -> false
    in

    if left_is_word_char = right_is_word_char then None
    else
      let is_forbidden_character codepoint =
        codepoint <= 0x20
        || codepoint = 0x7F
        || Character_class.is_javascript_whitespace codepoint
        || codepoint = 0x22
        || codepoint = 0x5B
        || codepoint = 0x5D
      in

      let url_content_start =
        if start_offset + 8 <= text_length && String.sub text start_offset 8 = "https://" then
          Some (start_offset + 8)
        else if start_offset + 7 <= text_length && String.sub text start_offset 7 = "http://" then
          Some (start_offset + 7)
        else if start_offset + 2 <= text_length && String.sub text start_offset 2 = "//" then
          Some (start_offset + 2)
        else None
      in

      match url_content_start with
      | None -> None
      | Some url_start ->
          let current = ref url_start in
          let characters_seen = ref 0 in
          let matched_length = ref 0 in
          let found_end = ref false in

          while !current <= text_length && not !found_end do
            if !current = text_length then
              if !characters_seen > 0 then (
                matched_length := text_length - start_offset;
                found_end := true)
              else found_end := true
            else
              match Utf8.decode_at text ~position:!current with
              | Some (codepoint, byte_length) ->
                  if is_forbidden_character codepoint then
                    if !characters_seen > 0 then (
                      matched_length := !current - start_offset;
                      found_end := true)
                    else found_end := true
                  else (
                    incr characters_seen;
                    current := !current + byte_length)
              | None ->
                  if !characters_seen > 0 then (
                    matched_length := !current - start_offset;
                    found_end := true)
                  else found_end := true
          done;

          if !characters_seen > 0 then Some !matched_length else None
  in

  while !offset < text_length do
    let start = !offset in
    let matched = ref false in

    let matched_length =
      match try_match_bracketed_link start with
      | Some length ->
          matched := true;
          length
      | None -> (
          match try_match_braced_template start with
          | Some length ->
              matched := true;
              length
          | None -> (
              match try_match_single_bracket_link start with
              | Some length ->
                  matched := true;
                  length
              | None -> (
                  match try_match_markup_tag start with
                  | Some length ->
                      matched := true;
                      length
                  | None -> (
                      match try_match_bracketed_link_with_trailing_pipe start with
                      | Some length ->
                          matched := true;
                          length
                      | None -> (
                          match try_match_template_parameter_start start with
                          | Some length ->
                              matched := true;
                              length
                          | None -> (
                              match try_match_url start with
                              | Some length ->
                                  matched := true;
                                  length
                              | None -> -1))))))
    in

    if !matched then (
      result := (start, matched_length) :: !result;
      offset := start + matched_length)
    else
      match Utf8.decode_at text ~position:start with
      | Some (_, byte_length) -> offset := start + byte_length
      | None -> offset := text_length
  done;

  List.rev !result
