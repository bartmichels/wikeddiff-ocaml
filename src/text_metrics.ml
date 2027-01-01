let code_units_of codepoint = if codepoint > 0xFFFF then 2 else 1

let utf16_length text =
  let text_length = String.length text in
  let rec count position accumulated =
    if position >= text_length then accumulated
    else
      match Utf8.decode_at text ~position with
      | None -> accumulated
      | Some (codepoint, byte_length) ->
        count (position + byte_length) (accumulated + code_units_of codepoint)
  in
  count 0 0

let byte_offset_of_utf16_offset text wanted_code_unit_offset =
  let text_length = String.length text in
  let rec scan position code_unit_offset =
    if position >= text_length || code_unit_offset >= wanted_code_unit_offset then position
    else
      match Utf8.decode_at text ~position with
      | None -> position
      | Some (codepoint, byte_length) ->
        scan (position + byte_length) (code_unit_offset + code_units_of codepoint)
  in
  scan 0 0

let word_count text = List.length (Word_lexer.word_run_spans text)

let is_blank_block text =
  let text_length = String.length text in
  let rec all_blanks_except_tab position =
    if position >= text_length then true
    else
      match Utf8.decode_at text ~position with
      | None -> false
      | Some (codepoint, byte_length) ->
        codepoint <> 0x09
        && Character_class.is_javascript_whitespace codepoint
        && all_blanks_except_tab (position + byte_length)
  in
  text_length > 0
  && (all_blanks_except_tab 0 || (utf16_length text = 1 && not (String.equal text "\t")))
