let fold_codepoints text ~initial ~f =
  let text_length = String.length text in
  let rec scan position accumulated =
    if position >= text_length then accumulated
    else
      match Utf8.decode_at text ~position with
      | None -> accumulated
      | Some (codepoint, byte_length) -> scan (position + byte_length) (f accumulated codepoint)
  in
  scan 0 initial

let last_codepoint text = fold_codepoints text ~initial:None ~f:(fun _ codepoint -> Some codepoint)

let is_blank_codepoint codepoint =
  Character_class.is_blank codepoint
  || Character_class.is_newline codepoint
  || Character_class.is_new_paragraph codepoint

let contains_non_blank_character text =
  fold_codepoints text ~initial:false ~f:(fun found codepoint ->
      found || not (is_blank_codepoint codepoint))

let ends_with_line_break text =
  match last_codepoint text with
  | None -> false
  | Some codepoint ->
      Character_class.is_newline codepoint || Character_class.is_new_paragraph codepoint

let ends_with_blank text =
  match last_codepoint text with
  | None -> false
  | Some codepoint -> Character_class.is_blank codepoint
