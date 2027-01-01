let matches_at haystack needle start =
  let needle_length = String.length needle in
  let rec compare_bytes offset =
    offset >= needle_length
    || (Char.equal haystack.[start + offset] needle.[offset] && compare_bytes (offset + 1))
  in
  compare_bytes 0

let index_of ~haystack ~needle =
  let last_possible_start = String.length haystack - String.length needle in
  let rec scan start =
    if start > last_possible_start then -1
    else if matches_at haystack needle start then start
    else scan (start + 1)
  in
  scan 0

let replace_all ~needle ~replacement text =
  let needle_length = String.length needle in
  if needle_length = 0 then text
  else (
    let text_length = String.length text in
    let result = Buffer.create text_length in
    let rec scan position =
      if position >= text_length then ()
      else if position + needle_length <= text_length && matches_at text needle position then (
        Buffer.add_string result replacement;
        scan (position + needle_length))
      else (
        Buffer.add_char result text.[position];
        scan (position + 1))
    in
    scan 0;
    Buffer.contents result)

let replace_first ~needle ~replacement text =
  if String.length needle = 0 then text
  else
    match index_of ~haystack:text ~needle with
    | -1 -> text
    | position ->
      let after_position = position + String.length needle in
      String.sub text 0 position ^ replacement
      ^ String.sub text after_position (String.length text - after_position)
