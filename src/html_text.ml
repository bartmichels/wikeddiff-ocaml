let escape text =
  let result = Buffer.create (String.length text) in
  for index = 0 to String.length text - 1 do
    match text.[index] with
    | '&' -> Buffer.add_string result "&amp;"
    | '<' -> Buffer.add_string result "&lt;"
    | '>' -> Buffer.add_string result "&gt;"
    | '"' -> Buffer.add_string result "&quot;"
    | character -> Buffer.add_char result character
  done;
  Buffer.contents result

let mark_up_blanks ~highlight text =
  let result = Buffer.create (String.length text * 2) in
  for index = 0 to String.length text - 1 do
    match text.[index] with
    | ' ' when highlight ->
        Buffer.add_string result
          "<span class=\"wikEdDiffSpace\"><span class=\"wikEdDiffSpaceSymbol\"></span> </span>"
    | '\n' when highlight -> Buffer.add_string result "<span class=\"wikEdDiffNewline\">\n</span>"
    | '\t' ->
        Buffer.add_string result
          "<span class=\"wikEdDiffTab\"><span class=\"wikEdDiffTabSymbol\"></span>\t</span>"
    | character -> Buffer.add_char result character
  done;
  Buffer.contents result

let shorten_title title =
  let title_length = Text_metrics.utf16_length title in
  let maximum_length = 512 in
  let kept_end_length = 128 in
  let gap_mark = " [...] " in
  let shortened =
    if title_length > maximum_length then (
      let kept_start_length = maximum_length - String.length gap_mark - kept_end_length in
      let start_cut = Text_metrics.byte_offset_of_utf16_offset title kept_start_length in
      let end_cut =
        Text_metrics.byte_offset_of_utf16_offset title (title_length - kept_end_length)
      in
      String.sub title 0 start_cut ^ gap_mark
      ^ String.sub title end_cut (String.length title - end_cut))
    else title
  in
  escape shortened
  |> Substring.replace_all ~needle:"\t" ~replacement:"&nbsp;&nbsp;"
  |> Substring.replace_all ~needle:"  " ~replacement:"&nbsp;&nbsp;"
