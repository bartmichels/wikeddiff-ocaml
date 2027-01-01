let no_change_start = "<div class=\"wikEdDiffNoChange\" title=\"=\">"
let no_change_end = "</div>"
let container_start = "<div class=\"wikEdDiffContainer\" id=\"wikEdDiffContainer\">"
let container_end = "</div>"
let fragment_start = "<pre class=\"wikEdDiffFragment\" style=\"white-space: pre-wrap;\">"
let fragment_end = "</pre>"
let separator = "<div class=\"wikEdDiffSeparator\"></div>"
let insert_start = "<span class=\"wikEdDiffInsert\" title=\"+\">"
let insert_start_blank = "<span class=\"wikEdDiffInsert wikEdDiffInsertBlank\" title=\"+\">"
let insert_end = "</span>"
let delete_start = "<span class=\"wikEdDiffDelete\" title=\"-\">"
let delete_start_blank = "<span class=\"wikEdDiffDelete wikEdDiffDeleteBlank\" title=\"-\">"
let delete_end = "</span>"

let block_start_template =
  "<span class=\"wikEdDiffBlock\"title=\"{title}\" id=\"wikEdDiffBlock{number}\">"

let block_colored_start_template =
  "<span class=\"wikEdDiffBlock wikEdDiffBlock wikEdDiffBlock{number}\"title=\"{title}\" \
   id=\"wikEdDiffBlock{number}\">"

let block_end = "</span>"

let mark_left_template =
  "<span class=\"wikEdDiffMarkLeft{nounicode}\"title=\"{title}\" \
   id=\"wikEdDiffMark{number}\"></span>"

let mark_left_colored_template =
  "<span class=\"wikEdDiffMarkLeft{nounicode} wikEdDiffMark \
   wikEdDiffMark{number}\"title=\"{title}\" id=\"wikEdDiffMark{number}\"></span>"

let mark_right_template =
  "<span class=\"wikEdDiffMarkRight{nounicode}\"title=\"{title}\" \
   id=\"wikEdDiffMark{number}\"></span>"

let mark_right_colored_template =
  "<span class=\"wikEdDiffMarkRight{nounicode} wikEdDiffMark \
   wikEdDiffMark{number}\"title=\"{title}\" id=\"wikEdDiffMark{number}\"></span>"

let newline = "<span class=\"wikEdDiffNewline\">\n</span>"
let tab = "<span class=\"wikEdDiffTab\"><span class=\"wikEdDiffTabSymbol\"></span>\t</span>"
let space = "<span class=\"wikEdDiffSpace\"><span class=\"wikEdDiffSpaceSymbol\"></span> </span>"
let omitted_characters = "<span class=\"wikEdDiffOmittedChars\">…</span>"

let error_start =
  "<div class=\"wikEdDiffError\" title=\"Error: diff not consistent with versions!\">"

let error_end = "</div>"
let empty_difference_message = "(No difference)"
let block_left_symbol = "◀"
let block_right_symbol = "▶"

let block_start ~colored ~number ~title =
  let template = if colored then block_colored_start_template else block_start_template in
  let number_string = string_of_int number in
  let with_number = Substring.replace_all ~needle:"{number}" ~replacement:number_string template in
  let with_nounicode = Substring.replace_all ~needle:"{nounicode}" ~replacement:"" with_number in
  let shortened_title = Html_text.shorten_title title in
  Substring.replace_first ~needle:"{title}" ~replacement:shortened_title with_nounicode

let mark_left ~colored ~number ~title =
  let template = if colored then mark_left_colored_template else mark_left_template in
  let number_string = string_of_int number in
  let with_number = Substring.replace_all ~needle:"{number}" ~replacement:number_string template in
  let with_nounicode = Substring.replace_all ~needle:"{nounicode}" ~replacement:"" with_number in
  let shortened_title = Html_text.shorten_title title in
  Substring.replace_first ~needle:"{title}" ~replacement:shortened_title with_nounicode

let mark_right ~colored ~number ~title =
  let template = if colored then mark_right_colored_template else mark_right_template in
  let number_string = string_of_int number in
  let with_number = Substring.replace_all ~needle:"{number}" ~replacement:number_string template in
  let with_nounicode = Substring.replace_all ~needle:"{nounicode}" ~replacement:"" with_number in
  let shortened_title = Html_text.shorten_title title in
  Substring.replace_first ~needle:"{title}" ~replacement:shortened_title with_nounicode
