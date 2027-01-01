let digit_value character =
  match character with
  | '0' .. '9' -> Char.code character - Char.code '0'
  | 'a' .. 'f' -> Char.code character - Char.code 'a' + 10
  | 'A' .. 'F' -> Char.code character - Char.code 'A' + 10
  | _ -> invalid_arg "Hexadecimal.decode"

let decode encoded =
  let encoded_length = String.length encoded in
  let decoded = Buffer.create (encoded_length / 2) in
  let position = ref 0 in
  while !position + 1 < encoded_length do
    Buffer.add_char decoded
      (Char.chr ((digit_value encoded.[!position] * 16) + digit_value encoded.[!position + 1]));
    position := !position + 2
  done;
  Buffer.contents decoded
