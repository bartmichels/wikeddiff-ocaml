let decode_at text ~position =
  let text_length = String.length text in
  if position < 0 || position >= text_length then None
  else
    let leading_byte = Char.code (String.get text position) in

    let is_continuation_byte byte = byte land 0xC0 = 0x80 in

    let get_byte offset =
      if offset < text_length then Some (Char.code (String.get text offset)) else None
    in

    if leading_byte < 0x80 then Some (leading_byte, 1)
    else if leading_byte < 0xC0 then Some (leading_byte, 1)
    else if leading_byte < 0xC2 then Some (leading_byte, 1)
    else if leading_byte < 0xE0 then
      match get_byte (position + 1) with
      | Some first_continuation_byte when is_continuation_byte first_continuation_byte ->
          let codepoint =
            ((leading_byte land 0x1F) lsl 6) lor (first_continuation_byte land 0x3F)
          in
          Some (codepoint, 2)
      | _ -> Some (leading_byte, 1)
    else if leading_byte < 0xF0 then
      match (get_byte (position + 1), get_byte (position + 2)) with
      | Some first_continuation_byte, Some second_continuation_byte
        when is_continuation_byte first_continuation_byte
             && is_continuation_byte second_continuation_byte ->
          let codepoint =
            ((leading_byte land 0x0F) lsl 12)
            lor ((first_continuation_byte land 0x3F) lsl 6)
            lor (second_continuation_byte land 0x3F)
          in
          if (codepoint >= 0xD800 && codepoint <= 0xDFFF) || codepoint < 0x800 then
            Some (leading_byte, 1)
          else Some (codepoint, 3)
      | _ -> Some (leading_byte, 1)
    else if leading_byte < 0xF5 then
      match (get_byte (position + 1), get_byte (position + 2), get_byte (position + 3)) with
      | Some first_continuation_byte, Some second_continuation_byte, Some third_continuation_byte
        when is_continuation_byte first_continuation_byte
             && is_continuation_byte second_continuation_byte
             && is_continuation_byte third_continuation_byte ->
          let codepoint =
            ((leading_byte land 0x07) lsl 18)
            lor ((first_continuation_byte land 0x3F) lsl 12)
            lor ((second_continuation_byte land 0x3F) lsl 6)
            lor (third_continuation_byte land 0x3F)
          in
          if codepoint > 0x10FFFF || codepoint < 0x10000 then Some (leading_byte, 1)
          else Some (codepoint, 4)
      | _ -> Some (leading_byte, 1)
    else Some (leading_byte, 1)

let byte_length_of_codepoint codepoint =
  if codepoint < 0 || codepoint > 0x10FFFF then 1
  else if codepoint < 0x80 then 1
  else if codepoint < 0x800 then 2
  else if codepoint < 0x10000 then 3
  else 4
