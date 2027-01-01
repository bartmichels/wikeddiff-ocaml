type t = { text : string; byte_offsets : int array; codepoints : int array }

let of_string text =
  let text_length = String.length text in
  let byte_offsets = Dynarray.create () in
  let codepoints = Dynarray.create () in
  let rec scan position =
    if position < text_length then
      match Utf8.decode_at text ~position with
      | None -> ()
      | Some (codepoint, byte_length) ->
        Dynarray.add_last byte_offsets position;
        Dynarray.add_last codepoints codepoint;
        if codepoint > 0xFFFF then (
          Dynarray.add_last byte_offsets position;
          Dynarray.add_last codepoints codepoint);
        scan (position + byte_length)
  in
  scan 0;
  Dynarray.add_last byte_offsets text_length;
  { text; byte_offsets = Dynarray.to_array byte_offsets; codepoints = Dynarray.to_array codepoints }

let length t = Array.length t.codepoints
let codepoint_at t index = t.codepoints.(index)

let sub t ~start ~stop =
  let start_byte = t.byte_offsets.(start) in
  let stop_byte = t.byte_offsets.(stop) in
  String.sub t.text start_byte (stop_byte - start_byte)
