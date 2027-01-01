type t = { text : string; token_store : Token_store.t; word_counts : (string, int) Hashtbl.t }

let normalize_line_endings raw_text =
  let text_length = String.length raw_text in
  let buffer = Buffer.create text_length in
  let index = ref 0 in

  while !index < text_length do
    match raw_text.[!index] with
    | '\r' ->
        if !index + 1 < text_length && raw_text.[!index + 1] = '\n' then (
          Buffer.add_char buffer '\n';
          index := !index + 2)
        else (
          Buffer.add_char buffer '\n';
          incr index)
    | character ->
        Buffer.add_char buffer character;
        incr index
  done;

  Buffer.contents buffer

let accumulate_word_counts word_counts spans text =
  List.iter
    (fun (span_start, span_length) ->
      let word = String.sub text span_start span_length in
      let current_count = try Hashtbl.find word_counts word with Not_found -> 0 in
      Hashtbl.replace word_counts word (current_count + 1))
    spans

let create raw_text =
  let normalized_text = normalize_line_endings raw_text in
  let word_counts = Hashtbl.create 1000 in

  accumulate_word_counts word_counts (Word_lexer.word_run_spans normalized_text) normalized_text;
  accumulate_word_counts word_counts (Chunk_lexer.chunk_spans normalized_text) normalized_text;

  { text = normalized_text; token_store = Token_store.create (); word_counts }

let text t = t.text
let token_store t = t.token_store
let word_occurrence_count t word = try Hashtbl.find t.word_counts word with Not_found -> 0

let split_whole_text t level =
  let pieces = Lexer.pieces_for_level level t.text in
  Token_store.append_whole_text_pieces t.token_store pieces

let refine_unlinked_tokens t level =
  Token_store.iterate_linked_tokens t.token_store ~f:(fun position token ->
      if Token_index.is_none token.link then
        let pieces = Lexer.pieces_for_level level token.text in
        Token_store.replace_token_with_pieces t.token_store ~position ~pieces)

let split_token_into_characters t position =
  let token = Token_store.token_at t.token_store position in
  let pieces = Lexer.pieces_for_level Split_level.Character token.text in
  Token_store.replace_token_with_pieces t.token_store ~position ~pieces

let enumerate_tokens t = Token_store.enumerate_linked_tokens t.token_store
