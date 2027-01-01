let spans_for_level level text =
  match (level : Split_level.t) with
  | Paragraph -> Separator_lexer.paragraph_separator_spans text
  | Line -> Separator_lexer.line_separator_spans text
  | Sentence -> Sentence_lexer.sentence_spans text
  | Chunk -> Chunk_lexer.chunk_spans text
  | Word -> Word_lexer.word_token_spans text
  | Character -> Separator_lexer.character_spans text

let pieces_for_level level text =
  let spans = spans_for_level level text in
  let collected_pieces = ref [] in
  let position_after_previous_span = ref 0 in
  List.iter
    (fun (span_start, span_length) ->
      if span_start > !position_after_previous_span then
        collected_pieces :=
          String.sub text !position_after_previous_span (span_start - !position_after_previous_span)
          :: !collected_pieces;
      collected_pieces := String.sub text span_start span_length :: !collected_pieces;
      position_after_previous_span := span_start + span_length)
    spans;
  if !position_after_previous_span < String.length text then
    collected_pieces :=
      String.sub text !position_after_previous_span
        (String.length text - !position_after_previous_span)
      :: !collected_pieces;
  List.rev !collected_pieces
