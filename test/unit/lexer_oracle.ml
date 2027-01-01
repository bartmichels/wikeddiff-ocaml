let oracle_file_path = "../fixtures/lexer_oracle.txt"

let parse_spans text =
  String.split_on_char ' ' (String.trim text)
  |> List.filter (fun field -> String.length field > 0)
  |> List.map (fun field ->
      match String.split_on_char ':' field with
      | [ offset; length ] -> (int_of_string offset, int_of_string length)
      | _ -> invalid_arg ("parse_spans: " ^ field))

type oracle_case = { input : string; expected_spans_by_pattern : (string * (int * int) list) list }

let read_oracle_cases () =
  let channel = open_in_bin oracle_file_path in
  let cases = ref [] in
  let current_input = ref "" in
  let current_patterns = ref [] in
  let flush_current_case () =
    if !current_patterns <> [] then
      cases :=
        { input = !current_input; expected_spans_by_pattern = List.rev !current_patterns } :: !cases
  in
  (try
     while true do
       let line = input_line channel in
       match String.index_opt line ' ' with
       | None ->
           if line = "case" then (
             flush_current_case ();
             current_input := "";
             current_patterns := [])
       | Some separator_position ->
           let keyword = String.sub line 0 separator_position in
           let remainder =
             String.sub line (separator_position + 1) (String.length line - separator_position - 1)
           in
           if keyword = "case" then (
             flush_current_case ();
             current_input := Hexadecimal.decode (String.trim remainder);
             current_patterns := [])
           else current_patterns := (keyword, parse_spans remainder) :: !current_patterns
     done
   with End_of_file -> ());
  close_in channel;
  flush_current_case ();
  List.rev !cases

let spans_from_port pattern_name text =
  match pattern_name with
  | "paragraph" -> Diff_engine.Separator_lexer.paragraph_separator_spans text
  | "line" -> Diff_engine.Separator_lexer.line_separator_spans text
  | "character" -> Diff_engine.Separator_lexer.character_spans text
  | "sentence" -> Diff_engine.Sentence_lexer.sentence_spans text
  | "chunk" -> Diff_engine.Chunk_lexer.chunk_spans text
  | "word" -> Diff_engine.Word_lexer.word_token_spans text
  | "word_run" -> Diff_engine.Word_lexer.word_run_spans text
  | _ -> invalid_arg ("spans_from_port: " ^ pattern_name)

let describe_spans spans =
  String.concat " " (List.map (fun (offset, length) -> Printf.sprintf "%d:%d" offset length) spans)

let text_contains_astral_character text =
  let rec scan position =
    if position >= String.length text then false
    else
      match Diff_engine.Utf8.decode_at text ~position with
      | None -> false
      | Some (codepoint, byte_length) ->
          if codepoint > 0xFFFF then true else scan (position + byte_length)
  in
  scan 0

let check_pattern pattern_name () =
  let cases =
    List.filter (fun case -> not (text_contains_astral_character case.input)) (read_oracle_cases ())
  in
  List.iter
    (fun case ->
      match List.assoc_opt pattern_name case.expected_spans_by_pattern with
      | None -> ()
      | Some expected_spans ->
          let actual_spans = spans_from_port pattern_name case.input in
          Alcotest.(check string)
            (Printf.sprintf "%s of %S" pattern_name case.input)
            (describe_spans expected_spans) (describe_spans actual_spans))
    cases

let tests =
  List.map
    (fun pattern_name ->
      (pattern_name ^ " matches the javascript engine", `Quick, check_pattern pattern_name))
    [ "paragraph"; "line"; "sentence"; "chunk"; "word"; "character"; "word_run" ]
