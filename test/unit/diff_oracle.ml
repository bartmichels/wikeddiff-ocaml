let oracle_file_path = "../fixtures/diff_oracle.txt"

type oracle_case = {
  settings : Diff_engine.Diff_settings.t;
  old_text : string;
  new_text : string;
  expected_html : string;
}

let settings_of_fields fields =
  match fields with
  | [ detail_level_name; scope_name; block_minimum_length_text ] ->
      let detail_level =
        match detail_level_name with
        | "character" -> Diff_engine.Diff_settings.Character
        | "word" -> Diff_engine.Diff_settings.Word
        | other -> invalid_arg ("unknown detail level: " ^ other)
      in
      let scope =
        match scope_name with
        | "whole_document" -> Diff_engine.Diff_settings.Whole_document
        | "changed_sections" -> Diff_engine.Diff_settings.Changed_sections
        | other -> invalid_arg ("unknown scope: " ^ other)
      in
      Diff_engine.Diff_settings.create ~detail_level ~scope
        ~block_minimum_length:(int_of_string block_minimum_length_text)
  | _ -> invalid_arg "expected three settings fields"

let split_on_first_space line =
  match String.index_opt line ' ' with
  | None -> (line, "")
  | Some separator_position ->
      ( String.sub line 0 separator_position,
        String.sub line (separator_position + 1) (String.length line - separator_position - 1) )

let read_oracle_cases () =
  let channel = open_in_bin oracle_file_path in
  let cases = ref [] in
  let pending_settings = ref None in
  let pending_old_text = ref "" in
  let pending_new_text = ref "" in
  (try
     while true do
       let keyword, remainder = split_on_first_space (input_line channel) in
       match keyword with
       | "case" ->
           pending_settings :=
             Some
               (settings_of_fields
                  (List.filter
                     (fun field -> String.length field > 0)
                     (String.split_on_char ' ' remainder)))
       | "old" -> pending_old_text := Hexadecimal.decode remainder
       | "new" -> pending_new_text := Hexadecimal.decode remainder
       | "html" ->
           let settings =
             match !pending_settings with
             | Some settings -> settings
             | None -> invalid_arg "html line before case line"
           in
           cases :=
             {
               settings;
               old_text = !pending_old_text;
               new_text = !pending_new_text;
               expected_html = Hexadecimal.decode remainder;
             }
             :: !cases
       | other -> invalid_arg ("unknown oracle keyword: " ^ other)
     done
   with End_of_file -> ());
  close_in channel;
  List.rev !cases

let oracle_cases = read_oracle_cases ()
let describe_case case = Printf.sprintf "old=%S new=%S" case.old_text case.new_text

let describe_variant (settings : Diff_engine.Diff_settings.t) =
  let detail_level =
    match settings.detail_level with
    | Diff_engine.Diff_settings.Character -> "character detail"
    | Diff_engine.Diff_settings.Word -> "word detail"
  in
  let scope =
    match settings.scope with
    | Diff_engine.Diff_settings.Whole_document -> "over the whole document"
    | Diff_engine.Diff_settings.Changed_sections -> "over changed sections only"
  in
  Printf.sprintf "%s %s with block minimum length %d" detail_level scope
    settings.block_minimum_length

let same_variant (left : Diff_engine.Diff_settings.t) (right : Diff_engine.Diff_settings.t) =
  left.detail_level = right.detail_level
  && left.scope = right.scope
  && left.block_minimum_length = right.block_minimum_length

let distinct_variants =
  List.fold_left
    (fun collected case ->
      if List.exists (same_variant case.settings) collected then collected
      else collected @ [ case.settings ])
    [] oracle_cases

let check_variant variant () =
  let selected = List.filter (fun case -> same_variant case.settings variant) oracle_cases in
  Alcotest.(check bool) "the oracle covers this variant" true (selected <> []);
  List.iter
    (fun case ->
      let produced =
        Diff_engine.Diff_html.render ~settings:case.settings
          (Diff_engine.Engine.compare ~settings:case.settings ~old_text:case.old_text
             ~new_text:case.new_text)
      in
      Alcotest.(check string) (describe_case case) case.expected_html produced)
    selected

let tests =
  List.map
    (fun variant -> (describe_variant variant, `Quick, check_variant variant))
    distinct_variants
