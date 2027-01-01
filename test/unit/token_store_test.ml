module Token_store = Diff_engine.Token_store
module Token_index = Diff_engine.Token_index

let linked_texts store =
  let collected = ref [] in
  Token_store.iterate_linked_tokens store ~f:(fun _ token -> collected := token.text :: !collected);
  List.rev !collected

let describe_texts texts = String.concat "|" texts

let store_with pieces =
  let store = Token_store.create () in
  Token_store.append_whole_text_pieces store pieces;
  store

let position_of_text store wanted_text =
  let found = ref (-1) in
  Token_store.iterate_linked_tokens store ~f:(fun position token ->
      if !found < 0 && token.text = wanted_text then found := position);
  !found

let check_linked_order ~description ~expected store =
  Alcotest.(check string)
    description (describe_texts expected)
    (describe_texts (linked_texts store))

let appending_threads_the_list () =
  let store = store_with [ "alpha"; "beta"; "gamma" ] in
  check_linked_order ~description:"appended order" ~expected:[ "alpha"; "beta"; "gamma" ] store;
  Alcotest.(check int) "token count" 3 (Token_store.token_count store);
  Alcotest.(check int) "first position" 0 (Token_index.position_exn (Token_store.first store));
  Alcotest.(check int) "last position" 2 (Token_index.position_exn (Token_store.last store))

let appending_nothing_leaves_the_list_empty () =
  let store = store_with [] in
  check_linked_order ~description:"empty order" ~expected:[] store;
  Alcotest.(check bool) "first is absent" true (Token_index.is_none (Token_store.first store));
  Alcotest.(check bool) "last is absent" true (Token_index.is_none (Token_store.last store))

let replacing_a_middle_token_relinks_both_neighbours () =
  let store = store_with [ "alpha"; "beta"; "gamma" ] in
  Token_store.replace_token_with_pieces store ~position:1 ~pieces:[ "be"; "ta" ];
  check_linked_order ~description:"middle replaced" ~expected:[ "alpha"; "be"; "ta"; "gamma" ] store;
  Alcotest.(check int) "first is unchanged" 0 (Token_index.position_exn (Token_store.first store));
  Alcotest.(check int) "last is unchanged" 2 (Token_index.position_exn (Token_store.last store))

let replacing_the_first_token_moves_the_head () =
  let store = store_with [ "alpha"; "beta" ] in
  Token_store.replace_token_with_pieces store ~position:0 ~pieces:[ "al"; "pha" ];
  check_linked_order ~description:"head replaced" ~expected:[ "al"; "pha"; "beta" ] store;
  Alcotest.(check string)
    "head token" "al"
    (Token_store.token_at store (Token_index.position_exn (Token_store.first store))).text

let replacing_the_last_token_moves_the_tail () =
  let store = store_with [ "alpha"; "beta" ] in
  Token_store.replace_token_with_pieces store ~position:1 ~pieces:[ "be"; "ta" ];
  check_linked_order ~description:"tail replaced" ~expected:[ "alpha"; "be"; "ta" ] store;
  Alcotest.(check string)
    "tail token" "ta"
    (Token_store.token_at store (Token_index.position_exn (Token_store.last store))).text

let replacing_the_only_token_moves_both_ends () =
  let store = store_with [ "alpha" ] in
  Token_store.replace_token_with_pieces store ~position:0 ~pieces:[ "al"; "pha" ];
  check_linked_order ~description:"only token replaced" ~expected:[ "al"; "pha" ] store;
  Alcotest.(check string)
    "head token" "al"
    (Token_store.token_at store (Token_index.position_exn (Token_store.first store))).text;
  Alcotest.(check string)
    "tail token" "pha"
    (Token_store.token_at store (Token_index.position_exn (Token_store.last store))).text

let replacing_with_nothing_changes_nothing () =
  let store = store_with [ "alpha"; "beta" ] in
  Token_store.replace_token_with_pieces store ~position:0 ~pieces:[];
  check_linked_order ~description:"unchanged" ~expected:[ "alpha"; "beta" ] store

let enumeration_numbers_the_linked_tokens_in_order () =
  let store = store_with [ "alpha"; "beta"; "gamma" ] in
  Token_store.replace_token_with_pieces store ~position:1 ~pieces:[ "be"; "ta" ];
  Token_store.enumerate_linked_tokens store;
  let numbers = ref [] in
  Token_store.iterate_linked_tokens store ~f:(fun _ token -> numbers := token.number :: !numbers);
  Alcotest.(check string)
    "numbers" "0,1,2,3"
    (String.concat "," (List.rev_map string_of_int !numbers))

let splitting_during_iteration_does_not_disturb_the_walk () =
  let store = store_with [ "alpha"; "beta"; "gamma" ] in
  let visited = ref [] in
  Token_store.iterate_linked_tokens store ~f:(fun position token ->
      visited := token.text :: !visited;
      if token.text = "beta" then
        Token_store.replace_token_with_pieces store ~position ~pieces:[ "be"; "ta" ]);
  Alcotest.(check string)
    "visited once each" "alpha|beta|gamma"
    (describe_texts (List.rev !visited));
  check_linked_order ~description:"split applied" ~expected:[ "alpha"; "be"; "ta"; "gamma" ] store

let repeated_splitting_keeps_the_list_consistent () =
  let store = store_with [ "one two"; " "; "three" ] in
  let position_of_pair = position_of_text store "one two" in
  Token_store.replace_token_with_pieces store ~position:position_of_pair
    ~pieces:[ "one"; " "; "two" ];
  let position_of_three = position_of_text store "three" in
  Token_store.replace_token_with_pieces store ~position:position_of_three ~pieces:[ "th"; "ree" ];
  check_linked_order ~description:"nested splits"
    ~expected:[ "one"; " "; "two"; " "; "th"; "ree" ]
    store

let tests =
  [
    ("appending threads the linked list", `Quick, appending_threads_the_list);
    ("appending nothing leaves the list empty", `Quick, appending_nothing_leaves_the_list_empty);
    ( "replacing a middle token relinks both neighbours",
      `Quick,
      replacing_a_middle_token_relinks_both_neighbours );
    ("replacing the first token moves the head", `Quick, replacing_the_first_token_moves_the_head);
    ("replacing the last token moves the tail", `Quick, replacing_the_last_token_moves_the_tail);
    ("replacing the only token moves both ends", `Quick, replacing_the_only_token_moves_both_ends);
    ("replacing with nothing changes nothing", `Quick, replacing_with_nothing_changes_nothing);
    ( "enumeration numbers the linked tokens in order",
      `Quick,
      enumeration_numbers_the_linked_tokens_in_order );
    ( "splitting during iteration does not disturb the walk",
      `Quick,
      splitting_during_iteration_does_not_disturb_the_walk );
    ( "repeated splitting keeps the list consistent",
      `Quick,
      repeated_splitting_keeps_the_list_consistent );
  ]
