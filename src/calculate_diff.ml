type symbol = {
  mutable new_count : int;
  mutable old_count : int;
  mutable new_token : Token_index.t;
  mutable old_token : Token_index.t;
}

type symbol_table = {
  entries : symbol Dynarray.t;
  index_by_token_text : (string, int) Hashtbl.t;
  mutable any_token_linked : bool;
}

type t = {
  shared_symbols : symbol_table;
  mutable borders_down : (int * int) list;
  mutable borders_up : (int * int) list;
}

let recursion_limit = 10

let create_symbol_table () =
  {
    entries = Dynarray.create ();
    index_by_token_text = Hashtbl.create 1000;
    any_token_linked = false;
  }

let create () = { shared_symbols = create_symbol_table (); borders_down = []; borders_up = [] }

let words_and_chunks_of token_text =
  let piece_of (offset, length) = String.sub token_text offset length in
  Array.of_list
    (List.map piece_of (Word_lexer.word_run_spans token_text)
    @ List.map piece_of (Chunk_lexer.chunk_spans token_text))

let run state ~settings ~new_text ~old_text ~level ~recurse =
  let new_store = Diff_text.token_store new_text in
  let old_store = Diff_text.token_store old_text in
  let new_token_at index : Token_store.token =
    Token_store.token_at new_store (Token_index.position_exn index)
  in
  let old_token_at index : Token_store.token =
    Token_store.token_at old_store (Token_index.position_exn index)
  in
  let step_to_next (token : Token_store.token) = token.next in
  let step_to_previous (token : Token_store.token) = token.previous in

  let rec diff_region ~repeating ~new_start ~old_start ~up ~recursion_level =
    let at_top_level = recursion_level = 0 && not repeating in
    let symbols = if at_top_level then state.shared_symbols else create_symbol_table () in
    let borders_down = Dynarray.of_list (if at_top_level then state.borders_down else []) in
    let borders_up = Dynarray.of_list (if at_top_level then state.borders_up else []) in
    let borders_down_next = Dynarray.create () in
    let borders_up_next = Dynarray.create () in

    let symbol_index_of token_text =
      match Hashtbl.find_opt symbols.index_by_token_text token_text with
      | Some symbol_index -> symbol_index
      | None ->
          let symbol_index = Dynarray.length symbols.entries in
          Dynarray.add_last symbols.entries
            {
              new_count = 0;
              old_count = 0;
              new_token = Token_index.none;
              old_token = Token_index.none;
            };
          Hashtbl.replace symbols.index_by_token_text token_text symbol_index;
          symbol_index
    in

    let collect_into_symbol_table ~(token_at : Token_index.t -> Token_store.token) ~start ~record =
      let step (token : Token_store.token) = if up then token.previous else token.next in
      let rec scan current_index =
        if not (Token_index.is_none current_index) then
          let current_token = token_at current_index in
          if Token_index.is_none current_token.link then (
            record (Dynarray.get symbols.entries (symbol_index_of current_token.text)) current_index;
            scan (step current_token))
          else if recursion_level > 0 then ()
          else scan (step current_token)
      in
      scan start
    in

    let parse_new_text_into_symbol_table () =
      collect_into_symbol_table ~token_at:new_token_at ~start:new_start
        ~record:(fun symbol token_index ->
          symbol.new_count <- symbol.new_count + 1;
          if Token_index.is_none symbol.new_token then symbol.new_token <- token_index)
    in

    let parse_old_text_into_symbol_table () =
      collect_into_symbol_table ~token_at:old_token_at ~start:old_start
        ~record:(fun symbol token_index ->
          symbol.old_count <- symbol.old_count + 1;
          symbol.old_token <- token_index)
    in

    let connect_unique_tokens () =
      let symbol_count = Dynarray.length symbols.entries in
      let symbol_scan_index = ref 0 in
      let contains_a_word_unique_to_both_versions words =
        let word_count = Array.length words in
        let found_unique_word = ref false in
        symbol_scan_index := 0;
        while !symbol_scan_index < word_count && not !found_unique_word do
          let word = words.(!symbol_scan_index) in
          if
            Diff_text.word_occurrence_count old_text word = 1
            && Diff_text.word_occurrence_count new_text word = 1
          then found_unique_word := true
          else incr symbol_scan_index
        done;
        !found_unique_word
      in
      let marks_a_unique_block token_text =
        match (level : Split_level.t) with
        | Character -> true
        | Paragraph | Line | Sentence | Chunk | Word ->
            let words = words_and_chunks_of token_text in
            Array.length words >= settings.Diff_settings.block_minimum_length
            || contains_a_word_unique_to_both_versions words
      in
      while !symbol_scan_index < symbol_count do
        let symbol = Dynarray.get symbols.entries !symbol_scan_index in
        (if symbol.new_count = 1 && symbol.old_count = 1 then
           let new_token = new_token_at symbol.new_token in
           let old_token = old_token_at symbol.old_token in
           if
             Token_index.is_none new_token.link
             && Token_predicate.contains_non_blank_character new_token.text
           then (
             new_token.link <- symbol.old_token;
             old_token.link <- symbol.new_token;
             symbols.any_token_linked <- true;
             let border =
               (Token_index.position_exn symbol.new_token, Token_index.position_exn symbol.old_token)
             in
             Dynarray.add_last borders_down border;
             Dynarray.add_last borders_up border;
             if recursion_level = 0 && marks_a_unique_block new_token.text then (
               new_token.unique <- true;
               old_token.unique <- true)));
        incr symbol_scan_index
      done
    in

    let connect_adjacent_tokens ~borders ~borders_next ~step =
      Dynarray.iter
        (fun (new_border_position, old_border_position) ->
          let rec walk ~current_new ~current_old ~matched_new ~matched_old =
            if (not (Token_index.is_none current_new)) && not (Token_index.is_none current_old) then
              let current_new_token = new_token_at current_new in
              let current_old_token = old_token_at current_old in
              if
                Token_index.is_none current_new_token.link
                && Token_index.is_none current_old_token.link
              then
                if String.equal current_new_token.text current_old_token.text then (
                  current_new_token.link <- current_old;
                  current_old_token.link <- current_new;
                  walk ~current_new:(step current_new_token) ~current_old:(step current_old_token)
                    ~matched_new:(Token_index.position_exn current_new)
                    ~matched_old:(Token_index.position_exn current_old))
                else Dynarray.add_last borders_next (matched_new, matched_old)
          in
          walk
            ~current_new:(step (Token_store.token_at new_store new_border_position))
            ~current_old:(step (Token_store.token_at old_store old_border_position))
            ~matched_new:new_border_position ~matched_old:old_border_position)
        borders
    in

    let connect_from_boundary ~start_new ~start_old ~step ~borders_next =
      let rec walk ~current_new ~current_old ~matched_new ~matched_old =
        if (not (Token_index.is_none current_new)) && not (Token_index.is_none current_old) then
          let current_new_token = new_token_at current_new in
          let current_old_token = old_token_at current_old in
          if
            Token_index.is_none current_new_token.link
            && Token_index.is_none current_old_token.link
            && String.equal current_new_token.text current_old_token.text
          then (
            current_new_token.link <- current_old;
            current_old_token.link <- current_new;
            walk ~current_new:(step current_new_token) ~current_old:(step current_old_token)
              ~matched_new:current_new ~matched_old:current_old)
          else (matched_new, matched_old)
        else (matched_new, matched_old)
      in
      let matched_new, matched_old =
        walk ~current_new:start_new ~current_old:start_old ~matched_new:Token_index.none
          ~matched_old:Token_index.none
      in
      if not (Token_index.is_none matched_new) then
        Dynarray.add_last borders_next
          (Token_index.position_exn matched_new, Token_index.position_exn matched_old)
    in

    let recurse_into_gaps ~borders_next ~step ~up =
      Dynarray.iter
        (fun (new_border_position, old_border_position) ->
          let gap_new = step (Token_store.token_at new_store new_border_position) in
          let gap_old = step (Token_store.token_at old_store old_border_position) in
          if
            (not (Token_index.is_none gap_new))
            && (not (Token_index.is_none gap_old))
            && Token_index.is_none (new_token_at gap_new).link
            && Token_index.is_none (old_token_at gap_old).link
          then
            diff_region ~repeating:false ~new_start:gap_new ~old_start:gap_old ~up
              ~recursion_level:(recursion_level + 1))
        borders_next
    in

    parse_new_text_into_symbol_table ();
    parse_old_text_into_symbol_table ();
    connect_unique_tokens ();

    if symbols.any_token_linked then (
      connect_adjacent_tokens ~borders:borders_down ~borders_next:borders_down_next
        ~step:step_to_next;
      connect_adjacent_tokens ~borders:borders_up ~borders_next:borders_up_next
        ~step:step_to_previous;

      if at_top_level then (
        connect_from_boundary ~start_new:(Token_store.first new_store)
          ~start_old:(Token_store.first old_store) ~step:step_to_next
          ~borders_next:borders_down_next;
        connect_from_boundary ~start_new:(Token_store.last new_store)
          ~start_old:(Token_store.last old_store) ~step:step_to_previous
          ~borders_next:borders_up_next);

      if at_top_level then (
        state.borders_down <- Dynarray.to_list borders_down_next;
        state.borders_up <- Dynarray.to_list borders_up_next)
      else (
        state.borders_down <- state.borders_down @ Dynarray.to_list borders_down_next;
        state.borders_up <- state.borders_up @ Dynarray.to_list borders_up_next);

      if (not repeating) && settings.Diff_settings.repeated_diff then
        diff_region ~repeating:true ~new_start ~old_start ~up ~recursion_level;

      if recurse && settings.Diff_settings.recursive_diff && recursion_level < recursion_limit then (
        recurse_into_gaps ~borders_next:borders_down_next ~step:step_to_next ~up:false;
        recurse_into_gaps ~borders_next:borders_up_next ~step:step_to_previous ~up:true))
  in

  diff_region ~repeating:false ~new_start:(Token_store.first new_store)
    ~old_start:(Token_store.first old_store) ~up:false ~recursion_level:0
