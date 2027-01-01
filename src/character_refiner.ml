type gap = {
  new_first : Token_index.t;
  mutable new_last : Token_index.t;
  mutable new_token_count : int;
  old_first : Token_index.t;
  mutable old_last : Token_index.t;
  mutable old_token_count : int option;
  mutable character_split : bool option;
}

let split_refine_characters ~new_text ~old_text =
  let new_store = Diff_text.token_store new_text in
  let old_store = Diff_text.token_store old_text in
  let new_token_at index : Token_store.token =
    Token_store.token_at new_store (Token_index.position_exn index)
  in
  let old_token_at index : Token_store.token =
    Token_store.token_at old_store (Token_index.position_exn index)
  in
  let gaps = Dynarray.create () in

  let find_corresponding_gaps () =
    let new_position = ref (Token_store.first new_store) in
    let old_position = ref (Token_store.first old_store) in
    let current_gap = ref None in
    while not (Token_index.is_none !new_position) do
      let new_token = new_token_at !new_position in
      let new_link = new_token.link in
      let old_link =
        if Token_index.is_none !old_position then Token_index.none
        else (old_token_at !old_position).link
      in
      (match !current_gap with
      | None ->
          if Token_index.is_none new_link && Token_index.is_none old_link then (
            let gap =
              {
                new_first = !new_position;
                new_last = !new_position;
                new_token_count = 1;
                old_first = !old_position;
                old_last = !old_position;
                old_token_count = None;
                character_split = None;
              }
            in
            Dynarray.add_last gaps gap;
            current_gap := Some gap)
      | Some gap ->
          if Token_index.is_none new_link then (
            gap.new_last <- !new_position;
            gap.new_token_count <- gap.new_token_count + 1)
          else current_gap := None);
      if not (Token_index.is_none new_link) then old_position := (old_token_at new_link).next;
      new_position := new_token.next
    done
  in

  let count_old_tokens_in_gaps () =
    Dynarray.iter
      (fun gap ->
        let scan_position = ref gap.old_first in
        let still_in_gap = ref true in
        while !still_in_gap do
          if Token_index.is_none !scan_position then still_in_gap := false
          else
            let scanned_token = old_token_at !scan_position in
            if not (Token_index.is_none scanned_token.link) then still_in_gap := false
            else (
              gap.old_last <- !scan_position;
              gap.old_token_count <-
                Some (match gap.old_token_count with None -> 1 | Some count -> count + 1);
              scan_position := scanned_token.next)
        done)
      gaps
  in

  let flanks_enclose_whole ~whole ~first_part ~last_part =
    Substring.index_of ~haystack:whole ~needle:first_part = 0
    && Substring.index_of ~haystack:whole ~needle:last_part
       = String.length whole - String.length last_part
  in

  let identical_prefix_length ~new_view ~old_view ~shorter_length =
    let rec count offset =
      if offset >= shorter_length then offset
      else if Utf16_view.codepoint_at new_view offset <> Utf16_view.codepoint_at old_view offset then
        offset
      else count (offset + 1)
    in
    count 0
  in

  let identical_suffix_length ~new_view ~old_view ~shorter_length =
    let new_length = Utf16_view.length new_view in
    let old_length = Utf16_view.length old_view in
    let rec count offset =
      if offset >= shorter_length then offset
      else if
        Utf16_view.codepoint_at new_view (new_length - 1 - offset)
        <> Utf16_view.codepoint_at old_view (old_length - 1 - offset)
      then offset
      else count (offset + 1)
    in
    count 0
  in

  let identical_code_unit_count ~shorter_view ~longer_view =
    let shorter_length = Utf16_view.length shorter_view in
    let rec count offset accumulated =
      if offset >= shorter_length then accumulated
      else if
        Utf16_view.codepoint_at shorter_view offset = Utf16_view.codepoint_at longer_view offset
      then count (offset + 1) (accumulated + 1)
      else count (offset + 1) accumulated
    in
    count 0 0
  in

  let tokens_are_too_different ~new_token_text ~old_token_text =
    let new_view = Utf16_view.of_string new_token_text in
    let old_view = Utf16_view.of_string old_token_text in
    let new_length = Utf16_view.length new_view in
    let old_length = Utf16_view.length old_view in
    let shorter_view, longer_view =
      if new_length < old_length then (new_view, old_view) else (old_view, new_view)
    in
    let shorter_token_text, longer_token_text =
      if new_length < old_length then (new_token_text, old_token_text)
      else (old_token_text, new_token_text)
    in
    let shorter_length = Utf16_view.length shorter_view in
    if new_length <> old_length then
      let prefix_length = identical_prefix_length ~new_view ~old_view ~shorter_length in
      let suffix_length = identical_suffix_length ~new_view ~old_view ~shorter_length in
      prefix_length + suffix_length <> shorter_length
      && Substring.index_of ~haystack:longer_token_text ~needle:shorter_token_text = -1
      && float_of_int prefix_length < float_of_int shorter_length /. 2.
      && float_of_int suffix_length < float_of_int shorter_length /. 2.
    else if not (String.equal new_token_text old_token_text) then
      float_of_int (identical_code_unit_count ~shorter_view ~longer_view)
      /. float_of_int shorter_length
      < 0.49
    else false
  in

  let select_gaps_for_character_split () =
    Dynarray.iter
      (fun gap ->
        if Some gap.new_token_count <> gap.old_token_count then (
          let separated_word_matches_its_parts =
            if gap.new_token_count = 1 && gap.old_token_count = Some 3 then
              flanks_enclose_whole ~whole:(new_token_at gap.new_first).text
                ~first_part:(old_token_at gap.old_first).text
                ~last_part:(old_token_at gap.old_last).text
            else if gap.old_token_count = Some 1 && gap.new_token_count = 3 then
              flanks_enclose_whole ~whole:(old_token_at gap.old_first).text
                ~first_part:(new_token_at gap.new_first).text
                ~last_part:(new_token_at gap.new_last).text
            else false
          in
          if separated_word_matches_its_parts then gap.character_split <- Some true)
        else
          let new_position = ref gap.new_first in
          let old_position = ref gap.old_first in
          let still_comparing = ref true in
          let character_split = ref true in
          while !still_comparing do
            if Token_index.is_none !new_position then still_comparing := false
            else
              let new_token_text = (new_token_at !new_position).text in
              let old_token_text = (old_token_at !old_position).text in
              if tokens_are_too_different ~new_token_text ~old_token_text then (
                character_split := false;
                still_comparing := false)
              else if Token_index.equal !new_position gap.new_last then still_comparing := false
              else (
                new_position := (new_token_at !new_position).next;
                old_position := (old_token_at !old_position).next)
          done;
          gap.character_split <- Some !character_split)
      gaps
  in

  let refine_selected_gaps_into_characters () =
    Dynarray.iter
      (fun gap ->
        if gap.character_split = Some true then
          let new_position = ref gap.new_first in
          let old_position = ref gap.old_first in
          let new_gap_length =
            Token_index.position_exn gap.new_first - Token_index.position_exn gap.new_last
          in
          let old_gap_length =
            Token_index.position_exn gap.old_first - Token_index.position_exn gap.old_last
          in
          while
            (not (Token_index.is_none !new_position)) || not (Token_index.is_none !old_position)
          do
            if
              new_gap_length = old_gap_length
              && String.equal (new_token_at !new_position).text (old_token_at !old_position).text
            then (
              (new_token_at !new_position).link <- !old_position;
              (old_token_at !old_position).link <- !new_position)
            else (
              if not (Token_index.is_none !new_position) then
                Diff_text.split_token_into_characters new_text
                  (Token_index.position_exn !new_position);
              if not (Token_index.is_none !old_position) then
                Diff_text.split_token_into_characters old_text
                  (Token_index.position_exn !old_position));
            let new_position_after_gap_end =
              if Token_index.equal !new_position gap.new_last then Token_index.none
              else !new_position
            in
            let old_position_after_gap_end =
              if Token_index.equal !old_position gap.old_last then Token_index.none
              else !old_position
            in
            new_position :=
              if Token_index.is_none new_position_after_gap_end then Token_index.none
              else (new_token_at new_position_after_gap_end).next;
            old_position :=
              if Token_index.is_none old_position_after_gap_end then Token_index.none
              else (old_token_at old_position_after_gap_end).next
          done)
      gaps
  in

  find_corresponding_gaps ();
  count_old_tokens_in_gaps ();
  select_gaps_for_character_split ();
  refine_selected_gaps_into_characters ()
