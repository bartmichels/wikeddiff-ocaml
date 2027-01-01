let number_or_zero = function None -> 0 | Some number -> number

let collect_same_blocks ~tables ~new_text ~old_text =
  let new_store = Diff_text.token_store new_text in
  let old_store = Diff_text.token_store old_text in
  let new_token_at index : Token_store.token =
    Token_store.token_at new_store (Token_index.position_exn index)
  in
  let old_token_at index : Token_store.token =
    Token_store.token_at old_store (Token_index.position_exn index)
  in
  let blocks = tables.Block_tables.blocks in
  Dynarray.clear blocks;

  let old_position = ref (Token_store.first old_store) in
  while not (Token_index.is_none !old_position) do
    while
      (not (Token_index.is_none !old_position))
      && Token_index.is_none (old_token_at !old_position).link
    do
      old_position := (old_token_at !old_position).next
    done;
    if not (Token_index.is_none !old_position) then (
      let new_block_start = (old_token_at !old_position).link in
      let old_block_start = !old_position in
      let new_position = ref new_block_start in
      let token_count = ref 0 in
      let contains_unique_token = ref false in
      let collected_text = Buffer.create 64 in
      while
        (not (Token_index.is_none !new_position))
        && (not (Token_index.is_none !old_position))
        && Token_index.equal (old_token_at !old_position).link !new_position
      do
        Buffer.add_string collected_text (old_token_at !old_position).text;
        incr token_count;
        if (new_token_at !new_position).unique then contains_unique_token := true;
        new_position := (new_token_at !new_position).next;
        old_position := (old_token_at !old_position).next
      done;
      let text = Buffer.contents collected_text in
      Dynarray.add_last blocks
        {
          Block.old_block = Some (Dynarray.length blocks);
          new_block = None;
          old_number = Some (old_token_at old_block_start).number;
          new_number = Some (new_token_at new_block_start).number;
          old_start = old_block_start;
          count = !token_count;
          unique = !contains_unique_token;
          words = Text_metrics.word_count text;
          characters = Text_metrics.utf16_length text;
          kind = Block.Same;
          section = None;
          group = None;
          fixed = None;
          moved = None;
          text;
        })
  done;

  let sorted = Dynarray.to_array blocks in
  Array.stable_sort
    (fun (left : Block.t) (right : Block.t) ->
      compare (number_or_zero left.new_number) (number_or_zero right.new_number))
    sorted;
  Dynarray.clear blocks;
  Array.iter (fun block -> Dynarray.add_last blocks block) sorted;
  Dynarray.iteri (fun position (block : Block.t) -> block.new_block <- Some position) blocks

let collect_sections ~tables =
  let blocks = tables.Block_tables.blocks in
  let sections = tables.Block_tables.sections in
  Dynarray.clear sections;
  let block_count = Dynarray.length blocks in
  let block_position = ref 0 in
  while !block_position < block_count do
    let section_start = !block_position in
    let section_end = ref section_start in
    let highest_old_number = ref (number_or_zero (Dynarray.get blocks section_start).old_number) in
    let section_highest_old_number = ref !highest_old_number in
    for candidate = section_start + 1 to block_count - 1 do
      let candidate_old_number = number_or_zero (Dynarray.get blocks candidate).old_number in
      if candidate_old_number > !highest_old_number then highest_old_number := candidate_old_number
      else if candidate_old_number < !section_highest_old_number then (
        section_end := candidate;
        section_highest_old_number := !highest_old_number)
    done;
    if !section_end > section_start then (
      for member = section_start to !section_end do
        (Dynarray.get blocks member).section <- Some (Dynarray.length sections)
      done;
      Dynarray.add_last sections
        { Block_section.block_start = section_start; block_end = !section_end };
      block_position := !section_end);
    incr block_position
  done

let collect_groups ~tables =
  let blocks = tables.Block_tables.blocks in
  let groups = tables.Block_tables.groups in
  Dynarray.clear groups;
  let block_count = Dynarray.length blocks in
  let block_position = ref 0 in
  while !block_position < block_count do
    let group_start = !block_position in
    let group_end = ref group_start in
    let first_block = Dynarray.get blocks group_start in
    let previous_old_block = ref (number_or_zero first_block.old_block) in
    let total_words = ref (Text_metrics.word_count first_block.text) in
    let longest_block_words = ref !total_words in
    let contains_unique_token = ref first_block.unique in
    let total_characters = ref first_block.characters in
    let still_consecutive = ref true in
    let candidate = ref (!group_end + 1) in
    while !still_consecutive && !candidate < block_count do
      let candidate_block = Dynarray.get blocks !candidate in
      if number_or_zero candidate_block.old_block <> !previous_old_block + 1 then
        still_consecutive := false
      else (
        previous_old_block := number_or_zero candidate_block.old_block;
        if candidate_block.words > !longest_block_words then
          longest_block_words := candidate_block.words;
        if candidate_block.unique then contains_unique_token := true;
        total_words := !total_words + candidate_block.words;
        total_characters := !total_characters + candidate_block.characters;
        group_end := !candidate;
        incr candidate)
    done;
    let fixed = (Dynarray.get blocks group_start).section = None in
    for member = group_start to !group_end do
      let member_block = Dynarray.get blocks member in
      member_block.group <- Some (Dynarray.length groups);
      member_block.fixed <- Some fixed
    done;
    Dynarray.add_last groups
      {
        Block_group.old_number = (Dynarray.get blocks group_start).old_number;
        block_start = group_start;
        block_end = !group_end;
        unique = !contains_unique_token;
        maximum_words = !longest_block_words;
        words = !total_words;
        characters = !total_characters;
        fixed = Some fixed;
        moved_from = None;
        color = None;
      };
    if !longest_block_words > tables.Block_tables.maximum_words then
      tables.Block_tables.maximum_words <- !longest_block_words;
    block_position := !group_end + 1
  done

let find_longest_increasing_path ~groups ~path_start ~group_end ~cache =
  let rec longest_from start =
    let start_old_number = number_or_zero (Dynarray.get groups start).Block_group.old_number in
    let best_path = ref [] in
    let best_characters = ref 0 in
    for candidate = start + 1 to group_end do
      let candidate_old_number =
        number_or_zero (Dynarray.get groups candidate).Block_group.old_number
      in
      if candidate_old_number >= start_old_number then (
        let candidate_path, candidate_characters =
          match Hashtbl.find_opt cache candidate with
          | Some cached -> cached
          | None -> longest_from candidate
        in
        if candidate_characters > !best_characters then (
          best_characters := candidate_characters;
          best_path := candidate_path))
    done;
    let path = start :: !best_path in
    let characters = !best_characters + (Dynarray.get groups start).Block_group.characters in
    if not (Hashtbl.mem cache start) then Hashtbl.replace cache start (path, characters);
    (path, characters)
  in
  longest_from path_start

let mark_fixed_groups ~tables =
  let blocks = tables.Block_tables.blocks in
  let groups = tables.Block_tables.groups in
  Dynarray.iter
    (fun (section : Block_section.t) ->
      let group_start = number_or_zero (Dynarray.get blocks section.block_start).group in
      let group_end = number_or_zero (Dynarray.get blocks section.block_end).group in
      let cache = Hashtbl.create 16 in
      let longest_path = ref [] in
      let longest_characters = ref 0 in
      for path_start = group_start to group_end do
        let path, characters = find_longest_increasing_path ~groups ~path_start ~group_end ~cache in
        if characters > !longest_characters then (
          longest_path := path;
          longest_characters := characters)
      done;
      List.iter
        (fun group_position ->
          let group = Dynarray.get groups group_position in
          group.Block_group.fixed <- Some true;
          for member = group.Block_group.block_start to group.Block_group.block_end do
            (Dynarray.get blocks member).fixed <- Some true
          done)
        !longest_path)
    tables.Block_tables.sections

let unlink_single_block ~new_text ~old_text (block : Block.t) =
  let new_store = Diff_text.token_store new_text in
  let old_store = Diff_text.token_store old_text in
  let old_position = ref block.old_start in
  for _ = 1 to block.count do
    let old_token = Token_store.token_at old_store (Token_index.position_exn !old_position) in
    let new_token = Token_store.token_at new_store (Token_index.position_exn old_token.link) in
    new_token.link <- Token_index.none;
    old_token.link <- Token_index.none;
    old_position := old_token.next
  done

let unlink_short_blocks ~tables ~settings ~new_text ~old_text =
  let blocks = tables.Block_tables.blocks in
  let groups = tables.Block_tables.groups in
  let any_unlinked = ref false in
  Dynarray.iter
    (fun (group : Block_group.t) ->
      let block_start = ref group.block_start in
      let block_end = group.block_end in
      if
        group.maximum_words < settings.Diff_settings.block_minimum_length && not group.unique
      then
        for member = !block_start to block_end do
          let block = Dynarray.get blocks member in
          if block.Block.kind = Block.Same then (
            unlink_single_block ~new_text ~old_text block;
            any_unlinked := true)
        done
      else (
        let still_unlinking_from_start = ref true in
        let member = ref !block_start in
        while !still_unlinking_from_start && !member <= block_end do
          let block = Dynarray.get blocks !member in
          if block.Block.kind = Block.Same then
            if block.Block.words > 1 || block.Block.unique then still_unlinking_from_start := false
            else (
              unlink_single_block ~new_text ~old_text block;
              any_unlinked := true;
              block_start := !member);
          if !still_unlinking_from_start then incr member
        done;
        let still_unlinking_from_end = ref true in
        let member = ref block_end in
        while !still_unlinking_from_end && !member > !block_start do
          let block = Dynarray.get blocks !member in
          if block.Block.kind = Block.Same then
            if block.Block.words > 1 || (block.Block.words = 1 && block.Block.unique) then
              still_unlinking_from_end := false
            else (
              unlink_single_block ~new_text ~old_text block;
              any_unlinked := true);
          if !still_unlinking_from_end then decr member
        done))
    groups;
  !any_unlinked
