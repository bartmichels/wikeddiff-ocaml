let number_or_zero = function None -> 0 | Some number -> number

let compare_by_new_then_old (left : Block.t) (right : Block.t) =
  let by_new_number =
    Int.compare (number_or_zero left.new_number) (number_or_zero right.new_number)
  in
  if by_new_number <> 0 then by_new_number
  else Int.compare (number_or_zero left.old_number) (number_or_zero right.old_number)

let sort_blocks_and_update_groups ~tables =
  let blocks = tables.Block_tables.blocks in
  let groups = tables.Block_tables.groups in
  let sorted = Dynarray.to_array blocks in
  Array.stable_sort compare_by_new_then_old sorted;
  Dynarray.clear blocks;
  Array.iter (fun block -> Dynarray.add_last blocks block) sorted;
  let current_group = ref None in
  Dynarray.iteri
    (fun block_position (block : Block.t) ->
      match block.group with
      | None -> ()
      | Some block_group ->
        if !current_group <> Some block_group then (
          current_group := Some block_group;
          let group = Dynarray.get groups block_group in
          group.Block_group.block_start <- block_position;
          group.Block_group.old_number <- block.old_number);
        (Dynarray.get groups block_group).Block_group.block_end <- block_position)
    blocks

let collect_deletion_blocks ~tables ~new_text ~old_text =
  let new_store = Diff_text.token_store new_text in
  let old_store = Diff_text.token_store old_text in
  let new_token_at index : Token_store.token =
    Token_store.token_at new_store (Token_index.position_exn index)
  in
  let old_token_at index : Token_store.token =
    Token_store.token_at old_store (Token_index.position_exn index)
  in
  let blocks = tables.Block_tables.blocks in
  let old_position = ref (Token_store.first old_store) in
  while not (Token_index.is_none !old_position) do
    let block_start = !old_position in
    let token_count = ref 0 in
    let collected_text = Buffer.create 64 in
    while
      (not (Token_index.is_none !old_position))
      && Token_index.is_none (old_token_at !old_position).link
    do
      incr token_count;
      Buffer.add_string collected_text (old_token_at !old_position).text;
      old_position := (old_token_at !old_position).next
    done;
    if !token_count <> 0 then (
      let text = Buffer.contents collected_text in
      Dynarray.add_last blocks
        {
          Block.old_block = None;
          new_block = None;
          old_number = Some (old_token_at block_start).number;
          new_number = None;
          old_start = block_start;
          count = !token_count;
          unique = false;
          words = 0;
          characters = Text_metrics.utf16_length text;
          kind = Block.Deletion;
          section = None;
          group = None;
          fixed = None;
          moved = None;
          text;
        });
    if not (Token_index.is_none !old_position) then (
      let new_position = ref (old_token_at !old_position).link in
      while
        (not (Token_index.is_none !new_position))
        && (not (Token_index.is_none !old_position))
        && Token_index.equal (old_token_at !old_position).link !new_position
      do
        new_position := (new_token_at !new_position).next;
        old_position := (old_token_at !old_position).next
      done)
  done

let position_deletion_blocks ~tables =
  let blocks = tables.Block_tables.blocks in
  let groups = tables.Block_tables.groups in
  let blocks_in_old_order = Dynarray.to_array blocks in
  Array.stable_sort
    (fun (left : Block.t) (right : Block.t) ->
      Int.compare (number_or_zero left.old_number) (number_or_zero right.old_number))
    blocks_in_old_order;
  let block_count = Array.length blocks_in_old_order in
  for old_order_position = 0 to block_count - 1 do
    let deletion_block = blocks_in_old_order.(old_order_position) in
    if deletion_block.Block.kind = Block.Deletion then (
      let previous_block_number =
        if old_order_position > 0 then blocks_in_old_order.(old_order_position - 1).Block.new_block
        else None
      in
      let previous_block =
        Option.map (fun position -> Dynarray.get blocks position) previous_block_number
      in
      let next_block_number =
        if old_order_position < block_count - 1 then
          blocks_in_old_order.(old_order_position + 1).Block.new_block
        else None
      in
      let next_block =
        Option.map (fun position -> Dynarray.get blocks position) next_block_number
      in
      let is_fixed_same_block = function
        | Some (block : Block.t) -> block.kind = Block.Same && block.fixed = Some true
        | None -> false
      in
      let closest_previous_fixed_block () =
        let found = ref None in
        let candidate = ref old_order_position in
        while !found = None && !candidate >= 0 do
          let candidate_block = blocks_in_old_order.(!candidate) in
          if candidate_block.Block.kind = Block.Same && candidate_block.Block.fixed = Some true
          then
            found := Some candidate_block
          else decr candidate
        done;
        !found
      in
      let reference_block =
        if is_fixed_same_block previous_block then previous_block
        else if is_fixed_same_block next_block then next_block
        else
          match (previous_block, previous_block_number) with
          | Some block, Some block_number
            when block.kind = Block.Same
                 && block_number
                    <> (Dynarray.get groups (number_or_zero block.group)).Block_group.block_end ->
            previous_block
          | _ -> (
            match (next_block, next_block_number) with
            | Some block, Some block_number
              when block.kind = Block.Same
                   && block_number
                      <> (Dynarray.get groups (number_or_zero block.group)).Block_group.block_start
              ->
              next_block
            | _ -> closest_previous_fixed_block ())
      in
      match reference_block with
      | None -> deletion_block.Block.new_number <- Some (-1)
      | Some block ->
        deletion_block.Block.new_number <- block.new_number;
        deletion_block.Block.section <- block.section;
        deletion_block.Block.group <- block.group;
        deletion_block.Block.fixed <- block.fixed)
  done;
  sort_blocks_and_update_groups ~tables

let collect_insertion_blocks ~tables ~new_text =
  let new_store = Diff_text.token_store new_text in
  let new_token_at index : Token_store.token =
    Token_store.token_at new_store (Token_index.position_exn index)
  in
  let blocks = tables.Block_tables.blocks in
  let new_position = ref (Token_store.first new_store) in
  while not (Token_index.is_none !new_position) do
    while
      (not (Token_index.is_none !new_position))
      && not (Token_index.is_none (new_token_at !new_position).link)
    do
      new_position := (new_token_at !new_position).next
    done;
    if not (Token_index.is_none !new_position) then (
      let block_start = !new_position in
      let token_count = ref 0 in
      let collected_text = Buffer.create 64 in
      while
        (not (Token_index.is_none !new_position))
        && Token_index.is_none (new_token_at !new_position).link
      do
        incr token_count;
        Buffer.add_string collected_text (new_token_at !new_position).text;
        new_position := (new_token_at !new_position).next
      done;
      let text = Buffer.contents collected_text in
      Dynarray.add_last blocks
        {
          Block.old_block = None;
          new_block = None;
          old_number = None;
          new_number = Some (new_token_at block_start).number;
          old_start = Token_index.none;
          count = !token_count;
          unique = false;
          words = 0;
          characters = Text_metrics.utf16_length text;
          kind = Block.Insertion;
          section = None;
          group = None;
          fixed = None;
          moved = None;
          text;
        })
  done;
  sort_blocks_and_update_groups ~tables

let set_insertion_groups ~tables =
  let blocks = tables.Block_tables.blocks in
  let groups = tables.Block_tables.groups in
  let group_count = Dynarray.length groups in
  for group_position = 0 to group_count - 1 do
    let group = Dynarray.get groups group_position in
    for member = group.Block_group.block_start to group.Block_group.block_end do
      let block = Dynarray.get blocks member in
      if block.Block.group = None then (
        block.Block.group <- Some group_position;
        block.Block.fixed <- group.Block_group.fixed)
    done
  done;
  Dynarray.iteri
    (fun block_position (block : Block.t) ->
      if block.group = None then (
        block.group <- Some (Dynarray.length groups);
        Dynarray.add_last groups
          {
            Block_group.old_number = block.old_number;
            block_start = block_position;
            block_end = block_position;
            unique = block.unique;
            maximum_words = block.words;
            words = block.words;
            characters = block.characters;
            fixed = block.fixed;
            moved_from = None;
            color = None;
          }))
    blocks

let insert_marks ~tables =
  let blocks = tables.Block_tables.blocks in
  let groups = tables.Block_tables.groups in
  let block_count = Dynarray.length blocks in
  let blocks_in_old_order =
    Array.init block_count (fun block_position -> (block_position, Dynarray.get blocks block_position))
  in
  Array.stable_sort
    (fun (_, (left : Block.t)) (_, (right : Block.t)) ->
      let by_old_number =
        Int.compare (number_or_zero left.old_number) (number_or_zero right.old_number)
      in
      if by_old_number <> 0 then by_old_number
      else Int.compare (number_or_zero left.new_number) (number_or_zero right.new_number))
    blocks_in_old_order;
  let old_order_of_block = Array.make block_count 0 in
  Array.iteri
    (fun old_order_position (original_position, _) ->
      old_order_of_block.(original_position) <- old_order_position)
    blocks_in_old_order;
  let block_in_old_order old_order_position = snd blocks_in_old_order.(old_order_position) in

  let next_color = ref 1 in
  let group_count = Dynarray.length groups in
  for moved_group_position = 0 to group_count - 1 do
    let moved_group = Dynarray.get groups moved_group_position in
    if moved_group.Block_group.fixed = Some false then (
      let moved_old_number = moved_group.Block_group.old_number in
      let first_in_old_order = old_order_of_block.(moved_group.Block_group.block_start) in
      let last_in_old_order = old_order_of_block.(moved_group.Block_group.block_end) in
      let previous_block =
        if first_in_old_order > 0 then Some (block_in_old_order (first_in_old_order - 1)) else None
      in
      let next_block =
        if last_in_old_order < block_count - 1 then
          Some (block_in_old_order (last_in_old_order + 1))
        else None
      in
      let is_fixed_same_block = function
        | Some (block : Block.t) -> block.kind = Block.Same && block.fixed = Some true
        | None -> false
      in
      let closest_previous_fixed_block () =
        let found = ref None in
        let candidate = ref (first_in_old_order - 1) in
        while !found = None && !candidate >= 0 do
          let candidate_block = block_in_old_order !candidate in
          if candidate_block.Block.kind = Block.Same && candidate_block.Block.fixed = Some true
          then
            found := Some candidate_block
          else decr candidate
        done;
        !found
      in
      let reference_block =
        if is_fixed_same_block previous_block then previous_block
        else if is_fixed_same_block next_block then next_block
        else closest_previous_fixed_block ()
      in
      let mark_new_number, mark_group =
        match reference_block with
        | None ->
          let mark_group = Dynarray.length groups in
          Dynarray.add_last groups
            {
              Block_group.old_number = Some 0;
              block_start = Dynarray.length blocks;
              block_end = Dynarray.length blocks;
              unique = false;
              maximum_words = 0;
              words = 0;
              characters = 0;
              fixed = None;
              moved_from = None;
              color = None;
            };
          (Some (-1), Some mark_group)
        | Some block -> (block.new_number, block.group)
      in
      Dynarray.add_last blocks
        {
          Block.old_block = None;
          new_block = None;
          old_number = moved_old_number;
          new_number = mark_new_number;
          old_start = Token_index.none;
          count = 0;
          unique = false;
          words = 0;
          characters = 0;
          kind = Block.Mark;
          section = None;
          group = mark_group;
          fixed = Some true;
          moved = Some moved_group_position;
          text = "";
        };
      moved_group.Block_group.color <- Some !next_color;
      moved_group.Block_group.moved_from <- mark_group;
      incr next_color)
  done;
  sort_blocks_and_update_groups ~tables
