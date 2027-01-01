let number_or_zero = function None -> 0 | Some number -> number

let build_fragments ~tables =
  let blocks = tables.Block_tables.blocks in
  let groups = tables.Block_tables.groups in
  let fragments = Dynarray.create () in
  let add text kind color = Dynarray.add_last fragments { Diff_fragment.text; kind; color } in

  let groups_by_block_start = Dynarray.to_array groups in
  Array.stable_sort
    (fun (left : Block_group.t) (right : Block_group.t) ->
      Int.compare left.block_start right.block_start)
    groups_by_block_start;

  Array.iter
    (fun (group : Block_group.t) ->
      let block_start = group.block_start in
      let block_end = group.block_end in
      let color = group.color in
      (match color with
      | None -> ()
      | Some _ ->
        let kind =
          if
            number_or_zero group.moved_from
            < number_or_zero (Dynarray.get blocks block_start).Block.group
          then Diff_fragment.Moved_block_start_left
          else Diff_fragment.Moved_block_start_right
        in
        add "" kind color);
      for block_position = block_start to block_end do
        let block = Dynarray.get blocks block_position in
        match block.Block.kind with
        | Block.Same -> add block.Block.text Diff_fragment.Same color
        | Block.Deletion -> add block.Block.text Diff_fragment.Deletion color
        | Block.Insertion -> add block.Block.text Diff_fragment.Insertion color
        | Block.Mark ->
          let moved_group = Dynarray.get groups (number_or_zero block.Block.moved) in
          let mark_text = Buffer.create 64 in
          for moved_block_position = moved_group.Block_group.block_start
              to moved_group.Block_group.block_end do
            let moved_block = Dynarray.get blocks moved_block_position in
            if moved_block.Block.kind = Block.Same || moved_block.Block.kind = Block.Deletion then
              Buffer.add_string mark_text moved_block.Block.text
          done;
          let kind =
            if moved_group.Block_group.block_start < block_start then Diff_fragment.Mark_left
            else Diff_fragment.Mark_right
          in
          add (Buffer.contents mark_text) kind moved_group.Block_group.color
      done;
      match color with None -> () | Some _ -> add "" Diff_fragment.Moved_block_end color)
    groups_by_block_start;

  let joined = Dynarray.create () in
  Dynarray.iter
    (fun (fragment : Diff_fragment.t) ->
      let previous_is_joinable =
        Dynarray.length joined > 0
        &&
        let previous = Dynarray.get joined (Dynarray.length joined - 1) in
        previous.Diff_fragment.kind = fragment.kind
        && previous.Diff_fragment.color = fragment.color
        && (not (String.equal previous.Diff_fragment.text ""))
        && not (String.equal fragment.text "")
      in
      if previous_is_joinable then (
        let previous = Dynarray.get joined (Dynarray.length joined - 1) in
        previous.Diff_fragment.text <- previous.Diff_fragment.text ^ fragment.text)
      else Dynarray.add_last joined fragment)
    fragments;

  let enclosed = Dynarray.create () in
  Dynarray.add_last enclosed
    { Diff_fragment.text = ""; kind = Diff_fragment.Container_start; color = None };
  Dynarray.add_last enclosed
    { Diff_fragment.text = ""; kind = Diff_fragment.Fragment_start; color = None };
  Dynarray.append enclosed joined;
  Dynarray.add_last enclosed
    { Diff_fragment.text = ""; kind = Diff_fragment.Fragment_end; color = None };
  Dynarray.add_last enclosed
    { Diff_fragment.text = ""; kind = Diff_fragment.Container_end; color = None };
  enclosed
