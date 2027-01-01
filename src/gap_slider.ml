let slide_gaps ~text ~linked_text =
  let token_store = Diff_text.token_store text in
  let linked_token_store = Diff_text.token_store linked_text in
  let token_at index = Token_store.token_at token_store (Token_index.position_exn index) in
  let linked_token_at index =
    Token_store.token_at linked_token_store (Token_index.position_exn index)
  in
  let texts_match left_index right_index =
    String.equal (token_at left_index).text (token_at right_index).text
  in
  let is_linked index = not (Token_index.is_none (token_at index).link) in

  let slide_down ~gap_front ~gap_back =
    let front = gap_front in
    let back = (token_at gap_back).next in
    if
      (not (Token_index.is_none front))
      && (not (Token_index.is_none back))
      && (not (is_linked front))
      && is_linked back
      && texts_match front back
    then (
      let front_token = token_at front in
      let back_token = token_at back in
      front_token.link <- back_token.link;
      (linked_token_at front_token.link).link <- front;
      back_token.link <- Token_index.none;
      ((token_at gap_front).next, (token_at gap_back).next))
    else (gap_front, gap_back)
  in

  let find_front_stop ~gap_front ~gap_back =
    let gap_front_ends_with_blank = Token_predicate.ends_with_blank (token_at gap_front).text in
    let initial_front = (token_at gap_front).previous in
    if is_linked gap_back then initial_front
    else
      let rec scan front back front_stop =
        if
          Token_index.is_none front
          || Token_index.is_none back
          || (not (is_linked front))
          || not (texts_match front back)
        then front_stop
        else if Token_predicate.ends_with_line_break (token_at front).text then front
        else
          let front_stop_after_border =
            if Token_predicate.ends_with_blank (token_at front).text <> gap_front_ends_with_blank
            then front
            else front_stop
          in
          scan (token_at front).previous (token_at back).previous front_stop_after_border
      in
      scan initial_front gap_back initial_front
  in

  let slide_up ~gap_front ~gap_back ~front_stop =
    let rec slide front back =
      if
        (not (Token_index.is_none front))
        && (not (Token_index.is_none back))
        && (not (Token_index.equal front front_stop))
        && is_linked front
        && (not (is_linked back))
        && texts_match front back
      then (
        let front_token = token_at front in
        let back_token = token_at back in
        back_token.link <- front_token.link;
        (linked_token_at back_token.link).link <- back;
        front_token.link <- Token_index.none;
        slide front_token.previous back_token.previous)
    in
    slide (token_at gap_front).previous gap_back
  in

  let rec walk current gap_start =
    if Token_index.is_none current then ()
    else
      let current_token = token_at current in
      let gap_start_after_current =
        if Token_index.is_none gap_start && Token_index.is_none current_token.link then current
        else if
          (not (Token_index.is_none gap_start)) && not (Token_index.is_none current_token.link)
        then (
          let gap_front, gap_back =
            slide_down ~gap_front:gap_start ~gap_back:current_token.previous
          in
          let front_stop = find_front_stop ~gap_front ~gap_back in
          slide_up ~gap_front ~gap_back ~front_stop;
          Token_index.none)
        else gap_start
      in
      walk current_token.next gap_start_after_current
  in
  walk (Token_store.first token_store) Token_index.none
