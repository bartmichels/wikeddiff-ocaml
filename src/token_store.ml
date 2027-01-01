type token = {
  text : string;
  mutable previous : Token_index.t;
  mutable next : Token_index.t;
  mutable link : Token_index.t;
  mutable number : int;
  mutable unique : bool;
}

type t = {
  mutable tokens : token array;
  mutable token_count : int;
  mutable first : Token_index.t;
  mutable last : Token_index.t;
}

let create () =
  let dummy_token =
    {
      text = "";
      previous = Token_index.none;
      next = Token_index.none;
      link = Token_index.none;
      number = -1;
      unique = false;
    }
  in
  {
    tokens = Array.make 16 dummy_token;
    token_count = 0;
    first = Token_index.none;
    last = Token_index.none;
  }

let token_at store position = store.tokens.(position)
let token_count store = store.token_count
let first store = store.first
let last store = store.last

let grow_if_needed store =
  if store.token_count >= Array.length store.tokens then (
    let new_size = Array.length store.tokens * 2 in
    let new_tokens = Array.make new_size store.tokens.(0) in
    Array.blit store.tokens 0 new_tokens 0 store.token_count;
    store.tokens <- new_tokens)

let append_whole_text_pieces store pieces =
  match pieces with
  | [] -> ()
  | first_piece :: rest_pieces ->
      let first_position = store.token_count in

      let first_token =
        {
          text = first_piece;
          previous = Token_index.none;
          next = Token_index.none;
          link = Token_index.none;
          number = -1;
          unique = false;
        }
      in

      grow_if_needed store;
      store.tokens.(store.token_count) <- first_token;
      store.token_count <- store.token_count + 1;

      let last_index =
        List.fold_left
          (fun previous_index piece ->
            let current_position = store.token_count in
            let current_index = Token_index.of_position current_position in

            let token =
              {
                text = piece;
                previous = previous_index;
                next = Token_index.none;
                link = Token_index.none;
                number = -1;
                unique = false;
              }
            in

            grow_if_needed store;
            store.tokens.(store.token_count) <- token;
            store.token_count <- store.token_count + 1;

            Token_index.fold previous_index ~none:() ~some:(fun previous_position ->
                store.tokens.(previous_position).next <- current_index);

            current_index)
          (Token_index.of_position first_position)
          rest_pieces
      in

      store.first <- Token_index.of_position first_position;
      store.last <- last_index

let replace_token_with_pieces store ~position ~pieces =
  if pieces <> [] then (
    let replaced_token = store.tokens.(position) in
    let previous = replaced_token.previous in
    let next = replaced_token.next in

    let first_new_position = store.token_count in

    let last_index =
      List.fold_left
        (fun previous_index piece ->
          let current_position = store.token_count in
          let current_index = Token_index.of_position current_position in

          let token =
            {
              text = piece;
              previous = previous_index;
              next = Token_index.none;
              link = Token_index.none;
              number = -1;
              unique = false;
            }
          in

          grow_if_needed store;
          store.tokens.(store.token_count) <- token;
          store.token_count <- store.token_count + 1;

          Token_index.fold previous_index ~none:() ~some:(fun previous_position ->
              store.tokens.(previous_position).next <- current_index);

          current_index)
        previous pieces
    in

    Token_index.fold last_index ~none:() ~some:(fun last_position ->
        store.tokens.(last_position).next <- next);

    Token_index.fold next ~none:() ~some:(fun next_position ->
        store.tokens.(next_position).previous <- last_index);

    if Token_index.fold store.first ~none:false ~some:(fun first_pos -> first_pos = position) then
      store.first <- Token_index.of_position first_new_position;

    if Token_index.fold store.last ~none:false ~some:(fun last_pos -> last_pos = position) then
      store.last <- last_index)

let enumerate_linked_tokens store =
  let number = ref 0 in
  let rec loop current_index =
    Token_index.fold current_index ~none:() ~some:(fun current_position ->
        store.tokens.(current_position).number <- !number;
        incr number;
        loop store.tokens.(current_position).next)
  in
  loop store.first

let iterate_linked_tokens store ~f =
  let rec loop current_index =
    Token_index.fold current_index ~none:() ~some:(fun current_position ->
        let next_index = store.tokens.(current_position).next in
        f current_position store.tokens.(current_position);
        loop next_index)
  in
  loop store.first
