open Final_proj

let deck = ref (Blackjack.start_game 1)
let discard = ref Blackjack.empty

let rec loop deck = 
  let d = deck in
  let s = read_line () in
  if s = "hit" then (
    discard := !discard @ [(Blackjack.hit !deck)];
    deck := List.tl !deck
    );
  if s = "shuffle" then (
    deck := Blackjack.shuffle !deck !discard;
    discard := Blackjack.empty
  );
  List.iter print_endline (List.map Blackjack.to_string !discard);
  loop d

let _ = loop deck