open Final_proj

let deck = ref (Blackjack.start_game 1)
let discard = ref Blackjack.empty

let rec loop deck = 
  let d = deck in
  let s = read_line () in
  if s = "hit" then (discard := !discard @ [(Blackjack.hit !deck)]) else ();
  print_endline (Blackjack.to_string (List.hd !deck));
  loop d

let _ = loop deck