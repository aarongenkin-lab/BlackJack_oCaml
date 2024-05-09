open Final_proj

let num_decks = try int_of_string Sys.argv.(1) with _ -> 1
let deck = ref (Blackjack.start_game num_decks)
let discard = ref Blackjack.empty
let hand = ref Blackjack.empty

let print_hand () =
  if Blackjack.eval !hand = 0 then () else
  (List.iter print_endline (List.map Blackjack.to_string !hand);
  print_endline ("Hand value: " ^ (string_of_int (Blackjack.eval !hand))))

let rec bjloop () = 
    (*First two cards*)
  if List.length !hand = 0 then
    (Blackjack.hit hand deck;
    Blackjack.hit hand deck;
    print_hand ())
  else ();
    (*Input checks*)
  let s = read_line () in
  if s = "hit" then (
    Blackjack.hit hand deck;
    ); (*TODO: after implementing betting, add checks for: double down, split, insurance*)
  if s = "stand" then (
    discard := !discard @ !hand;
    hand := Blackjack.empty (*TODO: replace this after implementing dealer AI*)
  );
    (*Game state checks*)
  if Blackjack.bust !hand then (
    print_hand ();
    print_endline "BUSTED";
    discard := !discard @ !hand;
    hand := Blackjack.empty
  );
  if List.length !deck < num_decks * 26 && List.length !hand = 0 then ( (*TODO: replace if statement later to have a user controlled %*)
    print_endline "Shuffling";
    Blackjack.shuffle deck discard
  );
    (*Print statements*)
  print_hand ();
  print_newline ();
  bjloop ()

let () = bjloop ()