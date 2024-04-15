open Final_proj

let num_decks = 1 (*TODO: replace this later with user input*)
let deck = ref (Blackjack.start_game num_decks)
let discard = ref Blackjack.empty
let hand = ref Blackjack.empty

let rec bjloop () = 
    (*TODO: Initial two cards*)
    (*Input checks*)
  let s = read_line () in
  if s = "hit" then (
    Blackjack.hit hand deck;
    );
  if s = "stand" then (
    discard := !discard @ !hand;
    hand := Blackjack.empty (*TODO: replace this after implementing dealer AI*)
  );
    (*Game state checks*)
  if Blackjack.bust !hand then (
    print_endline "Busted";
    discard := !discard @ !hand;
    hand := Blackjack.empty
  );
  if List.length !deck < num_decks * 26 && List.length !hand = 0 then ( (*TODO: replace if statement later to have a user controlled %*)
    print_endline "Shuffling";
    Blackjack.shuffle deck discard
  );
    (*Print statements*)
  List.iter print_endline (List.map Blackjack.to_string !hand);
  print_endline ("Hand value: " ^ (string_of_int (Blackjack.eval !hand)));
  bjloop ()

let () = bjloop ()