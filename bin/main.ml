open Final_proj

let num_decks = try int_of_string Sys.argv.(1) with _ -> 6
let deck = ref (Blackjack.start_game num_decks)
let discard = ref Blackjack.empty
let hand = ref Blackjack.empty
let dhand = ref Blackjack.empty

let starting_chips = try int_of_string Sys.argv.(2) with _ -> 100
let chips = ref starting_chips
let bet = ref 0

let print_hand () =
  if Blackjack.eval !hand = 0 then () else
  (print_endline "Your hand:";
  List.iter print_endline (List.map Blackjack.to_string !hand);
  print_endline ("Hand value: " ^ (string_of_int (Blackjack.eval !hand))))

let print_dhand_hole () = 
  print_endline "Dealer's hand:";
  print_endline (Blackjack.to_string (List.hd !dhand));
  print_endline "? of ?"

let print_dhand () =
  print_endline "Dealer's hand:";
  (List.iter print_endline (List.map Blackjack.to_string !dhand);
  print_endline ("Hand value: " ^ (string_of_int (Blackjack.eval !dhand))))

  (**[dealerAI] runs the dealer's turn*)
let rec dealerAI () = 
  print_dhand ();
  if Blackjack.eval !dhand < 17 then (
    Blackjack.hit dhand deck;
    dealerAI ();
  ) else ()

  (**[reset] hands for a new round*)
let reset () =
  discard := !discard @ !hand;
  hand := Blackjack.empty;
  discard := !discard @ !dhand;
  dhand := Blackjack.empty

let rec get_bet () =
  print_string "Enter bet: ";
  let inp = 
    let i = read_line () in
    try Some (int_of_string i) with _ -> None
  in
  if Option.is_none inp || Option.get inp < 1 then (
    print_endline "Invalid input (Needs to be an integer greater than 0)";
    get_bet ()
  ) else
  bet := Option.get inp;
  if !bet > !chips then (
    print_endline "You can't bet more than you have!";
    get_bet ()
  ) else chips := !chips - !bet

let rec bjloop () = 
    (*First two cards*)
  if List.length !hand = 0 then
    (print_endline ("Your chips: " ^ string_of_int !chips);
    if !chips = 0 then (
      print_endline "You are BROKE";
      bet := 0
    ) else
    get_bet ();
    Blackjack.hit hand deck;
    Blackjack.hit hand deck;
    Blackjack.hit dhand deck;
    Blackjack.hit dhand deck) 
  else ();
  if !chips = 0 && !bet = 0 then () else (*Broke check*)
  (
  print_dhand_hole ();
  print_newline ();
  print_hand ();
  print_newline ();
    (*Input checks*)
  let s = read_line () in
  if s = "hit" then (
    Blackjack.hit hand deck;
    ); (*TODO: after implementing betting, add checks for: double down, split, insurance*)
  if s = "stand" then (
    dealerAI ();
    if Blackjack.eval !dhand > 21 then (
      print_endline "Dealer BUST";
      chips := !chips + (!bet * 2)
    ) else (
      let mult = Blackjack.showdown !hand !dhand in
      if mult = 2 then print_endline "Player win" else (
        if mult = 1 then print_endline "Push" else print_endline "Dealer win"
      );
      chips := !chips + (!bet * mult)
    );
    reset ()
  );
  if s = "double down" then (
    if !chips < !bet then print_endline "You don't have enough chips" else (
      if List.length !hand > 2 then print_endline "You have already hit" else
        (chips := !chips - !bet;
        bet := !bet * 2;
        Blackjack.hit hand deck;
        dealerAI ();
        if Blackjack.eval !dhand > 21 then (
          print_endline "Dealer BUST";
          chips := !chips + (!bet * 2)
        ) else (
          let mult = Blackjack.showdown !hand !dhand in
          if mult = 2 then print_endline "Player win" else (
            if mult = 1 then print_endline "Push" else print_endline "Dealer win"
          );
          chips := !chips + (!bet * mult)
        );
        reset ())
    )
  );
    (*Game state checks*)
  if Blackjack.bust !hand then (
    print_hand ();
    print_endline "BUSTED";
    reset ()
  );
  if List.length !deck < num_decks * 26 && List.length !hand = 0 then ( (*TODO: replace if statement later to have a user controlled %*)
    print_endline "Shuffling";
    Blackjack.shuffle deck discard
  );
    (*Print statements*)
  print_newline ();
  bjloop ())

let () = bjloop ()