(* @author Saurav Tewari (st782), Nicholas Yap (ny224), Aaron Genkin (amg454)*)

open Final_proj

let print_help () =
  print_endline "Welcome to Blackjack!";
  print_endline "Rules and Commands:";
  print_endline
    "1. The goal is to get a hand value as close to 21 as possible without \
     exceeding it.";
  print_endline
    "2. Face cards (J, Q, K) are worth 10 points, Aces can be worth 1 or 11 \
     points, and other cards are worth their face value.";
  print_endline "3. You can enter the following commands during your turn:";
  print_endline "   - 'hit' or 'h': Draw a card";
  print_endline "   - 'stand' or 's': End your turn";
  print_endline
    "   - 'surrender' or 'ff': Forfeit the round and lose half your bet";
  print_endline
    "   - 'double down' or 'dd': Double your bet, draw one card, and end your \
     turn (only allowed with initial two cards)";
  print_endline
    "   - 'split' or 'st': Split your hand into two hands if you have two \
     cards of the same rank (requires doubling your bet)";
  print_endline "   - 'count' or 'c': Display the current card count";
  print_endline "4. The dealer must hit until their hand value is at least 17.";
  print_endline "5. If your hand value exceeds 21, you bust and lose the round.";
  print_endline "6. If the dealer busts, you win the round.";
  print_endline
    "7. A Blackjack is a hand value of 21 with exactly two cards (an Ace and a \
     10-point card).";
  print_endline
    "8. Winning a round pays 2:1, a tie (push) returns your bet, and losing a \
     round forfeits your bet.";
  print_endline "9. Enter your bet at the beginning of each round.";
  print_endline "10. The game ends when you run out of chips.";
  print_endline "\nEnjoy the game and good luck!\n"

(* Helper message printed at the beginning *)
let () = print_help ()

(*This is probably the worst OCaml code I have ever written It works but
  modifying it will be hell It was mostly caused by a lack of thought and
  foresight early on which led to an over-reliance on imperative features and
  poor coding practice The lesson is don't be lazy, the poor choices you make
  now WILL compound into mostrosities like the spaghetti below Thankfully this
  code can be abstracted and no one will ever have to look at it again*)
let num_decks = try int_of_string Sys.argv.(1) with _ -> 6

let deck =
  try
    if Sys.argv.(3) = "debug" then
      ref
        [
          Blackjack.mk_card "A" "Spades";
          Blackjack.mk_card "A" "Spades";
          Blackjack.mk_card "A" "Spades";
          Blackjack.mk_card "A" "Diamonds";
          Blackjack.mk_card "A" "Clubs";
          Blackjack.mk_card "J" "Spades";
          Blackjack.mk_card "Q" "Spades";
          Blackjack.mk_card "K" "Spades";
          Blackjack.mk_card "10" "Spades";
          Blackjack.mk_card "J" "Diamonds";
          Blackjack.mk_card "Q" "Diamonds";
          Blackjack.mk_card "K" "Diamonds";
        ]
    else ref (Blackjack.start_game num_decks)
  with _ -> ref (Blackjack.start_game num_decks)

let discard = ref Blackjack.empty
let dhand = ref Blackjack.empty
let (splits_lst : Blackjack.card list ref list ref) = ref []
let starting_chips = try int_of_string Sys.argv.(2) with _ -> 100
let chips = ref starting_chips
let bet = ref 0
let count = ref 0
let right_actions = ref 0
let total_actions = ref 0
let correct_move = ref ""
let current_turn_acc = ref 0

let print_card str =
  let rec print_chars str index =
    if index < String.length str then
      if
        str.[index] = '\\'
        && index + 1 < String.length str
        && str.[index + 1] = 'n'
      then (
        print_char '\n';
        print_chars str (index + 2))
      else (
        print_char str.[index];
        print_chars str (index + 1))
  in
  print_chars str 0

let print_hand lchand =
  if Blackjack.eval !lchand = 0 then ()
  else (
    print_endline "Your hand:";
    List.iter (fun card -> print_card (Blackjack.to_string card)) !lchand;
    print_endline ("Hand value: " ^ string_of_int (Blackjack.eval !lchand)))

let print_dhand_hole () =
  print_endline "Dealer's hand:";
  print_card (Blackjack.to_string (List.hd !dhand));
  print_card (Blackjack.to_string (Blackjack.mk_card "Back" "CardBack"))

let print_dhand () =
  print_endline "Dealer's hand:";
  List.iter print_card (List.map Blackjack.to_string !dhand);
  print_endline ("Hand value: " ^ string_of_int (Blackjack.eval !dhand))

(**[dealerAI] runs the dealer's turn*)
let rec dealerAI () =
  print_dhand ();
  if Blackjack.eval !dhand < 17 then (
    Blackjack.hit dhand deck;
    dealerAI ())
  else ()

(**[reset] hands for a new round*)
let reset lchand =
  discard := !discard @ !lchand;
  lchand := Blackjack.empty

let rec get_bet () =
  print_string "Enter bet: ";
  let inp =
    let i = read_line () in
    if i = "count" || i = "c" then
      print_endline ("Current count: " ^ string_of_int !count);
    try Some (int_of_string i) with _ -> None
  in
  if Option.is_none inp || Option.get inp < 1 then (
    print_endline "Invalid input (Needs to be an integer greater than 0)";
    get_bet ())
  else bet := Option.get inp;
  if !bet > !chips then (
    print_endline "You can't bet more than you have!";
    get_bet ())
  else chips := !chips - !bet

let rec update_count = function
  | h :: t ->
      let u_count c =
        match Blackjack.eval [ c ] with
        | 2 | 3 | 4 | 5 | 6 -> count := !count + 1
        | 7 | 8 | 9 -> ()
        | 10 | 11 | 1 -> count := !count - 1
        | _ -> ()
      in
      u_count h;
      update_count t
  | [] -> ()

let close_round lchand =
  if List.length !lchand = 0 then ()
  else
    let m = ref 1 in
    if Blackjack.cmp (List.hd !lchand) (Blackjack.mk_card "dd" "") = 0 then (
      lchand := List.tl !lchand;
      if Blackjack.eval !lchand > 21 then m := 0 else m := 2);
    print_hand lchand;
    if !m = 0 then print_endline "BUSTED";
    print_newline ();
    dealerAI ();
    (if Blackjack.eval !dhand > 21 then (
       print_endline "Dealer BUST";
       print_endline
         ("According to BJ Perfect Strategy, the correct move was to "
        ^ !correct_move);

       chips := !chips + (!bet * 2 * !m))
     else
       let mult = Blackjack.showdown !lchand !dhand in
       if mult = 2 then print_endline "Player win"
       else if mult = 1 then print_endline "Push"
       else print_endline "Dealer win";
       print_endline
         ("According to BJ Perfect Strategy, the correct move was to "
        ^ !correct_move);
       chips := !chips + (!bet * mult * !m));
    print_newline ();
    update_count !lchand;
    reset lchand

let rec bjloop lchand =
  (*First two cards*)
  if List.length !lchand = 0 then (
    print_endline ("\nYour chips: " ^ string_of_int !chips);
    if !chips = 0 then (
      print_endline "You are BROKE";
      bet := 0)
    else get_bet ();
    Blackjack.hit lchand deck;
    Blackjack.hit lchand deck;
    Blackjack.hit dhand deck;
    Blackjack.hit dhand deck)
  else ();
  if !chips = 0 && !bet = 0 then ()
  else (
    (*Broke check*)
    print_dhand_hole ();
    print_newline ();
    print_hand lchand;
    print_newline ();
    if Blackjack.blackjack !dhand then (
      print_endline "Dealer Blackjack";
      print_newline ();
      close_round lchand)
    else
      (*Input checks*)
      let s = read_line () in
      total_actions := !total_actions + 1;
      correct_move := Blackjack.correct_action !lchand !dhand;
      current_turn_acc := Blackjack.accuracy s !correct_move;
      right_actions := !right_actions + !current_turn_acc;
      if s = "count" || s = "c" then
        print_endline ("Current count: " ^ string_of_int !count);
      total_actions := !total_actions - 1;
      if s = "hit" || s = "h" then
        (*I should've written this with pattern matching but I didn't thin far
          ahead enough*)
        Blackjack.hit lchand deck;
      if s = "stand" || s = "s" then ( (*close this hand*) )
      else if (*stand check*)
              s = "surrender" || s = "ff" then
        if List.length !lchand > 2 then (
          print_endline "You have already hit";
          bjloop lchand)
        else (
          chips := !chips + (!bet / 2);
          lchand := [])
      else if s = "double down" || s = "dd" then
        if !chips < !bet then print_endline "You don't have enough chips"
        else if List.length !lchand > 2 then (
          print_endline "You have already hit";
          bjloop lchand)
        else (
          chips := !chips - !bet;
          Blackjack.hit lchand deck;
          print_hand lchand;
          lchand := [ Blackjack.mk_card "dd" "" ] @ !lchand (*💀💀💀*))
      else if s = "split" || s = "st" then (
        if
          List.length !lchand = 2
          && Blackjack.cmp (List.hd !lchand) (List.hd (List.tl !lchand)) = 0
        then (
          if !chips < !bet then
            print_endline "You do not have enough chips to split"
          else
            let c = [ List.hd (List.tl !lchand) ] in
            lchand := [ List.hd !lchand ];
            let spl_lst = [ ref c ] in
            Blackjack.hit lchand deck;
            chips := !chips - !bet;
            let rec itlst = function
              | h :: t ->
                  if List.length !h < 2 then Blackjack.hit h deck;
                  bjloop h;
                  splits_lst := !splits_lst @ [ h ];
                  itlst t
              | _ -> ()
            in
            itlst spl_lst)
        else print_endline "Cannot split this hand";
        bjloop lchand)
      else if (*Game state checks*)
              Blackjack.bust !lchand then (
        print_hand lchand;
        print_endline "BUSTED";
        print_endline
          ("According to BJ Perfect Strategy, the correct move was to "
         ^ !correct_move);
        update_count !lchand;
        reset lchand)
      else (
        (*close this hand*)
        if List.length !deck < num_decks * 26 && List.length !lchand = 0 then (
          print_endline "\n...Shuffling...";
          Blackjack.shuffle deck discard);
        (*Print statements*)
        print_endline
          ("According to BJ Perfect Strategy, the correct move was to "
         ^ !correct_move);
        print_newline ();
        bjloop lchand))

let rec handler (spl_lst : Blackjack.card list ref list ref) =
  let rec play_loop lst =
    match !lst with
    | h :: t ->
        bjloop h;
        spl_lst := !spl_lst @ [ h ];
        lst := t;
        play_loop lst
    | _ -> ()
  in
  let tmp_lst = ref !spl_lst in
  (*💀💀💀*)
  spl_lst := [];
  play_loop tmp_lst;
  let rec close_loop lst =
    match !lst with
    | h :: t ->
        close_round h;
        lst := t;
        close_loop lst
    | _ -> ()
  in
  close_loop spl_lst;
  update_count !dhand;
  reset dhand;
  if List.length !deck < num_decks * 26 then (
    print_endline "\n...Shuffling...\n";
    Blackjack.shuffle deck discard;
    count := 0);
  splits_lst := [ ref Blackjack.empty ];
  if !chips = 0 then print_endline "You are BROKE" else handler splits_lst

(*To the poor soul (future me) who has to look at this code: The basic strcture
  is that hands(card list ref) are stored splits_lst(card list ref list ref) The
  handler was originally designed to iterate each item in splits_lst through
  bjloop but in practice it never has to because the only instance where it
  would have to, splitting hands, is handled by the local function itlst in the
  "split" branch of the if-else tree The handler does, however, close each hand
  in splits_lst Rewriting bjloop to use pattern matching would look something
  like this:

  let s = read_line () in | "hit" -> (hit) bjloop lchand | "stand" -> () |
  "double down" -> (dd) | "split" -> (split) itlst spl_lst | _ -> bjloop lchand

  Note about doubling down: the way the program keeps track of which hand has
  been doubled down is by adding an "invisible" card "dd of"*)

let () =
  splits_lst := [ ref Blackjack.empty ];
  handler splits_lst
