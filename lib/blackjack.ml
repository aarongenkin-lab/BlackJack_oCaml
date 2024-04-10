module BJDeck : Deck.DeckSig = struct

  type card = string * string (*Rank, Suit*)

  let ranks = ["A"; "2"; "3"; "4"; "5"; "6"; "7"; "8"; "9"; "10"; "J"; "Q"; "K"]
  let suits = ["Spades"; "Hearts"; "Clubs"; "Diamonds"]

  let rec cc_helper s = function
    | h::t -> (h, s) :: cc_helper s t
    | _ -> []

  let rec card_constructor s r = 
    match s with
    | h::t -> cc_helper h r @ card_constructor t r
    | _ -> []

  let mk_deck = card_constructor suits ranks

  let shuffle d = 
    let rd = List.map (fun c -> (Random.bits (), c)) d in (*FIXME Random is not initialized in this domain*)
    let sd = List.sort compare rd in                      (*The cards are always shuffled in the same order*)
    List.map snd sd

  let draw = function
  | h::_ -> h
  | _ -> failwith ("Decked out") (* In blackjack, the deck should be reshuffled before
                                    this becomes an issue. Players should never reach a game state
                                    where they might draw from an empty deck. *)

  let to_string c = (fst c) ^ " of " ^ (snd c)

end

type card = BJDeck.card

let empty : card list = []

let init_rng = Random.self_init ()

let rec init_deck num_decks =
  match num_decks with
  | 0 -> []
  | _ -> BJDeck.mk_deck @ init_deck (num_decks - 1)

let start_game num_decks =
  init_rng;
  let d = init_deck num_decks in BJDeck.shuffle d

let shuffle r d = BJDeck.shuffle (r @ d)

let hit d = BJDeck.draw d

let to_string c = BJDeck.to_string c

(*TODO:
   Implement dealer
   Player hand
   Betting*)