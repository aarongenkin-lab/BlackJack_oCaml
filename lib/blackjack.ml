module type Deck = sig
  type card
  val mk_deck : card list
  (** [mk_deck] makes a standard 52-card deck *)

  val mk_card : string -> string -> card

  val shuffle : card list -> card list
  (** [shuffle d] shuffles [d] *)

  val draw : card list -> card
  (** [draw d] draws a card from [d] *)

  val eval : card list -> int
  (** [eval] evaluates the value the given hand *)

  val cmp : card -> card -> int

  val to_string : card -> string
  (** [to_string c] returns returns [c] as a string in the format "Rank of Suit"*)
end

module BJDeck : Deck = struct

  type card = string * string (*Rank, Suit*)

  let ranks = ["A"; "2"; "3"; "4"; "5"; "6"; "7"; "8"; "9"; "10"; "J"; "Q"; "K"]
  let suits = ["Spades"; "Hearts"; "Clubs"; "Diamonds"]

  let mk_card v s : card = (v,s)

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
  
  let eval_card = function
  |("2", _) -> 2
  |("3", _) -> 3
  |("4", _) -> 4
  |("5", _) -> 5
  |("6", _) -> 6
  |("7", _) -> 7
  |("8", _) -> 8
  |("9", _) -> 9
  |("10", _)
  |("J", _)
  |("Q", _)
  |("K", _) -> 10
  |("A", _) -> 11   (* A needs to update value after new cards are added*)
  |("dd",_) -> 0
  | _ -> failwith ("Invalid card")

  let rec ace_cnt n = function
  | h::t when h = ("A", "Spades") -> ace_cnt (n+1) t
  | h::t when h = ("A", "Hearts") -> ace_cnt (n+1) t
  | h::t when h = ("A", "Clubs") -> ace_cnt (n+1) t
  | h::t when h = ("A", "Diamonds") -> ace_cnt (n+1) t
  | _::t -> ace_cnt n t
  | _ -> n

  let rec ace_red a = function
  | v when v > 21 -> if a > 0 then ace_red (a-1) (v-10) else v
  | v -> v

  let rec eval_helper v = function
  | h::t -> eval_helper (v + (eval_card h)) t
  | _ -> v

  let eval h = 
  let aces = ace_cnt 0 h in
  let v = eval_helper 0 h in
  ace_red aces v

  let cmp_val= function
  |("2", _) -> 1
  |("3", _) -> 2
  |("4", _) -> 3
  |("5", _) -> 4
  |("6", _) -> 5
  |("7", _) -> 6
  |("8", _) -> 7
  |("9", _) -> 8
  |("10", _) -> 9
  |("J", _) -> 10
  |("Q", _) -> 11
  |("K", _) -> 12
  |("A", _) -> 13
  |("dd",_) -> 0
  | _ -> failwith ("Invalid card")

  let cmp c1 c2 = 
    match c1 with
    | c when cmp_val c < cmp_val c2 -> -1
    | c when cmp_val c > cmp_val c2 -> 1
    | _ -> 0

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

let shuffle deck discard = 
  deck := BJDeck.shuffle (!deck @ !discard);
  discard := empty

let eval h = BJDeck.eval h
let bust h = if eval h > 21 then true else false
let blackjack h = if eval h = 21 then true else false

let showdown p d = 
  if eval d > 21 then 2 else
  let diff = (eval p) - (eval d) in
  match diff with
  | d when d > 0 -> 2 (*payout rates: win doubles bet, push returns bet, loss takes bet*)
  | d when d = 0 -> 1
  | _ -> 0

let hit h d = 
  h := !h @ [(BJDeck.draw !d)];
  d := List.tl !d
  
let mk_card v s = BJDeck.mk_card v s

let to_string c = BJDeck.to_string c

let cmp c1 c2 = 
  BJDeck.cmp c1 c2

(*TODO:
   Card counting*)