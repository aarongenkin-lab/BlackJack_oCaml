open Ascii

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

  val correct_action : card list -> card list -> string
  (**[correct_action p d] returns what the BlackJack perfect strategy action is when dealers hand is [d] and player hand is [p]*)

  val accuracy : string -> string -> int
  (**[accuracy player_action perfect_action] returns 1 if the player acted correctly [player_action]=[perfect_action] adjusting for variations of the same input*)
end

module BJDeck : Deck = struct
  type card = string * string (*Rank, Suit*)

  let ranks =
    [ "A"; "2"; "3"; "4"; "5"; "6"; "7"; "8"; "9"; "10"; "J"; "Q"; "K" ]

  let suits = [ "Spades"; "Hearts"; "Clubs"; "Diamonds" ]
  let mk_card v s : card = (v, s)

  let rec cc_helper s = function
    | h :: t -> (h, s) :: cc_helper s t
    | _ -> []

  let rec card_constructor s r =
    match s with
    | h :: t -> cc_helper h r @ card_constructor t r
    | _ -> []

  let mk_deck = card_constructor suits ranks

  let shuffle d =
    let rd = List.map (fun c -> (Random.bits (), c)) d in
    (*FIXME Random is not initialized in this domain*)
    let sd = List.sort compare rd in
    (*The cards are always shuffled in the same order*)
    List.map snd sd

  let draw = function
    | h :: _ -> h
    | _ -> failwith "Decked out"
  (* In blackjack, the deck should be reshuffled before this becomes an issue.
     Players should never reach a game state where they might draw from an empty
     deck. *)

  let eval_card = function
    | "2", _ -> 2
    | "3", _ -> 3
    | "4", _ -> 4
    | "5", _ -> 5
    | "6", _ -> 6
    | "7", _ -> 7
    | "8", _ -> 8
    | "9", _ -> 9
    | "10", _ | "J", _ | "Q", _ | "K", _ -> 10
    | "A", _ -> 11 (* A needs to update value after new cards are added*)
    | "dd", _ -> 0
    | _ -> failwith "Invalid card"

  let rec ace_cnt n = function
    | h :: t when h = ("A", "Spades") -> ace_cnt (n + 1) t
    | h :: t when h = ("A", "Hearts") -> ace_cnt (n + 1) t
    | h :: t when h = ("A", "Clubs") -> ace_cnt (n + 1) t
    | h :: t when h = ("A", "Diamonds") -> ace_cnt (n + 1) t
    | _ :: t -> ace_cnt n t
    | _ -> n

  let rec ace_red a = function
    | v when v > 21 -> if a > 0 then ace_red (a - 1) (v - 10) else v
    | v -> v

  let rec eval_helper v = function
    | h :: t -> eval_helper (v + eval_card h) t
    | _ -> v

  let eval h =
    let aces = ace_cnt 0 h in
    let v = eval_helper 0 h in
    ace_red aces v

  let cmp_val = function
    | "2", _ -> 1
    | "3", _ -> 2
    | "4", _ -> 3
    | "5", _ -> 4
    | "6", _ -> 5
    | "7", _ -> 6
    | "8", _ -> 7
    | "9", _ -> 8
    | "10", _ -> 9
    | "J", _ -> 10
    | "Q", _ -> 11
    | "K", _ -> 12
    | "A", _ -> 13
    | "dd", _ -> 0
    | _ -> failwith "Invalid card"

  let cmp c1 c2 =
    match c1 with
    | c when cmp_val c < cmp_val c2 -> -1
    | c when cmp_val c > cmp_val c2 -> 1
    | _ -> 0

  let to_string = function
    | "2", "Spades" -> two_s_card
    | "3", "Spades" -> three_s_card
    | "4", "Spades" -> four_s_card
    | "5", "Spades" -> five_s_card
    | "6", "Spades" -> six_s_card
    | "7", "Spades" -> seven_s_card
    | "8", "Spades" -> eight_s_card
    | "9", "Spades" -> nine_s_card
    | "10", "Spades" -> ten_s_card
    | "J", "Spades" -> j_s_card
    | "Q", "Spades" -> q_s_card
    | "K", "Spades" -> k_s_card
    | "A", "Spades" -> a_s_card
    | "2", "Hearts" -> two_h_card
    | "3", "Hearts" -> three_h_card
    | "4", "Hearts" -> four_h_card
    | "5", "Hearts" -> five_h_card
    | "6", "Hearts" -> six_h_card
    | "7", "Hearts" -> seven_h_card
    | "8", "Hearts" -> eight_h_card
    | "9", "Hearts" -> nine_h_card
    | "10", "Hearts" -> ten_h_card
    | "J", "Hearts" -> j_h_card
    | "Q", "Hearts" -> q_h_card
    | "K", "Hearts" -> k_h_card
    | "A", "Hearts" -> a_h_card
    | "2", "Clubs" -> two_c_card
    | "3", "Clubs" -> three_c_card
    | "4", "Clubs" -> four_c_card
    | "5", "Clubs" -> five_c_card
    | "6", "Clubs" -> six_c_card
    | "7", "Clubs" -> seven_c_card
    | "8", "Clubs" -> eight_c_card
    | "9", "Clubs" -> nine_c_card
    | "10", "Clubs" -> ten_c_card
    | "J", "Clubs" -> j_c_card
    | "Q", "Clubs" -> q_c_card
    | "K", "Clubs" -> k_c_card
    | "A", "Clubs" -> a_c_card
    | "2", "Diamonds" -> two_d_card
    | "3", "Diamonds" -> three_d_card
    | "4", "Diamonds" -> four_d_card
    | "5", "Diamonds" -> five_d_card
    | "6", "Diamonds" -> six_d_card
    | "7", "Diamonds" -> seven_d_card
    | "8", "Diamonds" -> eight_d_card
    | "9", "Diamonds" -> nine_d_card
    | "10", "Diamonds" -> ten_d_card
    | "J", "Diamonds" -> j_d_card
    | "Q", "Diamonds" -> q_d_card
    | "K", "Diamonds" -> k_d_card
    | "A", "Diamonds" -> a_d_card
    | _ -> card_back

  let soft_eval h = 
    let aces = ace_cnt 0 h in
    let v = eval_helper 0 h in
    v - 10*aces

  let hard dv = function
    | 17 -> "stand"
    | 18 -> "stand"
    | 19 -> "stand"
    | 20 -> "stand"
    | 21 -> "stand"
    | 16 -> if dv < 7 then "stand" else if dv > 8 then "hit" else "surrender"
    | 15 -> if dv < 7 then "stand" else if dv = 10 then "hit" else "surrender"
    | 14 -> if dv < 7 then "stand" else "hit"
    | 13 -> if dv < 7 then "stand" else "hit"
    | 12 -> if dv = 4 || dv = 5 || dv = 6 then "stand" else "hit"
    | 11 -> "dd"
    | 10 -> if dv = 10 || dv = 11 then "hit" else "dd"
    | 9 -> if dv = 3 || dv = 4 || dv = 5 || dv = 6 then "dd" else "hit"
    | _ -> "hit"  (* Default case for other values *)


  let pairs dv = function
    | 11 -> "split"
    | 10 -> "stand"
    | 9 -> if dv = 7 || dv = 10 || dv = 11 then "stand" else "split"
    | 8 -> "split"
    | 7 -> if dv < 8 then "split" else hard dv 14
    | 6 -> if dv < 7 then "split" else hard dv 12
    | 5 -> hard dv 10
    | 4 -> if dv = 5 || dv = 6 then "split" else hard dv 8
    | 3 -> if dv < 8 then "split" else hard dv 6
    | 2 -> if dv < 8 then "split" else hard dv 4
    | _ -> "split"  (* Default case for other values *)


  let soft dv = function
    | 21 -> "stand"
    | 20 -> "stand"
    | 19 -> if dv = 6 then "dd" else "stand"
    | 18 -> if dv = 7 || dv = 8 then "stand" else if dv < 7 then "dd" else "hit"
    | 17 -> if dv > 2 && dv < 7 then "dd" else "hit"
    | 16 -> if dv > 3 && dv < 7 then "dd" else "hit"
    | 15 -> if dv > 3 && dv < 7 then "dd" else "hit"
    | 14 -> if dv > 4 && dv < 7 then "dd" else "hit"
    | 13 -> if dv > 4 && dv < 7 then "dd" else "hit"
    | _ -> "hit"

  let is_pair = function
    | first :: second :: [] -> eval_card first = eval_card second
    | _ -> false

  let is_hard pv p = 
    pv = soft_eval p

  let correct_action p d = 
    let pv = eval p in
    let dv = eval d in
    let output = 
    if is_pair p then pairs dv (pv/2)
    else if is_hard pv p then hard dv pv
    else soft dv pv in

    match output with
    | "dd" -> if List.length p <> 2 then "hit" else "dd"
    | _ -> output
  
  let accuracy player_action perfect_action = 
    let adjust = match player_action with
      | "double down" -> "dd"
      | "h" -> "hit"
      | "ff" -> "surrender"
      | "s" -> "stand"
      | "st" -> "split"
      | _ -> player_action in
    if adjust = perfect_action then 1
    else 0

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
  let d = init_deck num_decks in
  BJDeck.shuffle d

let shuffle deck discard =
  deck := BJDeck.shuffle (!deck @ !discard);
  discard := empty

let eval h = BJDeck.eval h
let bust h = if eval h > 21 then true else false
let blackjack h = List.length h = 2 && eval h = 21

let showdown p d =
  let pval = eval p in
  let dval = eval d in
  if pval = 21 && dval = 21 && blackjack p && blackjack d then 1
  else if pval = 21 && blackjack p then 2
  else if dval > 21 then 2
  else
    let diff = pval - dval in
    match diff with
    | d when d > 0 -> 2
    | d when d = 0 -> 1
    | _ -> 0

let hit h d =
  h := !h @ [ BJDeck.draw !d ];
  d := List.tl !d

let mk_card v s = BJDeck.mk_card v s
let to_string c = BJDeck.to_string c
let cmp c1 c2 = BJDeck.cmp c1 c2

let correct_action = BJDeck.correct_action

let accuracy = BJDeck.accuracy

let accuracy_pct correct total = 
  if total = 0 then "0"
  else 
    let frac = (float_of_int correct) /. (float_of_int total) in
    let pct = frac *. 100. in
    "Your Overall Accuracy is " ^ (string_of_float pct)
