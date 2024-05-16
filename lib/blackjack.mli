type card

val empty : card list
(**[empty] creates an empty deck*)

val mk_card : string -> string -> card

val start_game : int -> card list
(**[start_game] [num_decks] starts a blackjack game with [num_decks] number of decks*)

val shuffle : card list ref -> card list ref -> unit
(**[shuffle r d] shuffles the [r]emaining and [d]iscarded cards into one deck*)

val hit : card list ref -> card list ref -> unit
(**[hit d] draws from [d]*)

val eval : card list -> int
(**[eval h] returns the blackjack value of [h]and*)

val bust : card list -> bool
(**[bust h] returns a bool of whether the current [h]and is busted or not*)

val blackjack : card list -> bool
(**[blackjack h] returns a bool of whether the current [h]and is a blackjack or not*)

val showdown : card list -> card list -> int
(**[showdown p d] checks if the [p]layer's hand beats the [d]ealer's hand and returns the 
    payout rate*)

val to_string : card -> string
(**[to_string c] returns [c] as a string in the format "Rank of suit"*)

val cmp : card -> card -> int
(**[cmp c1 c2] is the comparator function and compares the ranks of [c1] and [c2]*)

val correct_action : card list -> card list -> string
(**[correct_action p d] returns what the BlackJack perfect strategy action is when dealers hand is [d] and player hand is [p]*)

val accuracy : string -> string -> int
(**[accuracy player_action perfect_action] returns 1 if the player acted correctly [player_action]=[perfect_action] adjusting for variations of the same input*)

val accuracy_pct : int -> int -> string
(**[accuracy_pct correct total] returns the percentage [correct]/[total] as a string, and zero if total = 0*)