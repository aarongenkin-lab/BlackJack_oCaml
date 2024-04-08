type card

val empty : card list
(**[empty] creates an empty deck*)

val start_game : int -> card list
(**[start_game] [num_decks] starts a blackjack game with [num_decks] number of decks*)

val shuffle : card list -> card list -> card list
(**[shuffle r d] shuffles the [r]emaining and [d]iscarded cards into one deck*)

val hit : card list -> card
(**[hit d] draws from [d]*)

val to_string : card -> string