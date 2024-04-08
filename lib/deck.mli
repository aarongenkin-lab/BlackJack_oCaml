module type DeckSig = sig
    type card
    val mk_deck : card list
    val shuffle : card list -> card list
    val draw : card list -> card
    val to_string : card -> string
  end