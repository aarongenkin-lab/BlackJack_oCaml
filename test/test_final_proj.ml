open Final_proj
open OUnit

let insert_card h c = h @ c


let hand_AA10 = [
  Blackjack.mk_card "A" "Spades"; 
  Blackjack.mk_card "10" "Spades"; 
  Blackjack.mk_card "10" "Hearts"
]

let hand_AA = [
  Blackjack.mk_card "A" "Spades"; 
  Blackjack.mk_card "A" "Diamonds"
]

let hand_AA3 = [
  Blackjack.mk_card "A" "Spades"; 
  Blackjack.mk_card "A" "Diamonds"; 
  Blackjack.mk_card "3" "Clubs"
]

let hand_AA39 = [
  Blackjack.mk_card "A" "Spades"; 
  Blackjack.mk_card "A" "Diamonds"; 
  Blackjack.mk_card "3" "Clubs"; 
  Blackjack.mk_card "9" "Hearts"
]

let hand_AA392 = [
  Blackjack.mk_card "A" "Spades"; 
  Blackjack.mk_card "A" "Diamonds"; 
  Blackjack.mk_card "3" "Clubs"; 
  Blackjack.mk_card "9" "Hearts"; 
  Blackjack.mk_card "2" "Spades"
]

let hand_AA392Q = [
  Blackjack.mk_card "A" "Spades"; 
  Blackjack.mk_card "A" "Diamonds"; 
  Blackjack.mk_card "3" "Clubs"; 
  Blackjack.mk_card "9" "Hearts"; 
  Blackjack.mk_card "2" "Spades"; 
  Blackjack.mk_card "Q" "Clubs"
]

let tests = [
  (* Existing test cases *)
  ("Eval 2" >:: fun _ -> assert_equal 2 (Blackjack.eval (insert_card Blackjack.empty [(Blackjack.mk_card "2" "Spades")])));

  ("Eval 3" >:: fun _ -> assert_equal 3 (Blackjack.eval (insert_card Blackjack.empty [(Blackjack.mk_card "3" "Spades")])));

  ("Eval 4" >:: fun _ -> assert_equal 4 (Blackjack.eval (insert_card Blackjack.empty [(Blackjack.mk_card "4" "Spades")])));

  ("Eval 5" >:: fun _ -> assert_equal 5 (Blackjack.eval (insert_card Blackjack.empty [(Blackjack.mk_card "5" "Spades")])));

  ("Eval 6" >:: fun _ -> assert_equal 6 (Blackjack.eval (insert_card Blackjack.empty [(Blackjack.mk_card "6" "Spades")])));

  ("Eval 7" >:: fun _ -> assert_equal 7 (Blackjack.eval (insert_card Blackjack.empty [(Blackjack.mk_card "7" "Spades")])));

  ("Eval 8" >:: fun _ -> assert_equal 8 (Blackjack.eval (insert_card Blackjack.empty [(Blackjack.mk_card "8" "Spades")])));

  ("Eval 9" >:: fun _ -> assert_equal 9 (Blackjack.eval (insert_card Blackjack.empty [(Blackjack.mk_card "9" "Spades")])));

  ("Eval 10" >:: fun _ -> assert_equal 10 (Blackjack.eval (insert_card Blackjack.empty [(Blackjack.mk_card "10" "Spades")])));

  ("Eval J" >:: fun _ -> assert_equal 10 (Blackjack.eval (insert_card Blackjack.empty [(Blackjack.mk_card "J" "Spades")])));

  ("Eval Q" >:: fun _ -> assert_equal 10 (Blackjack.eval (insert_card Blackjack.empty [(Blackjack.mk_card "Q" "Spades")])));

  ("Eval K" >:: fun _ -> assert_equal 10 (Blackjack.eval (insert_card Blackjack.empty [(Blackjack.mk_card "K" "Spades")])));

  ("Eval A" >:: fun _ -> assert_equal 11 (Blackjack.eval (insert_card Blackjack.empty [(Blackjack.mk_card "A" "Spades")])));
  
  ("Eval AK" >:: fun _ -> 
    assert_equal 21 (Blackjack.eval ([(Blackjack.mk_card "A" "Spades");(Blackjack.mk_card "K" "Spades")])));
  
  ("Eval KA" >:: fun _ -> 
    assert_equal 21 (Blackjack.eval ([(Blackjack.mk_card "K" "Spades");(Blackjack.mk_card "A" "Spades")])));
  
  ("Eval KKA" >:: fun _ -> 
    assert_equal 21 (Blackjack.eval ([(Blackjack.mk_card "K" "Spades");(Blackjack.mk_card "K" "Spades");(Blackjack.mk_card "A" "Spades")])));
  
  ("Eval AKK" >:: fun _ -> 
    assert_equal 21 (Blackjack.eval ([(Blackjack.mk_card "A" "Spades");(Blackjack.mk_card "K" "Spades");(Blackjack.mk_card "K" "Spades")])));
  
  ("Eval JKK" >:: fun _ -> 
    assert_equal 30 (Blackjack.eval ([(Blackjack.mk_card "J" "Spades");(Blackjack.mk_card "K" "Spades");(Blackjack.mk_card "K" "Spades")])));
  
  ("Eval AA10" >:: fun _ -> 
    assert_equal 21 (Blackjack.eval (insert_card Blackjack.empty hand_AA10)));

  ("Eval AA (two aces)" >:: fun _ -> 
    assert_equal 12 (Blackjack.eval (insert_card Blackjack.empty hand_AA)));

  ("Eval AA3" >:: fun _ -> 
    assert_equal 15 (Blackjack.eval (insert_card Blackjack.empty hand_AA3)));

  ("Eval AA39 (both aces are 1)" >:: fun _ -> 
    assert_equal 14 (Blackjack.eval (insert_card Blackjack.empty hand_AA39)));

  ("Eval AA392" >:: fun _ -> 
    assert_equal 16 (Blackjack.eval (insert_card Blackjack.empty hand_AA392)));

  ("Eval AA392Q" >:: fun _ -> 
    assert_equal 26 (Blackjack.eval (insert_card Blackjack.empty hand_AA392Q)));

  ("Eval 3 Aces - Total 13" >:: fun _ -> 
    assert_equal 13 (Blackjack.eval (insert_card Blackjack.empty [(Blackjack.mk_card "A" "Spades"); (Blackjack.mk_card "A" "Hearts"); (Blackjack.mk_card "A" "Clubs")])));

  ("Eval 4 Aces - Total 15" >:: fun _ -> 
    assert_equal 14 (Blackjack.eval (insert_card Blackjack.empty [(Blackjack.mk_card "A" "Spades"); (Blackjack.mk_card "A" "Hearts"); (Blackjack.mk_card "A" "Clubs"); (Blackjack.mk_card "A" "Diamonds")])));

  ("Eval Three Sevens - Total 21" >:: fun _ -> 
    assert_equal 21 (Blackjack.eval (insert_card Blackjack.empty [(Blackjack.mk_card "7" "Spades"); (Blackjack.mk_card "7" "Hearts"); (Blackjack.mk_card "7" "Clubs")])));

]

let test_suite = "Run tests" >::: tests
let _ = run_test_tt_main test_suite