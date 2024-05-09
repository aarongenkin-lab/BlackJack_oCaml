open Final_proj
open OUnit

let insert_card h c = h @ c

let eval_tests = 
  [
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
    ("Eval A" >:: fun _ -> assert_equal 11 (Blackjack.eval (insert_card Blackjack.empty [(Blackjack.mk_card "A" "Spades")]))); (*i forgot i could just hard code lists*)
    ("Eval AK" >:: fun _ -> assert_equal 21 (Blackjack.eval ([(Blackjack.mk_card "A" "Spades");(Blackjack.mk_card "K" "Spades")])));
    ("Eval KA" >:: fun _ -> assert_equal 21 (Blackjack.eval ([(Blackjack.mk_card "K" "Spades");(Blackjack.mk_card "A" "Spades")])));
    ("Eval KKA" >:: fun _ -> assert_equal 21 (Blackjack.eval ([(Blackjack.mk_card "K" "Spades");(Blackjack.mk_card "K" "Spades");(Blackjack.mk_card "A" "Spades")])));
    ("Eval AKK" >:: fun _ -> assert_equal 21 (Blackjack.eval ([(Blackjack.mk_card "A" "Spades");(Blackjack.mk_card "K" "Spades");(Blackjack.mk_card "K" "Spades")])));
    ("Eval JKK" >:: fun _ -> assert_equal 30 (Blackjack.eval ([(Blackjack.mk_card "J" "Spades");(Blackjack.mk_card "K" "Spades");(Blackjack.mk_card "K" "Spades")])));
  ]

let eval_test_suite = "eval tests" >::: eval_tests
let _ = run_test_tt_main eval_test_suite