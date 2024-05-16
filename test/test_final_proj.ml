open Final_proj
open OUnit
open Ascii
open Blackjack

let insert_card h c = h @ c

let hand_AA10 =
  [
    Blackjack.mk_card "A" "Spades";
    Blackjack.mk_card "10" "Spades";
    Blackjack.mk_card "10" "Hearts";
  ]

let hand_AA =
  [ Blackjack.mk_card "A" "Spades"; Blackjack.mk_card "A" "Diamonds" ]

let hand_AA3 =
  [
    Blackjack.mk_card "A" "Spades";
    Blackjack.mk_card "A" "Diamonds";
    Blackjack.mk_card "3" "Clubs";
  ]

let hand_AA39 =
  [
    Blackjack.mk_card "A" "Spades";
    Blackjack.mk_card "A" "Diamonds";
    Blackjack.mk_card "3" "Clubs";
    Blackjack.mk_card "9" "Hearts";
  ]

let hand_AA392 =
  [
    Blackjack.mk_card "A" "Spades";
    Blackjack.mk_card "A" "Diamonds";
    Blackjack.mk_card "3" "Clubs";
    Blackjack.mk_card "9" "Hearts";
    Blackjack.mk_card "2" "Spades";
  ]

let hand_AA392Q =
  [
    Blackjack.mk_card "A" "Spades";
    Blackjack.mk_card "A" "Diamonds";
    Blackjack.mk_card "3" "Clubs";
    Blackjack.mk_card "9" "Hearts";
    Blackjack.mk_card "2" "Spades";
    Blackjack.mk_card "Q" "Clubs";
  ]

let hand_of_val x =
  if x = 1 then [ Blackjack.mk_card "A" "Spades" ]
  else if x = 21 then
    [ Blackjack.mk_card "A" "Spades"; Blackjack.mk_card "10" "Spades" ]
  else if x < 10 then [ Blackjack.mk_card (string_of_int x) "Spades" ]
  else
    [
      Blackjack.mk_card (string_of_int (x - 10)) "Spades";
      Blackjack.mk_card "10" "Spades";
    ]

let tests =
  [
    (* - - - - - - - - - - - - eval tests - - - - - - - - - - - - - *)
    ( "Eval 2" >:: fun _ ->
      assert_equal 2
        (Blackjack.eval
           (insert_card Blackjack.empty [ Blackjack.mk_card "2" "Spades" ])) );
    ( "Eval 3" >:: fun _ ->
      assert_equal 3
        (Blackjack.eval
           (insert_card Blackjack.empty [ Blackjack.mk_card "3" "Spades" ])) );
    ( "Eval 4" >:: fun _ ->
      assert_equal 4
        (Blackjack.eval
           (insert_card Blackjack.empty [ Blackjack.mk_card "4" "Spades" ])) );
    ( "Eval 5" >:: fun _ ->
      assert_equal 5
        (Blackjack.eval
           (insert_card Blackjack.empty [ Blackjack.mk_card "5" "Spades" ])) );
    ( "Eval 6" >:: fun _ ->
      assert_equal 6
        (Blackjack.eval
           (insert_card Blackjack.empty [ Blackjack.mk_card "6" "Spades" ])) );
    ( "Eval 7" >:: fun _ ->
      assert_equal 7
        (Blackjack.eval
           (insert_card Blackjack.empty [ Blackjack.mk_card "7" "Spades" ])) );
    ( "Eval 8" >:: fun _ ->
      assert_equal 8
        (Blackjack.eval
           (insert_card Blackjack.empty [ Blackjack.mk_card "8" "Spades" ])) );
    ( "Eval 9" >:: fun _ ->
      assert_equal 9
        (Blackjack.eval
           (insert_card Blackjack.empty [ Blackjack.mk_card "9" "Spades" ])) );
    ( "Eval 10" >:: fun _ ->
      assert_equal 10
        (Blackjack.eval
           (insert_card Blackjack.empty [ Blackjack.mk_card "10" "Spades" ])) );
    ( "Eval J" >:: fun _ ->
      assert_equal 10
        (Blackjack.eval
           (insert_card Blackjack.empty [ Blackjack.mk_card "J" "Spades" ])) );
    ( "Eval Q" >:: fun _ ->
      assert_equal 10
        (Blackjack.eval
           (insert_card Blackjack.empty [ Blackjack.mk_card "Q" "Spades" ])) );
    ( "Eval K" >:: fun _ ->
      assert_equal 10
        (Blackjack.eval
           (insert_card Blackjack.empty [ Blackjack.mk_card "K" "Spades" ])) );
    ( "Eval A" >:: fun _ ->
      assert_equal 11
        (Blackjack.eval
           (insert_card Blackjack.empty [ Blackjack.mk_card "A" "Spades" ])) );
    ( "Eval J4" >:: fun _ ->
      assert_equal 14
        (Blackjack.eval
           (insert_card Blackjack.empty
              [ Blackjack.mk_card "J" "Spades"; Blackjack.mk_card "4" "Hearts" ]))
    );
    ( "Eval 96" >:: fun _ ->
      assert_equal 15
        (Blackjack.eval
           (insert_card Blackjack.empty
              [ Blackjack.mk_card "9" "Spades"; Blackjack.mk_card "6" "Hearts" ]))
    );
    ( "Eval 55" >:: fun _ ->
      assert_equal 10
        (Blackjack.eval
           (insert_card Blackjack.empty
              [ Blackjack.mk_card "5" "Spades"; Blackjack.mk_card "5" "Hearts" ]))
    );
    ( "Eval Q9" >:: fun _ ->
      assert_equal 19
        (Blackjack.eval
           (insert_card Blackjack.empty
              [ Blackjack.mk_card "Q" "Spades"; Blackjack.mk_card "9" "Hearts" ]))
    );
    ( "Eval AK" >:: fun _ ->
      assert_equal 21
        (Blackjack.eval
           [ Blackjack.mk_card "A" "Spades"; Blackjack.mk_card "K" "Spades" ])
    );
    ( "Eval KA" >:: fun _ ->
      assert_equal 21
        (Blackjack.eval
           [ Blackjack.mk_card "K" "Spades"; Blackjack.mk_card "A" "Spades" ])
    );
    ( "Eval KKA" >:: fun _ ->
      assert_equal 21
        (Blackjack.eval
           [
             Blackjack.mk_card "K" "Spades";
             Blackjack.mk_card "K" "Spades";
             Blackjack.mk_card "A" "Spades";
           ]) );
    ( "Eval AKK" >:: fun _ ->
      assert_equal 21
        (Blackjack.eval
           [
             Blackjack.mk_card "A" "Spades";
             Blackjack.mk_card "K" "Spades";
             Blackjack.mk_card "K" "Spades";
           ]) );
    ( "Eval JKK" >:: fun _ ->
      assert_equal 30
        (Blackjack.eval
           [
             Blackjack.mk_card "J" "Spades";
             Blackjack.mk_card "K" "Spades";
             Blackjack.mk_card "K" "Spades";
           ]) );
    ( "Eval AA10" >:: fun _ ->
      assert_equal 21 (Blackjack.eval (insert_card Blackjack.empty hand_AA10))
    );
    ( "Eval AA (two aces)" >:: fun _ ->
      assert_equal 12 (Blackjack.eval (insert_card Blackjack.empty hand_AA)) );
    ( "Eval AA3" >:: fun _ ->
      assert_equal 15 (Blackjack.eval (insert_card Blackjack.empty hand_AA3)) );
    ( "Eval AA39 (both aces are 1)" >:: fun _ ->
      assert_equal 14 (Blackjack.eval (insert_card Blackjack.empty hand_AA39))
    );
    ( "Eval AA392" >:: fun _ ->
      assert_equal 16 (Blackjack.eval (insert_card Blackjack.empty hand_AA392))
    );
    ( "Eval AA392Q" >:: fun _ ->
      assert_equal 26 (Blackjack.eval (insert_card Blackjack.empty hand_AA392Q))
    );
    ( "Eval 3 Aces - Total 13" >:: fun _ ->
      assert_equal 13
        (Blackjack.eval
           (insert_card Blackjack.empty
              [
                Blackjack.mk_card "A" "Spades";
                Blackjack.mk_card "A" "Hearts";
                Blackjack.mk_card "A" "Clubs";
              ])) );
    ( "Eval 4 Aces - Total 15" >:: fun _ ->
      assert_equal 14
        (Blackjack.eval
           (insert_card Blackjack.empty
              [
                Blackjack.mk_card "A" "Spades";
                Blackjack.mk_card "A" "Hearts";
                Blackjack.mk_card "A" "Clubs";
                Blackjack.mk_card "A" "Diamonds";
              ])) );
    ( "Eval Three Sevens - Total 21" >:: fun _ ->
      assert_equal 21
        (Blackjack.eval
           (insert_card Blackjack.empty
              [
                Blackjack.mk_card "7" "Spades";
                Blackjack.mk_card "7" "Hearts";
                Blackjack.mk_card "7" "Clubs";
              ])) );
    ( "Eval QKA" >:: fun _ ->
      assert_equal 21
        (Blackjack.eval
           [
             Blackjack.mk_card "Q" "Spades";
             Blackjack.mk_card "K" "Spades";
             Blackjack.mk_card "A" "Spades";
           ]) );
    ( "Eval AKQ" >:: fun _ ->
      assert_equal 21
        (Blackjack.eval
           [
             Blackjack.mk_card "A" "Spades";
             Blackjack.mk_card "K" "Spades";
             Blackjack.mk_card "Q" "Spades";
           ]) );
    ( "Eval KKJ" >:: fun _ ->
      assert_equal 30
        (Blackjack.eval
           [
             Blackjack.mk_card "K" "Spades";
             Blackjack.mk_card "K" "Spades";
             Blackjack.mk_card "J" "Spades";
           ]) );
    ( "Eval AA2" >:: fun _ ->
      assert_equal 14
        (Blackjack.eval
           [
             Blackjack.mk_card "A" "Spades";
             Blackjack.mk_card "A" "Hearts";
             Blackjack.mk_card "2" "Clubs";
           ]) );
    ( "Eval 888" >:: fun _ ->
      assert_equal 24
        (Blackjack.eval
           [
             Blackjack.mk_card "8" "Spades";
             Blackjack.mk_card "8" "Hearts";
             Blackjack.mk_card "8" "Clubs";
           ]) );
    ( "Eval 999" >:: fun _ ->
      assert_equal 27
        (Blackjack.eval
           [
             Blackjack.mk_card "9" "Spades";
             Blackjack.mk_card "9" "Hearts";
             Blackjack.mk_card "9" "Clubs";
           ]) );
    ( "Eval 777" >:: fun _ ->
      assert_equal 21
        (Blackjack.eval
           [
             Blackjack.mk_card "7" "Spades";
             Blackjack.mk_card "7" "Hearts";
             Blackjack.mk_card "7" "Clubs";
           ]) );
    ( "Eval JQK" >:: fun _ ->
      assert_equal 30
        (Blackjack.eval
           [
             Blackjack.mk_card "J" "Spades";
             Blackjack.mk_card "Q" "Hearts";
             Blackjack.mk_card "K" "Clubs";
           ]) );
    ( "Eval QJ10" >:: fun _ ->
      assert_equal 30
        (Blackjack.eval
           [
             Blackjack.mk_card "Q" "Spades";
             Blackjack.mk_card "J" "Hearts";
             Blackjack.mk_card "10" "Clubs";
           ]) );
    ( "Eval 222" >:: fun _ ->
      assert_equal 6
        (Blackjack.eval
           [
             Blackjack.mk_card "2" "Spades";
             Blackjack.mk_card "2" "Hearts";
             Blackjack.mk_card "2" "Clubs";
           ]) );
    ( "Eval 333" >:: fun _ ->
      assert_equal 9
        (Blackjack.eval
           [
             Blackjack.mk_card "3" "Spades";
             Blackjack.mk_card "3" "Hearts";
             Blackjack.mk_card "3" "Clubs";
           ]) );
    (* - - - - - - - - - - - - showdown tests - - - - - - - - - - - - - *)
    ( "Showdown 17 16" >:: fun _ ->
      assert_equal 2 (Blackjack.showdown (hand_of_val 17) (hand_of_val 16)) );
    ( "Showdown 17 16" >:: fun _ ->
      assert_equal 2 (Blackjack.showdown (hand_of_val 17) (hand_of_val 16)) );
    ( "Showdown 18 16" >:: fun _ ->
      assert_equal 2 (Blackjack.showdown (hand_of_val 18) (hand_of_val 16)) );
    ( "Showdown 19 17" >:: fun _ ->
      assert_equal 2 (Blackjack.showdown (hand_of_val 19) (hand_of_val 17)) );
    ( "Showdown 20 17" >:: fun _ ->
      assert_equal 2 (Blackjack.showdown (hand_of_val 20) (hand_of_val 17)) );
    ( "Showdown 16 17" >:: fun _ ->
      assert_equal 0 (Blackjack.showdown (hand_of_val 16) (hand_of_val 17)) );
    ( "Showdown 16 18" >:: fun _ ->
      assert_equal 0 (Blackjack.showdown (hand_of_val 16) (hand_of_val 18)) );
    ( "Showdown 17 19" >:: fun _ ->
      assert_equal 0 (Blackjack.showdown (hand_of_val 17) (hand_of_val 19)) );
    ( "Showdown 17 20" >:: fun _ ->
      assert_equal 0 (Blackjack.showdown (hand_of_val 17) (hand_of_val 20)) );
    ( "Showdown 16 16" >:: fun _ ->
      assert_equal 1 (Blackjack.showdown (hand_of_val 16) (hand_of_val 16)) );
    ( "Showdown 17 17" >:: fun _ ->
      assert_equal 1 (Blackjack.showdown (hand_of_val 17) (hand_of_val 17)) );
    ( "Showdown 18 18" >:: fun _ ->
      assert_equal 1 (Blackjack.showdown (hand_of_val 18) (hand_of_val 18)) );
    ( "Showdown 18 17" >:: fun _ ->
      assert_equal 2 (Blackjack.showdown (hand_of_val 18) (hand_of_val 17)) );
    ( "Showdown 19 18" >:: fun _ ->
      assert_equal 2 (Blackjack.showdown (hand_of_val 19) (hand_of_val 18)) );
    ( "Showdown 20 19" >:: fun _ ->
      assert_equal 2 (Blackjack.showdown (hand_of_val 20) (hand_of_val 19)) );
    ( "Showdown 21 20" >:: fun _ ->
      assert_equal 2 (Blackjack.showdown (hand_of_val 21) (hand_of_val 20)) );
    ( "Showdown 17 17" >:: fun _ ->
      assert_equal 1 (Blackjack.showdown (hand_of_val 17) (hand_of_val 17)) );
    ( "Showdown 18 18" >:: fun _ ->
      assert_equal 1 (Blackjack.showdown (hand_of_val 18) (hand_of_val 18)) );
    ( "Showdown 19 19" >:: fun _ ->
      assert_equal 1 (Blackjack.showdown (hand_of_val 19) (hand_of_val 19)) );
    ( "Showdown 20 20" >:: fun _ ->
      assert_equal 1 (Blackjack.showdown (hand_of_val 20) (hand_of_val 20)) );
    ( "Showdown 21 21" >:: fun _ ->
      assert_equal 1 (Blackjack.showdown (hand_of_val 21) (hand_of_val 21)) );
    ( "Showdown 16 17" >:: fun _ ->
      assert_equal 0 (Blackjack.showdown (hand_of_val 16) (hand_of_val 17)) );
    ( "Showdown 15 16" >:: fun _ ->
      assert_equal 0 (Blackjack.showdown (hand_of_val 15) (hand_of_val 16)) );
    (* - - - - - - - - - - - - to_string tests - - - - - - - - - - - - - *)
    ( "To_string 2 of Spades" >:: fun _ ->
      assert_equal two_s_card
        (Blackjack.to_string (Blackjack.mk_card "2" "Spades")) );
    ( "To_string 3 of Spades" >:: fun _ ->
      assert_equal three_s_card
        (Blackjack.to_string (Blackjack.mk_card "3" "Spades")) );
    ( "To_string 4 of Spades" >:: fun _ ->
      assert_equal four_s_card
        (Blackjack.to_string (Blackjack.mk_card "4" "Spades")) );
    ( "To_string 5 of Spades" >:: fun _ ->
      assert_equal five_s_card
        (Blackjack.to_string (Blackjack.mk_card "5" "Spades")) );
    ( "To_string 6 of Spades" >:: fun _ ->
      assert_equal six_s_card
        (Blackjack.to_string (Blackjack.mk_card "6" "Spades")) );
    ( "To_string 7 of Spades" >:: fun _ ->
      assert_equal seven_s_card
        (Blackjack.to_string (Blackjack.mk_card "7" "Spades")) );
    ( "To_string 8 of Spades" >:: fun _ ->
      assert_equal eight_s_card
        (Blackjack.to_string (Blackjack.mk_card "8" "Spades")) );
    ( "To_string 9 of Spades" >:: fun _ ->
      assert_equal nine_s_card
        (Blackjack.to_string (Blackjack.mk_card "9" "Spades")) );
    ( "To_string 10 of Spades" >:: fun _ ->
      assert_equal ten_s_card
        (Blackjack.to_string (Blackjack.mk_card "10" "Spades")) );
    ( "To_string J of Spades" >:: fun _ ->
      assert_equal j_s_card
        (Blackjack.to_string (Blackjack.mk_card "J" "Spades")) );
    ( "To_string Q of Spades" >:: fun _ ->
      assert_equal q_s_card
        (Blackjack.to_string (Blackjack.mk_card "Q" "Spades")) );
    ( "To_string K of Spades" >:: fun _ ->
      assert_equal k_s_card
        (Blackjack.to_string (Blackjack.mk_card "K" "Spades")) );
    ( "To_string A of Spades" >:: fun _ ->
      assert_equal a_s_card
        (Blackjack.to_string (Blackjack.mk_card "A" "Spades")) );
    ( "To_string 2 of Hearts" >:: fun _ ->
      assert_equal two_h_card
        (Blackjack.to_string (Blackjack.mk_card "2" "Hearts")) );
    ( "To_string 3 of Hearts" >:: fun _ ->
      assert_equal three_h_card
        (Blackjack.to_string (Blackjack.mk_card "3" "Hearts")) );
    ( "To_string 4 of Hearts" >:: fun _ ->
      assert_equal four_h_card
        (Blackjack.to_string (Blackjack.mk_card "4" "Hearts")) );
    ( "To_string 5 of Hearts" >:: fun _ ->
      assert_equal five_h_card
        (Blackjack.to_string (Blackjack.mk_card "5" "Hearts")) );
    ( "To_string 6 of Hearts" >:: fun _ ->
      assert_equal six_h_card
        (Blackjack.to_string (Blackjack.mk_card "6" "Hearts")) );
    ( "To_string 7 of Hearts" >:: fun _ ->
      assert_equal seven_h_card
        (Blackjack.to_string (Blackjack.mk_card "7" "Hearts")) );
    ( "To_string 8 of Hearts" >:: fun _ ->
      assert_equal eight_h_card
        (Blackjack.to_string (Blackjack.mk_card "8" "Hearts")) );
    ( "To_string 9 of Hearts" >:: fun _ ->
      assert_equal nine_h_card
        (Blackjack.to_string (Blackjack.mk_card "9" "Hearts")) );
    ( "To_string 10 of Hearts" >:: fun _ ->
      assert_equal ten_h_card
        (Blackjack.to_string (Blackjack.mk_card "10" "Hearts")) );
    ( "To_string J of Hearts" >:: fun _ ->
      assert_equal j_h_card
        (Blackjack.to_string (Blackjack.mk_card "J" "Hearts")) );
    ( "To_string Q of Hearts" >:: fun _ ->
      assert_equal q_h_card
        (Blackjack.to_string (Blackjack.mk_card "Q" "Hearts")) );
    ( "To_string K of Hearts" >:: fun _ ->
      assert_equal k_h_card
        (Blackjack.to_string (Blackjack.mk_card "K" "Hearts")) );
    ( "To_string A of Hearts" >:: fun _ ->
      assert_equal a_h_card
        (Blackjack.to_string (Blackjack.mk_card "A" "Hearts")) );
    ( "To_string 2 of Clubs" >:: fun _ ->
      assert_equal two_c_card
        (Blackjack.to_string (Blackjack.mk_card "2" "Clubs")) );
    ( "To_string 3 of Clubs" >:: fun _ ->
      assert_equal three_c_card
        (Blackjack.to_string (Blackjack.mk_card "3" "Clubs")) );
    ( "To_string 4 of Clubs" >:: fun _ ->
      assert_equal four_c_card
        (Blackjack.to_string (Blackjack.mk_card "4" "Clubs")) );
    ( "To_string 5 of Clubs" >:: fun _ ->
      assert_equal five_c_card
        (Blackjack.to_string (Blackjack.mk_card "5" "Clubs")) );
    ( "To_string 6 of Clubs" >:: fun _ ->
      assert_equal six_c_card
        (Blackjack.to_string (Blackjack.mk_card "6" "Clubs")) );
    ( "To_string 7 of Clubs" >:: fun _ ->
      assert_equal seven_c_card
        (Blackjack.to_string (Blackjack.mk_card "7" "Clubs")) );
    ( "To_string 8 of Clubs" >:: fun _ ->
      assert_equal eight_c_card
        (Blackjack.to_string (Blackjack.mk_card "8" "Clubs")) );
    ( "To_string 9 of Clubs" >:: fun _ ->
      assert_equal nine_c_card
        (Blackjack.to_string (Blackjack.mk_card "9" "Clubs")) );
    ( "To_string 10 of Clubs" >:: fun _ ->
      assert_equal ten_c_card
        (Blackjack.to_string (Blackjack.mk_card "10" "Clubs")) );
    ( "To_string J of Clubs" >:: fun _ ->
      assert_equal j_c_card
        (Blackjack.to_string (Blackjack.mk_card "J" "Clubs")) );
    ( "To_string Q of Clubs" >:: fun _ ->
      assert_equal q_c_card
        (Blackjack.to_string (Blackjack.mk_card "Q" "Clubs")) );
    ( "To_string K of Clubs" >:: fun _ ->
      assert_equal k_c_card
        (Blackjack.to_string (Blackjack.mk_card "K" "Clubs")) );
    ( "To_string A of Clubs" >:: fun _ ->
      assert_equal a_c_card
        (Blackjack.to_string (Blackjack.mk_card "A" "Clubs")) );
    ( "To_string 2 of Diamonds" >:: fun _ ->
      assert_equal two_d_card
        (Blackjack.to_string (Blackjack.mk_card "2" "Diamonds")) );
    ( "To_string 3 of Diamonds" >:: fun _ ->
      assert_equal three_d_card
        (Blackjack.to_string (Blackjack.mk_card "3" "Diamonds")) );
    ( "To_string 4 of Diamonds" >:: fun _ ->
      assert_equal four_d_card
        (Blackjack.to_string (Blackjack.mk_card "4" "Diamonds")) );
    ( "To_string 5 of Diamonds" >:: fun _ ->
      assert_equal five_d_card
        (Blackjack.to_string (Blackjack.mk_card "5" "Diamonds")) );
    ( "To_string 6 of Diamonds" >:: fun _ ->
      assert_equal six_d_card
        (Blackjack.to_string (Blackjack.mk_card "6" "Diamonds")) );
    ( "To_string 7 of Diamonds" >:: fun _ ->
      assert_equal seven_d_card
        (Blackjack.to_string (Blackjack.mk_card "7" "Diamonds")) );
    ( "To_string 8 of Diamonds" >:: fun _ ->
      assert_equal eight_d_card
        (Blackjack.to_string (Blackjack.mk_card "8" "Diamonds")) );
    ( "To_string 9 of Diamonds" >:: fun _ ->
      assert_equal nine_d_card
        (Blackjack.to_string (Blackjack.mk_card "9" "Diamonds")) );
    ( "To_string 10 of Diamonds" >:: fun _ ->
      assert_equal ten_d_card
        (Blackjack.to_string (Blackjack.mk_card "10" "Diamonds")) );
    ( "To_string J of Diamonds" >:: fun _ ->
      assert_equal j_d_card
        (Blackjack.to_string (Blackjack.mk_card "J" "Diamonds")) );
    ( "To_string Q of Diamonds" >:: fun _ ->
      assert_equal q_d_card
        (Blackjack.to_string (Blackjack.mk_card "Q" "Diamonds")) );
    ( "To_string K of Diamonds" >:: fun _ ->
      assert_equal k_d_card
        (Blackjack.to_string (Blackjack.mk_card "K" "Diamonds")) );
    ( "To_string A of Diamonds" >:: fun _ ->
      assert_equal a_d_card
        (Blackjack.to_string (Blackjack.mk_card "A" "Diamonds")) );
    (* - - - - - - - - - - - - blackjack tests - - - - - - - - - - - - - *)
    ( "Blackjack with A and 10" >:: fun _ ->
      assert_equal true
        (blackjack
           [ Blackjack.mk_card "A" "Spades"; Blackjack.mk_card "10" "Spades" ])
    );
    ( "Not blackjack with A and 9" >:: fun _ ->
      assert_equal false
        (blackjack
           [ Blackjack.mk_card "A" "Spades"; Blackjack.mk_card "9" "Spades" ])
    );
    ( "Not blackjack with A, 9 and A" >:: fun _ ->
      assert_equal false
        (blackjack
           [
             Blackjack.mk_card "A" "Spades";
             Blackjack.mk_card "9" "Spades";
             Blackjack.mk_card "A" "Hearts";
           ]) );
    ( "Not blackjack with two Aces" >:: fun _ ->
      assert_equal false
        (blackjack
           [ Blackjack.mk_card "A" "Spades"; Blackjack.mk_card "A" "Hearts" ])
    );
    ( "Not blackjack with K and 9" >:: fun _ ->
      assert_equal false
        (blackjack
           [ Blackjack.mk_card "K" "Spades"; Blackjack.mk_card "9" "Spades" ])
    );
    ( "Not blackjack with one card" >:: fun _ ->
      assert_equal false (blackjack [ Blackjack.mk_card "A" "Spades" ]) );
    ( "Not blackjack with empty hand" >:: fun _ ->
      assert_equal false (blackjack []) );
    ( "Not blackjack with Q and J" >:: fun _ ->
      assert_equal false
        (blackjack
           [ Blackjack.mk_card "Q" "Spades"; Blackjack.mk_card "J" "Spades" ])
    );
    ( "Blackjack with A and K" >:: fun _ ->
      assert_equal true
        (blackjack
           [ Blackjack.mk_card "A" "Spades"; Blackjack.mk_card "K" "Spades" ])
    );
    ( "Not blackjack with K and Q" >:: fun _ ->
      assert_equal false
        (blackjack
           [ Blackjack.mk_card "K" "Spades"; Blackjack.mk_card "Q" "Spades" ])
    );
    ( "Not blackjack with 10 and Q" >:: fun _ ->
      assert_equal false
        (blackjack
           [ Blackjack.mk_card "10" "Spades"; Blackjack.mk_card "Q" "Spades" ])
    );
    ( "Not blackjack with 7, 7, and 7" >:: fun _ ->
      assert_equal false
        (blackjack
           [
             Blackjack.mk_card "7" "Spades";
             Blackjack.mk_card "7" "Hearts";
             Blackjack.mk_card "7" "Clubs";
           ]) );
    ( "Not blackjack with J and Q" >:: fun _ ->
      assert_equal false
        (blackjack
           [ Blackjack.mk_card "J" "Spades"; Blackjack.mk_card "Q" "Hearts" ])
    );
    ( "Not blackjack with 5 and 6" >:: fun _ ->
      assert_equal false
        (blackjack
           [ Blackjack.mk_card "5" "Spades"; Blackjack.mk_card "6" "Spades" ])
    );
    ( "Not blackjack with J and 10" >:: fun _ ->
      assert_equal false
        (blackjack
           [ Blackjack.mk_card "J" "Spades"; Blackjack.mk_card "10" "Hearts" ])
    );
    ( "Blackjack with A and Q" >:: fun _ ->
      assert_equal true
        (blackjack
           [ Blackjack.mk_card "A" "Spades"; Blackjack.mk_card "Q" "Spades" ])
    );
    ( "Blackjack with A and J" >:: fun _ ->
      assert_equal true
        (blackjack
           [ Blackjack.mk_card "A" "Spades"; Blackjack.mk_card "J" "Spades" ])
    );
    ( "Blackjack with A and Q" >:: fun _ ->
      assert_equal true
        (blackjack
           [ Blackjack.mk_card "A" "Spades"; Blackjack.mk_card "Q" "Spades" ])
    );
    ( "Not blackjack with 9 and 2" >:: fun _ ->
      assert_equal false
        (blackjack
           [ Blackjack.mk_card "9" "Spades"; Blackjack.mk_card "2" "Hearts" ])
    );
    ( "Blackjack with K and A" >:: fun _ ->
      assert_equal true
        (blackjack
           [ Blackjack.mk_card "K" "Spades"; Blackjack.mk_card "A" "Hearts" ])
    );
    ( "Blackjack with Q and A" >:: fun _ ->
      assert_equal true
        (blackjack
           [ Blackjack.mk_card "Q" "Spades"; Blackjack.mk_card "A" "Hearts" ])
    );
    (* - - - - - - - - - - - - cmp tests - - - - - - - - - - - - - *)
    ( "Compare identical cards 2 of Spades" >:: fun _ ->
      assert_equal 0
        (cmp (Blackjack.mk_card "2" "Spades") (Blackjack.mk_card "2" "Spades"))
    );
    ( "Compare 2 of Spades and 2 of Hearts" >:: fun _ ->
      assert_equal 0
        (cmp (Blackjack.mk_card "2" "Spades") (Blackjack.mk_card "2" "Hearts"))
    );
    ( "Compare 2 of Spades and 3 of Spades" >:: fun _ ->
      assert_equal (-1)
        (cmp (Blackjack.mk_card "2" "Spades") (Blackjack.mk_card "3" "Spades"))
    );
    ( "Compare 3 of Spades and 2 of Spades" >:: fun _ ->
      assert_equal 1
        (cmp (Blackjack.mk_card "3" "Spades") (Blackjack.mk_card "2" "Spades"))
    );
    ( "Compare J of Spades and 10 of Spades" >:: fun _ ->
      assert_equal 1
        (cmp (Blackjack.mk_card "J" "Spades") (Blackjack.mk_card "10" "Spades"))
    );
    ( "Compare Q of Spades and K of Spades" >:: fun _ ->
      assert_equal (-1)
        (cmp (Blackjack.mk_card "Q" "Spades") (Blackjack.mk_card "K" "Spades"))
    );
    ( "Compare A of Spades and K of Spades" >:: fun _ ->
      assert_equal 1
        (cmp (Blackjack.mk_card "A" "Spades") (Blackjack.mk_card "K" "Spades"))
    );
    ( "Compare A of Spades and A of Hearts" >:: fun _ ->
      assert_equal 0
        (cmp (Blackjack.mk_card "A" "Spades") (Blackjack.mk_card "A" "Hearts"))
    );
    ( "Compare 5 of Spades and 5 of Diamonds" >:: fun _ ->
      assert_equal 0
        (cmp
           (Blackjack.mk_card "5" "Spades")
           (Blackjack.mk_card "5" "Diamonds")) );
    ( "Compare 7 of Spades and 6 of Spades" >:: fun _ ->
      assert_equal 1
        (cmp (Blackjack.mk_card "7" "Spades") (Blackjack.mk_card "6" "Spades"))
    );
    ( "Compare 4 of Spades and 6 of Spades" >:: fun _ ->
      assert_equal (-1)
        (cmp (Blackjack.mk_card "4" "Spades") (Blackjack.mk_card "6" "Spades"))
    );
    ( "Compare 9 of Spades and 10 of Spades" >:: fun _ ->
      assert_equal (-1)
        (cmp (Blackjack.mk_card "9" "Spades") (Blackjack.mk_card "10" "Spades"))
    );
    ( "Compare 8 of Spades and 9 of Spades" >:: fun _ ->
      assert_equal (-1)
        (cmp (Blackjack.mk_card "8" "Spades") (Blackjack.mk_card "9" "Spades"))
    );
    ( "Compare J of Spades and Q of Spades" >:: fun _ ->
      assert_equal (-1)
        (cmp (Blackjack.mk_card "J" "Spades") (Blackjack.mk_card "Q" "Spades"))
    );
    ( "Compare Q of Spades and J of Spades" >:: fun _ ->
      assert_equal 1
        (cmp (Blackjack.mk_card "Q" "Spades") (Blackjack.mk_card "J" "Spades"))
    );
    ( "Compare K of Spades and J of Spades" >:: fun _ ->
      assert_equal 1
        (cmp (Blackjack.mk_card "K" "Spades") (Blackjack.mk_card "J" "Spades"))
    );
    ( "Compare A of Spades and J of Spades" >:: fun _ ->
      assert_equal 1
        (cmp (Blackjack.mk_card "A" "Spades") (Blackjack.mk_card "J" "Spades"))
    );
    ( "Compare 10 of Spades and A of Spades" >:: fun _ ->
      assert_equal (-1)
        (cmp (Blackjack.mk_card "10" "Spades") (Blackjack.mk_card "A" "Spades"))
    );
    ( "Compare 2 of Diamonds and 3 of Hearts" >:: fun _ ->
      assert_equal (-1)
        (cmp
           (Blackjack.mk_card "2" "Diamonds")
           (Blackjack.mk_card "3" "Hearts")) );
    ( "Compare 4 of Clubs and 5 of Spades" >:: fun _ ->
      assert_equal (-1)
        (cmp (Blackjack.mk_card "4" "Clubs") (Blackjack.mk_card "5" "Spades"))
    );
    (* - - - - - - - - - - - - start game tests - - - - - - - - - - - - - *)
    ( "Start game with 1 deck" >:: fun _ ->
      let deck = start_game 1 in
      assert_equal 52 (List.length deck) );
    ( "Start game with 2 decks" >:: fun _ ->
      let deck = start_game 2 in
      assert_equal 104 (List.length deck) );
    ( "Start game with 3 decks" >:: fun _ ->
      let deck = start_game 3 in
      assert_equal 156 (List.length deck) );
    ( "Start game with 4 decks" >:: fun _ ->
      let deck = start_game 4 in
      assert_equal 208 (List.length deck) );
    ( "Start game with 5 decks" >:: fun _ ->
      let deck = start_game 5 in
      assert_equal 260 (List.length deck) );
    ( "Start game with 6 decks" >:: fun _ ->
      let deck = start_game 6 in
      assert_equal 312 (List.length deck) );
    ( "Start game with 7 decks" >:: fun _ ->
      let deck = start_game 7 in
      assert_equal 364 (List.length deck) );
    ( "Start game with 8 decks" >:: fun _ ->
      let deck = start_game 8 in
      assert_equal 416 (List.length deck) );
    ( "Start game with 9 decks" >:: fun _ ->
      let deck = start_game 9 in
      assert_equal 468 (List.length deck) );
    ( "Start game with 10 decks" >:: fun _ ->
      let deck = start_game 10 in
      assert_equal 520 (List.length deck) );
    ( "Start game with 11 decks" >:: fun _ ->
      let deck = start_game 11 in
      assert_equal 572 (List.length deck) );
    ( "Start game with 12 decks" >:: fun _ ->
      let deck = start_game 12 in
      assert_equal 624 (List.length deck) );
    ( "Start game with 13 decks" >:: fun _ ->
      let deck = start_game 13 in
      assert_equal 676 (List.length deck) );
    ( "Start game with 14 decks" >:: fun _ ->
      let deck = start_game 14 in
      assert_equal 728 (List.length deck) );
    ( "Start game with 15 decks" >:: fun _ ->
      let deck = start_game 15 in
      assert_equal 780 (List.length deck) );
    ( "Start game with 16 decks" >:: fun _ ->
      let deck = start_game 16 in
      assert_equal 832 (List.length deck) );
    ( "Start game with 17 decks" >:: fun _ ->
      let deck = start_game 17 in
      assert_equal 884 (List.length deck) );
    ( "Start game with 18 decks" >:: fun _ ->
      let deck = start_game 18 in
      assert_equal 936 (List.length deck) );
    ( "Start game with 19 decks" >:: fun _ ->
      let deck = start_game 19 in
      assert_equal 988 (List.length deck) );
    ( "Start game with 20 decks" >:: fun _ ->
      let deck = start_game 20 in
      assert_equal 1040 (List.length deck) );
    (* - - - - - - - - - - - - start game tests - - - - - - - - - - - - - *)
    (* Test case: Player has a pair of 8s, dealer has a 6 *)
    ( "Split pair of 8s against dealer 6" >:: fun _ ->
      assert_equal "split"
        (correct_action
           [ Blackjack.mk_card "8" "Spades"; Blackjack.mk_card "8" "Hearts" ]
           [ Blackjack.mk_card "6" "Spades" ]) );
    (* Test case: Player has a pair of 5s, dealer has a 10 *)
    ( "Double down pair of 5s against dealer 10" >:: fun _ ->
      assert_equal "hit"
        (correct_action
           [ Blackjack.mk_card "5" "Spades"; Blackjack.mk_card "5" "Hearts" ]
           [ Blackjack.mk_card "10" "Spades" ]) );
    (* Test case: Player has a pair of 5s, dealer has a 5 *)
    ( "Double down pair of 5s against dealer 5" >:: fun _ ->
      assert_equal "dd"
        (correct_action
           [ Blackjack.mk_card "5" "Spades"; Blackjack.mk_card "5" "Hearts" ]
           [ Blackjack.mk_card "5" "Spades" ]) );
    (* Test case: Player has 11, dealer has 10 *)
    ( "Double down 11 against dealer 10" >:: fun _ ->
      assert_equal "dd"
        (correct_action
           [ Blackjack.mk_card "6" "Spades"; Blackjack.mk_card "5" "Hearts" ]
           [ Blackjack.mk_card "10" "Spades" ]) );
    (* Test case: Player has a soft 18 (A, 7), dealer has 2 *)
    ( "Double down soft 18 against dealer 2" >:: fun _ ->
      assert_equal "dd"
        (correct_action
           [ Blackjack.mk_card "A" "Spades"; Blackjack.mk_card "7" "Hearts" ]
           [ Blackjack.mk_card "2" "Spades" ]) );
    (* Test case: Player has a hard 12, dealer has 4 *)
    ( "Stand hard 12 against dealer 4" >:: fun _ ->
      assert_equal "stand"
        (correct_action
           [ Blackjack.mk_card "8" "Spades"; Blackjack.mk_card "4" "Hearts" ]
           [ Blackjack.mk_card "4" "Spades" ]) );
    (* Test case: Player has a hard 12, dealer has 2 *)
    ( "Hit hard 12 against dealer 2" >:: fun _ ->
      assert_equal "hit"
        (correct_action
           [ Blackjack.mk_card "8" "Spades"; Blackjack.mk_card "4" "Hearts" ]
           [ Blackjack.mk_card "2" "Spades" ]) );
    (* Test case: Player has a soft 19 (A, 8), dealer has 6 *)
    ( "Stand soft 19 against dealer 6" >:: fun _ ->
      assert_equal "dd"
        (correct_action
           [ Blackjack.mk_card "A" "Spades"; Blackjack.mk_card "8" "Hearts" ]
           [ Blackjack.mk_card "6" "Spades" ]) );
    (* Test case: Player has a soft 19 (A, 8), dealer has 9 *)
    ( "Stand soft 19 against dealer 9" >:: fun _ ->
      assert_equal "stand"
        (correct_action
           [ Blackjack.mk_card "A" "Spades"; Blackjack.mk_card "8" "Hearts" ]
           [ Blackjack.mk_card "9" "Spades" ]) );
    (* Test case: Player has a soft 17 (A, 6), dealer has 3 *)
    ( "Double down soft 17 against dealer 3" >:: fun _ ->
      assert_equal "dd"
        (correct_action
           [ Blackjack.mk_card "A" "Spades"; Blackjack.mk_card "6" "Hearts" ]
           [ Blackjack.mk_card "3" "Spades" ]) );
    (* Test case: Player has 10, dealer has 9 *)
    ( "Double down 10 against dealer 9" >:: fun _ ->
      assert_equal "dd"
        (correct_action
           [ Blackjack.mk_card "6" "Spades"; Blackjack.mk_card "4" "Hearts" ]
           [ Blackjack.mk_card "9" "Spades" ]) );
    (* Test case: Player has 10, dealer has A *)
    ( "Hit 10 against dealer Ace" >:: fun _ ->
      assert_equal "hit"
        (correct_action
           [ Blackjack.mk_card "6" "Spades"; Blackjack.mk_card "4" "Hearts" ]
           [ Blackjack.mk_card "A" "Spades" ]) );
    (* Test case: Player has 17, dealer has 7 *)
    ( "Stand 17 against dealer 7" >:: fun _ ->
      assert_equal "stand"
        (correct_action
           [ Blackjack.mk_card "10" "Spades"; Blackjack.mk_card "7" "Hearts" ]
           [ Blackjack.mk_card "7" "Spades" ]) );
    (* Test case: Player has 20, dealer has 10 *)
    ( "Stand 20 against dealer 10" >:: fun _ ->
      assert_equal "stand"
        (correct_action
           [ Blackjack.mk_card "10" "Spades"; Blackjack.mk_card "Q" "Hearts" ]
           [ Blackjack.mk_card "10" "Spades" ]) );
    (* Test case: Player has 18, dealer has 9 *)
    ( "Stand 18 against dealer 9" >:: fun _ ->
      assert_equal "stand"
        (correct_action
           [ Blackjack.mk_card "10" "Spades"; Blackjack.mk_card "8" "Hearts" ]
           [ Blackjack.mk_card "9" "Spades" ]) );
    (* Test case: Player has a pair of 9s, dealer has a 7 *)
    ( "Stand pair of 9s against dealer 7" >:: fun _ ->
      assert_equal "stand"
        (correct_action
           [ Blackjack.mk_card "9" "Spades"; Blackjack.mk_card "9" "Hearts" ]
           [ Blackjack.mk_card "7" "Spades" ]) );
    (* Test case: Player has a pair of 6s, dealer has a 2 *)
    ( "Split pair of 6s against dealer 2" >:: fun _ ->
      assert_equal "split"
        (correct_action
           [ Blackjack.mk_card "6" "Spades"; Blackjack.mk_card "6" "Hearts" ]
           [ Blackjack.mk_card "2" "Spades" ]) );
    (* Test case: Player has a pair of 3s, dealer has a 3 *)
    ( "Split pair of 3s against dealer 3" >:: fun _ ->
      assert_equal "split"
        (correct_action
           [ Blackjack.mk_card "3" "Spades"; Blackjack.mk_card "3" "Hearts" ]
           [ Blackjack.mk_card "3" "Spades" ]) );
    (* Test case: Player has a pair of 2s, dealer has a 8 *)
    ( "Hit pair of 2s against dealer 8" >:: fun _ ->
      assert_equal "hit"
        (correct_action
           [ Blackjack.mk_card "2" "Spades"; Blackjack.mk_card "2" "Hearts" ]
           [ Blackjack.mk_card "8" "Spades" ]) );
  ]

let test_suite = "Run tests" >::: tests
let _ = run_test_tt_main test_suite
