open OUnit2
open When3meet

(* The text of one row, as a terminal without colours would show it. *)
let row_text image row =
  let width = Notty.I.width image in
  let buffer = Buffer.create width in
  Notty.Render.to_buffer buffer Notty.Cap.dumb (0, row) (width, 1) image;
  Buffer.contents buffer

let assert_text = assert_equal ~printer:(Printf.sprintf "%S")
let assert_int = assert_equal ~printer:string_of_int

(* Key presses, written the way the terminal reports them. *)
let key k : Notty.Unescape.key = (k, [])
let ctrl c : Notty.Unescape.key = (`ASCII c, [ `Ctrl ])
let left = key (`Arrow `Left)
let right = key (`Arrow `Right)
let up = key (`Arrow `Up)
let down = key (`Arrow `Down)
let press keys box = List.fold_left Tui_input.handle box keys

let type_text text box =
  press
    (List.map (fun c -> key (`ASCII c)) (List.of_seq (String.to_seq text)))
    box

let abc = type_text "abc" Tui_input.empty

let input_editing_tests =
  "input editing"
  >::: [
         ( "starts_empty" >:: fun _ ->
           assert_text "" (Tui_input.text Tui_input.empty);
           assert_int 0 (Tui_input.cursor Tui_input.empty) );
         ( "typing_appends_and_moves_the_cursor" >:: fun _ ->
           assert_text "abc" (Tui_input.text abc);
           assert_int 3 (Tui_input.cursor abc);
           assert_int 3 (Tui_input.length abc) );
         ( "length_does_not_depend_on_the_cursor" >:: fun _ ->
           assert_int 3 (Tui_input.length (press [ key `Home ] abc));
           assert_int 0 (Tui_input.length Tui_input.empty) );
         ( "backspace_removes_the_character_before_the_cursor" >:: fun _ ->
           assert_text "ab" (Tui_input.text (press [ key `Backspace ] abc));
           assert_text "ac"
             (Tui_input.text (press [ left; key `Backspace ] abc)) );
         ( "backspace_at_the_start_does_nothing" >:: fun _ ->
           assert_text "abc"
             (Tui_input.text (press [ key `Home; key `Backspace ] abc));
           assert_text ""
             (Tui_input.text (press [ key `Backspace ] Tui_input.empty)) );
         ( "delete_removes_the_character_at_the_cursor" >:: fun _ ->
           assert_text "bc"
             (Tui_input.text (press [ key `Home; key `Delete ] abc));
           assert_text "abc" (Tui_input.text (press [ key `Delete ] abc)) );
         ( "typing_inserts_at_the_cursor" >:: fun _ ->
           assert_text "abXc"
             (Tui_input.text (press [ left; key (`ASCII 'X') ] abc)) );
         ( "arrows_stop_at_both_ends" >:: fun _ ->
           assert_int 0
             (Tui_input.cursor (press [ left; left; left; left; left ] abc));
           assert_int 3 (Tui_input.cursor (press [ right; right ] abc)) );
         ( "home_and_end_jump" >:: fun _ ->
           assert_int 0 (Tui_input.cursor (press [ key `Home ] abc));
           assert_int 3 (Tui_input.cursor (press [ key `Home; key `End ] abc));
           assert_text "abc" (Tui_input.text (press [ key `Home ] abc)) );
         ( "other_keys_change_nothing" >:: fun _ ->
           let after =
             press
               [
                 key `Enter; key `Tab; key `Escape; up; down; ctrl 'C'; ctrl 'A';
               ]
               abc
           in
           assert_text "abc" (Tui_input.text after);
           assert_int 3 (Tui_input.cursor after) );
         ( "control_characters_are_not_typed" >:: fun _ ->
           assert_text "abc"
             (Tui_input.text
                (press [ key (`ASCII '\x01'); key (`ASCII '\x7f') ] abc)) );
         ( "accented_letters_count_as_one_character" >:: fun _ ->
           let e_acute = key (`Uchar (Uchar.of_int 0xe9)) in
           let box = press [ e_acute ] abc in
           assert_text "abcé" (Tui_input.text box);
           assert_int 4 (Tui_input.cursor box);
           assert_text "abc" (Tui_input.text (press [ key `Backspace ] box)) );
         ( "of_string_puts_the_cursor_at_the_end" >:: fun _ ->
           let box = Tui_input.of_string "café" in
           assert_text "café" (Tui_input.text box);
           assert_int 4 (Tui_input.cursor box) );
         ( "of_string_replaces_text_that_cannot_be_drawn" >:: fun _ ->
           assert_text "a b?" (Tui_input.text (Tui_input.of_string "a\nb\xff"))
         );
       ]

let draw ?mask ?(focused = true) ~width box =
  Tui_input.render ?mask ~focused ~width box

let input_drawing_tests =
  "input drawing"
  >::: [
         ( "is_one_row_of_the_requested_width" >:: fun _ ->
           List.iter
             (fun box ->
               let image = draw ~width:10 box in
               assert_int 10 (Notty.I.width image);
               assert_int 1 (Notty.I.height image))
             [ Tui_input.empty; abc; type_text "a much longer line" abc ] );
         ( "shows_the_text" >:: fun _ ->
           assert_text "abc       " (row_text (draw ~width:10 abc) 0) );
         ( "mask_hides_every_character" >:: fun _ ->
           assert_text "***       " (row_text (draw ~mask:true ~width:10 abc) 0)
         );
         ( "long_text_scrolls_to_keep_the_cursor_visible" >:: fun _ ->
           let box = type_text "abcdefgh" Tui_input.empty in
           (* Four characters and the cursor cell after them. *)
           assert_text "efgh " (row_text (draw ~width:5 box) 0) );
         ( "moving_home_scrolls_back" >:: fun _ ->
           let box =
             press [ key `Home ] (type_text "abcdefgh" Tui_input.empty)
           in
           assert_text "abcde" (row_text (draw ~width:5 box) 0) );
         ( "zero_width_draws_nothing" >:: fun _ ->
           assert_int 0 (Notty.I.width (draw ~width:0 abc)) );
         ( "unfocused_draws_the_same_text" >:: fun _ ->
           assert_text "abc       "
             (row_text (draw ~focused:false ~width:10 abc) 0) );
       ]

let rows = [ "Create"; "Join"; "Quit" ]
let count = List.length rows
let moves keys list = List.fold_left (Tui_list.handle ~count) list keys

let list_tests =
  "list"
  >::: [
         ( "starts_on_the_first_row" >:: fun _ ->
           assert_int 0 (Tui_list.selected Tui_list.first) );
         ( "down_and_up_move_one_row" >:: fun _ ->
           assert_int 1 (Tui_list.selected (moves [ down ] Tui_list.first));
           assert_int 0 (Tui_list.selected (moves [ down; up ] Tui_list.first))
         );
         ( "movement_stops_at_both_ends" >:: fun _ ->
           assert_int 0 (Tui_list.selected (moves [ up; up ] Tui_list.first));
           assert_int 2
             (Tui_list.selected
                (moves [ down; down; down; down ] Tui_list.first)) );
         ( "home_and_end_jump" >:: fun _ ->
           assert_int 2 (Tui_list.selected (moves [ key `End ] Tui_list.first));
           assert_int 0
             (Tui_list.selected (moves [ key `End; key `Home ] Tui_list.first))
         );
         ( "other_keys_change_nothing" >:: fun _ ->
           assert_int 1
             (Tui_list.selected
                (moves
                   [ down; key `Enter; key (`ASCII 'x'); left ]
                   Tui_list.first)) );
         ( "an_empty_list_never_moves" >:: fun _ ->
           let list = Tui_list.handle ~count:0 Tui_list.first down in
           assert_int 0 (Tui_list.selected list) );
         ( "a_shrunken_list_pulls_the_selection_back" >:: fun _ ->
           let last = moves [ key `End ] Tui_list.first in
           assert_int 1
             (Tui_list.selected (Tui_list.handle ~count:2 last (key `Enter))) );
         ( "marks_only_the_selected_row" >:: fun _ ->
           let image =
             Tui_list.render ~focused:true ~width:10 ~height:5 rows
               (moves [ down ] Tui_list.first)
           in
           assert_int 3 (Notty.I.height image);
           assert_text "  Create  " (row_text image 0);
           assert_text "> Join    " (row_text image 1);
           assert_text "  Quit    " (row_text image 2) );
         ( "scrolls_to_keep_the_selection_visible" >:: fun _ ->
           let image =
             Tui_list.render ~focused:true ~width:10 ~height:2 rows
               (moves [ key `End ] Tui_list.first)
           in
           assert_int 2 (Notty.I.height image);
           assert_text "  Join    " (row_text image 0);
           assert_text "> Quit    " (row_text image 1) );
         ( "long_rows_are_cropped" >:: fun _ ->
           let image =
             Tui_list.render ~focused:true ~width:6 ~height:5
               [ "A very long row" ] Tui_list.first
           in
           assert_int 6 (Notty.I.width image);
           assert_text "> A ve" (row_text image 0) );
         ( "click_selects_the_row_under_the_mouse" >:: fun _ ->
           match Tui_list.click ~count ~height:5 Tui_list.first 2 with
           | Some list -> assert_int 2 (Tui_list.selected list)
           | None -> assert_failure "expected a row at 2" );
         ( "click_accounts_for_scrolling" >:: fun _ ->
           let last = moves [ key `End ] Tui_list.first in
           match Tui_list.click ~count ~height:2 last 0 with
           | Some list -> assert_int 1 (Tui_list.selected list)
           | None -> assert_failure "expected a row at 0" );
         ( "click_outside_the_rows_is_ignored" >:: fun _ ->
           let miss row = Tui_list.click ~count ~height:5 Tui_list.first row in
           assert_bool "below the rows" (miss 3 = None);
           assert_bool "above the rows" (miss (-1) = None);
           assert_bool "past the visible height"
             (Tui_list.click ~count ~height:1 Tui_list.first 1 = None) );
       ]

let () =
  run_test_tt_main
    ("tui_widgets" >::: [ input_editing_tests; input_drawing_tests; list_tests ])
