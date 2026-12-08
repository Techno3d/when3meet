open OUnit2
open When3meet
open Tui_testing

let dates =
  [
    "2026-12-06";
    "2026-12-07";
    "2026-12-08";
    "2026-12-09";
    "2026-12-10";
    "2026-12-11";
    "2026-12-12";
  ]

(* Seconds since 1970 for a day of that week (0 is Sunday) and a time. *)
let time day hour minute =
  Int64.of_int (1796515200 + (day * 86400) + (((hour * 60) + minute) * 60))

let run start stop names_free : Calendar_tools.calendar_run =
  { start_time = start; end_time = stop; names_free }

(* What the server sends when chris is busy Monday 10:00 to 11:00 and maya is
   busy Monday 10:30 to 11:30. *)
let runs =
  [
    run (time 0 0 0) (time 1 10 0) [ "maya"; "chris" ];
    run (time 1 10 0) (time 1 10 30) [ "maya" ];
    run (time 1 10 30) (time 1 11 0) [];
    run (time 1 11 0) (time 1 11 30) [ "chris" ];
    run (time 1 11 30) (time 7 0 0) [ "maya"; "chris" ];
  ]

let group : Group_view.t =
  { dates; people = [ "chris"; "maya" ]; runs; cursor = (0, 0) }

let at cursor = { group with cursor }
let assert_names = assert_equal ~printer:(String.concat ", ")

(* Rows: 09:00 is row 0, so 10:00 is row 2. Monday is day 1. *)
let free_tests =
  "who is free"
  >::: [
         ( "a_cell_inside_one_run_takes_its_names" >:: fun _ ->
           assert_names [ "maya"; "chris" ] (Group_view.free_at group (0, 0));
           assert_names [ "maya" ] (Group_view.free_at group (1, 2));
           assert_names [] (Group_view.free_at group (1, 3));
           assert_names [ "chris" ] (Group_view.free_at group (1, 4));
           assert_names [ "maya"; "chris" ] (Group_view.free_at group (1, 5)) );
         ( "free_means_free_for_the_whole_half_hour" >:: fun _ ->
           (* chris is busy 10:15 to 10:45, cutting across two cells. *)
           let runs =
             [
               run (time 0 0 0) (time 1 10 15) [ "maya"; "chris" ];
               run (time 1 10 15) (time 1 10 45) [ "maya" ];
               run (time 1 10 45) (time 7 0 0) [ "maya"; "chris" ];
             ]
           in
           let group = { group with runs } in
           assert_names [ "maya" ] (Group_view.free_at group (1, 2));
           assert_names [ "maya" ] (Group_view.free_at group (1, 3));
           assert_names [ "maya"; "chris" ] (Group_view.free_at group (1, 4)) );
         ( "no_answer_means_nobody_is_free" >:: fun _ ->
           assert_names [] (Group_view.free_at { group with runs = [] } (1, 2))
         );
         ( "someone_busy_all_week_is_still_counted" >:: fun _ ->
           let group = { group with people = [ "chris"; "maya"; "zed" ] } in
           assert_text "Mon 10:00  free: maya  busy: chris, zed"
             (Group_view.detail { group with cursor = (1, 2) });
           assert_contains
             (row_text (Group_view.render ~height:31 group) 1)
             "2/3" );
       ]

let detail_tests =
  "detail line"
  >::: [
         ( "names_who_is_free_and_who_is_busy" >:: fun _ ->
           assert_text "Mon 10:00  free: maya  busy: chris"
             (Group_view.detail (at (1, 2))) );
         ( "says_nobody_when_a_side_is_empty" >:: fun _ ->
           assert_text "Sun 09:00  free: maya, chris  busy: nobody"
             (Group_view.detail (at (0, 0)));
           assert_text "Mon 10:30  free: nobody  busy: chris, maya"
             (Group_view.detail (at (1, 3))) );
       ]

(* Tall enough for the header and all thirty rows. *)
let height = 31
let key k = `Key (key k)
let click x y = `Mouse (`Press `Left, (x, y), [])

let after ?(height = height) ?(top = 0) events =
  List.fold_left (Group_view.handle ~height ~top) group events

let assert_cursor expected (group : Group_view.t) =
  assert_equal
    ~printer:(fun (day, row) -> Printf.sprintf "(%d, %d)" day row)
    expected group.cursor

let cursor_tests =
  let right = key (`Arrow `Right) and left = key (`Arrow `Left) in
  let down = key (`Arrow `Down) and up = key (`Arrow `Up) in
  "cursor"
  >::: [
         ( "arrows_move_one_cell" >:: fun _ ->
           assert_cursor (1, 0) (after [ right ]);
           assert_cursor (0, 1) (after [ down ]);
           assert_cursor (1, 2) (after [ right; down; down; right; left ]) );
         ( "arrows_stop_at_the_edges" >:: fun _ ->
           assert_cursor (0, 0) (after [ left; up ]);
           assert_cursor (6, 0) (after (List.init 20 (fun _ -> right)));
           assert_cursor (0, 29) (after (List.init 50 (fun _ -> down))) );
         ( "a_click_moves_the_cursor_to_that_cell" >:: fun _ ->
           (* Monday's cells start at column 14; 10:00 is two rows below
              09:00. *)
           assert_cursor (1, 2) (after [ click 15 3 ]);
           assert_cursor (1, 2) (after ~top:4 [ click 15 7 ]) );
         ( "a_click_outside_the_cells_is_ignored" >:: fun _ ->
           List.iter
             (fun (x, y) -> assert_cursor (0, 0) (after [ click x y ]))
             [ (15, 0); (3, 3); (13, 3); (60, 3); (15, 31) ] );
         ( "a_click_accounts_for_scrolling" >:: fun _ ->
           (* Ten rows fit; with the cursor on the last row the first row drawn
              is 19:00, which is row 20. *)
           let downs = List.init 50 (fun _ -> down) in
           assert_cursor (2, 20) (after ~height:11 (downs @ [ click 22 1 ])) );
       ]

let draw ?(height = height) group = Group_view.render ~height group

let render_tests =
  "drawing"
  >::: [
         ( "is_exactly_as_tall_as_asked" >:: fun _ ->
           List.iter
             (fun height ->
               assert_int height (Notty.I.height (draw ~height group)))
             [ 0; 1; 11; 31; 40 ] );
         ( "shows_free_out_of_total_in_each_cell" >:: fun _ ->
           let image = draw (at (6, 29)) in
           assert_contains (row_text image 0) "Mon";
           assert_text "09:00  2/2    2/2    2/2"
             (String.sub (row_text image 1) 0 24);
           assert_text "10:00  2/2    1/2    2/2"
             (String.sub (row_text image 3) 0 24);
           assert_text "10:30  2/2    0/2    2/2"
             (String.sub (row_text image 4) 0 24) );
         ( "scrolls_to_keep_the_cursor_visible" >:: fun _ ->
           let image = draw ~height:11 (at (0, 29)) in
           assert_contains (row_text image 0) "Sun";
           assert_contains (row_text image 1) "19:00";
           assert_contains (row_text image 10) "23:30" );
         ( "an_empty_answer_shows_nobody_free" >:: fun _ ->
           assert_contains (row_text (draw { group with runs = [] }) 1) "0/2" );
       ]

let () =
  run_test_tt_main
    ("group_view" >::: [ free_tests; detail_tests; cursor_tests; render_tests ])
