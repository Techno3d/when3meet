open OUnit2
open When3meet
open Tui_testing

let sunday = "2026-12-06"
let monday = "2026-12-07"

let dates =
  [
    sunday;
    monday;
    "2026-12-08";
    "2026-12-09";
    "2026-12-10";
    "2026-12-11";
    "2026-12-12";
  ]

let at hour minute = ((hour * 60) + minute) * 60

(* One saved event: Monday 10:00 to 11:00. *)
let events =
  Block_calendar.
    [
      {
        starts = { date = monday; seconds = at 10 0 };
        ends = { date = monday; seconds = at 11 0 };
      };
    ]

(* Tall enough for the header and all thirty rows, 09:00 to 23:30. *)
let height = 31

(* Where a cell is drawn: day 0 is Sunday and row 0 is 09:00. *)
let x day = ((day + 1) * 7) + 1
let y row = 1 + row
let mouse kind (day, row) = `Mouse (kind, (x day, y row), [])
let press = mouse (`Press `Left)
let drag = mouse `Drag
let release = mouse `Release
let down = `Key (`Arrow `Down, [])
let up = `Key (`Arrow `Up, [])

let after ?(height = height) ?(top = 0) inputs =
  List.fold_left
    (fun editor event ->
      Week_editor.handle ~dates ~height ~top events editor event)
    Week_editor.start inputs

let edits editor = Week_editor.Slots.bindings editor.Week_editor.edits

let show edits =
  String.concat "; "
    (List.map
       (fun ((date, seconds), busy) ->
         Printf.sprintf "%s %02d:%02d %s" date (seconds / 3600)
           (seconds / 60 mod 60)
           (if busy then "busy" else "free"))
       edits)

let assert_edits expected editor =
  assert_equal ~printer:show expected (edits editor)

let click_tests =
  "clicks"
  >::: [
         ( "a_free_cell_becomes_busy" >:: fun _ ->
           assert_edits [ ((sunday, at 9 0), true) ] (after [ press (0, 0) ]) );
         ( "clicking_it_again_undoes_the_edit" >:: fun _ ->
           assert_edits []
             (after [ press (0, 0); release (0, 0); press (0, 0) ]) );
         ( "a_saved_busy_cell_becomes_free" >:: fun _ ->
           assert_edits [ ((monday, at 10 0), false) ] (after [ press (1, 2) ])
         );
         ( "only_that_half_hour_is_freed" >:: fun _ ->
           assert_edits [ ((monday, at 10 30), false) ] (after [ press (1, 3) ])
         );
         ( "positions_outside_the_cells_are_ignored" >:: fun _ ->
           let at_position position =
             after [ `Mouse (`Press `Left, position, []) ]
           in
           List.iter
             (fun position -> assert_edits [] (at_position position))
             [ (x 0, 0); (3, y 0); (13, y 0); (x 7, y 0); (x 0, y 30) ] );
         ( "top_says_where_the_grid_starts_on_screen" >:: fun _ ->
           let pressed = `Mouse (`Press `Left, (x 0, 4), []) in
           assert_edits [ ((sunday, at 9 0), true) ] (after ~top:3 [ pressed ])
         );
       ]

let drag_tests =
  "drags"
  >::: [
         ( "a_drag_paints_a_rectangle" >:: fun _ ->
           assert_edits
             [
               ((sunday, at 9 0), true);
               ((sunday, at 9 30), true);
               ((monday, at 9 0), true);
               ((monday, at 9 30), true);
               (("2026-12-08", at 9 0), true);
               (("2026-12-08", at 9 30), true);
             ]
             (after [ press (0, 0); drag (2, 1) ]) );
         ( "the_first_cell_decides_busy_or_free" >:: fun _ ->
           (* Starting on the saved event frees both of its half-hours. *)
           assert_edits
             [ ((monday, at 10 0), false); ((monday, at 10 30), false) ]
             (after [ press (1, 2); drag (1, 3) ]) );
         ( "painting_busy_over_a_saved_event_adds_no_edit_there" >:: fun _ ->
           assert_edits
             [ ((monday, at 9 30), true) ]
             (after [ press (1, 1); drag (1, 2) ]) );
         ( "shrinking_a_drag_restores_the_cells_it_left" >:: fun _ ->
           assert_edits
             [ ((sunday, at 9 0), true) ]
             (after [ press (0, 0); drag (2, 4); drag (0, 0) ]) );
         ( "release_ends_the_drag" >:: fun _ ->
           assert_edits
             [ ((sunday, at 9 0), true) ]
             (after [ press (0, 0); release (0, 0); drag (2, 4) ]) );
         ( "earlier_edits_survive_a_later_drag" >:: fun _ ->
           assert_edits
             [ ((sunday, at 9 0), true); ((monday, at 9 0), true) ]
             (after [ press (0, 0); release (0, 0); press (1, 0); drag (1, 0) ])
         );
       ]

let scroll_tests =
  "scrolling"
  >::: [
         ( "down_moves_later_rows_under_the_mouse" >:: fun _ ->
           (* Only ten rows fit, so there is something to scroll to. *)
           assert_edits
             [ ((sunday, at 10 30), true) ]
             (after ~height:11 [ down; down; down; press (0, 0) ]) );
         ( "up_stops_at_the_top" >:: fun _ ->
           assert_edits
             [ ((sunday, at 9 0), true) ]
             (after [ up; up; press (0, 0) ]) );
         ( "down_stops_when_the_last_row_is_visible" >:: fun _ ->
           (* Ten rows fit, so the last visible row is 23:30 however far
              down. *)
           let inputs = List.init 50 (fun _ -> down) @ [ press (0, 9) ] in
           assert_edits [ ((sunday, at 23 30), true) ] (after ~height:11 inputs)
         );
         ( "nothing_scrolls_when_everything_fits" >:: fun _ ->
           assert_edits
             [ ((sunday, at 9 0), true) ]
             (after [ down; down; press (0, 0) ]) );
       ]

let draw ?(height = height) inputs =
  Week_editor.render ~dates ~height events (after ~height inputs)

let render_tests =
  "drawing"
  >::: [
         ( "is_exactly_as_tall_as_asked" >:: fun _ ->
           List.iter
             (fun height ->
               assert_int height (Notty.I.height (draw ~height [])))
             [ 0; 1; 11; 31; 40 ] );
         ( "starts_with_the_header_then_nine_oclock" >:: fun _ ->
           let image = draw [] in
           assert_contains (row_text image 0) "Sun";
           assert_contains (row_text image 1) "09:00" );
         ( "shows_saved_events_and_edits" >:: fun _ ->
           let image = draw [ press (0, 0) ] in
           assert_contains (row_text image (y 0)) "Busy";
           assert_contains (row_text image (y 2)) "Busy";
           assert_bool "11:00 is free"
             (not (contains (row_text image (y 4)) "Busy")) );
         ( "a_freed_cell_is_blank" >:: fun _ ->
           assert_bool "10:00 is free"
             (not (contains (row_text (draw [ press (1, 2) ]) (y 2)) "Busy")) );
         ( "scrolling_changes_the_first_row" >:: fun _ ->
           let image = draw ~height:11 [ down; down ] in
           assert_contains (row_text image 0) "Sun";
           assert_contains (row_text image 1) "10:00" );
       ]

let shift_tests =
  let assert_dates = assert_equal ~printer:(String.concat " ") in
  "changing week"
  >::: [
         ( "forward_and_back" >:: fun _ ->
           assert_dates
             [ "2026-12-13"; "2026-12-14" ]
             (Week_editor.shift ~weeks:1 [ sunday; monday ]);
           assert_dates [ "2026-11-29" ]
             (Week_editor.shift ~weeks:(-1) [ sunday ]);
           assert_dates dates (Week_editor.shift ~weeks:0 dates) );
         ( "across_a_year_and_a_leap_day" >:: fun _ ->
           assert_dates [ "2027-01-03" ]
             (Week_editor.shift ~weeks:1 [ "2026-12-27" ]);
           assert_dates [ "2028-03-05" ]
             (Week_editor.shift ~weeks:1 [ "2028-02-27" ]) );
         ( "there_and_back_is_the_same_week" >:: fun _ ->
           assert_dates dates
             (Week_editor.shift ~weeks:(-5) (Week_editor.shift ~weeks:5 dates))
         );
       ]

let () =
  run_test_tt_main
    ("week_editor"
    >::: [ click_tests; drag_tests; scroll_tests; render_tests; shift_tests ])
