open OUnit2
open When3meet.Block_calendar

let sunday = "2026-12-06"
let monday = "2026-12-07"
let tuesday = "2026-12-08"
let saturday = "2026-12-12"

let dates =
  [
    sunday; monday; tuesday; "2026-12-09"; "2026-12-10"; "2026-12-11"; saturday;
  ]

let at date hour minute = { date; seconds = ((hour * 60) + minute) * 60 }
let monday_class = { starts = at monday 10 0; ends = at monday 11 0 }

let render ?override_busy events =
  render_week ?override_busy ~dates ~start_hour:9 ~end_hour:24 events

(* Column 0 contains the time. Columns 1 through 7 are Sunday through Saturday.
   Each cell has six characters followed by a one-character gap. *)
let cell_text image ~column ~row =
  let width = Notty.I.width image in
  let buffer = Buffer.create width in
  Notty.Render.to_buffer buffer Notty.Cap.dumb (0, row) (width, 1) image;
  let line = Buffer.contents buffer in
  let start = column * 7 in
  String.sub line start 6 |> String.trim

let assert_cell image ~column ~row expected =
  assert_equal
    ~msg:(Printf.sprintf "calendar column %d, row %d" column row)
    ~printer:(Printf.sprintf "%S") expected
    (cell_text image ~column ~row)

(* Row 0 contains the headings. Row 1 starts at 09:00. *)
let row_at hour minute = 1 + ((((hour - 9) * 60) + minute) / 30)

let compare_time_tests =
  "compare_time"
  >::: [
         ( "orders_times_within_one_day" >:: fun _ ->
           assert_bool "09:00 precedes 10:00"
             (compare_time (at monday 9 0) (at monday 10 0) < 0);
           assert_bool "11:00 follows 10:00"
             (compare_time (at monday 11 0) (at monday 10 0) > 0) );
         ( "orders_dates_across_midnight" >:: fun _ ->
           assert_bool "Tuesday midnight follows Monday 23:59"
             (compare_time (at tuesday 0 0) (at monday 23 59) > 0) );
         ( "equal_endpoints" >:: fun _ ->
           assert_equal 0 (compare_time (at monday 10 30) (at monday 10 30)) );
       ]

let overlap_tests =
  "overlaps"
  >::: [
         ( "touching_endpoints_are_free" >:: fun _ ->
           assert_bool "09:30-10:00 ends when class begins"
             (not (overlaps monday_class (at monday 9 30) (at monday 10 0)));
           assert_bool "11:00-11:30 begins when class ends"
             (not (overlaps monday_class (at monday 11 0) (at monday 11 30))) );
         ( "contained_and_containing_intervals_overlap" >:: fun _ ->
           assert_bool "interval inside class"
             (overlaps monday_class (at monday 10 15) (at monday 10 45));
           assert_bool "interval containing class"
             (overlaps monday_class (at monday 9 0) (at monday 12 0)) );
         ( "overnight_event_ends_at_its_stated_time" >:: fun _ ->
           let overnight =
             { starts = at monday 23 30; ends = at tuesday 0 30 }
           in
           assert_bool "first half hour of Tuesday is busy"
             (overlaps overnight (at tuesday 0 0) (at tuesday 0 30));
           assert_bool "next half hour is free"
             (not (overlaps overnight (at tuesday 0 30) (at tuesday 1 0))) );
       ]

let render_tests =
  "render_week"
  >::: [
         ( "requires_seven_dates" >:: fun _ ->
           assert_raises (Invalid_argument "render_week: expected seven dates")
             (fun () ->
               render_week ~dates:(List.tl dates) ~start_hour:9 ~end_hour:24 [])
         );
         ( "rejects_invalid_hours" >:: fun _ ->
           List.iter
             (fun (start_hour, end_hour) ->
               assert_raises
                 (Invalid_argument "render_week: invalid hour range") (fun () ->
                   render_week ~dates ~start_hour ~end_hour []))
             [ (10, 10); (11, 10); (-1, 10); (9, 25) ] );
         ( "sunday_first_with_30_half_hour_rows" >:: fun _ ->
           let image = render [] in
           assert_equal ~printer:string_of_int 31 (Notty.I.height image);
           List.iteri
             (fun column label -> assert_cell image ~column ~row:0 label)
             [ "Time"; "Sun"; "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat" ];
           assert_cell image ~column:0 ~row:1 "09:00";
           assert_cell image ~column:0 ~row:30 "23:30" );
         ( "imported_event_appears_only_in_its_slots" >:: fun _ ->
           let image = render [ monday_class ] in
           assert_cell image ~column:2 ~row:(row_at 9 30) "";
           assert_cell image ~column:2 ~row:(row_at 10 0) "Busy";
           assert_cell image ~column:2 ~row:(row_at 10 30) "Busy";
           assert_cell image ~column:2 ~row:(row_at 11 0) "";
           assert_cell image ~column:1 ~row:(row_at 10 0) "" );
         ( "partial_half_hours_are_busy" >:: fun _ ->
           let event = { starts = at tuesday 14 20; ends = at tuesday 14 40 } in
           let image = render [ event ] in
           assert_cell image ~column:3 ~row:(row_at 14 0) "Busy";
           assert_cell image ~column:3 ~row:(row_at 14 30) "Busy";
           assert_cell image ~column:3 ~row:(row_at 15 0) "" );
         ( "multi_day_event_has_exclusive_end" >:: fun _ ->
           let event = { starts = at sunday 0 0; ends = at tuesday 0 0 } in
           let image = render [ event ] in
           assert_cell image ~column:1 ~row:(row_at 9 0) "Busy";
           assert_cell image ~column:2 ~row:(row_at 23 30) "Busy";
           assert_cell image ~column:3 ~row:(row_at 9 0) "" );
       ]

let override_tests =
  "busy_overrides"
  >::: [
         ( "clear_one_slot_of_an_imported_class" >:: fun _ ->
           let override_busy date seconds =
             if date = monday && seconds = (at monday 10 0).seconds then
               Some false
             else None
           in
           let image = render ~override_busy [ monday_class ] in
           assert_cell image ~column:2 ~row:(row_at 10 0) "";
           assert_cell image ~column:2 ~row:(row_at 10 30) "Busy" );
         ( "mark_an_empty_slot_busy" >:: fun _ ->
           let override_busy date seconds =
             if date = saturday && seconds = (at saturday 23 30).seconds then
               Some true
             else None
           in
           let image = render ~override_busy [] in
           assert_cell image ~column:7 ~row:(row_at 23 30) "Busy";
           assert_cell image ~column:7 ~row:(row_at 23 0) "";
           assert_cell image ~column:6 ~row:(row_at 23 30) "" );
         ( "removing_override_restores_imported_state" >:: fun _ ->
           let override_busy _ _ = None in
           let image = render ~override_busy [ monday_class ] in
           assert_cell image ~column:2 ~row:(row_at 10 0) "Busy";
           assert_cell image ~column:2 ~row:(row_at 11 0) "" );
       ]

let suite =
  "block_calendar"
  >::: [ compare_time_tests; overlap_tests; render_tests; override_tests ]

let () = run_test_tt_main suite
