open OUnit2
open When3meet
open Tui_testing

let height = 24
let press k = `Key (key k)
let enter = press `Enter
let down = press (`Arrow `Down)
let escape = press `Escape
let click y = `Mouse (`Press `Left, (5, y), [])
let write text = List.map (fun k -> `Key k) (typing text)

(* Feed events in order, ignoring what each one asks the caller to do. *)
let after events model =
  List.fold_left
    (fun model event -> fst (Tui_app.handle ~height model event))
    model events

let action_of events model =
  snd (Tui_app.handle ~height (after events model) enter)

let show : Tui_app.action -> string = function
  | Continue -> "Continue"
  | Quit -> "Quit"
  | Authenticate name -> Printf.sprintf "Authenticate %S" name
  | Create_session (name, password) ->
      Printf.sprintf "Create_session %S %S" name
        (Option.value password ~default:"<none>")
  | Join_session (name, password) ->
      Printf.sprintf "Join_session %S %S" name
        (Option.value password ~default:"<none>")
  | Import_calendar path -> Printf.sprintf "Import_calendar %S" path
  | Open_calendar -> "Open_calendar"
  | Fetch_group date -> "Fetch_group " ^ Option.value date ~default:"<today>"
  | Save_edits edits ->
      Week_editor.Slots.bindings edits
      |> List.map (fun ((date, seconds), busy) ->
          Printf.sprintf "%s@%d=%b" date seconds busy)
      |> String.concat " " |> ( ^ ) "Save_edits "

let assert_action = assert_equal ~printer:show

(* Repeating events are filled in for these three years. *)
let start = Tui_app.start ~expanded:("2025-01-01", "2028-01-01")
let screen model = screen_text (Tui_app.draw ~width:80 ~height model)
let assert_shows model part = assert_contains (screen model) part
let status model = (Tui_app.frame model).status
let hints model = List.map snd (Tui_app.frame model).hints

let on_menu model =
  match model.Tui_app.screen with
  | Menu _ -> true
  | Form _ | Calendar _ | Group _ -> false

(* The screens a user passes through. *)
let signed_in = Tui_app.signed_in start ~name:"chris" Success
let in_session = Tui_app.entered signed_in ~name:"cs3110" Success

(* Menu rows, in the order they are drawn. *)
let row label =
  let rec find i = function
    | [] -> assert_failure ("no menu row " ^ label)
    | (l, _) :: _ when l = label -> i
    | _ :: rest -> find (i + 1) rest
  in
  find 0 Tui_app.choices

let open_row label model =
  after (List.init (row label) (fun _ -> down) @ [ enter ]) model

let create = open_row "Create a session" signed_in
let join = open_row "Join a session" signed_in
let import = open_row "Import my calendar" in_session

let sign_in_tests =
  "sign in"
  >::: [
         ( "starts_signed_out_on_the_sign_in_form" >:: fun _ ->
           assert_text "not signed in" (status start);
           assert_shows start "Username";
           assert_equal [ "Sign in"; "Quit" ] (hints start) );
         ( "enter_sends_the_trimmed_name" >:: fun _ ->
           assert_action (Authenticate "chris")
             (action_of (write "  chris ") start) );
         ( "a_blank_name_is_refused_without_asking_the_server" >:: fun _ ->
           List.iter
             (fun text ->
               let model, action =
                 Tui_app.handle ~height (after (write text) start) enter
               in
               assert_action Continue action;
               assert_text "Fill in the username." model.message)
             [ ""; "   " ] );
         ( "q_is_typed_not_quit" >:: fun _ ->
           assert_shows (after (write "q") start) "q";
           assert_action (Authenticate "q") (action_of (write "q") start) );
         ( "escape_quits" >:: fun _ ->
           assert_action Quit (snd (Tui_app.handle ~height start escape)) );
         ( "success_opens_the_menu" >:: fun _ ->
           assert_bool "menu" (on_menu signed_in);
           assert_text "chris" (status signed_in);
           assert_text "Welcome, chris." signed_in.message;
           List.iter
             (fun (label, _) -> assert_shows signed_in label)
             Tui_app.choices );
         ( "a_refusal_keeps_the_form_and_what_was_typed" >:: fun _ ->
           let typed = after (write "chris") start in
           let model =
             Tui_app.signed_in typed ~name:"chris"
               (Malformed_message "Enter a nonblank name")
           in
           assert_text "Enter a nonblank name" model.message;
           assert_text "not signed in" (status model);
           assert_shows model "chris" );
       ]

let menu_tests =
  "menu"
  >::: [
         ( "actions_that_need_a_session_say_so" >:: fun _ ->
           List.iter
             (fun label ->
               let model = open_row label signed_in in
               assert_bool "still on the menu" (on_menu model);
               assert_text "Create or join a session first." model.message)
             [
               "Import my calendar";
               "Edit my busy times";
               "Show group availability";
             ] );
         ( "the_last_row_quits" >:: fun _ ->
           assert_action Quit (action_of [ press `End ] signed_in);
           assert_action Quit
             (action_of (List.init 20 (fun _ -> down)) signed_in) );
         ( "q_and_escape_quit" >:: fun _ ->
           assert_action Quit
             (snd (Tui_app.handle ~height signed_in (press (`ASCII 'q'))));
           assert_action Quit (snd (Tui_app.handle ~height signed_in escape)) );
         ( "clicking_a_row_chooses_it" >:: fun _ ->
           (* Screen row 0 is the title bar; the first menu row is on row 4. *)
           assert_shows (after [ click 4 ] signed_in) "Create a session. Leave";
           assert_shows (after [ click 5 ] signed_in) "Join a session.";
           assert_action Quit (snd (Tui_app.handle ~height signed_in (click 9)))
         );
         ( "clicking_elsewhere_does_nothing" >:: fun _ ->
           List.iter
             (fun y ->
               assert_bool "unchanged" (after [ click y ] signed_in = signed_in))
             [ 0; 1; 3; 10; 23 ] );
       ]

let session_tests =
  "create and join"
  >::: [
         ( "the_forms_ask_for_a_name_and_password" >:: fun _ ->
           List.iter
             (fun model ->
               assert_shows model "Session name";
               assert_shows model "Password")
             [ create; join ];
           assert_equal [ "Next"; "Create"; "Back" ] (hints create);
           assert_equal [ "Next"; "Join"; "Back" ] (hints join) );
         ( "tab_moves_to_the_password_which_is_hidden" >:: fun _ ->
           let model =
             after (write "cs3110" @ [ press `Tab ] @ write "secret") create
           in
           assert_shows model "cs3110";
           assert_shows model "******";
           assert_bool "password hidden"
             (not (contains (screen model) "secret")) );
         ( "enter_sends_the_name_and_password" >:: fun _ ->
           let filled = write " cs3110 " @ [ press `Tab ] @ write "secret" in
           assert_action
             (Create_session ("cs3110", Some "secret"))
             (action_of filled create);
           assert_action
             (Join_session ("cs3110", Some "secret"))
             (action_of filled join) );
         ( "a_blank_password_means_none" >:: fun _ ->
           assert_action
             (Create_session ("cs3110", None))
             (action_of (write "cs3110") create);
           assert_action
             (Join_session ("cs3110", None))
             (action_of (write "cs3110" @ [ press `Tab ] @ write "  ") join) );
         ( "a_blank_name_is_refused" >:: fun _ ->
           let model, action = Tui_app.handle ~height create enter in
           assert_action Continue action;
           assert_text "Fill in the session name." model.message );
         ( "tab_wraps_and_the_arrows_move_between_boxes" >:: fun _ ->
           let typed keys = after (keys @ write "x") create in
           assert_action
             (Create_session ("x", None))
             (action_of [] (typed [ press `Tab; press `Tab ]));
           assert_action
             (Create_session ("x", None))
             (action_of [] (typed [ down; press (`Arrow `Up) ])) );
         ( "clicking_a_box_focuses_it" >:: fun _ ->
           (* The boxes are on screen rows 4 and 6. *)
           let model =
             after ((click 6 :: write "pw") @ (click 4 :: write "room")) create
           in
           assert_action
             (Create_session ("room", Some "pw"))
             (action_of [] model) );
         ( "escape_returns_to_the_menu" >:: fun _ ->
           let model, action =
             Tui_app.handle ~height (after (write "abc") create) escape
           in
           assert_action Continue action;
           assert_bool "menu" (on_menu model) );
         ( "success_returns_to_the_menu_in_the_session" >:: fun _ ->
           assert_bool "menu" (on_menu in_session);
           assert_text "chris in cs3110" (status in_session);
           assert_text "You are in cs3110." in_session.message );
         ( "each_refusal_is_explained_and_the_form_is_kept" >:: fun _ ->
           let typed = after (write "cs3110") join in
           List.iter
             (fun (reply, expected) ->
               let model = Tui_app.entered typed ~name:"cs3110" reply in
               assert_text expected model.message;
               assert_text "chris" (status model);
               assert_shows model "cs3110")
             [
               ( Server_requests.Password_incorrect,
                 "Incorrect session password." );
               (Nonexistent_session, "That session does not exist.");
               ( Session_already_exists,
                 "A session with that name already exists." );
               (Malformed_message "bad request", "bad request");
             ] );
       ]

let import_tests =
  "import"
  >::: [
         ( "enter_sends_the_path_as_typed" >:: fun _ ->
           assert_shows import "File path";
           assert_action (Import_calendar "~/week.ics")
             (action_of (write "~/week.ics") import) );
         ( "success_returns_to_the_menu_with_a_count" >:: fun _ ->
           let model = Tui_app.saved import 4 in
           assert_bool "menu" (on_menu model);
           assert_text "Schedule saved (4 events)." model.message;
           assert_text "chris in cs3110" (status model) );
         ( "a_failure_keeps_the_path" >:: fun _ ->
           let typed = after (write "nope.ics") import in
           let model =
             Tui_app.failed typed "nope.ics: No such file or directory"
           in
           assert_text "nope.ics: No such file or directory" model.message;
           assert_action (Import_calendar "nope.ics") (action_of [] model) );
       ]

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

(* One saved event: Monday 10:00 to 11:00. *)
let monday_class =
  Block_calendar.
    {
      starts = { date = "2026-12-07"; seconds = 10 * 3600 };
      ends = { date = "2026-12-07"; seconds = 11 * 3600 };
    }

let calendar = Tui_app.editing in_session ~dates [ monday_class ]
let slots list = Week_editor.Slots.of_seq (List.to_seq list)
let right = press (`Arrow `Right)
let left = press (`Arrow `Left)

(* The grid's header is on screen row 3, so 09:00 is row 4 and 10:00 is row 6.
   Sunday's cells start at column 7 and Monday's at column 14. *)
let click_cell x y =
  [ `Mouse (`Press `Left, (x, y), []); `Mouse (`Release, (x, y), []) ]

let calendar_tests =
  "calendar"
  >::: [
         ( "choosing_edit_asks_for_the_saved_schedule" >:: fun _ ->
           let downs = List.init (row "Edit my busy times") (fun _ -> down) in
           assert_action Open_calendar (action_of downs in_session) );
         ( "shows_the_week_and_the_saved_busy_times" >:: fun _ ->
           assert_shows calendar "Week of 2026-12-06 (UTC)";
           assert_shows calendar "Mon";
           assert_shows calendar "Busy";
           assert_equal
             [ "Busy/free"; "Scroll"; "Week"; "Save"; "Cancel" ]
             (hints calendar) );
         ( "enter_saves_the_cells_that_were_clicked" >:: fun _ ->
           assert_action
             (Save_edits (slots [ (("2026-12-06", 9 * 3600), true) ]))
             (action_of (click_cell 8 4) calendar);
           assert_action
             (Save_edits (slots [ (("2026-12-07", 10 * 3600), false) ]))
             (action_of (click_cell 15 6) calendar) );
         ( "enter_with_no_changes_saves_no_edits" >:: fun _ ->
           assert_action (Save_edits (slots [])) (action_of [] calendar) );
         ( "left_and_right_change_the_week" >:: fun _ ->
           assert_shows (after [ right ] calendar) "Week of 2026-12-13";
           assert_shows (after [ left ] calendar) "Week of 2026-11-29";
           assert_shows (after [ right; left ] calendar) "Week of 2026-12-06" );
         ( "edits_are_kept_while_browsing_other_weeks" >:: fun _ ->
           assert_action
             (Save_edits (slots [ (("2026-12-06", 9 * 3600), true) ]))
             (action_of (click_cell 8 4 @ [ right; left ]) calendar) );
         ( "escape_returns_to_the_menu_without_saving" >:: fun _ ->
           let model, action =
             Tui_app.handle ~height (after (click_cell 8 4) calendar) escape
           in
           assert_action Continue action;
           assert_bool "menu" (on_menu model) );
         ( "q_does_not_quit_here" >:: fun _ ->
           assert_action Continue
             (snd (Tui_app.handle ~height calendar (press (`ASCII 'q')))) );
         ( "saving_returns_to_the_menu_with_a_count" >:: fun _ ->
           let model = Tui_app.saved calendar 5 in
           assert_bool "menu" (on_menu model);
           assert_text "Schedule saved (5 events)." model.message );
       ]

(* The server's answer when chris is busy Monday 10:00 to 11:00. *)
let runs : Calendar_tools.calendar_rle =
  let monday_ten = 1796637600L in
  [
    {
      start_time = 1796515200L;
      end_time = monday_ten;
      names_free = [ "maya"; "chris" ];
    };
    {
      start_time = monday_ten;
      end_time = Int64.add monday_ten 3600L;
      names_free = [ "maya" ];
    };
    {
      start_time = Int64.add monday_ten 3600L;
      end_time = 1797120000L;
      names_free = [ "maya"; "chris" ];
    };
  ]

let people = [ "chris"; "maya" ]
let group = Tui_app.grouped in_session ~dates ~people runs

let group_tests =
  "group availability"
  >::: [
         ( "choosing_it_asks_about_this_week" >:: fun _ ->
           let downs =
             List.init (row "Show group availability") (fun _ -> down)
           in
           assert_action (Fetch_group None) (action_of downs in_session) );
         ( "shows_the_week_the_counts_and_the_cursor_cell" >:: fun _ ->
           assert_shows group "Week of 2026-12-06 (UTC)";
           assert_shows group "Sun 09:00  free: maya, chris  busy: nobody";
           assert_shows group "2/2";
           assert_shows group "1/2";
           assert_equal [ "Move"; "Week"; "Refresh"; "Back" ] (hints group) );
         ( "moving_the_cursor_changes_the_detail_line" >:: fun _ ->
           assert_shows
             (after [ right; down; down ] group)
             "Mon 10:00  free: maya  busy: chris" );
         ( "clicking_a_cell_moves_the_cursor" >:: fun _ ->
           (* The grid's header is on screen row 4, so 10:00 is row 7. *)
           assert_shows
             (after [ `Mouse (`Press `Left, (15, 7), []) ] group)
             "Mon 10:00  free: maya  busy: chris" );
         ( "r_n_and_p_ask_the_server_again" >:: fun _ ->
           let asks k = snd (Tui_app.handle ~height group (press (`ASCII k))) in
           assert_action (Fetch_group (Some "2026-12-06")) (asks 'r');
           assert_action (Fetch_group (Some "2026-12-13")) (asks 'n');
           assert_action (Fetch_group (Some "2026-11-29")) (asks 'p') );
         ( "a_new_answer_keeps_the_cursor" >:: fun _ ->
           let moved = after [ right; down; down ] group in
           assert_shows (Tui_app.grouped moved ~dates ~people runs) "Mon 10:00"
         );
         ( "escape_returns_to_the_menu_and_q_does_not_quit" >:: fun _ ->
           let model, action = Tui_app.handle ~height group escape in
           assert_action Continue action;
           assert_bool "menu" (on_menu model);
           assert_action Continue
             (snd (Tui_app.handle ~height group (press (`ASCII 'q')))) );
       ]

let anywhere_tests =
  let screens =
    [ start; signed_in; in_session; create; join; import; calendar; group ]
  in
  "anywhere"
  >::: [
         ( "ctrl_c_quits" >:: fun _ ->
           List.iter
             (fun model ->
               assert_action Quit
                 (snd
                    (Tui_app.handle ~height model
                       (`Key (`ASCII 'C', [ `Ctrl ])))))
             screens );
         ( "a_resize_changes_nothing" >:: fun _ ->
           List.iter
             (fun model ->
               let same, action =
                 Tui_app.handle ~height model (`Resize (10, 5))
               in
               assert_action Continue action;
               assert_bool "unchanged" (same = model))
             screens );
         ( "draws_at_any_size" >:: fun _ ->
           List.iter
             (fun model ->
               List.iter
                 (fun (width, height) ->
                   let image = Tui_app.draw ~width ~height model in
                   assert_int width (Notty.I.width image);
                   assert_int height (Notty.I.height image))
                 [ (0, 0); (4, 2); (55, 30); (56, 12); (80, 24); (200, 60) ])
             screens );
         ( "a_window_too_small_for_the_grid_says_so" >:: fun _ ->
           List.iter
             (fun (width, height) ->
               let text = screen_text (Tui_app.draw ~width ~height calendar) in
               assert_contains text "Make the window larger.";
               assert_bool "nothing else" (not (contains text "Week of")))
             [ (55, 30); (80, 11) ];
           assert_contains
             (screen_text (Tui_app.draw ~width:56 ~height:12 calendar))
             "Week of" );
         ( "weeks_outside_the_filled_in_range_carry_a_note" >:: fun _ ->
           let note = "Repeating events are not shown this far from today." in
           let shows model = contains (screen model) note in
           assert_bool "this week has no note"
             (not (shows calendar || shows group));
           let far = Week_editor.shift ~weeks:60 dates in
           assert_bool "edit screen"
             (shows (Tui_app.editing in_session ~dates:far []));
           assert_bool "group screen"
             (shows (Tui_app.grouped in_session ~dates:far ~people runs));
           let past = Week_editor.shift ~weeks:(-110) dates in
           assert_bool "before the range"
             (shows (Tui_app.editing in_session ~dates:past [])) );
       ]

let () =
  run_test_tt_main
    ("tui_app"
    >::: [
           sign_in_tests;
           menu_tests;
           session_tests;
           import_tests;
           calendar_tests;
           group_tests;
           anywhere_tests;
         ])
