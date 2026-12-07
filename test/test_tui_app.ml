open OUnit2
open When3meet

let height = 24
let assert_text = assert_equal ~printer:(Printf.sprintf "%S")
let key k = `Key (k, [])
let enter = key `Enter
let down = key (`Arrow `Down)
let click y = `Mouse (`Press `Left, (5, y), [])

(* Feed events in order, ignoring what each one asks the caller to do. *)
let after events model =
  List.fold_left
    (fun model event -> fst (Tui_app.handle ~height model event))
    model events

let typing text =
  List.map (fun c -> key (`ASCII c)) (List.of_seq (String.to_seq text))

let action_name : Tui_app.action -> string = function
  | Continue -> "Continue"
  | Quit -> "Quit"
  | Authenticate name -> Printf.sprintf "Authenticate %S" name

let assert_action expected actual =
  assert_equal ~printer:action_name expected actual

let status model = (Tui_app.frame model).status

let on_login model =
  match model.Tui_app.screen with
  | Login _ -> true
  | _ -> false

let on_menu model =
  match model.Tui_app.screen with
  | Menu _ -> true
  | _ -> false

let typed_name model =
  match model.Tui_app.screen with
  | Login box -> Tui_input.text box
  | Menu _ -> assert_failure "expected the login screen"

let menu = Tui_app.signed_in Tui_app.start ~name:"chris" Success

(* Every row of the drawn screen, joined with newlines. *)
let drawn model =
  let width = 60 in
  let image =
    Tui_frame.render ~width ~height (Tui_app.frame model)
      (Tui_app.view ~width ~height model)
  in
  let buffer = Buffer.create 2048 in
  Notty.Render.to_buffer buffer Notty.Cap.dumb (0, 0) (width, height) image;
  Buffer.contents buffer

let contains text part =
  let n = String.length part in
  let rec search i =
    i + n <= String.length text && (String.sub text i n = part || search (i + 1))
  in
  search 0

let assert_shows model part =
  assert_bool
    (Printf.sprintf "expected %S on screen" part)
    (contains (drawn model) part)

let login_tests =
  "login"
  >::: [
         ( "starts_on_login_signed_out" >:: fun _ ->
           assert_bool "login screen" (on_login Tui_app.start);
           assert_text "not signed in" (status Tui_app.start);
           assert_shows Tui_app.start "Username" );
         ( "enter_asks_the_server_with_the_typed_name" >:: fun _ ->
           let model = after (typing "chris") Tui_app.start in
           assert_action (Authenticate "chris")
             (snd (Tui_app.handle ~height model enter)) );
         ( "the_name_is_trimmed" >:: fun _ ->
           let model = after (typing "  chris  ") Tui_app.start in
           assert_action (Authenticate "chris")
             (snd (Tui_app.handle ~height model enter)) );
         ( "a_blank_name_is_refused_without_asking_the_server" >:: fun _ ->
           List.iter
             (fun text ->
               let model, action =
                 Tui_app.handle ~height
                   (after (typing text) Tui_app.start)
                   enter
               in
               assert_action Continue action;
               assert_text "Enter a name to sign in." model.message)
             [ ""; "   " ] );
         ( "q_is_a_letter_here" >:: fun _ ->
           let model, action =
             Tui_app.handle ~height Tui_app.start (key (`ASCII 'q'))
           in
           assert_action Continue action;
           assert_text "q" (typed_name model) );
         ( "typed_text_appears_on_screen" >:: fun _ ->
           assert_shows (after (typing "chris") Tui_app.start) "chris" );
       ]

let reply_tests =
  "sign-in replies"
  >::: [
         ( "success_opens_the_menu" >:: fun _ ->
           assert_bool "menu screen" (on_menu menu);
           assert_text "chris" (status menu);
           assert_text "Welcome, chris." menu.message );
         ( "the_menu_lists_every_choice" >:: fun _ ->
           List.iter (fun (_, label) -> assert_shows menu label) Tui_app.choices
         );
         ( "a_server_reason_is_shown_and_login_stays" >:: fun _ ->
           let typed = after (typing "chris") Tui_app.start in
           let model =
             Tui_app.signed_in typed ~name:"chris"
               (Malformed_message "Enter a nonblank name")
           in
           assert_bool "login screen" (on_login model);
           assert_text "Enter a nonblank name" model.message;
           assert_text "not signed in" (status model);
           assert_text "chris" (typed_name model) );
         ( "any_other_reply_is_a_failure" >:: fun _ ->
           List.iter
             (fun (reply, expected) ->
               let model =
                 Tui_app.signed_in Tui_app.start ~name:"chris" reply
               in
               assert_bool "login screen" (on_login model);
               assert_text expected model.message)
             [
               ( Server_requests.Already_authenticated,
                 "This connection is already signed in." );
               (Not_authenticated, "Could not sign in.");
               (Nonexistent_session, "Could not sign in.");
             ] );
         ( "a_failed_request_keeps_the_screen" >:: fun _ ->
           let typed = after (typing "chris") Tui_app.start in
           let model = Tui_app.failed typed "Lost connection to the server." in
           assert_text "Lost connection to the server." model.message;
           assert_text "chris" (typed_name model) );
       ]

let menu_tests =
  "menu"
  >::: [
         ( "unbuilt_choices_say_so" >:: fun _ ->
           let model, action = Tui_app.handle ~height menu enter in
           assert_action Continue action;
           assert_text "Create a session: coming soon." model.message;
           let model, _ = Tui_app.handle ~height (after [ down ] menu) enter in
           assert_text "Join a session: coming soon." model.message );
         ( "the_last_choice_quits" >:: fun _ ->
           assert_action Quit
             (snd (Tui_app.handle ~height (after [ key `End ] menu) enter)) );
         ( "q_quits" >:: fun _ ->
           assert_action Quit
             (snd (Tui_app.handle ~height menu (key (`ASCII 'q')))) );
         ( "the_selection_cannot_leave_the_list" >:: fun _ ->
           let model = after (List.init 20 (fun _ -> down)) menu in
           assert_action Quit (snd (Tui_app.handle ~height model enter)) );
         ( "clicking_a_row_chooses_it" >:: fun _ ->
           (* Screen row 0 is the title bar and the first choice is drawn three
              rows into the screen's own area, after a blank row and the
              heading. *)
           let model, action = Tui_app.handle ~height menu (click 5) in
           assert_action Continue action;
           assert_text "Join a session: coming soon." model.message;
           assert_action Quit (snd (Tui_app.handle ~height menu (click 9))) );
         ( "clicking_elsewhere_does_nothing" >:: fun _ ->
           List.iter
             (fun y ->
               let model, action = Tui_app.handle ~height menu (click y) in
               assert_action Continue action;
               assert_text "Welcome, chris." model.message)
             [ 0; 1; 3; 10; 23 ] );
       ]

let anywhere_tests =
  let both f =
    f Tui_app.start;
    f menu
  in
  "anywhere"
  >::: [
         ( "escape_quits" >:: fun _ ->
           both (fun model ->
               assert_action Quit
                 (snd (Tui_app.handle ~height model (key `Escape)))) );
         ( "ctrl_c_quits" >:: fun _ ->
           both (fun model ->
               assert_action Quit
                 (snd
                    (Tui_app.handle ~height model
                       (`Key (`ASCII 'C', [ `Ctrl ]))))) );
         ( "a_resize_changes_nothing" >:: fun _ ->
           both (fun model ->
               let after, action =
                 Tui_app.handle ~height model (`Resize (10, 5))
               in
               assert_action Continue action;
               assert_bool "same screen" (after = model)) );
         ( "hints_match_the_screen" >:: fun _ ->
           let labels model = List.map snd (Tui_app.frame model).hints in
           assert_equal [ "Sign in"; "Quit" ] (labels Tui_app.start);
           assert_equal [ "Move"; "Select"; "Quit" ] (labels menu) );
         ( "draws_in_a_tiny_terminal" >:: fun _ ->
           both (fun model ->
               List.iter
                 (fun (width, height) ->
                   let image =
                     Tui_frame.render ~width ~height (Tui_app.frame model)
                       (Tui_app.view ~width ~height model)
                   in
                   assert_equal ~printer:string_of_int height
                     (Notty.I.height image))
                 [ (0, 0); (4, 2); (10, 4) ]) );
       ]

let () =
  run_test_tt_main
    ("tui_app" >::: [ login_tests; reply_tests; menu_tests; anywhere_tests ])
