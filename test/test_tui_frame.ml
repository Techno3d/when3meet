open OUnit2
open When3meet

let frame =
  Tui_frame.
    {
      status = "chris";
      message = "Session created.";
      hints = [ ("q", "Quit") ];
    }

let body = Notty.I.string Notty.A.empty "BODY"

(* The text of one row, as a terminal without colours would show it. *)
let row_text image row =
  let width = Notty.I.width image in
  let buffer = Buffer.create width in
  Notty.Render.to_buffer buffer Notty.Cap.dumb (0, row) (width, 1) image;
  Buffer.contents buffer

let contains text part =
  let n = String.length part in
  let rec search i =
    i + n <= String.length text && (String.sub text i n = part || search (i + 1))
  in
  search 0

let assert_contains ~msg text part =
  assert_bool
    (Printf.sprintf "%s: expected %S in %S" msg part text)
    (contains text part)

let render ?(frame = frame) ?(body = body) width height =
  Tui_frame.render ~width ~height frame body

let layout_tests =
  "layout"
  >::: [
         ( "title_bar_is_the_first_row" >:: fun _ ->
           let top = row_text (render 40 10) 0 in
           assert_contains ~msg:"title" top "When3Meet";
           assert_contains ~msg:"status" top "chris" );
         ( "status_sits_at_the_right_edge" >:: fun _ ->
           let top = row_text (render 40 10) 0 in
           assert_equal ~printer:Fun.id "chris "
             (String.sub top (String.length top - 6) 6) );
         ( "body_starts_on_the_second_row" >:: fun _ ->
           assert_contains ~msg:"body" (row_text (render 40 10) 1) "BODY" );
         ( "message_is_the_second_to_last_row" >:: fun _ ->
           assert_contains ~msg:"message"
             (row_text (render 40 10) 8)
             "Session created." );
         ( "hints_are_the_last_row" >:: fun _ ->
           let bottom = row_text (render 40 10) 9 in
           assert_contains ~msg:"key" bottom "q";
           assert_contains ~msg:"label" bottom "Quit" );
         ( "every_hint_is_shown" >:: fun _ ->
           let frame =
             { frame with hints = [ ("q", "Quit"); ("Enter", "Select") ] }
           in
           let bottom = row_text (render ~frame 40 10) 9 in
           assert_contains ~msg:"first" bottom "Quit";
           assert_contains ~msg:"second" bottom "Select" );
       ]

let size_tests =
  let assert_size width height =
    let image = render width height in
    assert_equal ~msg:"width" ~printer:string_of_int width (Notty.I.width image);
    assert_equal ~msg:"height" ~printer:string_of_int height
      (Notty.I.height image)
  in
  "size"
  >::: [
         ( "fills_the_terminal_exactly" >:: fun _ ->
           List.iter
             (fun (w, h) -> assert_size w h)
             [ (80, 24); (120, 50); (40, 10) ] );
         ( "survives_tiny_terminals" >:: fun _ ->
           List.iter
             (fun (w, h) -> assert_size w h)
             [ (0, 0); (1, 1); (5, 2); (3, 3); (200, 1) ] );
         ( "body_height_leaves_room_for_three_rows" >:: fun _ ->
           assert_equal 21 (Tui_frame.body_height 24);
           assert_equal 0 (Tui_frame.body_height 3);
           assert_equal 0 (Tui_frame.body_height 1) );
         ( "tall_body_does_not_push_the_message_down" >:: fun _ ->
           let body =
             Notty.I.vcat
               (List.init 50 (fun _ -> Notty.I.string Notty.A.empty "BODY"))
           in
           let image = render ~body 40 10 in
           assert_contains ~msg:"last body row" (row_text image 7) "BODY";
           assert_contains ~msg:"message" (row_text image 8) "Session created."
         );
         ( "wide_body_and_long_status_are_cropped" >:: fun _ ->
           let body = Notty.I.string Notty.A.empty (String.make 300 'x') in
           let frame = { frame with status = String.make 300 's' } in
           let image = render ~frame ~body 40 10 in
           assert_equal ~printer:string_of_int 40 (Notty.I.width image);
           (* The title wins when the two cannot both fit. *)
           assert_contains ~msg:"title" (row_text image 0) "When3Meet" );
       ]

let plain_tests =
  "plain"
  >::: [
         ( "keeps_ordinary_text" >:: fun _ ->
           assert_equal ~printer:Fun.id "Mon 10:00"
             (Tui_frame.plain "Mon 10:00") );
         ( "keeps_valid_utf8" >:: fun _ ->
           assert_equal ~printer:Fun.id "café" (Tui_frame.plain "café") );
         ( "replaces_control_characters" >:: fun _ ->
           assert_equal ~printer:Fun.id "a b c d"
             (Tui_frame.plain "a\nb\tc\x7fd") );
         ( "replaces_invalid_utf8" >:: fun _ ->
           assert_equal ~printer:Fun.id "a?b" (Tui_frame.plain "a\xffb") );
         ( "unsafe_text_can_be_drawn" >:: fun _ ->
           let frame =
             {
               Tui_frame.status = "bad\x00name";
               message = "line one\nline two\xff";
               hints = [ ("\t", "Tab\n") ];
             }
           in
           let image = render ~frame 40 10 in
           assert_contains ~msg:"message" (row_text image 8) "line one line two"
         );
       ]

let () =
  run_test_tt_main ("tui_frame" >::: [ layout_tests; size_tests; plain_tests ])
