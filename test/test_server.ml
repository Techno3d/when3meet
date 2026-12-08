open OUnit2
open When3meet_server_library

let schedule =
  When3meet.Calendar_tools.json_to_events
    {|[{"uid":"lab","dtstart":{"kind":"date","value":"20261207"}}]|}
  |> Result.get_ok

let suite =
  "room membership"
  >::: [
         ( "rejoin uses the same calendar" >:: fun _ ->
           let room = Session.create_session "study" in
           let mark = Session.create_user "Mark" in
           Session.add_user room mark;
           Session.change_user_schedule (Session.room_member room mark) schedule;
           let returning = Session.create_user "Mark" in
           assert_bool "rejoined" (Session.join room returning None);
           assert_equal schedule (Session.room_member room returning).schedule;
           assert_equal [ "Mark" ]
             (List.map Session.user_name (Session.session_users room)) );
         ( "rooms own independent calendars" >:: fun _ ->
           let mark = Session.create_user "Mark" in
           let lab = Session.create_session "lab" in
           let lecture = Session.create_session "lecture" in
           Session.add_user lab mark;
           Session.add_user lecture mark;
           Session.change_user_schedule (Session.room_member lab mark) schedule;
           assert_equal [] (Session.room_member lecture mark).schedule );
         ( "password checked before adding a member" >:: fun _ ->
           let room = Session.create_session ~pass_phrase:"team" "study" in
           let maya = Session.create_user "Maya" in
           assert_equal false (Session.join room maya None);
           assert_equal false (Session.join room maya (Some "incorrect"));
           assert_equal [] (Session.session_users room);
           assert_bool "correct password accepted"
             (Session.join room maya (Some "team")) );
       ]

let () = run_test_tt_main suite
