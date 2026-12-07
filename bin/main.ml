open Lwt.Infix

(** Convert an empty password into None. *)
let optional_password password =
  if String.trim password = "" then None else Some password

(** Open the sample week and print the user's final busy slots. *)
let edit_calendar () =
  let open When3meet.Block_calendar in
  let dates =
    [ "2026-12-06"; "2026-12-07"; "2026-12-08"; "2026-12-09";
      "2026-12-10"; "2026-12-11"; "2026-12-12" ]
  in
  let events =
    [
      {
        starts = { date = "2026-12-07"; seconds = 10 * 3600 };
        ends = { date = "2026-12-07"; seconds = 11 * 3600 };
      };
    ]
  in
  let edits = Calendar_view.edit_week ~dates events in
  let busy = Calendar_view.busy_slots ~dates events edits in
  let clock seconds =
    Printf.sprintf "%02d:%02d" (seconds / 3600) (seconds / 60 mod 60)
  in
  match busy with
  | [] -> print_endline "You have no busy slots this week."
  | slots ->
      print_endline "\nYour busy slots:";
      List.iter
        (fun slot ->
          Printf.printf "%s  %s-%s\n" slot.starts.date
            (clock slot.starts.seconds) (clock slot.ends.seconds))
        slots
        
(** Display the main menu after authentication. *)
let rec main_menu client username =
  print_endline "\nWhat would you like to do?";
  print_endline "1. Create a session";
  print_endline "2. Join a session";
  print_endline "3. Quit";
  print_endline "4. Edit my busy times (sample week)";
  print_string "\nEnter your choice: ";
  flush stdout;

  match read_line () with
  | "1" -> create_session_menu client >>= fun () -> main_menu client username
  | "2" -> join_session_menu client username
  | "3" ->
      print_endline "Goodbye!";
      Lwt.return_unit
  | "4" ->
      edit_calendar ();
      main_menu client username
  | _ ->
      print_endline "Invalid choice. Please try again.";
      main_menu client username

(** Prompt the user for information and create a session. *)
and create_session_menu client =
  print_string "\nEnter session name: ";
  flush stdout;
  let name = read_line () in

  print_string "Enter session password (leave blank for none): ";
  flush stdout;
  let password = optional_password (read_line ()) in

  print_endline "\nCreating session...";

  Client.create_session client name password >>= fun response ->
  begin match response with
  | When3meet.Server_requests.Success ->
      print_endline "Session created successfully!"
  | When3meet.Server_requests.Session_already_exists ->
      print_endline "A session with that name already exists."
  | When3meet.Server_requests.Not_authenticated ->
      print_endline "You must authenticate first."
  | When3meet.Server_requests.Malformed_message msg ->
      Printf.printf "Server error: %s\n" msg
  | _ -> print_endline "Something went wrong creating the session."
  end;

  Lwt.return_unit

and join_session_menu client username =
  print_string "\nEnter session code: ";
  flush stdout;
  let code = read_line () in

  print_string "Enter session password (leave blank for none): ";
  flush stdout;
  let password = optional_password (read_line ()) in

  print_endline "\nJoining session...";

  Client.join_session client code password >>= fun response ->
  begin match response with
  | When3meet.Server_requests.Success ->
      print_endline "Joined session successfully!"
  | When3meet.Server_requests.Nonexistent_session ->
      print_endline "That session does not exist."
  | When3meet.Server_requests.Password_incorrect ->
      print_endline "Incorrect session password."
  | When3meet.Server_requests.Not_authenticated ->
      print_endline "You must authenticate first."
  | When3meet.Server_requests.Malformed_message msg ->
      Printf.printf "Server error: %s\n" msg
  | _ -> print_endline "Something went wrong joining the session."
  end;

  Lwt.return_unit

(** Authenticate the user and start the application. *)
let () =
  Mirage_crypto_rng_unix.use_default ();

  Lwt_main.run
    ( Client.connect () >>= fun client ->
      print_endline "Connected to When3Meet server!";
      print_string "Enter your username: ";
      flush stdout;

      let username = read_line () in

      Client.authenticate client username >>= fun response ->
      match response with
      | When3meet.Server_requests.Success ->
          Printf.printf "\nWelcome, %s!\n" username;
          main_menu client username
      | When3meet.Server_requests.Already_authenticated ->
          print_endline "You are already authenticated.";
          Lwt.return_unit
      | When3meet.Server_requests.Malformed_message msg ->
          Printf.printf "Server error: %s\n" msg;
          Lwt.return_unit
      | _ ->
          print_endline "Authentication failed.";
          Lwt.return_unit )
(** Prompt the user for information and join a session. *)
