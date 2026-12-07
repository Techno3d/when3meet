open Lwt.Infix
open When3meet

let prompt text =
  print_string text;
  flush stdout;
  read_line ()

let password_prompt () =
  let password = prompt "Enter session password (leave blank for none): " in
  if String.trim password = "" then None else Some password

let save client events =
  Client.save_schedule client events >|= function
  | Server_requests.Success ->
      Printf.printf "Schedule saved (%d events).\n" (List.length events)
  | Malformed_message msg -> print_endline msg
  | _ -> print_endline "Create or join a session first."

let import_calendar client =
  let path = String.trim (prompt "Calendar path (.ics or .json): ") in
  let n = String.length path in
  let path =
    if n >= 2 && (path.[0] = '"' || path.[0] = '\'') && path.[n - 1] = path.[0]
    then String.sub path 1 (n - 2)
    else path
  in
  let path =
    if String.starts_with ~prefix:"~/" path then
      Filename.concat (Unix.getpwuid (Unix.getuid ())).pw_dir
        (String.sub path 2 (String.length path - 2))
    else path
  in
  let parse =
    match String.lowercase_ascii (Filename.extension path) with
    | ".ics" | ".ical" ->
        fun data -> Calendar_tools.ical_to_events ~utc:true data
    | ".json" -> Calendar_tools.json_to_events
    | _ -> failwith "Choose an .ics, .ical, or .json file."
  in
  let data = In_channel.with_open_bin path In_channel.input_all in
  if String.trim data = "" then failwith "This calendar file is empty.";
  match parse data with
  | Error reason -> failwith reason
  | Ok events -> save client events

let choose_week () =
  let dates, week =
    Week_schedule.week
      (prompt "Date in the week (YYYY-MM-DD, Enter for today): ")
  in
  let imported = Calendar_tools.default_recurrence_window () in
  if week.start_time < imported.start_time || week.end_time > imported.end_time
  then
    Printf.printf "Recurring events may be missing outside %s to %s UTC.\n"
      (Week_schedule.label imported.start_time)
      (Week_schedule.label imported.end_time);
  (dates, week)

let edit_calendar client =
  Client.get_schedule client >>= fun events ->
  let dates, _ = choose_week () in
  Printf.printf "Editing the week of %s UTC. Press q to save.\n%!"
    (List.hd dates);
  save client (Week_schedule.edit dates events)

let show_availability client =
  let _, window = choose_week () in
  Client.availability client window >|= function
  | Server_requests.RLEFail reason -> print_endline reason
  | RLESuccess runs ->
      print_endline "Group availability (UTC):";
      List.iter
        (fun (run : Calendar_tools.calendar_run) ->
          Printf.printf "%s to %s  Free: %s\n"
            (Week_schedule.label run.start_time)
            (Week_schedule.label run.end_time)
            (if run.names_free = [] then "nobody"
             else String.concat ", " run.names_free))
        runs

let create_session_menu client =
  let name = prompt "\nEnter session name: " in
  let password = password_prompt () in
  print_endline "\nCreating session...";
  Client.create_session client name password >|= function
  | Server_requests.Success -> print_endline "Session created successfully!"
  | Session_already_exists ->
      print_endline "A session with that name already exists."
  | Not_authenticated -> print_endline "You must authenticate first."
  | Malformed_message msg -> Printf.printf "Server error: %s\n" msg
  | _ -> print_endline "Something went wrong creating the session."

let join_session_menu client =
  let code = prompt "\nEnter session code: " in
  let password = password_prompt () in
  print_endline "\nJoining session...";
  Client.join_session client code password >|= function
  | Server_requests.Success -> print_endline "Joined session successfully!"
  | Nonexistent_session -> print_endline "That session does not exist."
  | Password_incorrect -> print_endline "Incorrect session password."
  | Not_authenticated -> print_endline "You must authenticate first."
  | Malformed_message msg -> Printf.printf "Server error: %s\n" msg
  | _ -> print_endline "Something went wrong joining the session."

(** Display the main menu after authentication. *)
let rec main_menu client =
  print_endline "\nWhat would you like to do?";
  print_endline "1. Create a session";
  print_endline "2. Join a session";
  print_endline "3. Quit";
  print_endline "4. Import and replace my schedule";
  print_endline "5. Edit my busy times";
  print_endline "6. Show group availability";
  match prompt "\nEnter your choice: " with
  | "3" ->
      print_endline "Goodbye!";
      Lwt.return_unit
  | choice ->
      Lwt.catch
        (fun () ->
          match choice with
          | "1" -> create_session_menu client
          | "2" -> join_session_menu client
          | "4" -> import_calendar client
          | "5" -> edit_calendar client
          | "6" -> show_availability client
          | _ ->
              print_endline "Invalid choice. Please try again.";
              Lwt.return_unit)
        (function
          | Sys_error msg | Failure msg | Invalid_argument msg ->
              print_endline msg;
              Lwt.return_unit
          | exn -> Lwt.fail exn)
      >>= fun () -> main_menu client

(** Authenticate the user and start the prompt-based client. *)
let prompts () =
  Mirage_crypto_rng_unix.use_default ();

  Lwt_main.run
    ( Client.connect () >>= fun client ->
      print_endline "Connected to When3Meet server!";
      let username = String.trim (prompt "Enter your username: ") in

      Client.authenticate client username >>= fun response ->
      match response with
      | When3meet.Server_requests.Success ->
          Printf.printf "\nWelcome, %s!\n" username;
          main_menu client
      | When3meet.Server_requests.Already_authenticated ->
          print_endline "You are already authenticated.";
          Lwt.return_unit
      | When3meet.Server_requests.Malformed_message msg ->
          Printf.printf "Server error: %s\n" msg;
          Lwt.return_unit
      | _ ->
          print_endline "Authentication failed.";
          Lwt.return_unit )

(** [--tui] opens the full-screen client, which is still being built. Without
    it the client keeps its prompts. *)
let () = if Array.mem "--tui" Sys.argv then App.run () else prompts ()
