(** Two terminal clients share a room on a real local WebSocket server. *)
let wait = Lwt_main.run

let read path = In_channel.with_open_bin path In_channel.input_all

let write path data =
  Out_channel.with_open_bin path (fun out -> output_string out data)

let contains text part =
  try
    ignore (Str.search_forward (Str.regexp_string part) text 0);
    true
  with Not_found -> false

let expect text part =
  if not (contains text part) then
    failwith (Printf.sprintf "Missing %S in:\n%s" part text)

let year = (Unix.gmtime (Unix.time ())).tm_year + 1900
let day y m d = Ptime.of_date (y, m, d) |> Option.get

(* Move all fixture dates together so Monday's lab stays on Monday in later
   years. *)
let shift =
  let dec7 = day year 12 7 in
  let days_back = (Ptime.weekday_num dec7 + 6) mod 7 in
  let monday =
    Ptime.sub_span dec7 (Ptime.Span.of_int_s (days_back * 86400)) |> Option.get
  in
  let offset = Ptime.diff monday (day 2026 12 7) in
  Str.global_substitute (Str.regexp "202[67]-?[01][0-9]-?[0-3][0-9]")
    (fun text ->
      let original = Str.matched_string text in
      let digits = String.concat "" (String.split_on_char '-' original) in
      let number i n = int_of_string (String.sub digits i n) in
      let date = day (number 0 4) (number 4 2) (number 6 2) in
      let y, m, d = Ptime.to_date (Option.get (Ptime.add_span date offset)) in
      let sep = if String.length original = 10 then "-" else "" in
      Printf.sprintf "%04d%s%02d%s%02d" y sep m sep d)

let command program args = (program, Array.of_list (program :: args))

let visit client answers =
  let input = String.concat "\n" (answers @ [ "3"; "" ]) in
  let output = wait (Lwt_process.pmap ~timeout:15. (command client [ "--prompts" ]) input) in
  expect output "Goodbye!";
  output

let check_run output first last names =
  let today time = shift ("2026-12-07 " ^ time ^ ":00") in
  expect output (today first ^ " to " ^ today last ^ "  Free: " ^ names ^ "\n")

let check_free output when_ names =
  let stamp = shift when_ in
  let range =
    Str.regexp
      "^\\(....-..-.. ..:..:..\\) to \\(....-..-.. ..:..:..\\)  Free: \\(.*\\)$"
  in
  let lookup line =
    if
      Str.string_match range line 0
      && Str.matched_group 1 line <= stamp
      && stamp < Str.matched_group 2 line
    then Some (Str.matched_group 3 line)
    else None
  in
  match List.find_map lookup (String.split_on_char '\n' output) with
  | Some found
    when List.sort compare (Str.split (Str.regexp ", ") found)
         = List.sort compare names -> ()
  | _ -> failwith ("Wrong availability at " ^ stamp ^ ":\n" ^ output)

let rec read_until input marker seen =
  if not (contains seen marker) then
    let chunk = wait (Lwt_io.read ~count:4096 input) in
    if chunk = "" then
      failwith ("Terminal closed before " ^ marker ^ ":\n" ^ seen)
    else read_until input marker (seen ^ chunk)

(* This mode runs inside the pseudo-terminal. Check terminal settings after the
   real client exits, including canonical input, echo and signal handling. *)
let editor_client client =
  let run program args =
    match wait (Lwt_process.exec ~timeout:20. (command program args)) with
    | Unix.WEXITED 0 -> ()
    | _ -> failwith (program ^ " failed or timed out")
  in
  run "stty" [ "rows"; "24"; "cols"; "100" ];
  let original = Unix.tcgetattr Unix.stdin in
  run client [ "--prompts" ];
  if Unix.tcgetattr Unix.stdin <> original then
    failwith "Terminal modes changed";
  print_endline "terminal-restored"

let edit_lab client check_before_save =
  let driver = Unix.realpath Sys.executable_name in
  let launch = [ "--edit-client"; Unix.realpath client ] in
  let util_linux =
    wait
      (Lwt_process.exec ~timeout:2. ~stdout:`Dev_null ~stderr:`Dev_null
         (command "script" [ "--version" ]))
    = Unix.WEXITED 0
  in
  let args =
    if util_linux then
      [ "-qec"; Filename.quote_command driver launch; "/dev/null" ]
    else [ "-q"; "/dev/null"; driver ] @ launch
  in
  let editor = Lwt_process.open_process ~timeout:30. (command "script" args) in
  let send s =
    wait (Lwt_io.write editor#stdin s);
    wait (Lwt_io.flush editor#stdin)
  in
  let await marker = read_until editor#stdout marker "" in
  Fun.protect
    ~finally:(fun () ->
      editor#terminate;
      ignore (wait editor#close))
    (fun () ->
      await "username";
      send (shift "Mark\n2\nreview\n\n5\n2026-12-07\n");
      await "Click/drag";
      send "\027[<0;16;4M\027[<0;16;4m";
      (* Monday at 10:00; press and release *)
      check_before_save ();
      send "q";
      await "Schedule saved";
      send "3\n";
      await "terminal-restored";
      if wait editor#status <> Unix.WEXITED 0 then
        failwith "Editor exited unexpectedly")

let with_server server test =
  let sock = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
  Unix.bind sock (Unix.ADDR_INET (Unix.inet_addr_loopback, 0));
  let address = Unix.getsockname sock in
  let port =
    match address with
    | ADDR_INET (_, p) -> p
    | _ -> assert false
  in
  Unix.close sock;
  Unix.putenv "WHEN3MEET_HOST" "127.0.0.1";
  Unix.putenv "WHEN3MEET_PORT" (string_of_int port);
  Unix.putenv "TERM" "xterm-256color";
  let process = Lwt_process.open_process_none (command server []) in
  let rec connect tries =
    let fd = Unix.socket Unix.PF_INET Unix.SOCK_STREAM 0 in
    let ready =
      Fun.protect
        ~finally:(fun () -> Unix.close fd)
        (fun () ->
          try
            Unix.connect fd address;
            true
          with Unix.Unix_error (ECONNREFUSED, _, _) -> false)
    in
    if not ready then
      if tries = 0 || process#state <> Lwt_process.Running then
        failwith "Server did not start"
      else (
        Unix.sleepf 0.05;
        connect (tries - 1))
  in
  Fun.protect
    ~finally:(fun () ->
      process#kill Sys.sigterm;
      ignore (wait process#close))
    (fun () ->
      connect 100;
      test ())

let run_test dir cli maya combined weekly =
  let fixture path =
    let dest = Filename.concat dir (Filename.basename path) in
    write dest (shift (read path));
    dest
  in
  let first = shift "2026-12-07" in
  let join name = [ name; "2"; "review"; "" ] in
  let import file = [ "4"; fixture file ] in
  let week = [ "6"; first ] in
  let query () = visit cli (join "Maya" @ week) in
  let both = [ "Mark"; "Maya" ] in
  let create = [ "1"; "study"; "team" ] in
  let host = visit cli ([ "Mark" ] @ create @ create) in
  expect host "Welcome, Mark!";
  expect host "Session created successfully!";
  expect host "A session with that name already exists.";
  let guest =
    visit cli
      ([ "Maya"; "2"; "missing"; ""; "2"; "study"; "wrong" ] @ week
      @ [ "2"; "study"; "team" ] @ week)
  in
  expect guest "That session does not exist.";
  expect guest "Incorrect session password.";
  expect guest "Create or join a session first.";
  expect guest "Joined session successfully!";
  check_free guest "2026-12-07 10:00:00" both;
  let original =
    visit cli ([ "Mark"; "1"; "review"; "" ] @ import combined @ week)
  in
  expect original "Schedule saved (11 events).";
  check_run original "13:00" "14:00" "nobody";
  let peer = visit cli (join "Maya" @ import maya @ week) in
  check_free peer "2026-12-09 14:00:00" [ "Maya" ];
  (* Mark's all-day field trip *)
  check_free peer "2026-12-12 09:00:00" [ "Maya" ];
  (* overnight shift *)
  expect (visit cli (join "Mark" @ import weekly)) "Schedule saved (4 events).";
  let peer = query () and notice = "Recurring events may be missing outside" in
  if contains peer notice then failwith "Unexpected import-window warning";
  expect
    (visit cli (join "Maya" @ [ "6"; Printf.sprintf "%d-06-01" (year + 10) ]))
    notice;
  check_run peer "10:00" "10:30" "Maya";
  check_run peer "10:30" "11:00" "nobody";
  check_run peer "11:00" "11:30" "Mark";
  check_free peer "2026-12-09 14:00:00" both;
  (* previous calendar was replaced *)
  edit_lab cli (fun () ->
      check_free (query ()) "2026-12-07 10:00:00" [ "Maya" ]);
  let peer = query () in
  check_free peer "2026-12-07 10:00:00" both;
  check_run peer "10:30" "11:00" "nobody";
  let bad = Filename.concat dir "broken.ics" in
  List.iter
    (fun text ->
      write bad text;
      if contains (visit cli (join "Mark" @ [ "4"; bad ])) "Schedule saved"
      then failwith "Invalid import replaced the saved schedule")
    [
      "BEGIN:VCALENDAR\nBEGIN:VEVENT\n";
      Str.global_replace
        (Str.regexp_string "COUNT=5")
        "COUNT=0"
        (shift (read weekly));
    ];
  let dates =
    [ "2026-12-14"; "2026-12-21"; "2026-12-28"; "2027-01-04"; "2027-01-11" ]
  in
  let weeks =
    visit cli (join "Maya" @ List.concat_map (fun d -> [ "6"; shift d ]) dates)
  in
  List.iter
    (fun t -> check_free weeks t both)
    [
      "2026-12-14 10:00:00";
      "2026-12-21 10:00:00";
      "2026-12-22 15:00:00";
      "2027-01-11 10:00:00";
    ];
  List.iter
    (fun t -> check_free weeks t [ "Maya" ])
    [ "2026-12-22 14:00:00"; "2026-12-28 10:00:00"; "2027-01-04 10:00:00" ];
  let third = visit cli (join "Participant 3" @ import weekly @ week) in
  expect third "Schedule saved (4 events).";
  check_free third "2026-12-07 09:00:00" [ "Mark"; "Maya"; "Participant 3" ];
  check_free third "2026-12-07 10:00:00" both;
  let local = Filename.concat dir "local.ics" in
  write local
    (shift
       "BEGIN:VCALENDAR\n\
        VERSION:2.0\n\
        PRODID:-//When3Meet//EN\n\
        BEGIN:VEVENT\n\
        UID:office-hour\n\
        DTSTAMP:20261201T120000Z\n\
        DTSTART;TZID=America/New_York:20261207T100000\n\
        DTEND;TZID=America/New_York:20261207T110000\n\
        END:VEVENT\n\
        END:VCALENDAR\n");
  let output = visit cli ([ "Maya"; "1"; "timezone"; ""; "4"; local ] @ week) in
  expect output "Schedule saved";
  check_run output "15:00" "16:00" "nobody";
  List.iter
    (fun t -> check_free output t [ "Maya" ])
    [ "2026-12-07 10:00:00"; "2026-12-07 14:59:59"; "2026-12-07 16:00:00" ]

let () =
  match Array.to_list Sys.argv with
  | [ _; "--edit-client"; client ] -> editor_client client
  | [ _; server; cli; maya; json; weekly ] ->
      let tmp = Filename.temp_dir "when3meet-" "" in
      Fun.protect
        ~finally:(fun () ->
          Array.iter
            (fun f -> Sys.remove (Filename.concat tmp f))
            (Sys.readdir tmp);
          Unix.rmdir tmp)
        (fun () ->
          with_server server (fun () -> run_test tmp cli maya json weekly));
      print_endline
        "Two-client recurrence, terminal edit, reviewer JSON, and local \
         timezone passed."
  | _ ->
      failwith
        "Expected paths to the server, client, and three reviewer calendars"
