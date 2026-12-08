open When3meet
module Term = Notty_unix.Term

(** The full-screen client. One terminal stays open from launch until the user
    quits, and a single loop draws the current screen and waits for the next
    key, click or resize. What each screen shows and does is decided in
    {!When3meet.Tui_app}; this file only connects it to the real terminal and
    the real server. *)

(* Wait for one request to the server. Each request is sent and answered before
   the next key is read, so the screen and the network take turns. *)
let ask request =
  try Ok (Lwt_main.run (request ())) with
  | Failure reason -> Error reason
  | End_of_file | Unix.Unix_error _ -> Error "Lost connection to the server."

(* Carry out what a screen asked for and give it the outcome. *)
let perform client model (action : Tui_app.action) =
  let reply request answered =
    match ask request with
    | Ok reply -> answered reply
    | Error reason -> Tui_app.failed model reason
  in
  let save events =
    reply
      (fun () -> Client.save_schedule client events)
      (function
        | Success -> Tui_app.saved model (List.length events)
        | refused -> Tui_app.failed model (Tui_app.explain refused))
  in
  match action with
  | Continue | Quit -> model
  | Authenticate name ->
      reply
        (fun () -> Client.authenticate client name)
        (Tui_app.signed_in model ~name)
  | Create_session (name, password) ->
      reply
        (fun () -> Client.create_session client name password)
        (Tui_app.entered model ~name)
  | Join_session (name, password) ->
      reply
        (fun () -> Client.join_session client name password)
        (Tui_app.entered model ~name)
  | Import_calendar path -> (
      match Calendar_file.load path with
      | exception (Failure reason | Sys_error reason) ->
          Tui_app.failed model reason
      | events -> save events)
  | Open_calendar ->
      reply
        (fun () -> Client.get_schedule client)
        (fun events ->
          let dates, _ = Week_schedule.week "" in
          Tui_app.editing model ~dates (Week_schedule.blocks events))
  | Fetch_group date ->
      let dates, window = Week_schedule.week (Option.value date ~default:"") in
      let ( let* ) = Lwt.bind in
      reply
        (fun () ->
          let* people = Client.list_users client in
          let* answer = Client.availability client window in
          Lwt.return (people, answer))
        (function
          | people, RLESuccess runs -> Tui_app.grouped model ~dates ~people runs
          | _, RLEFail reason -> Tui_app.failed model reason)
  | Save_edits edits ->
      (* Fetch again so the edits apply to what the server holds now. *)
      reply
        (fun () -> Client.get_schedule client)
        (fun events -> save (Week_schedule.apply edits events))

let screens client =
  let term = Term.create ~mouse:true () in
  Fun.protect
    ~finally:(fun () -> Term.release term)
    (fun () ->
      let rec loop model =
        let width, height = Term.size term in
        Term.image term (Tui_app.draw ~width ~height model);
        match Term.event term with
        | `End -> ()
        | event -> (
            match Tui_app.handle ~height model event with
            | _, Quit -> ()
            | model, action -> loop (perform client model action))
      in
      (* Imported repeating events are filled in for this range of dates. *)
      let range = Calendar_tools.default_recurrence_window () in
      let day seconds = String.sub (Week_schedule.label seconds) 0 10 in
      loop (Tui_app.start ~expanded:(day range.start_time, day range.end_time)))

(** [run ()] connects to the server, then takes over the terminal until the user
    quits. The terminal is restored on the way out, including when an exception
    escapes. If the server cannot be reached, it says so and exits without
    opening the full screen. *)
let run () =
  Mirage_crypto_rng_unix.use_default ();
  match try Ok (Lwt_main.run (Client.connect ())) with exn -> Error exn with
  | Ok client -> screens client
  | Error _ ->
      Printf.eprintf
        "Could not reach a When3Meet server on port %d.\n\
         Start one in another terminal with: dune exec when3meet-server\n"
        (Server_requests.port ());
      exit 1
