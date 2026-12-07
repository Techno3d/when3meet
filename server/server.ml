open When3meet
open When3meet_server_library

(** The port this application starts on. *)
let port = Server_requests.port ()

(** Testing session for now. *)
let main_sess = Session.create_session "main"

(** [session_table] stores sessions with their code as key. *)
let session_table = Hashtbl.create 50

let () =
  Hashtbl.add session_table "main" main_sess;
  Printf.printf "Starting When3Meet on port %d\n%!" port;
  Lwt_main.run
    (Websocket_lwt_unix.establish_standard_server
       ~mode:Conduit_lwt_unix.(`TCP (`Port port))
       (Server_logic.handle_client session_table))
