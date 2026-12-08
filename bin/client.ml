open When3meet
open Lwt.Infix

type t = Websocket_lwt_unix.conn

(** Connect to the When3Meet server. *)
let connect () =
  let host =
    Option.value (Sys.getenv_opt "WHEN3MEET_HOST") ~default:"127.0.0.1"
  in
  let port = Server_requests.port in
  let uri = Uri.make ~scheme:"ws" ~host ~port () in
  let endpoint = `TCP (`IP (Ipaddr.of_string_exn host), `Port port) in
  Websocket_lwt_unix.connect endpoint uri

(** Send a request to the server. *)
let send_request client request =
  let content =
    request |> Server_requests.requests_to_yojson |> Yojson.Safe.to_string
  in
  let frame =
    Websocket.Frame.create ~opcode:Websocket.Frame.Opcode.Text ~content ()
  in
  Websocket_lwt_unix.write client frame

(** Receive a response from the server, using [decode] for the expected reply. *)
let receive_response client decode =
  Websocket_lwt_unix.read client >>= fun frame ->
  match frame.Websocket.Frame.opcode with
  | Websocket.Frame.Opcode.Text ->
      let json = Yojson.Safe.from_string frame.content in
      begin match decode json with
      | Ok response -> Lwt.return response
      | Error message -> (
          match Server_requests.session_codes_of_yojson json with
          | Ok Nonexistent_session ->
              Lwt.fail_with "Create or join a session first."
          | Ok Not_authenticated -> Lwt.fail_with "Sign in first."
          | Ok (Malformed_message reason) -> Lwt.fail_with reason
          | _ -> Lwt.fail_with message)
      end
  | _ -> Lwt.fail_with "Unexpected WebSocket frame"

let request client message decode =
  send_request client message >>= fun () -> receive_response client decode

let status client message =
  request client message Server_requests.session_codes_of_yojson

(** Authenticate a user with the server. *)
let authenticate client username =
  status client (Authenticate { user_name = username })

(** Create a session on the server. *)
let create_session client name password =
  status client (Create { session_name = name; session_password = password })

(** Join an existing session on the server. *)
let join_session client code password =
  status client (Join { session_code = code; session_password = password })

let save_schedule client schedule = status client (Send_schedule { schedule })

let get_schedule client =
  request client Get_schedule Server_requests.send_schedule_of_yojson
  >|= fun reply -> reply.schedule

let list_users client =
  request client List_session_users Server_requests.user_list_of_yojson

let availability client interval =
  request client
    (Get_cal_rle { interval; timezone = "UTC" })
    Server_requests.calendar_rle_response_of_yojson
