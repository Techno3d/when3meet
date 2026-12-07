open When3meet

type t = Websocket_lwt_unix.conn

(** Connect to the When3Meet server. *)
let connect () =
  let uri = Uri.of_string "ws://127.0.0.1:5000" in
  let endpoint = `TCP (`IP (Ipaddr.of_string_exn "127.0.0.1"), `Port 5000) in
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

(** Receive a status response from the server. *)
let receive_response client =
  let open Lwt.Infix in
  Websocket_lwt_unix.read client >>= fun frame ->
  match frame.Websocket.Frame.opcode with
  | Websocket.Frame.Opcode.Text ->
      let json = Yojson.Safe.from_string frame.content in
      begin match Server_requests.session_codes_of_yojson json with
      | Ok response -> Lwt.return response
      | Error _ -> Lwt.fail_with "Could not parse server response"
      end
  | _ -> Lwt.fail_with "Unexpected WebSocket frame"

(** Authenticate a user with the server. *)
let authenticate client username =
  let request = Server_requests.Authenticate { user_name = username } in
  let open Lwt.Infix in
  send_request client request >>= fun () -> receive_response client

(** Create a session on the server. *)
let create_session client name password =
  let request =
    Server_requests.Create { session_name = name; session_password = password }
  in
  let open Lwt.Infix in
  send_request client request >>= fun () -> receive_response client

(** Join an existing session on the server. *)
let join_session client code password =
  let request =
    Server_requests.Join { session_code = code; session_password = password }
  in
  let open Lwt.Infix in
  send_request client request >>= fun () -> receive_response client
