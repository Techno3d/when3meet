let port () =
  match Sys.getenv_opt "WHEN3MEET_PORT" with
  | None -> 5000
  | Some value -> int_of_string value

type authenticate = { user_name : string } [@@deriving yojson]

type join_request = {
  session_code : string;
  session_password : string option;
}
[@@deriving yojson]

type create_request = {
  session_name : string;
  session_password : string option;
}
[@@deriving yojson]

type send_schedule = { schedule : Calendar_tools.calendar_event list }
[@@deriving yojson]

type calendar_rle_request = {
  interval : Calendar_tools.interval;
  timezone : string;
}
[@@deriving yojson]

type calendar_rle_response =
  | RLESuccess of Calendar_tools.calendar_rle
  | RLEFail of string
[@@deriving yojson]

type user_list = string list [@@deriving yojson]

type requests =
  | Authenticate of authenticate
  | Join of join_request
  | Create of create_request
  | Send_schedule of send_schedule
  | Get_schedule
  | Get_cal_rle of calendar_rle_request
  | List_session_users
[@@deriving yojson]

type session_codes =
  | Malformed_message of string
  | Password_incorrect
  | Nonexistent_session
  | Session_already_exists
  | Already_authenticated
  | Not_authenticated
  | Success
[@@deriving yojson]
