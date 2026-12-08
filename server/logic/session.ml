open When3meet

type user = {
  name : string;
  mutable schedule : Calendar_tools.calendar_event list;
}
(** [user] is the name of a user and their ical schedule. *)

type t = {
  name : string;
  pass_phrase : string option;
  mutable users : user list;
}

(** [create_user name] returns a user with the given name. *)
let create_user name = { name = String.trim name; schedule = [] }

(** [same_name user_a user_b] checks if 2 users share the same name *)
let same_name (a : user) (b : user) = a.name = b.name

(** [add_user session user] modifies session to add the user to the list, if the
    user hasn't already joined before. *)
let add_user session user =
  if not (List.exists (same_name user) session.users) then
    session.users <- create_user user.name :: session.users

(** [room_member room user] retrieves the calendar owner after a successful
    create or join. *)
let room_member room user = List.find (same_name user) room.users

let join session user password =
  if session.pass_phrase <> password then false
  else (
    add_user session user;
    true)

let change_user_schedule user schedule = user.schedule <- schedule

(** [user_name user] returns the name of the user. *)
let user_name (user : user) = user.name

let named_calendar (user : user) : Calendar_tools.named_calendar =
  { name = user.name; events = user.schedule }

(* End User *)

(** [session_name session] returns the name of the session. *)
let session_name (session : t) = session.name

(** [session_users session] returns the users in the session. *)
let session_users session = session.users

(** [create_session name] creates a session with the given name. *)
let create_session ?pass_phrase name = { name; pass_phrase; users = [] }
