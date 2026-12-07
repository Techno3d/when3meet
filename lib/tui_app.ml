open Notty

(** What the full-screen client shows and how it reacts. A value of type {!t} is
    everything on screen. [handle] turns one key press or click into the next
    value and says when something outside must happen; the outcome comes back
    through [signed_in], [entered], [imported] or [failed]. Nothing here touches
    the terminal, the network or the disk, so every step can be tested. *)

(** Every form is a heading and one or two text boxes. *)
type purpose =
  | Sign_in
  | Create
  | Join
  | Import

type form = {
  purpose : purpose;
  boxes : Tui_input.t list;  (** One per label of the form's [spec]. *)
  focus : int;  (** The box being typed in. *)
}

type screen =
  | Form of form
  | Menu of Tui_list.t

type t = {
  screen : screen;
  user : string option;  (** Set once the server accepts a name. *)
  session : string option;  (** Set once a session is created or joined. *)
  message : string;  (** The latest result or error. *)
}

(** What the caller must do after an event, before calling the matching function
    below with the outcome. *)
type action =
  | Continue  (** Nothing; draw and wait for the next event. *)
  | Quit
  | Authenticate of string
  | Create_session of string * string option  (** Name and password. *)
  | Join_session of string * string option
  | Import_calendar of string  (** A file path. *)

type spec = {
  heading : string;
  labels : string list;
  verb : string;  (** What Enter does, for the hint bar. *)
}

let password = "Password"

let spec = function
  | Sign_in ->
      {
        heading = "Choose a name to sign in.";
        labels = [ "Username" ];
        verb = "Sign in";
      }
  | Create ->
      {
        heading = "Create a session. Leave the password blank for none.";
        labels = [ "Session name"; password ];
        verb = "Create";
      }
  | Join ->
      {
        heading = "Join a session.";
        labels = [ "Session name"; password ];
        verb = "Join";
      }
  | Import ->
      {
        heading =
          "Import a calendar file (.ics or .json). It replaces your schedule.";
        labels = [ "File path" ];
        verb = "Import";
      }

let form purpose =
  let boxes = List.map (fun _ -> Tui_input.empty) (spec purpose).labels in
  Form { purpose; boxes; focus = 0 }

let start = { screen = form Sign_in; user = None; session = None; message = "" }

type choice =
  | Open of purpose
  | Soon  (** Not built yet. *)
  | Leave

let choices =
  [
    ("Create a session", Open Create);
    ("Join a session", Open Join);
    ("Import my calendar", Open Import);
    ("Edit my busy times", Soon);
    ("Show group availability", Soon);
    ("Quit", Leave);
  ]

let count = List.length choices

(* Rows of the screen's own area. A form's boxes and the menu's rows start at
   [content_row], below a blank row, the heading and another blank row; boxes
   are two rows apart. Clicks rely on this matching [view]. *)
let content_row = 3
let indent = 2
let field_width = 40
let menu_height height = max 0 (Tui_frame.body_height height - content_row)
let say model message = ({ model with message }, Continue)

(* Act on a menu row. *)
let choose model index =
  match List.nth choices index with
  | _, Leave -> (model, Quit)
  | _, (Soon | Open Import) when model.session = None ->
      say model "Create or join a session first."
  | _, Open purpose ->
      ({ model with screen = form purpose; message = "" }, Continue)
  | label, Soon -> say model (label ^ ": coming soon.")

(* Act on a filled-in form. *)
let submit model { purpose; boxes; _ } =
  let optional text = if String.trim text = "" then None else Some text in
  match (purpose, List.map Tui_input.text boxes) with
  | _, first :: _ when String.trim first = "" ->
      let label = List.hd (spec purpose).labels in
      say model ("Fill in the " ^ String.lowercase_ascii label ^ ".")
  | Sign_in, [ name ] -> (model, Authenticate (String.trim name))
  | Create, [ name; secret ] ->
      (model, Create_session (String.trim name, optional secret))
  | Join, [ name; secret ] ->
      (model, Join_session (String.trim name, optional secret))
  | Import, [ path ] -> (model, Import_calendar path)
  | _ -> (model, Continue)

(** [handle ~height model event] is the screen after one terminal event in a
    terminal [height] rows tall, and what the caller must do next. Ctrl-C always
    quits. Escape leaves a form for the menu, and quits from the menu or the
    sign-in form. The letter q quits from the menu only, because in a form it is
    text. *)
let handle ~height model event =
  let on form = ({ model with screen = Form form }, Continue) in
  match (event, model.screen) with
  | `Key (`ASCII 'C', [ `Ctrl ]), _ -> (model, Quit)
  | `Key (`Escape, _), Form { purpose = Create | Join | Import; _ } ->
      ({ model with screen = Menu Tui_list.first; message = "" }, Continue)
  | `Key (`Escape, _), _ -> (model, Quit)
  | `Key (`Enter, _), Form form -> submit model form
  | `Key ((`Tab | `Arrow `Down), _), Form form ->
      on { form with focus = (form.focus + 1) mod List.length form.boxes }
  | `Key (`Arrow `Up, _), Form form ->
      on { form with focus = max 0 (form.focus - 1) }
  | `Key key, Form form ->
      let edit i box =
        if i = form.focus then Tui_input.handle box key else box
      in
      on { form with boxes = List.mapi edit form.boxes }
  | `Mouse (`Press `Left, (_, y), _), Form form ->
      (* The screen's own area starts on the row below the title bar. *)
      let row = y - 1 - content_row in
      if row >= 0 && row mod 2 = 0 && row / 2 < List.length form.boxes then
        on { form with focus = row / 2 }
      else (model, Continue)
  | `Key (`ASCII 'q', []), Menu _ -> (model, Quit)
  | `Key (`Enter, _), Menu list -> choose model (Tui_list.selected list)
  | `Key key, Menu list ->
      ({ model with screen = Menu (Tui_list.handle ~count list key) }, Continue)
  | `Mouse (`Press `Left, (_, y), _), Menu list -> (
      let row = y - 1 - content_row in
      match Tui_list.click ~count ~height:(menu_height height) list row with
      | Some list ->
          choose { model with screen = Menu list } (Tui_list.selected list)
      | None -> (model, Continue))
  (* Anything else, including a resize, only redraws. *)
  | _ -> (model, Continue)

(** [explain reply] is a server status in words. *)
let explain : Server_requests.session_codes -> string = function
  | Success -> "Done."
  | Malformed_message reason -> reason
  | Password_incorrect -> "Incorrect session password."
  | Nonexistent_session -> "That session does not exist."
  | Session_already_exists -> "A session with that name already exists."
  | Already_authenticated -> "This connection is already signed in."
  | Not_authenticated -> "Sign in first."

(** [failed model reason] keeps the screen, with what was typed, and shows
    [reason]. *)
let failed model reason = { model with message = reason }

let menu model message = { model with screen = Menu Tui_list.first; message }

(** [signed_in model ~name reply] is the screen after the server answers
    [Authenticate name]: the menu on success, otherwise the same form. *)
let signed_in model ~name : Server_requests.session_codes -> t = function
  | Success -> { (menu model ("Welcome, " ^ name ^ ".")) with user = Some name }
  | reply -> failed model (explain reply)

(** [entered model ~name reply] is the screen after the server answers a request
    to create or join the session [name]. *)
let entered model ~name : Server_requests.session_codes -> t = function
  | Success ->
      { (menu model ("You are in " ^ name ^ ".")) with session = Some name }
  | reply -> failed model (explain reply)

(** [imported model count] is the screen after [count] events were saved. *)
let imported model count =
  menu model (Printf.sprintf "Schedule saved (%d events)." count)

(** [view ~width ~height model] draws the current screen's own area, to be
    placed inside {!Tui_frame.render}. *)
let view ~width ~height model =
  let line text = I.string A.empty (String.make indent ' ' ^ text) in
  let rows =
    match model.screen with
    | Form { purpose; boxes; focus } ->
        let { heading; labels; _ } = spec purpose in
        let field i label box =
          let box =
            Tui_input.render ~mask:(label = password) ~focused:(i = focus)
              ~width:field_width box
          in
          I.(line (Printf.sprintf "%-14s" label) <|> box <-> void 0 1)
        in
        line heading :: I.void 0 1
        :: List.mapi
             (fun i (label, box) -> field i label box)
             (List.combine labels boxes)
    | Menu list ->
        let width = max 0 (width - (2 * indent)) in
        let height = menu_height height in
        [
          line "What would you like to do?";
          I.void 0 1;
          I.hpad indent 0
            (Tui_list.render ~width ~height (List.map fst choices) list);
        ]
  in
  I.vcat (I.void 0 1 :: rows)

(** [frame model] is the title bar status, message and key hints that go around
    the current screen. *)
let frame model : Tui_frame.t =
  {
    status =
      (match (model.user, model.session) with
      | None, _ -> "not signed in"
      | Some user, None -> user
      | Some user, Some session -> user ^ " in " ^ session);
    message = model.message;
    hints =
      (match model.screen with
      | Menu _ -> [ ("↑↓", "Move"); ("Enter", "Select"); ("q", "Quit") ]
      | Form { purpose; boxes; _ } ->
          (if List.length boxes > 1 then [ ("Tab", "Next") ] else [])
          @ [
              ("Enter", (spec purpose).verb);
              ("Esc", if purpose = Sign_in then "Quit" else "Back");
            ]);
  }
