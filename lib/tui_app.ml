open Notty

(** What the full-screen client shows and how it reacts. A value of type {!t} is
    everything on screen. [handle] turns one key press or click into the next
    value, and says when the server must be asked something; the reply comes
    back through a function such as [signed_in]. Nothing here reads input, draws
    to the terminal or uses the network, so every step can be tested. *)

type screen =
  | Login of Tui_input.t  (** Asking for a name. *)
  | Menu of Tui_list.t  (** Choosing what to do. *)

type t = {
  screen : screen;
  user : string option;  (** The signed-in name, once the server accepts it. *)
  message : string;  (** The latest result or error. *)
}

let start = { screen = Login Tui_input.empty; user = None; message = "" }

(** What the caller must do after an event. *)
type action =
  | Continue  (** Nothing; draw and wait for the next event. *)
  | Quit
  | Authenticate of string
      (** Ask the server to sign in with this name, then call {!signed_in}. *)

type choice =
  | Create
  | Join
  | Import
  | Edit
  | Availability
  | Leave

let choices =
  [
    (Create, "Create a session");
    (Join, "Join a session");
    (Import, "Import my calendar");
    (Edit, "Edit my busy times");
    (Availability, "Show group availability");
    (Leave, "Quit");
  ]

let count = List.length choices

(* Where things sit, in rows of the screen's own area. Clicks rely on these
   matching what [view] draws. *)
let heading_row = 1
let content_row = 3
let indent = 2
let field_width = 30
let menu_height height = max 0 (Tui_frame.body_height height - content_row)

(* Act on the highlighted menu row. *)
let choose model index =
  match List.nth choices index with
  | Leave, _ -> (model, Quit)
  | _, label -> ({ model with message = label ^ ": coming soon." }, Continue)

(** [handle ~height model event] is the screen after one terminal event in a
    terminal [height] rows tall, and what the caller must do next. Escape and
    Ctrl-C always quit. The letter q quits from the menu only, because on the
    login screen it is part of a name. *)
let handle ~height model event =
  match (event, model.screen) with
  | `Key (`Escape, _), _ | `Key (`ASCII 'C', [ `Ctrl ]), _ -> (model, Quit)
  | `Key (`Enter, _), Login box ->
      let name = String.trim (Tui_input.text box) in
      if name = "" then
        ({ model with message = "Enter a name to sign in." }, Continue)
      else (model, Authenticate name)
  | `Key key, Login box ->
      ({ model with screen = Login (Tui_input.handle box key) }, Continue)
  | `Key (`ASCII 'q', []), Menu _ -> (model, Quit)
  | `Key (`Enter, _), Menu list -> choose model (Tui_list.selected list)
  | `Key key, Menu list ->
      ({ model with screen = Menu (Tui_list.handle ~count list key) }, Continue)
  | `Mouse (`Press `Left, (_, y), _), Menu list -> (
      (* The screen's own area starts on the row below the title bar. *)
      let row = y - 1 - content_row in
      match Tui_list.click ~count ~height:(menu_height height) list row with
      | Some list ->
          choose { model with screen = Menu list } (Tui_list.selected list)
      | None -> (model, Continue))
  (* Anything else, including a resize, only redraws. *)
  | _ -> (model, Continue)

(** [signed_in model ~name reply] is the screen after the server answers a
    request to sign in as [name]. Success opens the menu; anything else stays on
    the login screen, keeping what was typed, and explains why. *)
let signed_in model ~name (reply : Server_requests.session_codes) =
  match reply with
  | Success ->
      {
        screen = Menu Tui_list.first;
        user = Some name;
        message = "Welcome, " ^ name ^ ".";
      }
  | Malformed_message reason -> { model with message = reason }
  | Already_authenticated ->
      { model with message = "This connection is already signed in." }
  | _ -> { model with message = "Could not sign in." }

(** [failed model reason] is the same screen with [reason] in the message line,
    for a request that got no usable answer. *)
let failed model reason = { model with message = reason }

let line text = I.string A.empty (String.make indent ' ' ^ text)

(** [view ~width ~height model] draws the current screen's own area, to be
    placed inside {!Tui_frame.render}. *)
let view ~width ~height model =
  let rows =
    match model.screen with
    | Login box ->
        [
          line "Choose a name to sign in.";
          I.void 0 1;
          I.(
            line "Username  "
            <|> Tui_input.render ~focused:true ~width:field_width box);
        ]
    | Menu list ->
        [
          line "What would you like to do?";
          I.void 0 1;
          I.hpad indent 0
            (Tui_list.render ~focused:true
               ~width:(max 0 (width - (2 * indent)))
               ~height:(menu_height height) (List.map snd choices) list);
        ]
  in
  I.vcat (I.void 0 heading_row :: rows)

(** [frame model] is the title bar status, message and key hints that go around
    the current screen. *)
let frame model : Tui_frame.t =
  {
    status = Option.value model.user ~default:"not signed in";
    message = model.message;
    hints =
      (match model.screen with
      | Login _ -> [ ("Enter", "Sign in"); ("Esc", "Quit") ]
      | Menu _ -> [ ("↑↓", "Move"); ("Enter", "Select"); ("q", "Quit") ]);
  }
