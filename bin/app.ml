open Notty
open When3meet
module Term = Notty_unix.Term

(** The full-screen client. One terminal stays open from launch until the user
    quits, and a single loop draws the current view and waits for the next key,
    click or resize.

    For now the only view is a place to try the text box and the list. The login
    and menu views replace it next. *)

type focus =
  | Name
  | Password
  | Menu

type model = {
  name : Tui_input.t;
  password : Tui_input.t;
  menu : Tui_list.t;
  focus : focus;
  message : string;
}

let start =
  {
    name = Tui_input.empty;
    password = Tui_input.empty;
    menu = Tui_list.first;
    focus = Name;
    message = "Tab moves between the boxes and the list.";
  }

let choices =
  [
    "Create a session";
    "Join a session";
    "Import my calendar";
    "Edit my busy times";
    "Show group availability";
  ]

(* Where things sit, in rows and columns of the view's own area. The mouse
   handling below relies on these matching what [view] draws. *)
let name_row = 1
let password_row = 3
let menu_row = 6
let indent = 2
let label_width = 10
let field_width = 30
let menu_height height = max 0 (Tui_frame.body_height height - menu_row)

let view ~width ~height model =
  let gap = I.void 0 1 in
  let field label ?mask focus box =
    I.(
      string A.empty (Printf.sprintf "%*s%-*s" indent "" label_width label)
      <|> Tui_input.render ?mask ~focused:(model.focus = focus)
            ~width:field_width box)
  in
  I.vcat
    [
      gap;
      field "Name" Name model.name;
      gap;
      field "Password" ~mask:true Password model.password;
      gap;
      I.string A.empty (String.make indent ' ' ^ "Pick one:");
      I.hpad indent 0
        (Tui_list.render ~focused:(model.focus = Menu)
           ~width:(max 0 (width - (2 * indent)))
           ~height:(menu_height height) choices model.menu);
    ]

let hints model =
  match model.focus with
  | Name | Password -> [ ("Tab", "Next"); ("Enter", "Submit"); ("Esc", "Quit") ]
  | Menu ->
      [ ("↑↓", "Move"); ("Enter", "Select"); ("Tab", "Next"); ("q", "Quit") ]

let frame model : Tui_frame.t =
  { status = "not signed in"; message = model.message; hints = hints model }

let next = function
  | Name -> Password
  | Password -> Menu
  | Menu -> Name

let previous = function
  | Name -> Menu
  | Password -> Name
  | Menu -> Password

let chosen model =
  "Selected: " ^ List.nth choices (Tui_list.selected model.menu)

(** [update ~height model event] is the model after one event, or [None] when
    the event asks to quit. *)
let update ~height model event =
  match event with
  | `Key (`Escape, _) | `Key (`ASCII 'C', [ `Ctrl ]) -> None
  (* q only quits from the list; in a text box it is a letter. *)
  | `Key (`ASCII 'q', []) when model.focus = Menu -> None
  | `Key (`Tab, mods) ->
      let move = if List.mem `Shift mods then previous else next in
      Some { model with focus = move model.focus }
  | `Key (`Enter, _) ->
      let message =
        match model.focus with
        | Name -> "Name: " ^ Tui_input.text model.name
        | Password ->
            Printf.sprintf "Password: %d characters"
              (Tui_input.length model.password)
        | Menu -> chosen model
      in
      Some { model with message }
  | `Key key ->
      Some
        (match model.focus with
        | Name -> { model with name = Tui_input.handle model.name key }
        | Password ->
            { model with password = Tui_input.handle model.password key }
        | Menu ->
            {
              model with
              menu = Tui_list.handle ~count:(List.length choices) model.menu key;
            })
  | `Mouse (`Press `Left, (_, y), _) ->
      (* The view starts on the row below the title bar. *)
      let row = y - 1 in
      if row = name_row then Some { model with focus = Name }
      else if row = password_row then Some { model with focus = Password }
      else
        let clicked =
          Tui_list.click ~count:(List.length choices)
            ~height:(menu_height height) model.menu (row - menu_row)
        in
        Some
          (match clicked with
          | None -> model
          | Some menu ->
              let model = { model with menu; focus = Menu } in
              { model with message = chosen model })
  (* Anything else, including a resize, only redraws. *)
  | _ -> Some model

(** [run ()] takes over the terminal until the user quits, then restores it,
    including when an exception escapes. *)
let run () =
  let term = Term.create ~mouse:true () in
  Fun.protect
    ~finally:(fun () -> Term.release term)
    (fun () ->
      let rec loop model =
        let width, height = Term.size term in
        Term.image term
          (Tui_frame.render ~width ~height (frame model)
             (view ~width ~height model));
        match Term.event term with
        | `End -> ()
        | event -> (
            match update ~height model event with
            | None -> ()
            | Some model -> loop model)
      in
      loop start)
