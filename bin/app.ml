open Notty
open When3meet
module Term = Notty_unix.Term

(** The full-screen client. One terminal stays open from launch until the user
    quits, and a single loop draws the current view and waits for the next key,
    click or resize. *)

(* Placeholder content until the login and menu views exist. *)
let body =
  I.pad ~l:2 ~t:1
    (I.vcat
       [
         I.string A.(st bold) "Welcome to When3Meet.";
         I.string A.empty "The full-screen client is under construction.";
       ])

let frame =
  Tui_frame.
    { status = "not signed in"; message = ""; hints = [ ("q", "Quit") ] }

(** [run ()] takes over the terminal until the user quits, then restores it,
    including when an exception escapes. *)
let run () =
  let term = Term.create ~mouse:true () in
  Fun.protect
    ~finally:(fun () -> Term.release term)
    (fun () ->
      let rec loop () =
        let width, height = Term.size term in
        Term.image term (Tui_frame.render ~width ~height frame body);
        match Term.event term with
        | `End
        | `Key (`Escape, _)
        | `Key (`ASCII 'q', _)
        | `Key (`ASCII 'C', [ `Ctrl ]) -> ()
        (* Anything else, including a resize, redraws at the current size. *)
        | _ -> loop ()
      in
      loop ())
