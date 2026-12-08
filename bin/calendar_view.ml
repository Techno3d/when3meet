open Notty
open When3meet
module Term = Notty_unix.Term
module Slots = Week_editor.Slots

let slot_seconds = Week_editor.slot_seconds

(** [edit_week ~dates events] opens the editor on a screen of its own and
    returns the user's changes. A true value means busy; a false value means
    free. The editing itself is in {!When3meet.Week_editor}. *)
let edit_week ~dates events =
  if List.length dates <> 7 then invalid_arg "edit_week: expected seven dates";
  let footer =
    I.string A.empty "Click/drag: busy or free   Up/Down: scroll   q: done"
  in
  let term = Term.create ~mouse:true () in
  Fun.protect
    ~finally:(fun () -> Term.release term)
    (fun () ->
      let rec loop (editor : Week_editor.t) =
        let height = snd (Term.size term) - 1 in
        Term.image term
          (I.vcat [ Week_editor.render ~dates ~height events editor; footer ]);
        match Term.event term with
        | `End | `Key (`Escape, _) | `Key (`ASCII 'q', _) -> editor.edits
        | event ->
            loop (Week_editor.handle ~dates ~height ~top:0 events editor event)
      in
      loop Week_editor.start)
