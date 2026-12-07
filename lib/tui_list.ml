open Notty

(** A list with one highlighted row. Only the selected index is remembered; the
    rows are supplied when drawing, and their [count] when handling input. *)

type t = { selected : int }

let first = { selected = 0 }
let selected list = list.selected

(* Keep the selection on a row that exists. *)
let select ~count index = { selected = max 0 (min index (count - 1)) }

(** [handle ~count list key] is [list] after one key press. Up and Down move one
    row and stop at the ends; Home and End jump to the first and last row. *)
let handle ~count list ((key, _) : Unescape.key) =
  match key with
  | `Arrow `Up -> select ~count (list.selected - 1)
  | `Arrow `Down -> select ~count (list.selected + 1)
  | `Home -> select ~count 0
  | `End -> select ~count (count - 1)
  | _ -> select ~count list.selected

(* The index drawn on the first visible row: the list scrolls only as far as
   needed to keep the selected row on screen. *)
let offset ~height list = max 0 (list.selected - height + 1)

(** [click ~count ~height list row] selects the row drawn [row] rows from the
    top, or is [None] when no row is drawn there. *)
let click ~count ~height list row =
  let index = offset ~height list + row in
  if row < 0 || row >= height || index >= count then None
  else Some { selected = index }

(** [render ~width ~height rows list] draws at most [height] of [rows], each
    exactly [width] columns wide, with the selected row marked and highlighted.
*)
let render ~width ~height rows list =
  if width <= 0 || height <= 0 then I.empty
  else
    let start = offset ~height list in
    let row i label =
      if i < start || i >= start + height then I.empty
      else
        let chosen = i = list.selected in
        let style = if chosen then A.(fg black ++ bg cyan) else A.empty in
        let text = (if chosen then "> " else "  ") ^ Tui_frame.plain label in
        let fill = I.char style ' ' width 1 in
        I.hsnap ~align:`Left width I.(string style text </> fill)
    in
    I.vcat (List.mapi row rows)
