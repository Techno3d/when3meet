open Notty

(** A list with one highlighted row. The value only remembers which row is
    selected; the rows themselves are supplied when drawing, and their number
    ([count]) when handling input. Nothing here reads input or touches the
    terminal. *)

type t = { selected : int }

(** The first row is selected. *)
let first = { selected = 0 }

(** [selected list] is the index of the highlighted row, starting at 0. *)
let selected list = list.selected

(* Keep the selection on a row that exists. An empty list selects row 0. *)
let select ~count index = { selected = max 0 (min index (count - 1)) }

(** [handle ~count list key] is [list] after one key press in a list of [count]
    rows. Up and Down move one row and stop at the ends; Home, End, Page Up and
    Page Down jump to the first or last row. Any other key leaves the list
    unchanged. *)
let handle ~count list ((key, _) : Unescape.key) =
  match key with
  | `Arrow `Up -> select ~count (list.selected - 1)
  | `Arrow `Down -> select ~count (list.selected + 1)
  | `Home | `Page `Up -> select ~count 0
  | `End | `Page `Down -> select ~count (count - 1)
  | _ -> select ~count list.selected

(* The index drawn on the first visible row. The list scrolls only as far as
   needed to keep the selected row on screen. *)
let offset ~height list = max 0 (list.selected - height + 1)

(** [click ~count ~height list row] is the list with the row drawn at [row]
    selected, counting visible rows from 0, or [None] when no row is drawn
    there. *)
let click ~count ~height list row =
  let index = offset ~height list + row in
  if row < 0 || row >= height || index >= count then None
  else Some { selected = index }

let focused_style = A.(fg black ++ bg cyan)
let unfocused_style = A.(st bold)

(** [render ~focused ~width ~height rows list] draws at most [height] of [rows],
    each exactly [width] columns wide. The selected row is marked with [>] and
    highlighted, more strongly when [focused]. *)
let render ~focused ~width ~height rows list =
  if width <= 0 || height <= 0 then I.empty
  else
    let start = offset ~height list in
    let row i label =
      if i < start || i >= start + height then I.empty
      else
        let chosen = i = list.selected in
        let style =
          if not chosen then A.empty
          else if focused then focused_style
          else unfocused_style
        in
        let text = (if chosen then "> " else "  ") ^ Tui_frame.plain label in
        let fill = I.char style ' ' width 1 in
        I.hsnap ~align:`Left width I.(string style text </> fill)
    in
    I.vcat (List.mapi row rows)
