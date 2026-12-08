open Notty
open Block_calendar

(** The week grid as something the user can edit: which half-hour cells they
    have flipped between busy and free, and how far the grid is scrolled.
    [handle] applies one key press or mouse event and [render] draws the grid.
*)

(* A cell is identified by its date and start time in seconds since midnight. *)
module Slots = Map.Make (struct
  type t = string * int

  let compare = Stdlib.compare
end)

let start_hour = 9
let end_hour = 24
let slot_seconds = 30 * 60
let row_count = (end_hour - start_hour) * 2

(* Matches the renderer: six characters per cell plus a one-character gutter. *)
let column_width = 7

type t = {
  edits : bool Slots.t;
      (** Cells changed from what the events say: true is busy, false free. *)
  drag : ((int * int) * bool * bool Slots.t) option;
      (** While the button is held: the first cell as (day, row), the value
          being painted, and the edits before the press. Keeping those lets a
          drag that shrinks or reverses restore the cells it no longer covers.
      *)
  offset : int;  (** Rows scrolled past. *)
}

let start = { edits = Slots.empty; drag = None; offset = 0 }

(* Rows of cells that fit under the header in [height] rows. *)
let visible height = min row_count (max 0 (height - 1))
let clamp ~height offset = max 0 (min offset (row_count - visible height))

let slot_key dates (day, row) =
  (List.nth dates day, (start_hour * 3600) + (row * slot_seconds))

let imported_busy events (date, seconds) =
  let starts = { date; seconds } in
  let ends = { date; seconds = seconds + slot_seconds } in
  List.exists (fun event -> overlaps event starts ends) events

(* Set every cell between where the drag started and [(day, row)]. *)
let paint ~dates events editor (day, row) =
  match editor.drag with
  | None -> editor
  | Some ((first_day, first_row), value, before_drag) ->
      let edits = ref before_drag in
      for d = min first_day day to max first_day day do
        for r = min first_row row to max first_row row do
          let key = slot_key dates (d, r) in
          edits :=
            if value = imported_busy events key then Slots.remove key !edits
            else Slots.add key value !edits
        done
      done;
      { editor with edits = !edits }

(** [cell_at ~height ~offset (x, y)] is the cell drawn at a position as (day,
    row), where [y] counts from the grid's header and [offset] rows are scrolled
    past, or [None] when no cell is drawn there. *)
let cell_at ~height ~offset (x, y) =
  let day = (x / column_width) - 1 in
  if
    day < 0 || day >= 7
    || x mod column_width = column_width - 1
    || y < 1
    || y > visible height
  then None
  else Some (day, offset + y - 1)

(** [handle ~dates ~height ~top events editor event] is the editor after one
    terminal event, for a grid drawn [height] rows tall with its header on
    screen row [top]. Pressing a cell flips it, dragging paints a rectangle with
    that value, and Up and Down scroll. *)
let handle ~dates ~height ~top events editor event =
  let editor = { editor with offset = clamp ~height editor.offset } in
  let cell (x, y) = cell_at ~height ~offset:editor.offset (x, y - top) in
  let painted position =
    Option.fold ~none:editor ~some:(paint ~dates events editor) (cell position)
  in
  match event with
  | `Mouse (`Press `Left, position, _) -> (
      match cell position with
      | None -> { editor with drag = None }
      | Some first ->
          let key = slot_key dates first in
          let busy =
            Option.value
              (Slots.find_opt key editor.edits)
              ~default:(imported_busy events key)
          in
          let drag = Some (first, not busy, editor.edits) in
          paint ~dates events { editor with drag } first)
  | `Mouse (`Drag, position, _) -> painted position
  | `Mouse (`Release, position, _) -> { (painted position) with drag = None }
  | `Key (`Arrow `Up, _) ->
      { editor with offset = clamp ~height (editor.offset - 1) }
  | `Key (`Arrow `Down, _) ->
      { editor with offset = clamp ~height (editor.offset + 1) }
  | _ -> editor

(** [render ~dates ~height events editor] draws the header and as many rows of
    cells as fit in [height] rows, starting from the scroll position. *)
let render ~dates ~height events editor =
  let offset = clamp ~height editor.offset in
  let calendar =
    render_week
      ~override_busy:(fun date seconds ->
        Slots.find_opt (date, seconds) editor.edits)
      ~dates ~start_hour ~end_hour events
  in
  let header = I.vcrop 0 row_count calendar in
  let rows =
    I.vcrop (1 + offset) (row_count - offset - visible height) calendar
  in
  I.vsnap ~align:`Top (max 0 height) I.(header <-> rows)

(** [shift ~weeks dates] is each of [dates] (as YYYY-MM-DD) moved by a number of
    weeks, which may be negative. *)
let shift ~weeks dates =
  let move date =
    let moved =
      Result.to_option (Ptime.of_rfc3339 (date ^ "T00:00:00Z"))
      |> Fun.flip Option.bind (fun (day, _, _) ->
          Ptime.add_span day (Ptime.Span.of_int_s (weeks * 7 * 86400)))
    in
    match Option.map Ptime.to_date moved with
    | Some (year, month, day) -> Printf.sprintf "%04d-%02d-%02d" year month day
    | None -> date
  in
  List.map move dates
