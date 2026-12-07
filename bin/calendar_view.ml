open Notty
open When3meet.Block_calendar
module Term = Notty_unix.Term

(* A slot is identified by its date and start time in seconds since midnight. *)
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

(** [edit_week ~dates events] opens the editor and returns the user's changes. A
    true value means busy; a false value means free. *)
let edit_week ~dates events =
  if List.length dates <> 7 then invalid_arg "edit_week: expected seven dates";
  let days = Array.of_list dates in
  let slot_key day row =
    (days.(day), (start_hour * 3600) + (row * slot_seconds))
  in
  let edits = ref Slots.empty in

  let imported_busy (date, seconds) =
    let starts = { date; seconds } in
    let ends = { date; seconds = seconds + slot_seconds } in
    List.exists (fun event -> overlaps event starts ends) events
  in
  let is_busy key =
    match Slots.find_opt key !edits with
    | Some value -> value
    | None -> imported_busy key
  in

  (* Keep the edits from before the press so shrinking or reversing a drag
     restores cells that are no longer inside the selected rectangle. *)
  let drag = ref None in
  let paint (day, row) =
    match !drag with
    | None -> ()
    | Some ((first_day, first_row), value, before_drag) ->
        edits := before_drag;
        for d = min first_day day to max first_day day do
          for r = min first_row row to max first_row row do
            let key = slot_key d r in
            if value = imported_busy key then edits := Slots.remove key !edits
            else edits := Slots.add key value !edits
          done
        done
  in

  let term = Term.create ~mouse:true () in
  Fun.protect
    ~finally:(fun () -> Term.release term)
    (fun () ->
      let rec loop offset =
        let _, height = Term.size term in
        let visible = min row_count (max 0 (height - 2)) in
        let offset = max 0 (min offset (row_count - visible)) in
        let calendar =
          render_week
            ~override_busy:(fun date seconds ->
              Slots.find_opt (date, seconds) !edits)
            ~dates ~start_hour ~end_hour events
        in
        let header = I.vcrop 0 row_count calendar in
        let rows =
          I.vcrop (1 + offset) (row_count - offset - visible) calendar
        in
        let footer =
          I.string A.empty
            "Click/drag: busy or free   Up/Down: scroll   q: done"
        in
        Term.image term (I.vcat [ header; rows; footer ]);

        let cell_at (x, y) =
          let day = (x / column_width) - 1 in
          if
            day < 0
            || day >= Array.length days
            || x mod column_width = column_width - 1
            || y < 1 || y > visible
          then None
          else Some (day, offset + y - 1)
        in
        match Term.event term with
        | `End | `Key (`Escape, _) | `Key (`ASCII 'q', _) -> !edits
        | `Mouse (`Press `Left, pos, _) ->
            drag := None;
            Option.iter
              (fun ((day, row) as cell) ->
                let value = not (is_busy (slot_key day row)) in
                drag := Some (cell, value, !edits);
                paint cell)
              (cell_at pos);
            loop offset
        | `Mouse (`Drag, pos, _) ->
            Option.iter paint (cell_at pos);
            loop offset
        | `Mouse (`Release, pos, _) ->
            Option.iter paint (cell_at pos);
            drag := None;
            loop offset
        | `Key (`Arrow `Up, _) -> loop (offset - 1)
        | `Key (`Arrow `Down, _) -> loop (offset + 1)
        | _ -> loop offset
      in
      loop 0)

(** [busy_slots ~dates events edits] returns the final busy half-hour intervals
    for the displayed week, in day and time order. *)
let busy_slots ~dates events edits =
  List.concat_map
    (fun date ->
      List.init row_count (fun row ->
          let seconds = (start_hour * 3600) + (row * slot_seconds) in
          let starts = { date; seconds } in
          let ends = { date; seconds = seconds + slot_seconds } in
          let busy =
            match Slots.find_opt (date, seconds) edits with
            | Some value -> value
            | None ->
                List.exists (fun event -> overlaps event starts ends) events
          in
          if busy then Some { starts; ends } else None)
      |> List.filter_map Fun.id)
    dates

(** Entry point for the existing demo. *)
let show_week ~dates events = ignore (edit_week ~dates events)
