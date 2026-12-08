open When3meet
(** Display UTC events in the weekly grid and apply edits to their exact times.
*)

module C = Calendar_tools
module B = Block_calendar

let day = 86400L
let tm seconds = Unix.gmtime (Int64.to_float seconds)

let date t =
  Printf.sprintf "%04d-%02d-%02d" (t.Unix.tm_year + 1900) (t.tm_mon + 1)
    t.tm_mday

let label seconds =
  let t = tm seconds in
  Printf.sprintf "%s %02d:%02d:%02d" (date t) t.tm_hour t.tm_min t.tm_sec

let midnight date =
  match Ptime.of_rfc3339 (date ^ "T00:00:00Z") with
  | Ok (ts, _, _) -> Int64.of_float (Ptime.to_float_s ts)
  | Error _ -> invalid_arg "Enter a date as YYYY-MM-DD."

(** The editor and server query share the same Sunday-to-Sunday UTC window. *)
let week input =
  let input = String.trim input in
  let selected =
    midnight (if input = "" then date (Unix.gmtime (Unix.time ())) else input)
  in
  let sunday =
    Int64.sub selected (Int64.mul day (Int64.of_int (tm selected).tm_wday))
  in
  let boundary n = Int64.add sunday (Int64.mul day (Int64.of_int n)) in
  ( List.init 7 (fun n -> date (tm (boundary n))),
    C.{ start_time = sunday; end_time = boundary 7 } )

let blocking_span event =
  if not (C.is_blocking event) then None
  else
    match C.event_interval ~default_timezone:"UTC" event with
    | Ok span -> span
    | Error reason -> invalid_arg reason

let grid_time seconds =
  let t = tm seconds in
  B.{ date = date t; seconds = (t.tm_hour * 3600) + (t.tm_min * 60) + t.tm_sec }

let utc seconds =
  let t = tm seconds in
  C.Date_time
    {
      date = { year = t.tm_year + 1900; month = t.tm_mon + 1; day = t.tm_mday };
      time = { hour = t.tm_hour; minute = t.tm_min; second = t.tm_sec };
      timezone = Utc;
    }

let manual (a, b) =
  C.
    {
      uid = Printf.sprintf "manual-%Ld@when3meet" a;
      dtstart = utc a;
      dtend = Some (utc b);
      summary = Some "Busy";
      description = None;
      location = None;
      status = Confirmed;
      transparency = Opaque;
    }

(** Remove only the intersection with a cleared cell. An imported event can span
    both sides or extend outside the displayed week. *)
let subtract (x, y) (a, b) =
  if b <= x || y <= a then [ (a, b) ]
  else (if a < x then [ (a, x) ] else []) @ if y < b then [ (y, b) ] else []

let apply_edits edits events_with_spans =
  let busy, free = Calendar_view.Slots.bindings edits |> List.partition snd in
  let span ((date, seconds), _) =
    let a = Int64.add (midnight date) (Int64.of_int seconds) in
    (a, Int64.add a (Int64.of_int Calendar_view.slot_seconds))
  in
  let holes = List.map span free in
  let trim ((event : C.calendar_event), span) =
    match span with
    | None -> [ event ]
    | Some (original : C.interval) ->
        let bounds = (original.start_time, original.end_time) in
        let kept =
          List.fold_left
            (fun spans hole -> List.concat_map (subtract hole) spans)
            [ bounds ] holes
        in
        if kept = [ bounds ] then [ event ]
        else
          List.map
            (fun (a, b) -> { event with dtstart = utc a; dtend = Some (utc b) })
            kept
  in
  List.concat_map trim events_with_spans
  @ List.map (fun cell -> manual (span cell)) busy

let spans events = List.map (fun e -> (e, blocking_span e)) events

(** The blocks the weekly grid shows as busy. *)
let blocks events =
  let grid_block (_, span) =
    Option.map
      (fun (i : C.interval) ->
        B.{ starts = grid_time i.start_time; ends = grid_time i.end_time })
      span
  in
  List.filter_map grid_block (spans events)

(** The events after the user's grid edits. *)
let apply edits events = apply_edits edits (spans events)

let edit dates events =
  apply (Calendar_view.edit_week ~dates (blocks events)) events
