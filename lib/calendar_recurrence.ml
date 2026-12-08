(* Materialize concrete occurrences before they enter the existing room
   protocol. Rule generation uses civil clocks. Overrides and exclusions match
   UTC instants so the same occurrence can be identified in either local time or
   UTC. *)
open Icalendar
module Times = Map.Make (Int64)
module Skips = Set.Make (Int64)

let seconds t = Int64.of_float (Ptime.to_float_s t)

let stamp t =
  match Ptime.of_float_s (Int64.to_float t) with
  | Some t -> t
  | None -> invalid_arg "Date outside the supported calendar range."

let day = 86400L

let is_date = function
  | `Date _ -> true
  | `Datetime _ -> false

let clock ~zones (parameters, value) =
  let time, zone =
    match value with
    | `Date d -> (Option.get (Ptime.of_date d), None)
    | `Datetime (`Utc t) -> (t, None)
    | `Datetime (`With_tzid (t, (global, name))) ->
        (t, Some ((if global then "/" else "") ^ name))
    | `Datetime (`Local t) ->
        let zone =
          match Params.find (Iana_param "TZID") parameters with
          | None -> None
          | Some [ (`Quoted name | `String name) ] -> Some name
          | Some _ -> invalid_arg "Expected one TZID."
        in
        (t, zone)
  in
  let utc =
    match zone with
    | None -> Fun.id
    | Some tzid ->
        fun n -> seconds (Calendar_zone.to_utc ~zones ~tzid (stamp n))
  in
  (seconds time, utc)

let utc ~zones value =
  let wall, convert = clock ~zones value in
  convert wall

let dates = function
  | `Dates ds -> List.map (fun d -> `Date d) ds
  | `Datetimes ts -> List.map (fun t -> `Datetime t) ts

let occurrence_property = function
  | `Recur_id _ | `Rdate _ | `Exdate _ -> true
  | _ -> false

(* A malformed known property can be returned as an untyped IANA property by the
   parser. Reject it even when the offending event is outside the window. *)
let scheduling_field name =
  match String.uppercase_ascii name with
  | "DTSTART"
  | "DTEND"
  | "DURATION"
  | "RRULE"
  | "RDATE"
  | "EXDATE"
  | "EXRULE"
  | "RECURRENCE-ID"
  | "STATUS"
  | "TRANSP" -> true
  | _ -> false

let expand ~start_time:lo ~end_time:hi ~events components =
  let run () =
    ignore (stamp lo);
    ignore (stamp hi);
    if lo >= hi then invalid_arg "Invalid recurrence window.";
    let zones =
      List.filter_map
        (function
          | `Timezone z -> Some z
          | _ -> None)
        components
    in
    let instant = utc ~zones in
    let overrides = Hashtbl.create 16 and families = Hashtbl.create 16 in
    let original e =
      List.find_map
        (function
          | `Recur_id (p, _)
            when Params.mem Range p || Params.mem (Iana_param "RANGE") p ->
              invalid_arg
                "RECURRENCE-ID ranges are unsupported; supply individual \
                 exceptions."
          | `Recur_id field -> Some (instant field)
          | _ -> None)
        e.props
    in
    let events = List.map (fun e -> (e, original e)) events in
    (* Record replacements before expanding their master: a moved appointment
       can land in the window even when its original start lies outside it. *)
    List.iter
      (fun (e, id) ->
        Option.iter
          (fun time ->
            let uid = snd e.uid in
            Hashtbl.replace families uid ();
            Hashtbl.replace overrides (uid, time) e)
          id)
      events;
    let expand_event (e, id) =
      let uid = snd e.uid in
      if String.trim uid = "" then invalid_arg "Each event needs a UID.";
      List.iter
        (function
          | `Iana_prop (name, _, _) when scheduling_field name ->
              invalid_arg ("Invalid calendar property: " ^ name)
          | _ -> ())
        e.props;
      let all_day = is_date (snd e.dtstart) in
      let local, convert = clock ~zones e.dtstart in
      let first = convert local in
      let check_kind field =
        if is_date (snd field) <> all_day then
          invalid_arg "Event date types must match.";
        instant field
      in
      let length =
        match e.dtend_or_duration with
        | None -> if all_day then day else 0L
        | Some endpoint ->
            let n =
              match endpoint with
              | `Dtend field -> Int64.sub (check_kind field) first
              | `Duration (_, span) ->
                  Int64.of_float (Ptime.Span.to_float_s span)
            in
            if n <= 0L || (all_day && Int64.rem n day <> 0L) then
              invalid_arg "Event end must follow start.";
            n
      in
      let repeating =
        Option.is_some e.rrule || Hashtbl.mem families uid
        || List.exists occurrence_property e.props
      in
      let props = List.filter (fun p -> not (occurrence_property p)) e.props in
      let temporal t =
        ( Params.empty,
          if all_day then `Date (Ptime.to_date (stamp t))
          else `Datetime (`Utc (stamp t)) )
      in
      let emit a duration =
        let b = Int64.add a duration in
        if repeating && (a >= hi || b < lo || (b = lo && a < lo)) then None
        else
          Some
            {
              e with
              rrule = None;
              props;
              dtstart = temporal a;
              dtend_or_duration =
                (if duration = 0L then None else Some (`Dtend (temporal b)));
            }
      in
      match id with
      | Some old when Hashtbl.find overrides (uid, old) != e -> []
      | Some _ -> Option.to_list (emit first length)
      | None ->
          let from_ = Int64.sub (Int64.sub lo length) (Int64.mul 2L day)
          and stop = Int64.add hi (Int64.mul 2L day) in
          let starts =
            match e.rrule with
            | None -> []
            | Some (_, rule) ->
                Calendar_rule.starts ~from_ ~first:local ~stop ~utc:convert rule
          in
          let base =
            List.fold_left
              (fun m t -> Times.add (convert t) length m)
              (Times.singleton first length)
              starts
          in
          let add_prop (kept, skipped) = function
            | `Exdate (p, ds) ->
                ( kept,
                  List.fold_left
                    (fun s d -> Skips.add (check_kind (p, d)) s)
                    skipped (dates ds) )
            | `Rdate (p, `Periods periods) ->
                let add m (t, span, _) =
                  let n = Int64.of_float (Ptime.Span.to_float_s span) in
                  if n <= 0L then
                    invalid_arg "RDATE period must have a positive duration.";
                  Times.add (check_kind (p, `Datetime t)) n m
                in
                (List.fold_left add kept periods, skipped)
            | `Rdate (p, (#dates_or_datetimes as ds)) ->
                ( List.fold_left
                    (fun m d ->
                      let t = check_kind (p, d) in
                      if Times.mem t m then m else Times.add t length m)
                    kept (dates ds),
                  skipped )
            | _ -> (kept, skipped)
          in
          let instances, skipped =
            List.fold_left add_prop (base, Skips.empty) e.props
          in
          Times.bindings instances
          |> List.filter_map (fun (t, duration) ->
              if Skips.mem t skipped || Hashtbl.mem overrides (uid, t) then None
              else emit t duration)
    in
    List.concat_map expand_event events
  in
  try Ok (run ()) with Invalid_argument why -> Error why
