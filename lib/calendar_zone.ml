(** Resolve an iCalendar wall clock without changing the process time zone. *)
let named_time tz wall =
  let (year, month, day), ((hour, minute, second), _) =
    Ptime.to_date_time wall
  in
  Timedesc.make ~tz ~year ~month ~day ~hour ~minute ~second ()
  |> Result.map (fun local ->
      (* At a fall-back transition RFC 5545 chooses the first occurrence. *)
      Timedesc.to_timestamp local
      |> Timedesc.min_of_local_date_time_result
      |> Timedesc.Utils.ptime_of_timestamp |> Option.get)

let in_zone tz wall =
  match named_time tz wall with
  | Ok instant -> instant
  | Error `Does_not_exist -> (
      (* A spring-forward gap uses the offset in effect before the jump. *)
      let day = Ptime.Span.of_int_s 86400 in
      let previous = Option.get (Ptime.sub_span wall day) in
      match named_time tz previous with
      | Ok instant -> Option.get (Ptime.add_span instant day)
      | Error _ -> invalid_arg "Invalid local calendar time")
  | Error _ -> invalid_arg "Invalid local calendar time"

(* TZif records (RFC 9636) supply the host's historical and announced changes.
   Timedesc handles local-time lookup once the transition table is loaded. *)
let system_zones = Hashtbl.create 8

let system_zone name =
  match Hashtbl.find_opt system_zones name with
  | Some data -> Some data
  | None
    when List.exists
           (fun part -> part = "" || part = "." || part = "..")
           (String.split_on_char '/' name) -> None
  | None -> (
      try
        let s =
          In_channel.with_open_bin
            (Filename.concat "/usr/share/zoneinfo" name)
            In_channel.input_all
        in
        let int at = String.get_int32_be s at |> Int32.to_int in
        let byte at = Char.code s.[at] in
        let block_end h width =
          let count k = int (h + k) in
          h + 44 + count 20 + count 24
          + ((width + 4) * count 28)
          + ((width + 1) * count 32)
          + (6 * count 36)
          + count 40
        in
        if String.sub s 0 4 <> "TZif" then None
        else
          let header, width =
            if byte 4 = 0 then (0, 4) else (block_end 0 4, 8)
          in
          let count = int (header + 32) and times = header + 44 in
          let indices = times + (width * count) in
          let entry k =
            let pos = indices + count + (6 * k) in
            Timedesc.Time_zone.
              { offset = int pos; is_dst = byte (pos + 4) <> 0 }
          in
          let transition i =
            let at = times + (i * width) in
            if width = 8 then String.get_int64_be s at
            else Int64.of_int (int at)
          in
          let transitions =
            List.init count (fun i ->
                (transition i, entry (byte (indices + i))))
          in
          let first = Int64.of_float (Ptime.to_float_s Ptime.min) in
          let zone =
            Timedesc.Time_zone.Raw.of_transitions ~name
              ((first, entry 0) :: transitions)
            |> Option.get
          in
          (* A fixed POSIX footer applies permanently after the last transition.
             A seasonal footer can introduce changes beyond the explicit
             table. *)
          let at = block_end header width in
          let footer = String.sub s at (String.length s - at) |> String.trim in
          let fixed =
            Str.regexp "^\\(<[^>]+>\\|[a-zA-Z]+\\)[+-]?[0-9]+\\(:[0-9]+\\)*$"
          in
          let until =
            if Str.string_match fixed footer 0 then Int64.max_int
            else if count = 0 then first
            else transition (count - 1)
          in
          Hashtbl.add system_zones name (zone, until);
          Some (zone, until)
      with Sys_error _ | Invalid_argument _ -> None)

(** Convert a local iCalendar wall clock to UTC. Prefer the export's VTIMEZONE,
    then the host IANA table. Timedesc includes fallback transitions through
    2039. Reject seasonal times outside the known range rather than guessing. *)
let to_utc ?(zones = []) ~tzid wall =
  let global = String.starts_with ~prefix:"/" tzid in
  let name =
    if global then String.sub tzid 1 (String.length tzid - 1) else tzid
  in
  match Icalendar.normalize_timezone wall (global, name) zones with
  | Some instant -> instant
  | exception (Not_found | Invalid_argument _ | Assert_failure _) ->
      invalid_arg "Invalid VTIMEZONE definition"
  | None -> (
      let host = system_zone name in
      match
        Option.map (fun (zone, until) -> (in_zone zone wall, until)) host
      with
      | Some (utc, until) when Int64.of_float (Ptime.to_float_s utc) <= until ->
          utc
      | _ -> (
          let year, _, _ = Ptime.to_date wall in
          match Timedesc.Time_zone.make name with
          | Some zone
            when (1971 <= year && year < 2040)
                 || List.length (Timedesc.Time_zone.recorded_offsets zone) = 1
            -> in_zone zone wall
          | None when Option.is_none host ->
              invalid_arg "Unknown calendar time zone"
          | _ -> invalid_arg "Date outside available time zone transitions"))
