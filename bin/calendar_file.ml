open When3meet

(** [load path] is the events in the calendar file at [path], which may be
    quoted or start with [~/]. Raises [Failure] or [Sys_error] with a message
    for the user when the file cannot be read or is not a calendar. *)
let load path =
  let path = String.trim path in
  let n = String.length path in
  let path =
    if n >= 2 && (path.[0] = '"' || path.[0] = '\'') && path.[n - 1] = path.[0]
    then String.sub path 1 (n - 2)
    else path
  in
  let path =
    if String.starts_with ~prefix:"~/" path then
      Filename.concat (Unix.getpwuid (Unix.getuid ())).pw_dir
        (String.sub path 2 (String.length path - 2))
    else path
  in
  let parse =
    match String.lowercase_ascii (Filename.extension path) with
    | ".ics" | ".ical" ->
        fun data -> Calendar_tools.ical_to_events ~utc:true data
    | ".json" -> Calendar_tools.json_to_events
    | _ -> failwith "Choose an .ics, .ical, or .json file."
  in
  let data = In_channel.with_open_bin path In_channel.input_all in
  if String.trim data = "" then failwith "This calendar file is empty.";
  match parse data with
  | Error reason -> failwith reason
  | Ok events -> events
