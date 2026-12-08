open Notty

(** The week grid showing the whole group: each half-hour cell says how many
    people are free, and one cell is the cursor. The server answers "who is
    free" as stretches of time ([runs]); this turns them into an answer per
    cell. The grid has the same rows and columns as {!Week_editor}. *)

type t = {
  dates : string list;  (** The seven days shown, Sunday first. *)
  runs : Calendar_tools.calendar_rle;  (** The server's answer for that week. *)
  cursor : int * int;  (** The chosen cell as (day, row). *)
}

let days = [ "Sun"; "Mon"; "Tue"; "Wed"; "Thu"; "Fri"; "Sat" ]

(** [people group] is everyone the server named at least once. Someone busy for
    the whole week is never named, so is not counted. *)
let people group =
  List.sort_uniq compare
    (List.concat_map
       (fun (run : Calendar_tools.calendar_run) -> run.names_free)
       group.runs)

(* The seconds since midnight at which a row starts. *)
let seconds row =
  (Week_editor.start_hour * 3600) + (row * Week_editor.slot_seconds)

(** [free_at group (day, row)] is who is free for that whole half hour: the
    people named by every run that overlaps it. *)
let free_at group (day, row) =
  match Ptime.of_rfc3339 (List.nth group.dates day ^ "T00:00:00Z") with
  | Error _ -> []
  | Ok (midnight, _, _) -> (
      let start =
        Int64.add
          (Int64.of_float (Ptime.to_float_s midnight))
          (Int64.of_int (seconds row))
      in
      let stop = Int64.add start (Int64.of_int Week_editor.slot_seconds) in
      let overlapping =
        List.filter
          (fun (run : Calendar_tools.calendar_run) ->
            run.start_time < stop && start < run.end_time)
          group.runs
      in
      match overlapping with
      | [] -> []
      | first :: rest ->
          List.filter
            (fun name ->
              List.for_all
                (fun (run : Calendar_tools.calendar_run) ->
                  List.mem name run.names_free)
                rest)
            first.names_free)

let clock row =
  Printf.sprintf "%02d:%02d" (seconds row / 3600) (seconds row / 60 mod 60)

(** [detail group] describes the cursor's cell in words. *)
let detail group =
  let day, row = group.cursor in
  let free = free_at group group.cursor in
  let busy =
    List.filter (fun name -> not (List.mem name free)) (people group)
  in
  let names = function
    | [] -> "nobody"
    | names -> String.concat ", " names
  in
  Printf.sprintf "%s %s  free: %s  busy: %s" (List.nth days day) (clock row)
    (names free) (names busy)

(* The first row drawn: the grid scrolls only as far as needed to keep the
   cursor on screen. *)
let offset ~height group =
  max 0 (snd group.cursor - Week_editor.visible height + 1)

(** [handle ~height ~top group event] is the group view after one terminal
    event, for a grid drawn [height] rows tall with its header on screen row
    [top]. The arrow keys and a click move the cursor. *)
let handle ~height ~top group event =
  let day, row = group.cursor in
  let move (day, row) =
    let within limit n = max 0 (min n (limit - 1)) in
    { group with cursor = (within 7 day, within Week_editor.row_count row) }
  in
  match event with
  | `Key (`Arrow `Left, _) -> move (day - 1, row)
  | `Key (`Arrow `Right, _) -> move (day + 1, row)
  | `Key (`Arrow `Up, _) -> move (day, row - 1)
  | `Key (`Arrow `Down, _) -> move (day, row + 1)
  | `Mouse (`Press `Left, (x, y), _) ->
      let offset = offset ~height group in
      Option.fold ~none:group ~some:move
        (Week_editor.cell_at ~height ~offset (x, y - top))
  | _ -> group

(** [render ~height group] draws the header and as many rows as fit in [height]
    rows. Each cell shows free/total; a cell where everyone is free is
    highlighted, and so is the cursor. *)
let render ~height group =
  let total = List.length (people group) in
  let cell style text =
    I.(string style (Printf.sprintf "%-6s" text) <|> string A.empty " ")
  in
  let header = I.hcat (List.map (cell A.(st bold)) ("Time" :: days)) in
  let row r =
    let count day =
      let free = List.length (free_at group (day, r)) in
      let style =
        if (day, r) = group.cursor then A.(st reverse)
        else if total > 0 && free = total then A.(fg black ++ bg green)
        else A.empty
      in
      cell style (Printf.sprintf "%d/%d" free total)
    in
    I.hcat (cell A.empty (clock r) :: List.init 7 count)
  in
  let first = offset ~height group in
  let rows =
    List.init (Week_editor.visible height) (fun i -> row (first + i))
  in
  I.vsnap ~align:`Top (max 0 height) (I.vcat (header :: rows))
