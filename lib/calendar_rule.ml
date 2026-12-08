(** Expand parsed RRULEs in local wall time. [utc] is used for UTC UNTIL, so a
    weekly 9 a.m. meeting stays at 9 a.m. on both sides of a clock change. *)

let day = 86_400
let modulo n k = ((n mod k) + k) mod k
let floor n k = (n - modulo n k) / k
let civil d = Unix.gmtime (float_of_int (d * day))
let seconds t = Int64.of_float (Ptime.to_float_s t)

let month_start year month =
  Timedesc.Utils.jd_of_ymd ~year ~month ~day:1 - Timedesc.Utils.jd_of_unix_epoch

let days_in_year year = month_start (year + 1) 1 - month_start year 1

let days_in_month year month =
  let next =
    if month = 12 then month_start (year + 1) 1 else month_start year (month + 1)
  in
  next - month_start year month

let weekday = function
  | `Sunday -> 0
  | `Monday -> 1
  | `Tuesday -> 2
  | `Wednesday -> 3
  | `Thursday -> 4
  | `Friday -> 5
  | `Saturday -> 6

let matches values x = values = [] || List.mem x values

let indexed values pos total =
  matches values pos || List.mem (pos - total - 1) values

type selectors = {
  months : int list;
  monthdays : int list;
  weekdays : (int * Icalendar.weekday) list;
  yeardays : int list;
  weeks : int list;
  positions : int list;
  hours : int list;
  minutes : int list;
  seconds_by : int list;
  wkst : int option;
}

let selectors parts =
  let once previous values =
    if previous <> [] then invalid_arg "Duplicate BY selector in RRULE";
    List.sort_uniq compare values
  in
  let add s = function
    | `Bymonth v -> { s with months = once s.months v }
    | `Bymonthday v -> { s with monthdays = once s.monthdays v }
    | `Byday v -> { s with weekdays = once s.weekdays v }
    | `Byyearday v -> { s with yeardays = once s.yeardays v }
    | `Byweek v -> { s with weeks = once s.weeks v }
    | `Bysetposday v -> { s with positions = once s.positions v }
    | `Byhour v -> { s with hours = once s.hours v }
    | `Byminute v -> { s with minutes = once s.minutes v }
    | `Bysecond v -> { s with seconds_by = once s.seconds_by v }
    | `Weekday w ->
        if s.wkst <> None then invalid_arg "Duplicate WKST in RRULE"
        else { s with wkst = Some (weekday w) }
  in
  List.fold_left add
    {
      months = [];
      monthdays = [];
      weekdays = [];
      yeardays = [];
      weeks = [];
      positions = [];
      hours = [];
      minutes = [];
      seconds_by = [];
      wkst = None;
    }
    parts

let week wkst d = floor (d + 4 - wkst) 7
let week_start wkst n = (n * 7) - 4 + wkst
let week1 wkst y = week_start wkst (week wkst (month_start y 1 + 3))

let week_year wkst y d =
  if d < week1 wkst y then y - 1
  else if d >= week1 wkst (y + 1) then y + 1
  else y

(** Numeric selectors count from either end of their month, year or week set. *)
let matches_date r freq wkst (original : Unix.tm) d =
  let t = civil d in
  let year = t.tm_year + 1900 and month = t.tm_mon + 1 and md = t.tm_mday in
  let month_length = days_in_month year month
  and year_length = days_in_year year in
  let implicit_day =
    r.monthdays = [] && r.weekdays = [] && r.yeardays = [] && r.weeks = []
  in
  let by_week () =
    let y = week_year wkst year d in
    let first = week1 wkst y in
    indexed r.weeks (((d - first) / 7) + 1) ((week1 wkst (y + 1) - first) / 7)
  in
  let by_weekday (nth, w) =
    let pos, total =
      if freq = `Yearly && r.months = [] then (t.tm_yday + 1, year_length)
      else (md, month_length)
    in
    weekday w = t.tm_wday
    && (nth = 0 || nth = 1 + ((pos - 1) / 7) || nth = -1 - ((total - pos) / 7))
  in
  matches r.months month
  && indexed r.monthdays md month_length
  && indexed r.yeardays (t.tm_yday + 1) year_length
  && (r.weeks = [] || by_week ())
  && (r.weekdays = [] || List.exists by_weekday r.weekdays)
  && (freq <> `Weekly || r.weekdays <> [] || t.tm_wday = original.tm_wday)
  && ((not implicit_day)
     || (freq <> `Monthly && freq <> `Yearly)
     || md = original.tm_mday)
  && (freq <> `Yearly || (not implicit_day) || r.months <> []
    || t.tm_mon = original.tm_mon)

(** At the frequency's own precision and above, a BY field filters the period.
    Finer BY fields contribute every listed time within that period. *)
let times r rank (original : Unix.tm) stamp =
  let now = modulo stamp day in
  let clock level values current default =
    if rank <= level then if matches values current then [ current ] else []
    else if values = [] then [ default ]
    else values
  in
  let hours = clock 2 r.hours (now / 3600) original.tm_hour
  and minutes = clock 1 r.minutes (now / 60 mod 60) original.tm_min
  and seconds = clock 0 r.seconds_by (now mod 60) original.tm_sec in
  List.concat_map
    (fun hour ->
      List.concat_map
        (fun minute ->
          List.map
            (fun second -> (hour * 3600) + (minute * 60) + second)
            seconds)
        minutes)
    hours
  |> Array.of_list

(** [from_] and [stop] bound the returned local starts; [stop] is exclusive.
    COUNT counts from DTSTART even when the caller requests a later window. *)
let starts ?from_ ~first ~stop ~utc
    ((freq, limit, interval, parts) : Icalendar.recurrence) =
  let interval = Option.value interval ~default:1 in
  let count =
    match limit with
    | Some (`Count n) -> n
    | _ -> max_int
  in
  if interval < 1 || count < 1 then
    invalid_arg "RRULE COUNT and INTERVAL must be positive";
  let r = selectors parts in
  if List.mem 60 r.seconds_by then
    invalid_arg "Unsupported leap second in RRULE";
  let rate =
    match freq with
    | `Secondly -> day
    | `Minutely -> 1440
    | `Hourly -> 24
    | _ -> 1
  in
  let rate =
    List.fold_left
      (fun n l -> n * max 1 (List.length l))
      rate
      [ r.hours; r.minutes; r.seconds_by ]
  in
  if rate > 24 && count > 10_000 then
    invalid_arg "High-frequency RRULE requires COUNT of 10000 or less";
  let from_ = Int64.to_int (Option.value from_ ~default:first)
  and first = Int64.to_int first in
  let stop =
    match limit with
    | Some (`Until (`Utc t | `Local t)) ->
        min stop (Int64.add (seconds t) 172800L)
    | _ -> stop
  in
  let stop = min (month_start 10000 1 * day) (Int64.to_int stop) in
  let wkst = Option.value r.wkst ~default:1 in
  let rank =
    match freq with
    | `Secondly -> 0
    | `Minutely -> 1
    | `Hourly -> 2
    | `Daily -> 3
    | `Weekly -> 4
    | `Monthly -> 5
    | `Yearly -> 6
  in
  let unit =
    match freq with
    | `Secondly -> 1
    | `Minutely -> 60
    | `Hourly -> 3600
    | _ -> day
  in
  let group stamp =
    let d = floor stamp day in
    match freq with
    | `Yearly ->
        let y = (civil d).tm_year + 1900 in
        if r.weeks = [] then y else week_year wkst y d
    | `Monthly ->
        let t = civil d in
        ((t.tm_year + 1900) * 12) + t.tm_mon
    | `Weekly -> week wkst d
    | _ -> floor stamp unit
  in
  let start_group n =
    match freq with
    | `Yearly -> (if r.weeks = [] then month_start n 1 else week1 wkst n) * day
    | `Monthly -> month_start (n / 12) ((n mod 12) + 1) * day
    | `Weekly -> week_start wkst n * day
    | _ -> n * unit
  in
  let original = Unix.gmtime (float_of_int first) in
  let within_until wall =
    match limit with
    | Some (`Until (`Utc t)) -> utc wall <= seconds t
    | Some (`Until (`Local t)) -> wall <= seconds t
    | _ -> true
  in
  let output = ref [] and left = ref count in
  let initial = group first and last = group (stop - 1) in
  let start =
    if count = max_int then
      initial + (max 0 (group (max first from_) - initial) / interval * interval)
    else initial
  in
  let rec periods n =
    if n <= last && !left > 0 then (
      let base = start_group n in
      let d0 = floor base day and d1 = floor (start_group (n + 1) - 1) day in
      let dates =
        List.init (d1 - d0 + 1) (( + ) d0)
        |> List.filter (matches_date r freq wkst original)
        |> Array.of_list
      in
      let clocks =
        if Array.length dates = 0 then [||] else times r rank original base
      in
      let width = Array.length clocks in
      let total = Array.length dates * width in
      let emit i =
        let wall = (dates.(i / width) * day) + clocks.(i mod width) in
        if
          wall >= first && wall < stop && !left > 0
          && within_until (Int64.of_int wall)
        then (
          decr left;
          if wall >= from_ then output := Int64.of_int wall :: !output)
      in
      if r.positions = [] then
        let i = ref 0 in
        while !i < total && !left > 0 do
          emit !i;
          incr i
        done
      else
        r.positions
        |> List.map (fun i -> if i > 0 then i - 1 else total + i)
        |> List.filter (fun i -> i >= 0 && i < total)
        |> List.sort_uniq compare |> List.iter emit;
      if interval <= last - n && !left > 0 then
        (* Jump over rejected dates and clock fields, preserving INTERVAL's
           alignment with DTSTART. *)
        let next_boundary size = (floor base size + 1) * size in
        let next =
          if rank < 3 && Array.length dates = 0 then next_boundary day
          else if rank <= 2 && not (matches r.hours (modulo base day / 3600))
          then next_boundary 3600
          else if rank <= 1 && not (matches r.minutes (modulo base 3600 / 60))
          then next_boundary 60
          else base
        in
        let distance = max 1 (group next - n) in
        let steps = 1 + ((distance - 1) / interval) in
        if steps <= (last - n) / interval then periods (n + (steps * interval)))
  in
  if stop > first && stop > from_ then periods start;
  List.rev !output
