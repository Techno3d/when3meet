(** Import real iCalendar text through the public calendar API. The expected
    dates below are hand-calculated and use UTC unless they are all-day dates. *)
open OUnit2
open When3meet.Calendar_tools

let event ?(uid = "lab") fields =
  [ "BEGIN:VEVENT"; "DTSTAMP:20260101T000000Z"; "UID:" ^ uid ] @ fields @ [ "END:VEVENT" ]

let timed ?uid first last fields = event ?uid (("DTSTART:" ^ first) :: ("DTEND:" ^ last) :: fields)
let nine day = day ^ "T090000Z"
let ten day = day ^ "T100000Z"
let lab ?uid day = timed ?uid (nine day) (ten day)
let first = "20260302"
let start = nine first
let rule s = "RRULE:FREQ=" ^ s
let daily n = rule ("DAILY;COUNT=" ^ string_of_int n)
let series n = lab first [ daily n ]

let ics ?(properties = []) events =
  String.concat "\r\n"
    ([ "BEGIN:VCALENDAR"; "VERSION:2.0"; "PRODID:-//Tests//EN" ] @ properties
     @ List.concat events @ [ "END:VCALENDAR"; "" ])

let seconds s =
  let stamp = if String.length s = 10 then s ^ "T00:00:00Z" else s in
  let t, _, _ = Ptime.of_rfc3339 stamp |> Result.get_ok in
  Int64.of_float (Ptime.to_float_s t)

let window first last : interval = { start_time = seconds first; end_time = seconds last }
let broad = window "2024-01-01" "2033-01-01"
let march2 = window "2026-03-02" "2026-03-03"
let import ?(window = broad) ?properties events =
  ical_to_events ~window ~utc:true (ics ?properties events)

let ok = function Ok x -> x | Error why -> assert_failure why
let rejected = function
  | Error why -> assert_bool "expected an explanation" (String.trim why <> "")
  | Ok _ -> assert_failure "invalid calendar was accepted"

let day d = Printf.sprintf "%04d%02d%02d" d.year d.month d.day
let stamp = function
  | Date d -> day d
  | Date_time { date; time; timezone = Utc } ->
      Printf.sprintf "%sT%02d%02d%02dZ" (day date) time.hour time.minute time.second
  | Date_time _ -> assert_failure "expanded occurrence should be in UTC"

let starts events = List.map (fun e -> stamp e.dtstart) events
let spans events =
  List.filter_map (fun e ->
    if is_blocking e then Option.map (fun stop -> stamp e.dtstart ^ "/" ^ stamp stop) e.dtend
    else None) events

let words s = String.split_on_char ' ' s |> List.filter ((<>) "")
let equal expected actual =
  assert_equal ~printer:(String.concat " ") (List.sort String.compare expected)
    (List.sort String.compare actual)
let check name f = name >:: (fun _ -> f ())
let expect ?window ?properties name project events expected =
  check name (fun () -> equal (words expected) (project (ok (import ?window ?properties events))))
let check_starts ?window ?properties name = expect ?window ?properties name starts
let check_spans ?window name = expect ?window name spans

let rules = [
  ("count includes first", first, "DAILY;COUNT=1", first);
  ("daily interval", "20260330", "DAILY;INTERVAL=2;COUNT=3", "20260330 20260401 20260403");
  ("until inclusive", first, "DAILY;UNTIL=20260304T090000Z", "20260302 20260303 20260304");
  ("until one second before", first, "DAILY;UNTIL=20260304T085959Z", "20260302 20260303");
  ("weekly crosses year", "20251222", "WEEKLY;COUNT=3", "20251222 20251229 20260105");
  ("several weekdays", first, "WEEKLY;BYDAY=MO,WE,FR;COUNT=4", "20260302 20260304 20260306 20260309");
  ("two week interval", first, "WEEKLY;INTERVAL=2;COUNT=3", "20260302 20260316 20260330");
  ("week starts Sunday", "20260303", "WEEKLY;INTERVAL=2;WKST=SU;BYDAY=TU,SU;COUNT=3", "20260303 20260315 20260317");
  ("skip short months", "20260131", "MONTHLY;COUNT=3", "20260131 20260331 20260531");
  ("second Tuesday", "20260113", "MONTHLY;BYDAY=2TU;COUNT=3", "20260113 20260210 20260310");
  ("last weekday", "20260130", "MONTHLY;BYDAY=MO,TU,WE,TH,FR;BYSETPOS=-1;COUNT=3", "20260130 20260227 20260331");
  ("last calendar day", "20260131", "MONTHLY;BYMONTHDAY=-1;COUNT=3", "20260131 20260228 20260331");
  ("leap day", "20240229", "YEARLY;COUNT=3", "20240229 20280229 20320229");
  ("October Sunday", "20251005", "YEARLY;BYMONTH=10;BYDAY=1SU;COUNT=3", "20251005 20261004 20271003");
]

let rule_case (name, date, recurrence, days) =
  check name (fun () ->
    let events = ok (import [ lab date [ rule recurrence ] ]) in
    equal (List.map (fun d -> nine d ^ "/" ^ ten d) (words days)) (spans events))

let instance = "RECURRENCE-ID:20260303T090000Z"
let moved = timed "20260310T130000Z" "20260310T140000Z" [ instance ]
let floating = event [ "DTSTART:20260302T090000"; "DTEND:20260302T100000"; daily 4 ]
let all_day fields = event ("DTSTART;VALUE=DATE:20260302" :: fields)
let new_york date recurrence =
  event [ "DTSTART;TZID=America/New_York:" ^ date ^ "T090000";
          "DTEND;TZID=America/New_York:" ^ date ^ "T100000"; rule recurrence ]
let weekly = rule "WEEKLY;COUNT=2"

let examples = [
  check_starts "multiple EXDATE properties and values" [
    lab first [ daily 4; "EXDATE:20260302T090000Z,20260303T090000Z"; "EXDATE:20260305T090000Z" ]
  ] "20260304T090000Z";
  check_starts "RDATE alone" [ lab first [ "RDATE:20260320T090000Z" ] ] "20260302T090000Z 20260320T090000Z";
  check_starts "RDATE duplicate" [ lab first [ daily 2; "RDATE:20260303T090000Z,20260315T090000Z" ] ]
    "20260302T090000Z 20260303T090000Z 20260315T090000Z";
  check_starts "EXDATE wins over RDATE" [ lab first [ "RDATE:20260315T090000Z"; "EXDATE:20260315T090000Z" ] ] start;
  check_spans "rescheduled instance has its own length"
    [ series 2; timed "20260305T130000Z" "20260305T131500Z" [ instance ] ]
    "20260302T090000Z/20260302T100000Z 20260305T130000Z/20260305T131500Z";
  check_spans "cancelling one instance preserves neighbours"
    [ series 3; lab "20260303" [ instance; "STATUS:CANCELLED" ] ]
    "20260302T090000Z/20260302T100000Z 20260304T090000Z/20260304T100000Z";
  expect "exception only affects its own UID"
    (List.filter_map (fun e -> if stamp e.dtstart = start && e.status <> Cancelled then Some e.uid else None))
    [ series 2; lab ~uid:"other" first [ daily 2 ]; lab first [ "RECURRENCE-ID:" ^ start; "STATUS:CANCELLED" ] ] "other";
  check_starts "detached override without a master"
    [ timed "20260305T170000Z" "20260305T180000Z" [ "RECURRENCE-ID:" ^ start ] ] "20260305T170000Z";
  check_starts "spring DST" [ new_york first "WEEKLY;COUNT=2" ] "20260302T140000Z 20260309T130000Z";
  check_starts "fall DST" [ new_york "20261026" "WEEKLY;COUNT=2" ] "20261026T130000Z 20261102T140000Z";
  check_starts "floating dates use UTC" [ floating ]
    "20260302T090000Z 20260303T090000Z 20260304T090000Z 20260305T090000Z";
  check_spans "one day implied for all-day dates" [ all_day [ weekly ] ] "20260302/20260303 20260309/20260310";
  check_spans "DURATION crosses midnight"
    [ event [ "DTSTART:20260302T233000Z"; "DURATION:PT2H"; daily 2 ] ]
    "20260302T233000Z/20260303T013000Z 20260303T233000Z/20260304T013000Z";
  check "timed reminders occupy no interval" (fun () ->
    let events = ok (import [ event [ "DTSTART:" ^ start; daily 2 ] ]) in
    equal [ start; "20260303T090000Z" ] (starts events); equal [] (spans events));
  check_starts ~window:(window "2026-03-02" "2026-03-04") "unbounded rule stops at exclusive end"
    [ timed "20260301T000000Z" "20260301T010000Z" [ rule "DAILY" ] ] "20260302T000000Z 20260303T000000Z";
  check_spans ~window:march2 "overlapping window start keeps original start"
    [ timed "20260301T233000Z" "20260302T003000Z" [ weekly ] ] "20260301T233000Z/20260302T003000Z";
  check_starts ~window:march2 "event ending at window start is excluded"
    [ timed "20260301T230000Z" "20260302T000000Z" [ weekly ] ] "";
  check_starts ~window:(window "2026-04-01" "2026-05-01") "past series" [ series 4 ] "";
  expect "independent UID preserved" (List.map (fun e -> e.uid)) [
    series 2; timed ~uid:"talk" "20260307T121500Z" "20260307T131500Z" [] ] "lab lab talk";
  check "metadata preserved on transparent instances" (fun () ->
    let events = ok (import [ lab first [ daily 2; "SUMMARY:Lunch\\, optional"; "DESCRIPTION:Bring food";
      "LOCATION:Room 2"; "STATUS:TENTATIVE"; "TRANSP:TRANSPARENT" ] ]) in
    assert_equal 2 (List.length events);
    List.iter (fun e ->
      assert_equal ("lab", Some "Lunch, optional", Some "Bring food", Some "Room 2", Tentative, Transparent)
        (e.uid, e.summary, e.description, e.location, e.status, e.transparency)) events;
    equal [] (spans events));
  check_spans "monthly interval crosses midnight"
    [ timed "20260131T234500Z" "20260201T001500Z" [ rule "MONTHLY;COUNT=2" ] ]
    "20260131T234500Z/20260201T001500Z 20260331T234500Z/20260401T001500Z";
  check_starts "hourly interval preserves seconds" [
    timed "20260302T090017Z" "20260302T100017Z" [ rule "HOURLY;INTERVAL=3;COUNT=3" ]
  ] "20260302T090017Z 20260302T120017Z 20260302T150017Z";
  check_starts "bounded dense series" [ lab first [ rule "MINUTELY;INTERVAL=15;COUNT=3" ] ]
    "20260302T090000Z 20260302T091500Z 20260302T093000Z";
  check_spans "two-day all-day block" [ all_day [ "DTEND;VALUE=DATE:20260304"; weekly ] ]
    "20260302/20260304 20260309/20260311";
  check_starts "date-only UNTIL includes last day" [ all_day [ rule "WEEKLY;UNTIL=20260316" ] ]
    "20260302 20260309 20260316";
  check_starts "UTC UNTIL for a named zone after DST" [ new_york first "WEEKLY;UNTIL=20260309T130000Z" ]
    "20260302T140000Z 20260309T130000Z";
  check_spans "UTC conversion can change date"
    [ event [ "DTSTART;TZID=Asia/Taipei:20260302T001500"; "DTEND;TZID=Asia/Taipei:20260302T004500"; daily 2 ] ]
    "20260301T161500Z/20260301T164500Z 20260302T161500Z/20260302T164500Z";
  check_spans ~window:march2 "window end does not truncate duration"
    [ timed "20260302T230000Z" "20260303T010000Z" [ weekly ] ] "20260302T230000Z/20260303T010000Z";
  check_starts ~window:(window "2026-03-02T10:00:00Z" "2026-03-04T09:00:00Z") "sub-day window" [ series 4 ] "20260303T090000Z";
  expect "two series share a start time"
    (List.filter_map (fun e -> if stamp e.dtstart = start then Some e.uid else None))
    [ series 4; lab ~uid:"other" first [ daily 2 ] ] "lab other";
  check_starts ~window:(window "2026-03-03" "2026-03-04") "independent appointment outside window survives"
    [ lab ~uid:"archive" "20220101" []; series 4 ] "20220101T090000Z 20260303T090000Z";
  check_starts "EXDATE excludes only occurrence" [ lab first [ daily 1; "EXDATE:" ^ start ] ] "";
  check_starts ~window:(window "2026-03-10" "2026-03-11") "moved into window" [ series 4; moved ] "20260310T130000Z";
  check_spans ~window:(window "2026-03-03" "2026-03-04") "moved out of window" [ series 4; moved ] "";
  check_starts ~properties:[ "X-WR-TIMEZONE:America/New_York" ] "display timezone leaves floating dates in UTC"
    [ floating ] "20260302T090000Z 20260303T090000Z 20260304T090000Z 20260305T090000Z";
  check_spans "cancelled override without DTSTART" [ series 2; event [ instance; "STATUS:CANCELLED" ] ]
    "20260302T090000Z/20260302T100000Z";
  check "point at left boundary is included" (fun () ->
    let events = ok (import ~window:march2 [ event [ "DTSTART:20260302T000000Z"; daily 2 ] ]) in
    equal ["20260302T000000Z"] (starts events); assert_equal [None] (List.map (fun e -> e.dtend) events));
  check "invalid rule rejects entire export" (fun () ->
    rejected (import [ series 4; lab ~uid:"bad" first [ rule "NOPE" ] ]));
  check "blank UID" (fun () -> rejected (import [ lab ~uid:"" first [ daily 4 ] ]));
  check "bare VEVENT needs wrapper" (fun () ->
    rejected (ical_to_events ~window:broad ~utc:true (String.concat "\r\n" (series 4))));
  check_starts "override may appear before its master" [ moved; series 2 ] "20260302T090000Z 20260310T130000Z";
  check "invalid window" (fun () ->
    List.iter (fun window -> rejected (import ~window [ series 4 ]))
      [ window "2026-03-01" "2026-03-01"; window "2026-03-02" "2026-03-01" ]);
]

let advanced =
  let overnight = window "2026-03-02" "2026-03-04" in
  let custom_zone =
    [ "BEGIN:VTIMEZONE"; "TZID:Campus/Clock"; "BEGIN:STANDARD";
      "DTSTART:20000101T000000"; "TZOFFSETFROM:+0545"; "TZOFFSETTO:+0545";
      "END:STANDARD"; "END:VTIMEZONE" ] in
  [
    check_starts "daily hour and minute selectors"
      [ lab first [ rule "DAILY;BYHOUR=9,17;BYMINUTE=0,30;COUNT=5" ] ]
      "20260302T090000Z 20260302T093000Z 20260302T170000Z 20260302T173000Z 20260303T090000Z";
    check_starts "secondly interval crosses midnight"
      [ event [ "DTSTART:20260302T235958Z"; rule "SECONDLY;INTERVAL=2;COUNT=3" ] ]
      "20260302T235958Z 20260303T000000Z 20260303T000002Z";
    check_starts "penultimate day of each year"
      [ lab "20241230" [ rule "YEARLY;BYYEARDAY=-2;COUNT=3" ] ]
      "20241230T090000Z 20251230T090000Z 20261230T090000Z";
    (* Jan 4 belongs to week one. With a Sunday start, week one of 2025
       begins in 2024 while week one of 2026 starts on Jan 4 itself. *)
    check_starts "Sunday in week one may belong to December"
      [ lab "20241229" [ rule "YEARLY;BYWEEKNO=1;WKST=SU;BYDAY=SU;COUNT=3" ] ]
      "20241229T090000Z 20260104T090000Z 20270103T090000Z";
    check_starts "BYSETPOS is applied after hour and minute expansion"
      [ timed "20260302T160000Z" "20260302T170000Z"
          [ rule "DAILY;BYHOUR=9,16;BYMINUTE=0,30;BYSETPOS=-2;COUNT=3" ] ]
      "20260302T160000Z 20260303T160000Z 20260304T160000Z";
    check_spans "RDATE periods keep their own durations and explicit endpoints"
      [ lab first [ "RDATE;VALUE=PERIOD:20260303T090000Z/PT30M,20260304T090000Z/20260304T114500Z" ] ]
      "20260302T090000Z/20260302T100000Z 20260303T090000Z/20260303T093000Z 20260304T090000Z/20260304T114500Z";
    check_starts "UTC override identifies the same instance as a local TZID"
      [ new_york first "WEEKLY;COUNT=2"; timed "20260310T183000Z" "20260310T190000Z"
          [ "RECURRENCE-ID:20260309T130000Z" ] ]
      "20260302T140000Z 20260310T183000Z";
    (* An explicitly supplied DTSTART in the missing New York hour uses the
       offset before the jump. Its next daily start uses daylight time. *)
    check_starts "nonexistent local DTSTART at the spring transition"
      [ event [ "DTSTART;TZID=America/New_York:20260308T023000"; daily 2 ] ]
      "20260308T073000Z 20260309T063000Z";
    (* On Nov 1, 01:30 occurs twice. Choose the first instance, still EDT. *)
    check_starts "first of two 01:30 clocks at the fall transition"
      [ event [ "DTSTART;TZID=America/New_York:20261031T013000"; daily 3 ] ]
      "20261031T053000Z 20261101T053000Z 20261102T063000Z";
    check_starts ~properties:custom_zone ~window:overnight "export-defined time zone"
      [ event [ "DTSTART;TZID=Campus/Clock:20260302T090000"; daily 2 ] ]
      "20260302T031500Z 20260303T031500Z";
    (* IANA's Etc/GMT+7 is fixed at seven hours west of UTC. *)
    check_starts ~window:(window "2500-07-01" "2500-07-03") "fixed offset in 2500"
      [ event [ "DTSTART;TZID=Etc/GMT+7:25000701T120000"; daily 2 ] ]
      "25000701T190000Z 25000702T190000Z";
    check_starts ~properties:custom_zone ~window:(window "2500-07-01" "2500-07-03")
      "custom +05:45 definition in 2500"
      [ event [ "DTSTART;TZID=Campus/Clock:25000701T120000"; daily 2 ] ]
      "25000701T061500Z 25000702T061500Z";
    check_starts "sparse seconds across a whole year"
      [ event [ "DTSTART:20250101T000000Z";
          rule "SECONDLY;BYMONTH=1;BYMONTHDAY=1;BYHOUR=0;BYMINUTE=0;BYSECOND=0;COUNT=2" ] ]
      "20250101T000000Z 20260101T000000Z";
    check "unsupported bulk override rejects the whole calendar" (fun () ->
      rejected (import [ series 4; lab "20260310" [ "RECURRENCE-ID;RANGE=THISANDFUTURE:20260303T090000Z" ] ]));
  ]

let invalid =
  let dtstart = "DTSTART:" ^ start in
  [
    ("missing DTSTART", [daily 2]);
    ("mixed endpoint types", ["DTSTART;VALUE=DATE:20260302"; "DTEND:20260303T120000Z"]);
    ("end before start", [dtstart; "DTEND:20260301T090000Z"]);
    ("explicit zero length", [dtstart; "DTEND:" ^ start]);
    ("DTEND and DURATION", [dtstart; "DTEND:20260302T100000Z"; "DURATION:PT1H"]);
    ("missing FREQ", [dtstart; "RRULE:COUNT=2"]);
    ("two rules", [dtstart; daily 4; weekly]);
    ("nonpositive COUNT", [dtstart; daily 0]);
    ("nonpositive INTERVAL", [dtstart; rule "DAILY;INTERVAL=0"]);
    ("COUNT and UNTIL", [dtstart; rule "DAILY;UNTIL=20260304T090000Z;COUNT=2"]);
    ("date UNTIL on timed rule", [dtstart; rule "DAILY;UNTIL=20260304"]);
    ("zero month day", [dtstart; rule "MONTHLY;BYMONTHDAY=0;COUNT=2"]);
    ("invalid month", [dtstart; rule "YEARLY;BYMONTH=13;COUNT=2"]);
    ("unbounded dense series", [dtstart; rule "MINUTELY"]);
    ("oversize dense series", [dtstart; rule "MINUTELY;COUNT=10001"]);
    ("unknown zone", ["DTSTART;TZID=Test/Missing:20260302T090000"; daily 2]);
    ("deprecated EXRULE", [dtstart; daily 4; "EXRULE:FREQ=DAILY;COUNT=1"]);
  ]

let invalid_case (name, fields) =
  check ("reject " ^ name) (fun () -> rejected (import ~window:march2 [ series 4; event ~uid:"bad" fields ]))

let () =
  run_test_tt_main ("recurrence" >::: (List.map rule_case rules @ examples @ advanced @ List.map invalid_case invalid))
