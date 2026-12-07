open When3meet.Block_calendar

let () =
  (* Seven consecutive dates, Sunday through Saturday. *)
  let dates =
    [
      "2026-12-06";
      "2026-12-07";
      "2026-12-08";
      "2026-12-09";
      "2026-12-10";
      "2026-12-11";
      "2026-12-12";
    ]
  in

  (* Sample event on Monday from 10:00 AM to 11:00 AM. *)
  let events =
    [
      {
        starts = { date = "2026-12-07"; seconds = 10 * 3600 };
        ends = { date = "2026-12-07"; seconds = 11 * 3600 };
      };
    ]
  in

  let edits = Calendar_view.edit_week ~dates events in
  let busy = Calendar_view.busy_slots ~dates events edits in
  let clock seconds =
    Printf.sprintf "%02d:%02d" (seconds / 3600) (seconds / 60 mod 60)
  in
  List.iter
    (fun slot ->
      Printf.printf "%s  %s-%s\n" slot.starts.date
        (clock slot.starts.seconds)
        (clock slot.ends.seconds))
    busy
