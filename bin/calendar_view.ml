open Notty
open When3meet.Block_calendar
module Term = Notty_unix.Term

let show_calendar calendar =
  let term = Term.create () in
  Fun.protect
    ~finally:(fun () -> Term.release term)
    (fun () ->
      (* Keep the day headings visible while the time slots scroll. *)
      let header = I.vcrop 0 (I.height calendar - 1) calendar in
      let slots = I.vcrop 1 0 calendar in
      let footer = I.string A.empty "Up/Down: scroll   q: quit" in

      let rec loop offset =
        let _, height = Term.size term in
        let visible = max 0 (height - 2) in
        let total = I.height slots in
        let offset = max 0 (min offset (max 0 (total - visible))) in
        let bottom = max 0 (total - offset - visible) in
        let rows = I.vcrop offset bottom slots in
        Term.image term (I.vcat [ header; rows; footer ]);
        match Term.event term with
        | `End | `Key (`Escape, _) | `Key (`ASCII 'q', _) -> ()
        | `Key (`Arrow `Down, _) -> loop (offset + 1)
        | `Key (`Arrow `Up, _) -> loop (offset - 1)
        | _ -> loop offset
      in
      loop 0)

(** [show_week ~dates events] displays the week from 9 AM to midnight. [dates]
    contains seven consecutive YYYY-MM-DD dates, starting on Sunday. Press q or
    Escape to return to the caller. *)
let show_week ~dates events =
  render_week ~dates ~start_hour:9 ~end_hour:24 events |> show_calendar
