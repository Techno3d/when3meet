(** Helpers shared by the tests of the full-screen client. *)

(** [row_text image row] is one row of [image] as a terminal without colours
    would show it. *)
let row_text image row =
  let width = Notty.I.width image in
  let buffer = Buffer.create width in
  Notty.Render.to_buffer buffer Notty.Cap.dumb (0, row) (width, 1) image;
  Buffer.contents buffer

(** [screen_text image] is every row of [image], one per line. *)
let screen_text image =
  String.concat "\n" (List.init (Notty.I.height image) (row_text image))

let contains text part =
  let n = String.length part in
  let rec search i =
    i + n <= String.length text && (String.sub text i n = part || search (i + 1))
  in
  search 0

let assert_contains text part =
  OUnit2.assert_bool
    (Printf.sprintf "expected %S in %S" part text)
    (contains text part)

let assert_text = OUnit2.assert_equal ~printer:(Printf.sprintf "%S")
let assert_int = OUnit2.assert_equal ~printer:string_of_int

(** A key press with no modifier, as the terminal reports it. *)
let key k : Notty.Unescape.key = (k, [])

(** The key presses that type [text]. *)
let typing text =
  List.map (fun c -> key (`ASCII c)) (List.of_seq (String.to_seq text))
