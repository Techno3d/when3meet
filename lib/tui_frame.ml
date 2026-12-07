open Notty

(** The fixed layout that every full-screen view is drawn inside: a title bar on
    the first row, the view's own content in the middle, then a message line and
    a bar of key hints on the last two rows. Nothing here reads input or touches
    the terminal, so the layout can be tested by inspecting the image. *)

type t = {
  status : string;
      (** Shown at the right of the title bar, such as the signed-in name. *)
  message : string;
      (** The latest result or error. Empty when there is nothing to say. *)
  hints : (string * string) list;
      (** Each key and what it does on this view, such as [("q", "Quit")]. *)
}

let title = "When3Meet"

(** Rows used by the title bar, message line and hint bar. *)
let chrome_rows = 3

(** [body_height height] is the number of rows left for a view's content in a
    terminal [height] rows tall. *)
let body_height height = max 0 (height - chrome_rows)

(** [plain text] is [text] made safe to draw on one line. Notty rejects control
    characters and invalid UTF-8, and text such as a server error or a file path
    can contain either. *)
let plain text =
  let valid = String.is_valid_utf_8 text in
  String.map
    (fun c ->
      let code = Char.code c in
      if code < 0x20 || code = 0x7f then ' '
      else if code >= 0x80 && not valid then '?'
      else c)
    text

let title_style = A.(fg black ++ bg cyan)
let key_style = A.(st bold)
let label_style = A.(fg black ++ bg cyan)

(* Crop or pad [image] to exactly [width] columns and [rows] rows, keeping its
   top-left corner. *)
let fit ~width ~rows image =
  I.vsnap ~align:`Top rows (I.hsnap ~align:`Left width image)

(* A filled row with [left] at the left edge and [right] at the right edge. When
   the terminal is too narrow for both, [left] is drawn over [right]. *)
let bar style ~width left right =
  (* [I.width] would shadow [width] inside [I.( ... )]. *)
  let right = I.hsnap ~align:`Right width (I.string style right) in
  let fill = I.char style ' ' width 1 in
  I.(string style left </> right </> fill) |> fit ~width ~rows:1

let hint (key, label) =
  I.(
    string key_style (" " ^ plain key ^ " ")
    <|> string label_style (plain label ^ " "))

(** [render ~width ~height frame body] draws [body] inside the layout for a
    terminal of the given size. The result is always exactly [width] by
    [height]: a [body] that is too large is cropped, and when the terminal is
    shorter than the layout the bottom rows are dropped first. *)
let render ~width ~height frame body =
  I.vcat
    [
      bar title_style ~width (" " ^ title) (plain frame.status ^ " ");
      fit ~width ~rows:(body_height height) body;
      fit ~width ~rows:1 (I.string A.empty (" " ^ plain frame.message));
      fit ~width ~rows:1 (I.hcat (List.map hint frame.hints));
    ]
  |> fit ~width ~rows:height
