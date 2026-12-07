open Notty

(** The layout every screen is drawn inside: a title bar on the first row, the
    screen's own content in the middle, then a message line and a bar of key
    hints on the last two rows. *)

type t = {
  status : string;  (** Right side of the title bar, such as the user's name. *)
  message : string;  (** The latest result or error; may be empty. *)
  hints : (string * string) list;  (** Keys and what they do: [("q", "Quit")]. *)
}

(** [body_height height] is the rows left for a screen's content once the title
    bar, message line and hint bar are drawn. *)
let body_height height = max 0 (height - 3)

(** [plain text] is [text] made safe to draw. Notty rejects control characters
    and invalid UTF-8, and a server error or file path can contain either. *)
let plain text =
  let valid = String.is_valid_utf_8 text in
  String.map
    (fun c ->
      let code = Char.code c in
      if code < 0x20 || code = 0x7f then ' '
      else if code >= 0x80 && not valid then '?'
      else c)
    text

let bar_style = A.(fg black ++ bg cyan)

(* Crop or pad [image] to exactly [width] by [rows], keeping its top-left. *)
let fit ~width ~rows image =
  I.vsnap ~align:`Top rows (I.hsnap ~align:`Left width image)

(* A filled row with [left] and [right] at its two edges. *)
let bar ~width left right =
  let right = I.hsnap ~align:`Right width (I.string bar_style right) in
  let fill = I.char bar_style ' ' width 1 in
  I.(string bar_style left </> right </> fill) |> fit ~width ~rows:1

let hint (key, label) =
  I.(
    string A.(st bold) (" " ^ plain key ^ " ")
    <|> string bar_style (plain label ^ " "))

(** [render ~width ~height frame body] draws [body] inside the layout. The
    result is always exactly [width] by [height]; whatever does not fit is
    cropped. *)
let render ~width ~height frame body =
  I.vcat
    [
      bar ~width " When3Meet" (plain frame.status ^ " ");
      fit ~width ~rows:(body_height height) body;
      fit ~width ~rows:1 (I.string A.empty (" " ^ plain frame.message));
      fit ~width ~rows:1 (I.hcat (List.map hint frame.hints));
    ]
  |> fit ~width ~rows:height
