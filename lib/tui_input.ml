open Notty

(** A one-line text box. The value holds the text and where the cursor is;
    [handle] applies one key press and [render] draws it. Nothing here reads
    input or touches the terminal. *)

type t = {
  before : string list;
      (** The characters left of the cursor, nearest first. *)
  after : string list;  (** The characters from the cursor onwards. *)
}
(** Each list element is one character, encoded as UTF-8. *)

let empty = { before = []; after = [] }

(* Split valid UTF-8 text into its characters. *)
let characters text =
  let rec split i acc =
    if i >= String.length text then List.rev acc
    else
      let n = Uchar.utf_decode_length (String.get_utf_8_uchar text i) in
      split (i + n) (String.sub text i n :: acc)
  in
  split 0 []

(** [of_string text] is a box holding [text] with the cursor at the end.
    Characters that cannot be drawn are replaced as in {!Tui_frame.plain}. *)
let of_string text =
  { before = List.rev (characters (Tui_frame.plain text)); after = [] }

(** [text box] is what has been typed. *)
let text box = String.concat "" (List.rev_append box.before box.after)

(** [length box] is the number of characters typed. *)
let length box = List.length box.before + List.length box.after

(** [cursor box] is the number of characters left of the cursor. *)
let cursor box = List.length box.before

(* The text a key types, if it types any. *)
let typed = function
  | `ASCII c when c >= ' ' && c < '\x7f' -> Some (String.make 1 c)
  | `Uchar u when Uchar.to_int u >= 0xa0 ->
      let buffer = Buffer.create 4 in
      Buffer.add_utf_8_uchar buffer u;
      Some (Buffer.contents buffer)
  | _ -> None

(** [handle box key] is [box] after one key press: typing inserts at the cursor,
    Backspace and Delete remove a character, and the Left, Right, Home and End
    keys move the cursor. Any other key, including one pressed with Ctrl or
    Meta, leaves the box unchanged, so the caller can give keys such as Enter
    and Tab their own meaning. *)
let handle box ((key, mods) : Unescape.key) =
  if List.mem `Ctrl mods || List.mem `Meta mods then box
  else
    match (key, box) with
    | `Backspace, { before = _ :: before; _ } -> { box with before }
    | `Delete, { after = _ :: after; _ } -> { box with after }
    | `Arrow `Left, { before = c :: before; after } ->
        { before; after = c :: after }
    | `Arrow `Right, { before; after = c :: after } ->
        { before = c :: before; after }
    | `Home, _ -> { before = []; after = List.rev_append box.before box.after }
    | `End, _ -> { before = List.rev_append box.after box.before; after = [] }
    | _ -> (
        match typed key with
        | Some c -> { box with before = c :: box.before }
        | None -> box)

let field_style = A.(st underline)
let cursor_style = A.(st reverse)

(** [render ?mask ~focused ~width box] draws the box as one row exactly [width]
    columns wide. When [focused] the cursor is highlighted. When the text is
    longer than the box it scrolls so the cursor stays in view. With [mask]
    every character is drawn as [*], for passwords. Scrolling counts characters,
    so text with double-width characters may be cropped early. *)
let render ?(mask = false) ~focused ~width box =
  if width <= 0 then I.empty
  else
    let cursor = cursor box in
    let start = max 0 (cursor - width + 1) in
    (* The extra cell gives the cursor somewhere to sit after the last
       character. *)
    let cells = List.rev_append box.before box.after @ [ " " ] in
    let cell i c =
      if i < start || i >= start + width then I.empty
      else
        let style =
          if focused && i = cursor then cursor_style else field_style
        in
        I.string style (if mask && i < List.length cells - 1 then "*" else c)
    in
    let fill = I.char field_style ' ' width 1 in
    I.hsnap ~align:`Left width I.(hcat (List.mapi cell cells) </> fill)
