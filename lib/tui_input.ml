open Notty

(** A one-line text box: the text typed so far and where the cursor is. *)

type t = {
  before : string list;  (** Characters left of the cursor, nearest first. *)
  after : string list;  (** Characters from the cursor onwards. *)
}
(** Splitting the text at the cursor makes every edit a change to the head of a
    list. Each element is one character, which may be several bytes of UTF-8. *)

let empty = { before = []; after = [] }
let text box = String.concat "" (List.rev_append box.before box.after)
let length box = List.length box.before + List.length box.after

(** [cursor box] is the number of characters left of the cursor. *)
let cursor box = List.length box.before

(* The character a key types, if it types one. *)
let typed = function
  | `ASCII c when c >= ' ' && c < '\x7f' -> Some (String.make 1 c)
  | `Uchar u when Uchar.to_int u >= 0xa0 ->
      let buffer = Buffer.create 4 in
      Buffer.add_utf_8_uchar buffer u;
      Some (Buffer.contents buffer)
  | _ -> None

(** [handle box key] is [box] after one key press. Typing inserts at the cursor;
    Backspace, Delete, Left, Right, Home and End edit and move as usual. Any
    other key leaves the box unchanged, so the caller can give Enter and Tab
    their own meaning. *)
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

(** [render ?mask ~focused ~width box] draws the box as one row exactly [width]
    columns wide, highlighting the cursor when [focused]. Long text scrolls to
    keep the cursor in view. With [mask] every character is drawn as [*]. *)
let render ?(mask = false) ~focused ~width box =
  if width <= 0 then I.empty
  else
    let field = A.(st underline) in
    let cursor = cursor box in
    let start = max 0 (cursor - width + 1) in
    let characters = List.rev_append box.before box.after in
    (* One extra cell, so the cursor can sit after the last character. *)
    let cell i c =
      if i < start || i >= start + width then I.empty
      else if focused && i = cursor then I.string A.(st reverse) c
      else I.string field c
    in
    let shown = List.map (fun c -> if mask then "*" else c) characters in
    let fill = I.char field ' ' width 1 in
    I.hsnap ~align:`Left width
      I.(hcat (List.mapi cell (shown @ [ " " ])) </> fill)
