type t = { blank : char; left : char list; head : char; right : char list }

let make ~blank input =
  match String.to_seq input |> List.of_seq with
  | [] -> { blank; left = []; head = blank; right = [] }
  | x :: xs -> { blank; left = []; head = x; right = xs }

let read { head; _ } = head
let write char tape = { tape with head = char }

let move_left tape =
  match tape.left with
  | [] -> { tape with head = tape.blank; right = tape.head :: tape.right }
  | x :: xs ->
      { tape with left = xs; head = x; right = tape.head :: tape.right }

let move_right tape =
  match tape.right with
  | [] -> { tape with head = tape.blank; left = tape.head :: tape.left }
  | x :: xs -> { tape with left = tape.head :: tape.left; head = x; right = xs }

let to_string ~width tape =
  let blank = tape.blank in
  let rec take n list =
    if n <= 0 then []
    else match list with [] -> [] | x :: xs -> x :: take (n - 1) xs
  in
  let rec drop n list =
    if n <= 0 then list
    else match list with [] -> [] | _ :: xs -> drop (n - 1) xs
  in
  let has_non_blank = List.exists (fun c -> c <> blank) in
  let chars_to_string chars = chars |> List.to_seq |> String.of_seq in
  let pad n = String.make (max 0 n) blank in
  let left_count = max 0 ((width - 1) / 2) in
  let right_count = max 0 (width - 1 - left_count) in
  let left_visible = take left_count tape.left in
  let right_visible = take right_count tape.right in
  let left_str =
    pad (left_count - List.length left_visible)
    ^ (List.rev left_visible |> chars_to_string)
  in
  let right_str =
    chars_to_string right_visible ^ pad (right_count - List.length right_visible)
  in
  let head_str = String.make 1 tape.head in
  let content = Printf.sprintf "%s<%s>%s" left_str head_str right_str in
  let prefix = if has_non_blank (drop left_count tape.left) then "<" else " " in
  let suffix =
    if has_non_blank (drop right_count tape.right) then ">" else " "
  in
  prefix ^ "[" ^ content ^ "]" ^ suffix
