type t = { left : char list; head : char; right : char list }

let read { head; _ } = head
let write tape char = { tape with head = char }

let move_left tape blank =
  match tape.left with
  | [] -> { tape with head = blank; right = tape.head :: tape.right }
  | x :: xs -> { left = xs; head = x; right = tape.head :: tape.right }

let move_right tape blank =
  match tape.right with
  | [] -> { tape with head = blank; left = tape.head :: tape.left }
  | x :: xs -> { left = tape.head :: tape.left; head = x; right = xs }

let make init_string =
  match String.to_seq init_string |> List.of_seq with
  | [] -> raise (Invalid_argument "Initial string cannot be empty")
  | x :: xs -> { left = []; head = x; right = xs }

let to_string min_width blank tape =
  let chars_to_string chars = chars |> List.to_seq |> String.of_seq in
  let left_str = tape.left |> List.rev |> chars_to_string in
  let right_str = tape.right |> chars_to_string in
  let head_str = String.make 1 tape.head in
  let content = Printf.sprintf "%s<%s>%s" left_str head_str right_str in
  let padding =
    String.make (max 0 (min_width + 2 - String.length content)) blank
  in
  "[" ^ content ^ padding ^ "]"
