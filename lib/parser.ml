module Raw = struct
  type transition = {
    read : string;
    to_state : string;
    write : string;
    action : string;
  }

  type spec = {
    name : string;
    alphabet : string list;
    blank : string;
    states : string list;
    initial : string;
    finals : string list;
    transitions : (string * transition list) list;
  }
end

let ( let* ) = Result.bind

let with_error_context prefix res =
  Result.map_error (fun e -> Printf.sprintf "%s: %s" prefix e) res

let result_list_map f lst =
  let rec aux acc = function
    | [] -> Ok (List.rev acc)
    | x :: xs ->
        let* y = f x in
        aux (y :: acc) xs
  in
  aux [] lst

let as_string (v : Yojson.Safe.t) =
  match v with `String s -> Ok s | _ -> Error "expected string"

let as_string_list (v : Yojson.Safe.t) =
  match v with
  | `List lst ->
      let rec aux acc = function
        | [] -> Ok (List.rev acc)
        | `String s :: xs -> aux (s :: acc) xs
        | _ -> Error "expected list of strings"
      in
      aux [] lst
  | _ -> Error "expected list"

let as_assoc (v : Yojson.Safe.t) =
  match v with `Assoc lst -> Ok lst | _ -> Error "expected object"

let field name assoc =
  match List.assoc_opt name assoc with
  | Some v -> Ok v
  | None -> Error (Printf.sprintf "missing field: %s" name)

let string_field name assoc =
  let* v = field name assoc in
  with_error_context (Printf.sprintf "field %S" name) (as_string v)

let string_list_field name assoc =
  let* v = field name assoc in
  with_error_context (Printf.sprintf "field %S" name) (as_string_list v)

let parse_transition v =
  let* assoc = as_assoc v in
  let* read = string_field "read" assoc in
  let* to_state = string_field "to_state" assoc in
  let* write = string_field "write" assoc in
  let* action = string_field "action" assoc in
  Ok Raw.{ read; to_state; write; action }

let parse_transitions v =
  let* assoc = as_assoc v in
  result_list_map
    (fun (state, value) ->
      with_error_context
        (Printf.sprintf "transitions for state %S" state)
        (match value with
        | `List transitions ->
            let* parsed = result_list_map parse_transition transitions in
            Ok (state, parsed)
        | _ -> Error "expected list of transitions"))
    assoc

let parse_raw_spec v =
  let* assoc = as_assoc v in
  let* name = string_field "name" assoc in
  let* alphabet = string_list_field "alphabet" assoc in
  let* blank = string_field "blank" assoc in
  let* states = string_list_field "states" assoc in
  let* initial = string_field "initial" assoc in
  let* finals = string_list_field "finals" assoc in
  let* transitions_v = field "transitions" assoc in
  let* transitions =
    with_error_context "field \"transitions\"" (parse_transitions transitions_v)
  in
  Ok Raw.{ name; alphabet; blank; states; initial; finals; transitions }

let parse_spec s =
  match Yojson.Safe.from_string s with
  | exception Yojson.Json_error e -> Error ("JSON parse error: " ^ e)
  | json -> parse_raw_spec json

let load_spec filename =
  match Yojson.Safe.from_file filename with
  | exception Yojson.Json_error e -> Error ("JSON parse error: " ^ e)
  | exception Sys_error e -> Error ("cannot read file: " ^ e)
  | json -> parse_raw_spec json
