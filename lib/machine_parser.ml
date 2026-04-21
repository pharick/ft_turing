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

module Raw = struct
  type transition = {
    read : string;
    to_state : string;
    write : string;
    action : string;
  }

  type machine = {
    name : string;
    alphabet : string list;
    blank : string;
    states : string list;
    initial : string;
    finals : string list;
    transitions : (string * transition list) list;
  }
end

module Parser = struct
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

  let parse_machine v =
    let* assoc = as_assoc v in
    let* name = string_field "name" assoc in
    let* alphabet = string_list_field "alphabet" assoc in
    let* blank = string_field "blank" assoc in
    let* states = string_list_field "states" assoc in
    let* initial = string_field "initial" assoc in
    let* finals = string_list_field "finals" assoc in
    let* transitions_v = field "transitions" assoc in
    let* transitions =
      with_error_context "field \"transitions\""
        (parse_transitions transitions_v)
    in
    Ok Raw.{ name; alphabet; blank; states; initial; finals; transitions }
end

module Validator = struct
  let string_to_char s =
    if String.length s = 1 then Ok s.[0]
    else Error (Printf.sprintf "expected single character, got %S" s)

  let parse_action s =
    match String.lowercase_ascii s with
    | "left" -> Ok Machine.Left
    | "right" -> Ok Machine.Right
    | _ -> Error (Printf.sprintf "invalid action: %S" s)

  let ensure_in ~show valid_values v =
    if List.mem v valid_values then Ok v
    else
      Error
        (Printf.sprintf "value %S not in expected set: [%s]" (show v)
           (String.concat ", " (valid_values |> List.map show)))

  let ensure_char_in valid_values c =
    ensure_in ~show:(Printf.sprintf "%c") valid_values c

  let ensure_string_in valid_values s = ensure_in ~show:Fun.id valid_values s

  let validate_alphabet alphabet =
    let* chars =
      with_error_context "alphabet" (result_list_map string_to_char alphabet)
    in
    if List.length chars = List.length (List.sort_uniq compare chars) then
      Ok chars
    else Error "alphabet contains duplicate characters"

  let validate_blank blank alphabet =
    let* char = with_error_context "blank" (string_to_char blank) in
    if List.mem char alphabet then Ok char
    else Error "blank character must be in the alphabet"

  let validate_state state states = ensure_string_in states state

  let validate_finals finals states =
    result_list_map
      (fun final ->
        with_error_context
          (Printf.sprintf "final state %S" final)
          (validate_state final states))
      finals

  let convert_transition ~states ~alphabet (raw : Raw.transition) =
    let* read = with_error_context "read" (string_to_char raw.read) in
    let* read = with_error_context "read" (ensure_char_in alphabet read) in
    let* write = with_error_context "write" (string_to_char raw.write) in
    let* write = with_error_context "write" (ensure_char_in alphabet write) in
    let* to_state =
      with_error_context "to_state" (validate_state raw.to_state states)
    in
    let* action = with_error_context "action" (parse_action raw.action) in
    Ok (read, Machine.{ to_state; write; action })

  let convert_transitions ~states ~alphabet raw_transitions =
    let* pairs_nested =
      result_list_map
        (fun (state, transitions) ->
          with_error_context
            (Printf.sprintf "transitions for state %S" state)
            (let* state = validate_state state states in
             let* converted =
               result_list_map
                 (convert_transition ~states ~alphabet)
                 transitions
             in
             Ok (List.map (fun (read, tr) -> ((state, read), tr)) converted)))
        raw_transitions
    in
    let all_pairs = List.concat pairs_nested in
    List.fold_left
      (fun acc_res (key, tr) ->
        let* acc = acc_res in
        if Machine.TransitionMap.mem key acc then
          let st, c = key in
          Error
            (Printf.sprintf "duplicate transition for state %S, read %C" st c)
        else Ok (Machine.TransitionMap.add key tr acc))
      (Ok Machine.TransitionMap.empty) all_pairs

  let validate_machine raw =
    let* alphabet = validate_alphabet raw.Raw.alphabet in
    let* blank = validate_blank raw.Raw.blank alphabet in
    let states = raw.Raw.states in
    let* () =
      if states = [] then Error "states list must not be empty"
      else if List.length states <> List.length (List.sort_uniq compare states)
      then Error "states list contains duplicates"
      else Ok ()
    in
    let* initial = validate_state raw.Raw.initial states in
    let* finals = validate_finals raw.Raw.finals states in
    let* transitions =
      convert_transitions ~states ~alphabet raw.Raw.transitions
    in
    Ok
      Machine.
        {
          name = raw.Raw.name;
          alphabet;
          blank;
          states;
          initial;
          finals;
          transitions;
        }
end

let parse_machine s =
  match Yojson.Safe.from_string s with
  | exception Yojson.Json_error e -> Error ("JSON parse error: " ^ e)
  | json ->
      let* raw = Parser.parse_machine json in
      Validator.validate_machine raw

let load_machine filename =
  match Yojson.Safe.from_file filename with
  | exception Yojson.Json_error e -> Error ("JSON parse error: " ^ e)
  | exception Sys_error e -> Error ("cannot read file: " ^ e)
  | json ->
      let* raw = Parser.parse_machine json in
      Validator.validate_machine raw
