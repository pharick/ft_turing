type state = string
type action = Left | Right
type transition = { to_state : state; write : char; action : action }
type transition_key = state * char

module TransitionMap = Map.Make (struct
  type t = transition_key

  let compare = compare
end)

type t = {
  name : string;
  alphabet : char list;
  blank : char;
  states : state list;
  initial : state;
  finals : state list;
  transitions : transition TransitionMap.t;
}

let is_final state spec = List.mem state spec.finals

let find_transition ~state ~read spec =
  let key = (state, read) in
  TransitionMap.find_opt key spec.transitions

let show_transition ~from_state ~read { to_state; write; action } =
  let action_to_string = function Left -> "LEFT" | Right -> "RIGHT" in
  Printf.sprintf "(%s, %c) -> (%s, %c, %s)" from_state read to_state write
    (action_to_string action)

let show { name; alphabet; blank; states; initial; finals; transitions } =
  let show_name_banner name =
    let star_line = String.make (String.length name + 4) '*' in
    Printf.sprintf "%s\n* %s *\n%s" star_line name star_line
  in
  let show_list f lst = "[ " ^ String.concat ", " (List.map f lst) ^ " ]" in
  String.concat "\n"
    [
      show_name_banner name;
      "Alphabet: " ^ show_list (Printf.sprintf "%c") alphabet;
      "States : " ^ show_list Fun.id states;
      "Initial : " ^ initial;
      "Finals : " ^ show_list Fun.id finals;
      TransitionMap.bindings transitions
      |> List.map (fun ((from_state, read), tr) ->
          show_transition ~from_state ~read tr)
      |> String.concat "\n";
    ]

module Validator = struct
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

  let string_to_char s =
    if String.length s = 1 then Ok s.[0]
    else Error (Printf.sprintf "expected single character, got %S" s)

  let parse_action s =
    match String.lowercase_ascii s with
    | "left" -> Ok Left
    | "right" -> Ok Right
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

  let convert_transition ~states ~alphabet (raw : Parser.Raw.transition) =
    let* read = with_error_context "read" (string_to_char raw.read) in
    let* read = with_error_context "read" (ensure_char_in alphabet read) in
    let* write = with_error_context "write" (string_to_char raw.write) in
    let* write = with_error_context "write" (ensure_char_in alphabet write) in
    let* to_state =
      with_error_context "to_state" (validate_state raw.to_state states)
    in
    let* action = with_error_context "action" (parse_action raw.action) in
    Ok (read, { to_state; write; action })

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
        if TransitionMap.mem key acc then
          let st, c = key in
          Error
            (Printf.sprintf "duplicate transition for state %S, read %C" st c)
        else Ok (TransitionMap.add key tr acc))
      (Ok TransitionMap.empty) all_pairs

  let make_from_raw (raw : Parser.Raw.spec) =
    let* alphabet = validate_alphabet raw.alphabet in
    let* blank = validate_blank raw.blank alphabet in
    let states = raw.states in
    let* () =
      if states = [] then Error "states list must not be empty"
      else if List.length states <> List.length (List.sort_uniq compare states)
      then Error "states list contains duplicates"
      else Ok ()
    in
    let* initial = validate_state raw.initial states in
    let* finals = validate_finals raw.finals states in
    let* transitions = convert_transitions ~states ~alphabet raw.transitions in
    Ok
      { name = raw.name; alphabet; blank; states; initial; finals; transitions }

  let check_input spec input =
    let check_char c =
      if c = spec.blank then
        Some (Printf.sprintf "input cannot contain the blank character %C" c)
      else
        match ensure_char_in spec.alphabet c with
        | Ok _ -> None
        | Error e -> Some e
    in
    match String.to_seq input |> Seq.find_map check_char with
    | None -> Ok input
    | Some e -> Error e
end

let make_from_raw = Validator.make_from_raw
let check_input = Validator.check_input
