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
