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

let is_final machine state = List.mem state machine.finals

let find_transition machine state read =
  let key = (state, read) in
  TransitionMap.find_opt key machine.transitions

let action_to_string = function Left -> "LEFT" | Right -> "RIGHT"

let show_transition (s, c) { to_state; write; action } =
  Printf.sprintf "(%s, %c) -> (%s, %c, %s)" s c to_state write
    (action_to_string action)

let show_machine_name_banner name =
  let star_line = String.make (String.length name + 4) '*' in
  Printf.sprintf "%s\n* %s *\n%s" star_line name star_line

let show machine =
  let show_list f lst = "[ " ^ String.concat ", " (List.map f lst) ^ " ]" in
  String.concat "\n"
    [
      show_machine_name_banner machine.name;
      "Alphabet: " ^ show_list (Printf.sprintf "%c") machine.alphabet;
      "States : " ^ show_list Fun.id machine.states;
      "Initial : " ^ machine.initial;
      "Finals : " ^ show_list Fun.id machine.finals;
      TransitionMap.bindings machine.transitions
      |> List.map (fun (key, tr) -> show_transition key tr)
      |> String.concat "\n";
    ]
