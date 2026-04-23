type state = string
type action = Left | Right
type transition = { to_state : state; write : char; action : action }
type transition_key = state * char

module TransitionMap : Map.S with type key = transition_key

type t = {
  name : string;
  alphabet : char list;
  blank : char;
  states : state list;
  initial : state;
  finals : state list;
  transitions : transition TransitionMap.t;
}

val is_final : state -> t -> bool
val find_transition : state:state -> read:char -> t -> transition option
val show_transition : from_state:state -> read:char -> transition -> string
val show : t -> string
val make_from_raw : Parser.Raw.spec -> (t, string) result
val check_input : t -> string -> (string, string) result
