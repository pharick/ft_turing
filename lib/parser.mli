module Raw : sig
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

val parse_spec : string -> (Raw.spec, string) result
val load_spec : string -> (Raw.spec, string) result
