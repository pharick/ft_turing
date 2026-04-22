type t
type final_result = Halted of t | Blocked of t

val make : spec:Spec.t -> input:string -> (t, string) result
val tape : t -> Tape.t
val state : t -> Spec.state
val spec : t -> Spec.t
val show : t -> string
val run : ?on_step:(t -> Spec.transition -> unit) -> t -> final_result
