type t = { tape : Tape.t; state : Machine.state }
type final_result = Halted of t | Blocked of (char * Machine.state)
type step_result = Running of t | Finished of final_result

val step : Machine.t -> t -> step_result
val run : Machine.t -> Tape.t -> on_step:(t -> unit) -> final_result
