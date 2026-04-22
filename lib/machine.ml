type t = { spec : Spec.t; tape : Tape.t; state : Spec.state }
type final_result = Halted of t | Blocked of t
type step_result = Running of t | Stop of final_result

let ( let* ) = Result.bind

let make ~spec ~input =
  let* tape = Tape.make input in
  Ok { spec; tape; state = spec.initial }

let tape { tape; _ } = tape
let state { state; _ } = state
let spec { spec; _ } = spec

let show { spec; tape; state } =
  let tape_str = Tape.to_string ~min_width:20 ~blank:spec.blank tape in
  Printf.sprintf "%s state=%s" tape_str state

let step ({ spec; tape; state } as machine) =
  if Spec.is_final state spec then Stop (Halted machine)
  else
    let read = Tape.read tape in
    match Spec.find_transition ~state ~read spec with
    | None -> Stop (Blocked machine)
    | Some { action; to_state; write } ->
        let tape_after_write = Tape.write write tape in
        let tape_after_action =
          match action with
          | Spec.Left -> Tape.move_left ~blank:spec.blank tape_after_write
          | Spec.Right -> Tape.move_right ~blank:spec.blank tape_after_write
        in
        let updated =
          { machine with tape = tape_after_action; state = to_state }
        in
        if Spec.is_final to_state spec then Stop (Halted updated)
        else Running updated

let run ?(on_step = fun _ -> ()) machine =
  let rec loop m =
    on_step m;
    match step m with Running m' -> loop m' | Stop final -> final
  in
  loop machine
