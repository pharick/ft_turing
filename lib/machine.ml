type t = { spec : Spec.t; tape : Tape.t; state : Spec.state }
type final_result = Halted of t | Blocked of t

let ( let* ) = Result.bind

let make ~spec ~input =
  let* input = Spec.check_input spec input in
  Ok { spec; tape = Tape.make ~blank:spec.blank input; state = spec.initial }

let tape { tape; _ } = tape
let state { state; _ } = state
let spec { spec; _ } = spec

let show { spec; tape; state } =
  let tape_str = Tape.to_string ~min_width:20 ~blank:spec.blank tape in
  Printf.sprintf "%s state=%s" tape_str state

let apply_transition ({ spec; tape; _ } as m) Spec.{ action; to_state; write } =
  let tape = Tape.write write tape in
  let tape =
    match action with
    | Spec.Left -> Tape.move_left ~blank:spec.blank tape
    | Spec.Right -> Tape.move_right ~blank:spec.blank tape
  in
  { m with tape; state = to_state }

let run ?(on_step = fun _ _ -> ()) machine =
  let rec loop ({ spec; tape; state } as m) =
    if Spec.is_final state spec then Halted m
    else
      let read = Tape.read tape in
      match Spec.find_transition ~state ~read spec with
      | None -> Blocked m
      | Some transition ->
          on_step m transition;
          loop (apply_transition m transition)
  in
  loop machine
