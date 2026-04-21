type t = { tape : Tape.t; state : Machine.state }
type final_result = Halted of t | Blocked of (char * Machine.state)
type step_result = Running of t | Finished of final_result

let step machine { tape; state } =
  if Machine.is_final machine state then Finished (Halted { tape; state })
  else
    let read = Tape.read tape in
    match Machine.find_transition machine state read with
    | None -> Finished (Blocked (read, state))
    | Some { action; to_state; write } ->
        let tape_after_write = Tape.write tape write in
        let tape_after_action =
          match action with
          | Machine.Left -> Tape.move_left tape_after_write machine.blank
          | Machine.Right -> Tape.move_right tape_after_write machine.blank
        in
        let new_s = { tape = tape_after_action; state = to_state } in
        if Machine.is_final machine to_state then Finished (Halted new_s)
        else Running new_s

let run machine tape ~on_step =
  let rec loop s =
    on_step s;
    match step machine s with Running s' -> loop s' | Finished res -> res
  in
  loop { tape; state = machine.initial }
