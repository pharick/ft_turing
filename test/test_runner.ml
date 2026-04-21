open Ft_turing

let blank = '.'

let make_machine ?(name = "test") ?(alphabet = [ '0'; '1'; '.' ])
    ?(states = [ "q0"; "q1"; "HALT" ]) ?(initial = "q0") ?(finals = [ "HALT" ])
    transitions =
  let open Machine in
  let trans_map =
    List.fold_left
      (fun acc ((st, rd), tr) -> TransitionMap.add (st, rd) tr acc)
      TransitionMap.empty transitions
  in
  { name; alphabet; blank; states; initial; finals; transitions = trans_map }

let is_running = function Runner.Running _ -> true | _ -> false
let is_halted = function Runner.Finished (Halted _) -> true | _ -> false
let is_blocked = function Runner.Finished (Blocked _) -> true | _ -> false

let unwrap_state = function
  | Runner.Running r | Runner.Finished (Halted r) -> r
  | Runner.Finished (Blocked _) -> failwith "no runner state in Blocked"

(* step on a final state immediately halts *)
let test_step_halts_on_final_state () =
  let machine = make_machine [] in
  let runner = Runner.{ tape = Tape.make "0"; state = "HALT" } in
  let result = Runner.step machine runner in
  Alcotest.(check bool) "is halted" true (is_halted result);
  let r = unwrap_state result in
  Alcotest.(check string) "state unchanged" "HALT" r.Runner.state;
  Alcotest.(check char) "tape unchanged" '0' (Tape.read r.Runner.tape)

(* step with no matching transition returns Blocked *)
let test_step_blocked_no_transition () =
  let machine = make_machine [] in
  let runner = Runner.{ tape = Tape.make "0"; state = "q0" } in
  let result = Runner.step machine runner in
  Alcotest.(check bool) "is blocked" true (is_blocked result);
  match result with
  | Runner.Finished (Blocked (ch, st)) ->
      Alcotest.(check char) "read char" '0' ch;
      Alcotest.(check string) "blocked state" "q0" st
  | _ -> Alcotest.fail "expected Blocked"

(* step writes, moves right, transitions to non-final state -> Running *)
let test_step_running_move_right () =
  let transitions =
    [
      ( ("q0", '0'),
        Machine.{ to_state = "q1"; write = '1'; action = Machine.Right } );
    ]
  in
  let machine = make_machine transitions in
  let runner = Runner.{ tape = Tape.make "00"; state = "q0" } in
  let result = Runner.step machine runner in
  Alcotest.(check bool) "is running" true (is_running result);
  let r = unwrap_state result in
  Alcotest.(check string) "moved to q1" "q1" r.Runner.state;
  Alcotest.(check char) "head is next char" '0' (Tape.read r.Runner.tape)

(* step writes, moves left *)
let test_step_running_move_left () =
  let transitions =
    [
      ( ("q0", '1'),
        Machine.{ to_state = "q1"; write = '0'; action = Machine.Left } );
    ]
  in
  let machine = make_machine transitions in
  let tape = Tape.make "01" in
  let tape = Tape.move_right tape blank in
  let runner = Runner.{ tape; state = "q0" } in
  let result = Runner.step machine runner in
  Alcotest.(check bool) "is running" true (is_running result);
  let r = unwrap_state result in
  Alcotest.(check string) "moved to q1" "q1" r.Runner.state;
  Alcotest.(check char) "head moved left to '0'" '0' (Tape.read r.Runner.tape)

(* step that transitions directly to a final state returns Halted *)
let test_step_halts_on_transition_to_final () =
  let transitions =
    [
      ( ("q0", '0'),
        Machine.{ to_state = "HALT"; write = '1'; action = Machine.Right } );
    ]
  in
  let machine = make_machine transitions in
  let runner = Runner.{ tape = Tape.make "0"; state = "q0" } in
  let result = Runner.step machine runner in
  Alcotest.(check bool) "is halted" true (is_halted result);
  let r = unwrap_state result in
  Alcotest.(check string) "reached HALT" "HALT" r.Runner.state

(* step writes the correct character *)
let test_step_writes_correct_char () =
  let transitions =
    [
      ( ("q0", '0'),
        Machine.{ to_state = "HALT"; write = 'X'; action = Machine.Right } );
    ]
  in
  let machine = make_machine transitions in
  let runner = Runner.{ tape = Tape.make "0"; state = "q0" } in
  let result = Runner.step machine runner in
  let r = unwrap_state result in
  let tape = Tape.move_left r.Runner.tape blank in
  Alcotest.(check char) "wrote 'X'" 'X' (Tape.read tape)

(* multi-step: append '1' to a unary string *)
let test_multi_step_simple_program () =
  let transitions =
    [
      ( ("q0", '1'),
        Machine.{ to_state = "q0"; write = '1'; action = Machine.Right } );
      ( ("q0", '.'),
        Machine.{ to_state = "HALT"; write = '1'; action = Machine.Right } );
    ]
  in
  let machine = make_machine transitions in
  let runner = Runner.{ tape = Tape.make "11"; state = "q0" } in
  (* step 1: read '1', stay q0, move right *)
  let result = Runner.step machine runner in
  Alcotest.(check bool) "step 1 running" true (is_running result);
  (* step 2: read '1', stay q0, move right *)
  let result = Runner.step machine (unwrap_state result) in
  Alcotest.(check bool) "step 2 running" true (is_running result);
  (* step 3: read '.', write '1', go HALT *)
  let result = Runner.step machine (unwrap_state result) in
  Alcotest.(check bool) "step 3 halted" true (is_halted result)

(* move left from start of tape extends with blank *)
let test_step_move_left_extends_tape () =
  let transitions =
    [
      ( ("q0", '0'),
        Machine.{ to_state = "q1"; write = '0'; action = Machine.Left } );
    ]
  in
  let machine = make_machine transitions in
  let runner = Runner.{ tape = Tape.make "0"; state = "q0" } in
  let result = Runner.step machine runner in
  let r = unwrap_state result in
  Alcotest.(check char)
    "head is blank after left extend" blank (Tape.read r.Runner.tape)

(* move right past end extends with blank *)
let test_step_move_right_extends_tape () =
  let transitions =
    [
      ( ("q0", '0'),
        Machine.{ to_state = "q1"; write = '0'; action = Machine.Right } );
    ]
  in
  let machine = make_machine transitions in
  let runner = Runner.{ tape = Tape.make "0"; state = "q0" } in
  let result = Runner.step machine runner in
  let r = unwrap_state result in
  Alcotest.(check char)
    "head is blank after right extend" blank (Tape.read r.Runner.tape)

(* run: halts after processing full tape *)
let test_run_halts () =
  let transitions =
    [
      ( ("q0", '1'),
        Machine.{ to_state = "q0"; write = '1'; action = Machine.Right } );
      ( ("q0", '.'),
        Machine.{ to_state = "HALT"; write = '1'; action = Machine.Right } );
    ]
  in
  let machine = make_machine transitions in
  let result = Runner.run machine (Tape.make "11") ~on_step:(fun _ -> ()) in
  match result with
  | Runner.Halted r ->
      Alcotest.(check string) "final state" "HALT" r.Runner.state
  | Runner.Blocked _ -> Alcotest.fail "expected Halted"

(* run: blocks when no transition available *)
let test_run_blocks () =
  let machine = make_machine [] in
  let result = Runner.run machine (Tape.make "0") ~on_step:(fun _ -> ()) in
  match result with
  | Runner.Blocked (ch, st) ->
      Alcotest.(check char) "read char" '0' ch;
      Alcotest.(check string) "blocked state" "q0" st
  | Runner.Halted _ -> Alcotest.fail "expected Blocked"

(* run: on_step is called for every state visited *)
let test_run_on_step_called () =
  let transitions =
    [
      ( ("q0", '1'),
        Machine.{ to_state = "q0"; write = '1'; action = Machine.Right } );
      ( ("q0", '.'),
        Machine.{ to_state = "HALT"; write = '1'; action = Machine.Right } );
    ]
  in
  let machine = make_machine transitions in
  let count = ref 0 in
  let _ = Runner.run machine (Tape.make "111") ~on_step:(fun _ -> incr count) in
  Alcotest.(check int) "on_step called 4 times" 4 !count

(* run: on_step receives correct states in order *)
let test_run_on_step_states () =
  let transitions =
    [
      ( ("q0", '0'),
        Machine.{ to_state = "q1"; write = '0'; action = Machine.Right } );
      ( ("q1", '.'),
        Machine.{ to_state = "HALT"; write = '.'; action = Machine.Right } );
    ]
  in
  let machine = make_machine ~states:[ "q0"; "q1"; "HALT" ] transitions in
  let states = ref [] in
  let _ =
    Runner.run machine (Tape.make "0") ~on_step:(fun r ->
        states := r.Runner.state :: !states)
  in
  Alcotest.(check (list string)) "visited states" [ "q1"; "q0" ] !states

(* run: initial state is final -> halts immediately, on_step called once *)
let test_run_initial_is_final () =
  let machine = make_machine ~initial:"HALT" [] in
  let count = ref 0 in
  let result =
    Runner.run machine (Tape.make "0") ~on_step:(fun _ -> incr count)
  in
  Alcotest.(check int) "on_step called once" 1 !count;
  match result with
  | Runner.Halted r ->
      Alcotest.(check string) "state is HALT" "HALT" r.Runner.state
  | Runner.Blocked _ -> Alcotest.fail "expected Halted"

let suite =
  ( "runner",
    [
      Alcotest.test_case "halts on final state" `Quick
        test_step_halts_on_final_state;
      Alcotest.test_case "blocked when no transition" `Quick
        test_step_blocked_no_transition;
      Alcotest.test_case "running with move right" `Quick
        test_step_running_move_right;
      Alcotest.test_case "running with move left" `Quick
        test_step_running_move_left;
      Alcotest.test_case "halts on transition to final" `Quick
        test_step_halts_on_transition_to_final;
      Alcotest.test_case "writes correct char" `Quick
        test_step_writes_correct_char;
      Alcotest.test_case "multi-step simple program" `Quick
        test_multi_step_simple_program;
      Alcotest.test_case "move left extends tape" `Quick
        test_step_move_left_extends_tape;
      Alcotest.test_case "move right extends tape" `Quick
        test_step_move_right_extends_tape;
      Alcotest.test_case "run halts" `Quick test_run_halts;
      Alcotest.test_case "run blocks" `Quick test_run_blocks;
      Alcotest.test_case "run on_step called" `Quick test_run_on_step_called;
      Alcotest.test_case "run on_step states" `Quick test_run_on_step_states;
      Alcotest.test_case "run initial is final" `Quick test_run_initial_is_final;
    ] )
