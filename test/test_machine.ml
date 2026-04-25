open Ft_turing

let blank = '.'

let make_spec ?(name = "test") ?(alphabet = [ '0'; '1'; '.' ])
    ?(states = [ "q0"; "q1"; "HALT" ]) ?(initial = "q0") ?(finals = [ "HALT" ])
    transitions =
  let trans_map = transitions |> List.to_seq |> Spec.TransitionMap.of_seq in
  Spec.
    { name; alphabet; blank; states; initial; finals; transitions = trans_map }

let make_machine ?(input = "0") spec =
  match Machine.make ~spec ~input with
  | Ok m -> m
  | Error e -> Alcotest.failf "Machine.make failed: %s" e

let test_run_halts () =
  let transitions =
    [
      (("q0", '1'), Spec.{ to_state = "q0"; write = '1'; action = Spec.Right });
      (("q0", '.'), Spec.{ to_state = "HALT"; write = '1'; action = Spec.Right });
    ]
  in
  let spec = make_spec transitions in
  let m = make_machine ~input:"11" spec in
  match Machine.run m with
  | Halted m' -> Alcotest.(check string) "final state" "HALT" (Machine.state m')
  | Blocked _ -> Alcotest.fail "expected Halted"

let test_run_blocks () =
  let spec = make_spec [] in
  let m = make_machine ~input:"0" spec in
  match Machine.run m with
  | Blocked m' ->
      Alcotest.(check string) "blocked state" "q0" (Machine.state m');
      Alcotest.(check char) "read char" '0' (Tape.read (Machine.tape m'))
  | Halted _ -> Alcotest.fail "expected Blocked"

let test_run_initial_is_final () =
  let spec = make_spec ~initial:"HALT" [] in
  let m = make_machine ~input:"0" spec in
  match Machine.run m with
  | Halted m' ->
      Alcotest.(check string) "state is HALT" "HALT" (Machine.state m')
  | Blocked _ -> Alcotest.fail "expected Halted"

let test_run_on_step_count () =
  let transitions =
    [
      (("q0", '1'), Spec.{ to_state = "q0"; write = '1'; action = Spec.Right });
      (("q0", '.'), Spec.{ to_state = "HALT"; write = '1'; action = Spec.Right });
    ]
  in
  let spec = make_spec transitions in
  let m = make_machine ~input:"111" spec in
  let count = ref 0 in
  let _ = Machine.run ~on_step:(fun _ _ -> incr count) m in
  Alcotest.(check int) "on_step called 4 times" 4 !count

let test_run_on_step_states_in_order () =
  let transitions =
    [
      (("q0", '0'), Spec.{ to_state = "q1"; write = '0'; action = Spec.Right });
      (("q1", '.'), Spec.{ to_state = "HALT"; write = '.'; action = Spec.Right });
    ]
  in
  let spec = make_spec transitions in
  let m = make_machine ~input:"0" spec in
  let states = ref [] in
  let _ =
    Machine.run m ~on_step:(fun m _ -> states := Machine.state m :: !states)
  in
  Alcotest.(check (list string)) "visited states" [ "q1"; "q0" ] !states

let test_run_writes_correct_char () =
  let transitions =
    [
      (("q0", '0'), Spec.{ to_state = "HALT"; write = 'X'; action = Spec.Right });
    ]
  in
  let spec = make_spec ~alphabet:[ '0'; '1'; '.'; 'X' ] transitions in
  let m = make_machine ~input:"0" spec in
  match Machine.run m with
  | Halted m' ->
      let tape = Machine.tape m' in
      let tape = Tape.move_left ~blank tape in
      Alcotest.(check char) "wrote 'X'" 'X' (Tape.read tape)
  | Blocked _ -> Alcotest.fail "expected Halted"

let test_run_move_left () =
  let transitions =
    [
      (("q0", '1'), Spec.{ to_state = "HALT"; write = '0'; action = Spec.Left });
    ]
  in
  let spec = make_spec transitions in
  let m = make_machine ~input:"1" spec in
  match Machine.run m with
  | Halted m' ->
      Alcotest.(check char)
        "head is blank after left extend" blank
        (Tape.read (Machine.tape m'))
  | Blocked _ -> Alcotest.fail "expected Halted"

let test_run_transition_to_final_halts () =
  let transitions =
    [
      (("q0", '0'), Spec.{ to_state = "HALT"; write = '1'; action = Spec.Right });
    ]
  in
  let spec = make_spec transitions in
  let m = make_machine ~input:"0" spec in
  match Machine.run m with
  | Halted m' ->
      Alcotest.(check string) "reached HALT" "HALT" (Machine.state m')
  | Blocked _ -> Alcotest.fail "expected Halted"

let test_make_input_char_not_in_alphabet () =
  let spec = make_spec [] in
  match Machine.make ~spec ~input:"0Z1" with
  | Ok _ -> Alcotest.fail "expected Error for char not in alphabet"
  | Error _ -> ()

let test_make_input_contains_blank () =
  let spec = make_spec [] in
  match Machine.make ~spec ~input:"0.1" with
  | Ok _ -> Alcotest.fail "expected Error for blank character in input"
  | Error _ -> ()

let suite =
  ( "machine",
    [
      Alcotest.test_case "run halts" `Quick test_run_halts;
      Alcotest.test_case "run blocks" `Quick test_run_blocks;
      Alcotest.test_case "run initial is final" `Quick test_run_initial_is_final;
      Alcotest.test_case "run on_step call count" `Quick test_run_on_step_count;
      Alcotest.test_case "run on_step states in order" `Quick
        test_run_on_step_states_in_order;
      Alcotest.test_case "run writes correct char" `Quick
        test_run_writes_correct_char;
      Alcotest.test_case "run move_left extends tape" `Quick test_run_move_left;
      Alcotest.test_case "run transition to final halts" `Quick
        test_run_transition_to_final_halts;
      Alcotest.test_case "make rejects input with char not in alphabet" `Quick
        test_make_input_char_not_in_alphabet;
      Alcotest.test_case "make rejects input containing blank" `Quick
        test_make_input_contains_blank;
    ] )
