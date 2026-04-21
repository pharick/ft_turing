open Ft_turing

let contains_substring ~sub s =
  let len_sub = String.length sub in
  let len_s = String.length s in
  if len_sub > len_s then false
  else
    let rec aux i =
      if i > len_s - len_sub then false
      else if String.sub s i len_sub = sub then true
      else aux (i + 1)
    in
    aux 0

let result_testable ok_testable =
  Alcotest.testable
    (fun fmt r ->
      match r with
      | Ok v -> Fmt.pf fmt "Ok(%a)" (Alcotest.pp ok_testable) v
      | Error e -> Fmt.pf fmt "Error(%s)" e)
    (fun a b ->
      match (a, b) with
      | Ok a, Ok b -> Alcotest.equal ok_testable a b
      | Error a, Error b -> String.equal a b
      | _ -> false)

let is_ok = function Ok _ -> true | Error _ -> false
let is_error = function Ok _ -> false | Error _ -> true
let get_ok = function Ok v -> v | Error e -> failwith ("unexpected error: " ^ e)

let get_error = function
  | Ok _ -> failwith "expected error"
  | Error e -> e

let valid_json =
  {|{
    "name": "unary_sub",
    "alphabet": ["1", ".", "-", "="],
    "blank": ".",
    "states": ["scanright", "eraseone", "subone", "skip", "HALT"],
    "initial": "scanright",
    "finals": ["HALT"],
    "transitions": {
      "scanright": [
        { "read": ".", "to_state": "scanright", "write": ".", "action": "RIGHT" },
        { "read": "1", "to_state": "scanright", "write": "1", "action": "RIGHT" },
        { "read": "-", "to_state": "scanright", "write": "-", "action": "RIGHT" },
        { "read": "=", "to_state": "eraseone",  "write": ".", "action": "LEFT"  }
      ],
      "eraseone": [
        { "read": "1", "to_state": "subone", "write": "=", "action": "LEFT" },
        { "read": "-", "to_state": "HALT",   "write": ".", "action": "LEFT" }
      ],
      "subone": [
        { "read": "1", "to_state": "subone", "write": "1", "action": "LEFT" },
        { "read": "-", "to_state": "skip",   "write": "-", "action": "LEFT" }
      ],
      "skip": [
        { "read": ".", "to_state": "skip",       "write": ".", "action": "LEFT" },
        { "read": "1", "to_state": "scanright",  "write": ".", "action": "RIGHT" }
      ]
    }
  }|}

(* ---- parse_machine: valid input ---- *)

let test_parse_valid_machine () =
  let result = Machine_parser.parse_machine valid_json in
  Alcotest.(check bool) "parses successfully" true (is_ok result);
  let m = get_ok result in
  Alcotest.(check string) "name" "unary_sub" m.Machine.name;
  Alcotest.(check string) "initial" "scanright" m.Machine.initial;
  Alcotest.(check (list char))
    "alphabet" [ '1'; '.'; '-'; '=' ] m.Machine.alphabet;
  Alcotest.(check char) "blank" '.' m.Machine.blank;
  Alcotest.(check (list string))
    "states"
    [ "scanright"; "eraseone"; "subone"; "skip"; "HALT" ]
    m.Machine.states;
  Alcotest.(check (list string)) "finals" [ "HALT" ] m.Machine.finals

let test_parse_transitions_present () =
  let m = get_ok (Machine_parser.parse_machine valid_json) in
  let tr = Machine.find_transition m "scanright" '=' in
  Alcotest.(check bool) "transition exists" true (Option.is_some tr);
  let tr = Option.get tr in
  Alcotest.(check string) "to_state" "eraseone" tr.Machine.to_state;
  Alcotest.(check char) "write" '.' tr.Machine.write;
  Alcotest.(check bool) "action is LEFT" true (tr.Machine.action = Machine.Left)

(* ---- parse_machine: minimal valid machine ---- *)

let test_parse_minimal_machine () =
  let json =
    {|{
      "name": "min",
      "alphabet": ["a"],
      "blank": "a",
      "states": ["s0"],
      "initial": "s0",
      "finals": ["s0"],
      "transitions": {}
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "parses successfully" true (is_ok result);
  let m = get_ok result in
  Alcotest.(check string) "name" "min" m.Machine.name;
  Alcotest.(check (list char)) "alphabet" [ 'a' ] m.Machine.alphabet;
  Alcotest.(check int) "no transitions" 0
    (Machine.TransitionMap.cardinal m.Machine.transitions)

(* ---- JSON parse errors ---- *)

let test_parse_invalid_json () =
  let result = Machine_parser.parse_machine "not json" in
  Alcotest.(check bool) "is error" true (is_error result);
  let err = get_error result in
  Alcotest.(check bool) "mentions JSON" true (String.length err > 0)

let test_parse_empty_string () =
  let result = Machine_parser.parse_machine "" in
  Alcotest.(check bool) "is error" true (is_error result)

(* ---- missing fields ---- *)

let test_missing_name () =
  let json =
    {|{
      "alphabet": ["a"],
      "blank": "a",
      "states": ["s"],
      "initial": "s",
      "finals": ["s"],
      "transitions": {}
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result);
  let err = get_error result in
  Alcotest.(check bool) "mentions name" true
    (contains_substring ~sub:"name" err)

let test_missing_alphabet () =
  let json =
    {|{
      "name": "test",
      "blank": "a",
      "states": ["s"],
      "initial": "s",
      "finals": ["s"],
      "transitions": {}
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result);
  let err = get_error result in
  Alcotest.(check bool) "mentions alphabet" true
    (contains_substring ~sub:"alphabet" err)

let test_missing_transitions () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["a"],
      "blank": "a",
      "states": ["s"],
      "initial": "s",
      "finals": ["s"]
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result);
  let err = get_error result in
  Alcotest.(check bool) "mentions transitions" true
    (contains_substring ~sub:"transitions" err)

(* ---- wrong types ---- *)

let test_name_not_string () =
  let json =
    {|{
      "name": 42,
      "alphabet": ["a"],
      "blank": "a",
      "states": ["s"],
      "initial": "s",
      "finals": ["s"],
      "transitions": {}
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result)

let test_alphabet_not_list () =
  let json =
    {|{
      "name": "test",
      "alphabet": "abc",
      "blank": "a",
      "states": ["s"],
      "initial": "s",
      "finals": ["s"],
      "transitions": {}
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result)

let test_alphabet_contains_non_string () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["a", 1],
      "blank": "a",
      "states": ["s"],
      "initial": "s",
      "finals": ["s"],
      "transitions": {}
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result)

let test_top_level_not_object () =
  let result = Machine_parser.parse_machine "[1, 2, 3]" in
  Alcotest.(check bool) "is error" true (is_error result)

(* ---- validation errors ---- *)

let test_alphabet_multi_char () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["ab", "c"],
      "blank": "c",
      "states": ["s"],
      "initial": "s",
      "finals": ["s"],
      "transitions": {}
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result);
  let err = get_error result in
  Alcotest.(check bool) "mentions single character" true
    (contains_substring ~sub:"single character" err)

let test_alphabet_duplicates () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["a", "a"],
      "blank": "a",
      "states": ["s"],
      "initial": "s",
      "finals": ["s"],
      "transitions": {}
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result);
  let err = get_error result in
  Alcotest.(check bool) "mentions duplicate" true
    (contains_substring ~sub:"duplicate" err)

let test_blank_not_in_alphabet () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["a", "b"],
      "blank": "c",
      "states": ["s"],
      "initial": "s",
      "finals": ["s"],
      "transitions": {}
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result);
  let err = get_error result in
  Alcotest.(check bool) "mentions blank" true
    (contains_substring ~sub:"blank" err)

let test_blank_multi_char () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["a"],
      "blank": "ab",
      "states": ["s"],
      "initial": "s",
      "finals": ["s"],
      "transitions": {}
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result)

let test_empty_states () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["a"],
      "blank": "a",
      "states": [],
      "initial": "s",
      "finals": ["s"],
      "transitions": {}
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result);
  let err = get_error result in
  Alcotest.(check bool) "mentions empty" true
    (contains_substring ~sub:"empty" err)

let test_duplicate_states () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["a"],
      "blank": "a",
      "states": ["s", "s"],
      "initial": "s",
      "finals": ["s"],
      "transitions": {}
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result);
  let err = get_error result in
  Alcotest.(check bool) "mentions duplicates" true
    (contains_substring ~sub:"duplicate" err)

let test_initial_not_in_states () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["a"],
      "blank": "a",
      "states": ["s0"],
      "initial": "s1",
      "finals": ["s0"],
      "transitions": {}
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result)

let test_final_not_in_states () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["a"],
      "blank": "a",
      "states": ["s0"],
      "initial": "s0",
      "finals": ["unknown"],
      "transitions": {}
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result)

let test_transition_read_not_in_alphabet () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["a", "b"],
      "blank": "a",
      "states": ["s0", "s1"],
      "initial": "s0",
      "finals": ["s1"],
      "transitions": {
        "s0": [
          { "read": "z", "to_state": "s1", "write": "a", "action": "RIGHT" }
        ]
      }
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result)

let test_transition_write_not_in_alphabet () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["a", "b"],
      "blank": "a",
      "states": ["s0", "s1"],
      "initial": "s0",
      "finals": ["s1"],
      "transitions": {
        "s0": [
          { "read": "a", "to_state": "s1", "write": "z", "action": "RIGHT" }
        ]
      }
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result)

let test_transition_to_state_not_in_states () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["a", "b"],
      "blank": "a",
      "states": ["s0", "s1"],
      "initial": "s0",
      "finals": ["s1"],
      "transitions": {
        "s0": [
          { "read": "a", "to_state": "unknown", "write": "a", "action": "RIGHT" }
        ]
      }
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result)

let test_transition_invalid_action () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["a", "b"],
      "blank": "a",
      "states": ["s0", "s1"],
      "initial": "s0",
      "finals": ["s1"],
      "transitions": {
        "s0": [
          { "read": "a", "to_state": "s1", "write": "a", "action": "UP" }
        ]
      }
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result);
  let err = get_error result in
  Alcotest.(check bool) "mentions invalid action" true
    (contains_substring ~sub:"invalid action" err)

let test_transition_state_not_in_states () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["a"],
      "blank": "a",
      "states": ["s0"],
      "initial": "s0",
      "finals": ["s0"],
      "transitions": {
        "ghost": [
          { "read": "a", "to_state": "s0", "write": "a", "action": "RIGHT" }
        ]
      }
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result)

let test_duplicate_transition () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["a", "b"],
      "blank": "a",
      "states": ["s0", "s1"],
      "initial": "s0",
      "finals": ["s1"],
      "transitions": {
        "s0": [
          { "read": "a", "to_state": "s1", "write": "b", "action": "RIGHT" },
          { "read": "a", "to_state": "s0", "write": "a", "action": "LEFT" }
        ]
      }
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result);
  let err = get_error result in
  Alcotest.(check bool) "mentions duplicate transition" true
    (contains_substring ~sub:"duplicate transition" err)

(* ---- action case insensitivity ---- *)

let test_action_case_insensitive () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["a"],
      "blank": "a",
      "states": ["s0", "s1"],
      "initial": "s0",
      "finals": ["s1"],
      "transitions": {
        "s0": [
          { "read": "a", "to_state": "s1", "write": "a", "action": "left" }
        ]
      }
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "parses with lowercase action" true (is_ok result);
  let m = get_ok result in
  let tr = Machine.find_transition m "s0" 'a' in
  Alcotest.(check bool) "action is Left" true
    ((Option.get tr).Machine.action = Machine.Left)

(* ---- transition field errors ---- *)

let test_transition_missing_read () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["a"],
      "blank": "a",
      "states": ["s0", "s1"],
      "initial": "s0",
      "finals": ["s1"],
      "transitions": {
        "s0": [
          { "to_state": "s1", "write": "a", "action": "RIGHT" }
        ]
      }
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result)

let test_transition_not_list () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["a"],
      "blank": "a",
      "states": ["s0", "s1"],
      "initial": "s0",
      "finals": ["s1"],
      "transitions": {
        "s0": "not a list"
      }
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result)

let test_transitions_not_object () =
  let json =
    {|{
      "name": "test",
      "alphabet": ["a"],
      "blank": "a",
      "states": ["s0"],
      "initial": "s0",
      "finals": ["s0"],
      "transitions": [1, 2, 3]
    }|}
  in
  let result = Machine_parser.parse_machine json in
  Alcotest.(check bool) "is error" true (is_error result)

let suite =
  ( "machine_parser",
    [
      (* valid input *)
      Alcotest.test_case "parse valid machine" `Quick test_parse_valid_machine;
      Alcotest.test_case "transitions are present" `Quick
        test_parse_transitions_present;
      Alcotest.test_case "parse minimal machine" `Quick
        test_parse_minimal_machine;
      (* JSON errors *)
      Alcotest.test_case "invalid JSON" `Quick test_parse_invalid_json;
      Alcotest.test_case "empty string" `Quick test_parse_empty_string;
      (* missing fields *)
      Alcotest.test_case "missing name" `Quick test_missing_name;
      Alcotest.test_case "missing alphabet" `Quick test_missing_alphabet;
      Alcotest.test_case "missing transitions" `Quick test_missing_transitions;
      (* wrong types *)
      Alcotest.test_case "name not string" `Quick test_name_not_string;
      Alcotest.test_case "alphabet not list" `Quick test_alphabet_not_list;
      Alcotest.test_case "alphabet contains non-string" `Quick
        test_alphabet_contains_non_string;
      Alcotest.test_case "top level not object" `Quick test_top_level_not_object;
      (* validation *)
      Alcotest.test_case "alphabet multi-char" `Quick test_alphabet_multi_char;
      Alcotest.test_case "alphabet duplicates" `Quick test_alphabet_duplicates;
      Alcotest.test_case "blank not in alphabet" `Quick
        test_blank_not_in_alphabet;
      Alcotest.test_case "blank multi-char" `Quick test_blank_multi_char;
      Alcotest.test_case "empty states" `Quick test_empty_states;
      Alcotest.test_case "duplicate states" `Quick test_duplicate_states;
      Alcotest.test_case "initial not in states" `Quick
        test_initial_not_in_states;
      Alcotest.test_case "final not in states" `Quick test_final_not_in_states;
      Alcotest.test_case "transition read not in alphabet" `Quick
        test_transition_read_not_in_alphabet;
      Alcotest.test_case "transition write not in alphabet" `Quick
        test_transition_write_not_in_alphabet;
      Alcotest.test_case "transition to_state not in states" `Quick
        test_transition_to_state_not_in_states;
      Alcotest.test_case "transition invalid action" `Quick
        test_transition_invalid_action;
      Alcotest.test_case "transition state not in states" `Quick
        test_transition_state_not_in_states;
      Alcotest.test_case "duplicate transition" `Quick test_duplicate_transition;
      Alcotest.test_case "action case insensitive" `Quick
        test_action_case_insensitive;
      Alcotest.test_case "transition missing read field" `Quick
        test_transition_missing_read;
      Alcotest.test_case "transition not list" `Quick test_transition_not_list;
      Alcotest.test_case "transitions not object" `Quick
        test_transitions_not_object;
    ] )
