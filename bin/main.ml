open Ft_turing

type anon_args = {
  mutable spec_filename : string option;
  mutable input : string option;
}

let usage_message = "usage: ft_turing [-h|--help] jsonfile input"

let help_message =
  usage_message
  ^ {|

positional arguments:
  jsonfile          json description of the machine
  input             input of the machine

optional arguments:
  -h, --help        show this help message and exit|}

let speclist =
  [
    ( "-h",
      Arg.Unit
        (fun () ->
          print_endline help_message;
          exit 0),
      "Show this help message" );
    ( "--help",
      Arg.Unit
        (fun () ->
          print_endline help_message;
          exit 0),
      "Show this help message" );
  ]

let print_usage_error_and_exit msg =
  prerr_endline ("Error: " ^ msg);
  prerr_endline usage_message;
  exit 1

let on_step machine transition =
  let spec = Machine.spec machine in
  let tape = Machine.tape machine in
  let state = Machine.state machine in
  let read = Tape.read tape in
  let tape_str = Tape.to_string ~min_width:20 ~blank:spec.blank tape in
  Printf.printf "%s %s\n" tape_str
    (Spec.show_transition ~from_state:state ~read transition)

let run_machine spec_filename input =
  let result =
    let ( let* ) = Result.bind in
    let* raw = Parser.load_spec spec_filename in
    let* spec = Spec.make_from_raw raw in
    let* input = Spec.check_input spec input in
    Ok (spec, input)
  in
  match result with
  | Error e ->
      prerr_endline ("load failed: " ^ e);
      exit 1
  | Ok (spec, input) -> (
      print_endline (Spec.show spec);
      match Machine.make ~spec ~input with
      | Error e ->
          prerr_endline ("machine initialization failed: " ^ e);
          exit 1
      | Ok machine -> (
          match Machine.run machine ~on_step with
          | Machine.Halted m -> Printf.printf "HALTED: %s\n" (Machine.show m)
          | Machine.Blocked m -> Printf.printf "BLOCKED: %s\n" (Machine.show m))
      )

let () =
  let args = { spec_filename = None; input = None } in
  let anon_fun arg =
    match (args.spec_filename, args.input) with
    | None, _ -> args.spec_filename <- Some arg
    | _, None -> args.input <- Some arg
    | _ -> print_usage_error_and_exit "Too many arguments"
  in
  Arg.parse speclist anon_fun usage_message;
  match (args.spec_filename, args.input) with
  | Some spec_filename, Some input -> run_machine spec_filename input
  | _ -> print_usage_error_and_exit "Missing required arguments"
