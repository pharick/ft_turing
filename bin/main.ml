open Ft_turing

let on_step (machine : Machine.t) (s : Runner.t) =
  let read = Tape.read s.tape in
  let tape_str = Tape.to_string 20 machine.blank s.tape in
  match Machine.find_transition machine s.state read with
  | Some tr ->
      Printf.printf "%s %s\n" tape_str
        (Machine.show_transition (s.state, read) tr)
  | None -> Printf.printf "%s (%s, %c) -> BLOCKED\n" tape_str s.state read

let run_machine spec_filename program =
  match Machine_parser.load_machine spec_filename with
  | Error e ->
      prerr_endline ("load failed: " ^ e);
      exit 1
  | Ok machine -> (
      print_endline (Machine.show machine);
      let tape = Tape.make program in
      match Runner.run machine tape ~on_step:(on_step machine) with
      | Runner.Halted _ -> print_endline "HALTED"
      | Runner.Blocked (c, st) ->
          Printf.printf "BLOCKED: state=%s read=%c\n" st c)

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

let () =
  let args = { spec_filename = None; input = None } in
  let anon_fun arg =
    match args with
    | { spec_filename = None; _ } -> args.spec_filename <- Some arg
    | { input = None; _ } -> args.input <- Some arg
    | _ -> print_usage_error_and_exit "Too many arguments"
  in
  Arg.parse speclist anon_fun usage_message;
  match (args.spec_filename, args.input) with
  | Some spec_filename, Some input -> run_machine spec_filename input
  | _ -> print_usage_error_and_exit "Missing required arguments"
