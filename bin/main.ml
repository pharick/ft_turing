open Ft_turing

let on_step (machine : Machine.t) (s : Runner.t) =
  let read = Tape.read s.tape in
  let tape_str = Tape.to_string 20 machine.blank s.tape in
  match Machine.find_transition machine s.state read with
  | Some tr ->
      Printf.printf "%s %s\n" tape_str
        (Machine.show_transition (s.state, read) tr)
  | None -> Printf.printf "%s (%s, %c) -> BLOCKED\n" tape_str s.state read

let () =
  match Machine_parser.load_machine "res/unary_sub.json" with
  | Error e ->
      prerr_endline ("load failed: " ^ e);
      exit 1
  | Ok machine -> (
      print_endline (Machine.show machine);
      let tape = Tape.make "111-11=" in
      match Runner.run machine tape ~on_step:(on_step machine) with
      | Runner.Halted _ -> print_endline "HALTED"
      | Runner.Blocked (c, st) ->
          Printf.printf "BLOCKED: state=%s read=%c\n" st c)
