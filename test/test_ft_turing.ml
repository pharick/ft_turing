let () =
  Alcotest.run "ft_turing"
    [ Test_tape.suite; Test_runner.suite; Test_machine_parser.suite ]
