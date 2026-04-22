let () =
  Alcotest.run "ft_turing"
    [ Test_tape.suite; Test_machine.suite; Test_parser.suite ]
