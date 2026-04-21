open Ft_turing

let test_make_put_first_char_to_head () =
  let tape = Tape.make "abc" in
  Alcotest.(check char) "head is 'a'" 'a' (Tape.read tape)

let test_make_single_char () =
  let tape = Tape.make "x" in
  Alcotest.(check char) "head is 'x'" 'x' (Tape.read tape)

let test_make_empty_string_raises () =
  Alcotest.check_raises "empty string raises"
    (Invalid_argument "Initial string cannot be empty") (fun () ->
      let _ = Tape.make "" in
      ())

let test_write_changes_head () =
  let tape = Tape.make "abc" in
  let tape = Tape.write tape 'z' in
  Alcotest.(check char) "head is 'z' after write" 'z' (Tape.read tape)

let test_write_does_not_affect_neighbors () =
  let tape = Tape.make "abc" in
  let tape = Tape.write tape 'z' in
  let tape = Tape.move_right tape '.' in
  Alcotest.(check char) "right neighbor preserved" 'b' (Tape.read tape)

let test_move_right_reads_next_char () =
  let tape = Tape.make "abc" in
  let tape = Tape.move_right tape '.' in
  Alcotest.(check char) "head is 'b'" 'b' (Tape.read tape)

let test_move_right_past_end_uses_blank () =
  let tape = Tape.make "a" in
  let tape = Tape.move_right tape '.' in
  Alcotest.(check char) "head is blank '.'" '.' (Tape.read tape)

let test_move_right_multiple_times () =
  let tape = Tape.make "abc" in
  let tape = Tape.move_right tape '.' in
  let tape = Tape.move_right tape '.' in
  Alcotest.(check char) "head is 'c'" 'c' (Tape.read tape)

let test_move_left_from_start_uses_blank () =
  let tape = Tape.make "abc" in
  let tape = Tape.move_left tape '.' in
  Alcotest.(check char) "head is blank '.'" '.' (Tape.read tape)

let test_move_left_after_right_restores_head () =
  let tape = Tape.make "abc" in
  let tape = Tape.move_right tape '.' in
  let tape = Tape.move_left tape '.' in
  Alcotest.(check char) "head is 'a' again" 'a' (Tape.read tape)

let test_move_left_right_round_trip_preserves_content () =
  let tape = Tape.make "abc" in
  let tape = Tape.move_right tape '.' in
  let tape = Tape.move_right tape '.' in
  let tape = Tape.move_left tape '.' in
  let tape = Tape.move_left tape '.' in
  Alcotest.(check char) "head is 'a'" 'a' (Tape.read tape);
  let tape = Tape.move_right tape '.' in
  Alcotest.(check char) "head is 'b'" 'b' (Tape.read tape);
  let tape = Tape.move_right tape '.' in
  Alcotest.(check char) "head is 'c'" 'c' (Tape.read tape)

let test_move_right_then_write_then_left () =
  let tape = Tape.make "abc" in
  let tape = Tape.move_right tape '.' in
  let tape = Tape.write tape 'B' in
  let tape = Tape.move_left tape '.' in
  Alcotest.(check char) "head is 'a'" 'a' (Tape.read tape);
  let tape = Tape.move_right tape '.' in
  Alcotest.(check char) "head is 'B'" 'B' (Tape.read tape)

let test_extend_right_with_blank_then_write () =
  let tape = Tape.make "a" in
  let tape = Tape.move_right tape '.' in
  let tape = Tape.write tape 'Z' in
  let tape = Tape.move_left tape '.' in
  Alcotest.(check char) "head is 'a'" 'a' (Tape.read tape);
  let tape = Tape.move_right tape '.' in
  Alcotest.(check char) "head is 'Z'" 'Z' (Tape.read tape)

let test_extend_left_with_blank_then_write () =
  let tape = Tape.make "a" in
  let tape = Tape.move_left tape '.' in
  let tape = Tape.write tape 'Z' in
  let tape = Tape.move_right tape '.' in
  Alcotest.(check char) "head is 'a'" 'a' (Tape.read tape);
  let tape = Tape.move_left tape '.' in
  Alcotest.(check char) "head is 'Z'" 'Z' (Tape.read tape)

let test_to_string_basic () =
  let tape = Tape.make "abc" in
  Alcotest.(check string) "formatted tape" "[<a>bc]" (Tape.to_string 3 '.' tape)

let test_to_string_pads_to_min_width () =
  let tape = Tape.make "abc" in
  Alcotest.(check string)
    "padded to min_width" "[<a>bc..]"
    (Tape.to_string 5 '.' tape)

let test_to_string_no_padding_when_content_longer () =
  let tape = Tape.make "abcdef" in
  Alcotest.(check string) "no padding" "[<a>bcdef]" (Tape.to_string 1 '.' tape)

let test_to_string_after_move_right () =
  let tape = Tape.make "abc" in
  let tape = Tape.move_right tape '.' in
  Alcotest.(check string) "head moved" "[a<b>c]" (Tape.to_string 3 '.' tape)

let test_to_string_after_move_left_extends_with_blank () =
  let tape = Tape.make "abc" in
  let tape = Tape.move_left tape '.' in
  Alcotest.(check string)
    "extended left with blank" "[<.>abc]"
    (Tape.to_string 4 '.' tape)

let test_to_string_after_move_right_past_end () =
  let tape = Tape.make "a" in
  let tape = Tape.move_right tape '.' in
  Alcotest.(check string)
    "extended right with blank" "[a<.>]"
    (Tape.to_string 2 '.' tape)

let test_to_string_uses_custom_blank_for_padding () =
  let tape = Tape.make "a" in
  Alcotest.(check string)
    "padding uses blank char" "[<a>###]"
    (Tape.to_string 4 '#' tape)

let suite =
  ( "tape",
    [
      Alcotest.test_case "make puts first char on head" `Quick
        test_make_put_first_char_to_head;
      Alcotest.test_case "make with single char" `Quick test_make_single_char;
      Alcotest.test_case "make with empty string raises" `Quick
        test_make_empty_string_raises;
      Alcotest.test_case "write changes head" `Quick test_write_changes_head;
      Alcotest.test_case "write does not affect neighbors" `Quick
        test_write_does_not_affect_neighbors;
      Alcotest.test_case "move_right reads next char" `Quick
        test_move_right_reads_next_char;
      Alcotest.test_case "move_right past end uses blank" `Quick
        test_move_right_past_end_uses_blank;
      Alcotest.test_case "move_right multiple times" `Quick
        test_move_right_multiple_times;
      Alcotest.test_case "move_left from start uses blank" `Quick
        test_move_left_from_start_uses_blank;
      Alcotest.test_case "move_left after move_right restores head" `Quick
        test_move_left_after_right_restores_head;
      Alcotest.test_case "move left/right round trip preserves content" `Quick
        test_move_left_right_round_trip_preserves_content;
      Alcotest.test_case "move_right, write, move_left preserves write" `Quick
        test_move_right_then_write_then_left;
      Alcotest.test_case "extend right with blank then write" `Quick
        test_extend_right_with_blank_then_write;
      Alcotest.test_case "extend left with blank then write" `Quick
        test_extend_left_with_blank_then_write;
      Alcotest.test_case "to_string basic format" `Quick test_to_string_basic;
      Alcotest.test_case "to_string pads to min_width" `Quick
        test_to_string_pads_to_min_width;
      Alcotest.test_case "to_string no padding when content longer" `Quick
        test_to_string_no_padding_when_content_longer;
      Alcotest.test_case "to_string after move_right" `Quick
        test_to_string_after_move_right;
      Alcotest.test_case "to_string after move_left extends with blank" `Quick
        test_to_string_after_move_left_extends_with_blank;
      Alcotest.test_case "to_string after move_right past end" `Quick
        test_to_string_after_move_right_past_end;
      Alcotest.test_case "to_string uses custom blank for padding" `Quick
        test_to_string_uses_custom_blank_for_padding;
    ] )
