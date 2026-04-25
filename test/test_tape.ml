open Ft_turing

let make_tape = Tape.make ~blank:'.'

let test_make_put_first_char_to_head () =
  let tape = make_tape "abc" in
  Alcotest.(check char) "head is 'a'" 'a' (Tape.read tape)

let test_make_single_char () =
  let tape = make_tape "x" in
  Alcotest.(check char) "head is 'x'" 'x' (Tape.read tape)

let test_make_empty_string_has_blank_head () =
  let tape = Tape.make ~blank:'.' "" in
  Alcotest.(check char) "empty input gives blank head" '.' (Tape.read tape)

let test_write_changes_head () =
  let tape = make_tape "abc" in
  let tape = Tape.write 'z' tape in
  Alcotest.(check char) "head is 'z' after write" 'z' (Tape.read tape)

let test_write_does_not_affect_neighbors () =
  let tape = make_tape "abc" in
  let tape = Tape.write 'z' tape in
  let tape = Tape.move_right ~blank:'.' tape in
  Alcotest.(check char) "right neighbor preserved" 'b' (Tape.read tape)

let test_move_right_reads_next_char () =
  let tape = make_tape "abc" in
  let tape = Tape.move_right ~blank:'.' tape in
  Alcotest.(check char) "head is 'b'" 'b' (Tape.read tape)

let test_move_right_past_end_uses_blank () =
  let tape = make_tape "a" in
  let tape = Tape.move_right ~blank:'.' tape in
  Alcotest.(check char) "head is blank '.'" '.' (Tape.read tape)

let test_move_right_multiple_times () =
  let tape = make_tape "abc" in
  let tape = Tape.move_right ~blank:'.' tape in
  let tape = Tape.move_right ~blank:'.' tape in
  Alcotest.(check char) "head is 'c'" 'c' (Tape.read tape)

let test_move_left_from_start_uses_blank () =
  let tape = make_tape "abc" in
  let tape = Tape.move_left ~blank:'.' tape in
  Alcotest.(check char) "head is blank '.'" '.' (Tape.read tape)

let test_move_left_after_right_restores_head () =
  let tape = make_tape "abc" in
  let tape = Tape.move_right ~blank:'.' tape in
  let tape = Tape.move_left ~blank:'.' tape in
  Alcotest.(check char) "head is 'a' again" 'a' (Tape.read tape)

let test_move_left_right_round_trip_preserves_content () =
  let tape = make_tape "abc" in
  let tape = Tape.move_right ~blank:'.' tape in
  let tape = Tape.move_right ~blank:'.' tape in
  let tape = Tape.move_left ~blank:'.' tape in
  let tape = Tape.move_left ~blank:'.' tape in
  Alcotest.(check char) "head is 'a'" 'a' (Tape.read tape);
  let tape = Tape.move_right ~blank:'.' tape in
  Alcotest.(check char) "head is 'b'" 'b' (Tape.read tape);
  let tape = Tape.move_right ~blank:'.' tape in
  Alcotest.(check char) "head is 'c'" 'c' (Tape.read tape)

let test_move_right_then_write_then_left () =
  let tape = make_tape "abc" in
  let tape = Tape.move_right ~blank:'.' tape in
  let tape = Tape.write 'B' tape in
  let tape = Tape.move_left ~blank:'.' tape in
  Alcotest.(check char) "head is 'a'" 'a' (Tape.read tape);
  let tape = Tape.move_right ~blank:'.' tape in
  Alcotest.(check char) "head is 'B'" 'B' (Tape.read tape)

let test_extend_right_with_blank_then_write () =
  let tape = make_tape "a" in
  let tape = Tape.move_right ~blank:'.' tape in
  let tape = Tape.write 'Z' tape in
  let tape = Tape.move_left ~blank:'.' tape in
  Alcotest.(check char) "head is 'a'" 'a' (Tape.read tape);
  let tape = Tape.move_right ~blank:'.' tape in
  Alcotest.(check char) "head is 'Z'" 'Z' (Tape.read tape)

let test_extend_left_with_blank_then_write () =
  let tape = make_tape "a" in
  let tape = Tape.move_left ~blank:'.' tape in
  let tape = Tape.write 'Z' tape in
  let tape = Tape.move_right ~blank:'.' tape in
  Alcotest.(check char) "head is 'a'" 'a' (Tape.read tape);
  let tape = Tape.move_left ~blank:'.' tape in
  Alcotest.(check char) "head is 'Z'" 'Z' (Tape.read tape)

let test_to_string_basic () =
  let tape = make_tape "abc" in
  Alcotest.(check string)
    "formatted tape" "[.<a>b]..."
    (Tape.to_string ~width:3 ~blank:'.' tape)

let test_to_string_pads_to_width () =
  let tape = make_tape "abc" in
  Alcotest.(check string)
    "padded left and right fit exactly" "[..<a>bc]"
    (Tape.to_string ~width:5 ~blank:'.' tape)

let test_to_string_overflow_right () =
  let tape = make_tape "abcdef" in
  Alcotest.(check string)
    "clipped right indicated with ..." "[<a>]..."
    (Tape.to_string ~width:1 ~blank:'.' tape)

let test_to_string_centers_head () =
  let tape = make_tape "abc" in
  let tape = Tape.move_right ~blank:'.' tape in
  Alcotest.(check string)
    "head centered" "[a<b>c]"
    (Tape.to_string ~width:3 ~blank:'.' tape)

let test_to_string_after_move_left_extends_with_blank () =
  let tape = make_tape "abc" in
  let tape = Tape.move_left ~blank:'.' tape in
  Alcotest.(check string)
    "extended left with blank" "[.<.>ab]..."
    (Tape.to_string ~width:4 ~blank:'.' tape)

let test_to_string_after_move_right_past_end () =
  let tape = make_tape "a" in
  let tape = Tape.move_right ~blank:'.' tape in
  Alcotest.(check string)
    "left overflow indicated" "...[<.>.]"
    (Tape.to_string ~width:2 ~blank:'.' tape)

let test_to_string_uses_custom_blank_for_padding () =
  let tape = make_tape "a" in
  Alcotest.(check string)
    "padding uses blank char" "[#<a>##]"
    (Tape.to_string ~width:4 ~blank:'#' tape)

let test_to_string_overflow_both_sides () =
  let tape = make_tape "abcde" in
  let tape = Tape.move_right ~blank:'.' tape in
  let tape = Tape.move_right ~blank:'.' tape in
  Alcotest.(check string)
    "both sides clipped" "...[b<c>d]..."
    (Tape.to_string ~width:3 ~blank:'.' tape)

let test_to_string_no_overflow_for_blanks_only () =
  let tape = make_tape "a" in
  let tape = Tape.move_right ~blank:'.' tape in
  let tape = Tape.move_right ~blank:'.' tape in
  let tape = Tape.move_left ~blank:'.' tape in
  let tape = Tape.move_left ~blank:'.' tape in
  Alcotest.(check string)
    "no overflow when clipped cells are blank" "[.<a>.]"
    (Tape.to_string ~width:3 ~blank:'.' tape)

let suite =
  ( "tape",
    [
      Alcotest.test_case "make puts first char on head" `Quick
        test_make_put_first_char_to_head;
      Alcotest.test_case "make with single char" `Quick test_make_single_char;
      Alcotest.test_case "make with empty string has blank head" `Quick
        test_make_empty_string_has_blank_head;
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
      Alcotest.test_case "to_string pads to width" `Quick
        test_to_string_pads_to_width;
      Alcotest.test_case "to_string indicates right overflow" `Quick
        test_to_string_overflow_right;
      Alcotest.test_case "to_string centers head" `Quick
        test_to_string_centers_head;
      Alcotest.test_case "to_string after move_left extends with blank" `Quick
        test_to_string_after_move_left_extends_with_blank;
      Alcotest.test_case "to_string after move_right past end" `Quick
        test_to_string_after_move_right_past_end;
      Alcotest.test_case "to_string uses custom blank for padding" `Quick
        test_to_string_uses_custom_blank_for_padding;
      Alcotest.test_case "to_string indicates overflow on both sides" `Quick
        test_to_string_overflow_both_sides;
      Alcotest.test_case "to_string does not indicate overflow for blanks" `Quick
        test_to_string_no_overflow_for_blanks_only;
    ] )
