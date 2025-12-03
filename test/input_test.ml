open OUnit2
module I = Project3110.Input
module M = Project3110.Model

(* Test that the empty input record has all fields false. *)
let test_empty _ =
  let e = I.empty in
  assert_bool "quit false" (not e.quit);
  assert_bool "jump false" (not e.jump);
  assert_bool "duck false" (not e.duck)

(* poll () must not crash, even though we cannot generate real SDL events. *)
let test_poll_safe_default _ =
  let inp = I.poll () in
  assert_bool "quit is a bool" (inp.quit = true || inp.quit = false);
  assert_bool "jump is a bool" (inp.jump = true || inp.jump = false);
  assert_bool "duck is a bool" (inp.duck = true || inp.duck = false)

(* process_command should return exactly whatever input record is passed in. *)
let test_process_command_identity _ =
  let cmd = { I.quit = true; jump = false; duck = true } in
  let out = I.process_command cmd in
  assert_equal cmd out

(* process_command should also work on the empty input. *)
let test_process_command_empty_record _ =
  let out = I.process_command I.empty in
  assert_equal I.empty out

(* Test with a variety of input patterns. *)
let test_process_command_various _ =
  let cmd = { I.quit = false; jump = true; duck = false } in
  let out = I.process_command cmd in
  assert_equal cmd out

(* Test is_game_over through Model. *)
let test_is_game_over _ =
  let s = M.initial () in
  assert_bool "initially not over" (not (M.is_game_over s));

  let s2 = { s with game_over = true } in
  assert_bool "game is over after flag" (M.is_game_over s2)

let suite =
  "Input tests"
  >::: [
         "empty" >:: test_empty;
         "poll_safe" >:: test_poll_safe_default;
         "cmd_identity" >:: test_process_command_identity;
         "cmd_empty_record" >:: test_process_command_empty_record;
         "cmd_various" >:: test_process_command_various;
         "is_game_over" >:: test_is_game_over;
       ]

let () = run_test_tt_main suite
