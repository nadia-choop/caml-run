open OUnit2

let eps = 1e-6

let test_step_jump _ =
  let s = Project3110.Model.initial () in
  let input = Project3110.Input.{ quit = false; jump = true; duck = false } in
  let s' = Project3110.Game.step ~state:s ~input ~dt:0.016 in
  assert_bool "dino should have positive vy after jump"
    (s'.Project3110.Model.dino.vy > 0.)

let suite = "Game tests" >::: [ "step_jump" >:: test_step_jump ]
let () = run_test_tt_main suite

let test_run_loop _ =
  let draw_calls = ref 0 in
  let present_calls = ref 0 in
  (* poll sequence: first frame -> jump=true, second frame -> quit=true *)
  let calls = ref 0 in
  let poll () =
    incr calls;
    if !calls = 1 then
      Project3110.Input.{ quit = false; jump = true; duck = false }
    else if !calls = 2 then
      Project3110.Input.{ quit = true; jump = false; duck = false }
    else Project3110.Input.{ quit = true; jump = false; duck = false }
  in
  let draw _state = incr draw_calls in
  let present () = incr present_calls in
  Project3110.Game.run ~poll ~draw ~present ~max_frames:10 ();
  assert_bool "draw called at least once" (!draw_calls >= 1);
  assert_bool "present called at least once" (!present_calls >= 1)

let suite2 = "Game run tests" >::: [ "run_loop" >:: test_run_loop ]
let () = run_test_tt_main suite2
