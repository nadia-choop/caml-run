open OUnit2

(* Definition of the small epsilon value we're using to say eh close enough. *)
let eps = 1e-6

(* If the camel jumps, then input.jump should be true. *)
let test_step_jump _ =
  let s = Project3110.Model.initial () in
  let input = Project3110.Input.{ quit = false; jump = true; duck = false } in
  let s' = Project3110.Game.step ~state:s ~input ~dt:0.016 in
  assert_bool "dino should have positive vy after jump"
    (s'.Project3110.Model.caml.vy > 0.)

(* The run loop should call both draw and present once or more before quit is
   true. *)
let test_run_loop _ =
  let draw_calls = ref 0 in
  let present_calls = ref 0 in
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

(* Obstacles should move left after a step because the project is moving. *)
let test_obstacle_moves_left _ =
  let s =
    Project3110.Model.
      {
        caml = { x = 0.0; y = 0.0; vy = 0.0; inset = 10.0; sprite_index = 0 };
        obstacles = [ { x = 100.0; y = 0.0; variant = 0; inset = 10.0 } ];
        score = 0;
        speed = 100.0;
        obs_cooldown = 1.0;
        game_over = false;
        elapsed_secs = 0.0;
        sprite_index = 0;
        high_score = 0;
      }
  in
  let input = Project3110.Input.{ quit = false; jump = false; duck = false } in
  let s' = Project3110.Game.step ~state:s ~input ~dt:0.1 in
  let x' = (List.hd s'.Project3110.Model.obstacles).x in
  assert_bool "obstacle moves left" (x' < 100.0)

(* Obstacles should be removed from the list after being left enough. *)
let test_obstacle_pruned_offscreen _ =
  let off_left = -.(Project3110.Constants.obstacle_w +. 1.0) in
  let s =
    Project3110.Model.
      {
        caml = { x = 0.0; y = 0.0; vy = 0.0; inset = 10.0; sprite_index = 0 };
        obstacles = [ { x = off_left; y = 0.0; variant = 0; inset = 10.0 } ];
        score = 0;
        speed = 0.0;
        obs_cooldown = 1.0;
        game_over = false;
        elapsed_secs = 0.0;
        sprite_index = 0;
        high_score = 0;
      }
  in
  let input = Project3110.Input.{ quit = false; jump = false; duck = false } in
  let s' = Project3110.Game.step ~state:s ~input ~dt:0.1 in
  assert_equal 0 (List.length s'.Project3110.Model.obstacles)

(* Once the camel hits an obstacle, the game should end. *)
let test_collision_triggers_game_over _ =
  let s =
    Project3110.Model.
      {
        caml = { x = 50.0; y = 0.0; vy = 0.0; inset = 10.0; sprite_index = 0 };
        obstacles = [ { x = 50.0; y = 0.0; variant = 0; inset = 10.0 } ];
        score = 0;
        speed = 0.0;
        obs_cooldown = 1.0;
        game_over = false;
        elapsed_secs = 0.0;
        sprite_index = 0;
        high_score = 0;
      }
  in
  let input = Project3110.Input.{ quit = false; jump = false; duck = false } in
  let s' = Project3110.Game.step ~state:s ~input ~dt:0.0 in
  assert_bool "collision marks game over" s'.Project3110.Model.game_over

(* The update should spawn at least one obstacle when cooldown is zero. *)
let test_spawns_when_cooldown_elapsed _ =
  Random.init 42;
  let s =
    Project3110.Model.
      {
        caml = { x = 0.0; y = 0.0; vy = 0.0; inset = 10.0; sprite_index = 0 };
        obstacles = [];
        score = 0;
        speed = Project3110.Model.initial_speed;
        obs_cooldown = 0.0;
        game_over = false;
        elapsed_secs = 0.0;
        sprite_index = 0;
        high_score = 0;
      }
  in
  let input = Project3110.Input.{ quit = false; jump = false; duck = false } in
  let s' = Project3110.Game.step ~state:s ~input ~dt:0.1 in
  assert_bool "obstacle spawned"
    (List.length s'.Project3110.Model.obstacles >= 1)

(* The run loop should stop when it hits max_frames. *)
let test_run_max_frames_branch _ =
  let poll () =
    Project3110.Input.{ quit = false; jump = false; duck = false }
  in
  let draw _ = () in
  let present () = () in
  Project3110.Game.run ~poll ~draw ~present ~max_frames:2 ();
  assert_bool "max_frames branch covered" true

(* Suite of all game tests. *)
let suite3 =
  "Obstacle tests"
  >::: [
         "step_jump" >:: test_step_jump;
         "run_loop" >:: test_run_loop;
         "obstacle_moves_left" >:: test_obstacle_moves_left;
         "obstacle_pruned_offscreen" >:: test_obstacle_pruned_offscreen;
         "collision_triggers_game_over" >:: test_collision_triggers_game_over;
         "spawns_when_cooldown_elapsed" >:: test_spawns_when_cooldown_elapsed;
         "run_max_frames_branch" >:: test_run_max_frames_branch;
       ]

let () = run_test_tt_main suite3
