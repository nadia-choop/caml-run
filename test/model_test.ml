open OUnit2
open Project3110

let eps = 1e-6
let float_eq a b = abs_float (a -. b) < eps

(* Model.initial should start camel at y=0 and vy=0. *)
let test_initial _ =
  let s = Model.initial () in
  assert_equal 0.0 s.Model.caml.y ~printer:string_of_float;
  assert_equal 0.0 s.Model.caml.vy ~printer:string_of_float

(* Jumping from ground should give upward velocity and height gain. *)
let test_jump_from_ground _ =
  let s = Model.initial () in
  let s' = Model.update s ~jump:true ~duck:false ~dt:0.016 in
  assert_bool "caml y increased after jump" (s'.Model.caml.y > 0.);
  assert_bool "caml vy positive after jump" (s'.Model.caml.vy > 0.)

(* After enough simulation steps, camel should land back on y=0. *)
let test_landing _ =
  let rec sim state steps last_jump_step =
    if steps = 0 then state
    else
      let jump = steps = last_jump_step in
      let state' = Model.update state ~jump ~duck:false ~dt:0.02 in
      sim state' (steps - 1) last_jump_step
  in
  let final = sim (Model.initial ()) 200 190 in
  assert_bool "caml back on ground (y==0)" (float_eq final.Model.caml.y 0.0);
  assert_bool "caml vy zero on ground" (float_eq final.Model.caml.vy 0.0)

(* Speed should increase slightly every frame. *)
let test_speed_increases _ =
  let s = Model.initial () in
  let dt = 0.5 in
  let s' = Model.update s ~jump:false ~duck:false ~dt in
  assert_bool "speed should increase after update"
    (s'.Model.speed > s.Model.speed)

(* Score should increase as time passes. *)
let test_score_increases _ =
  let s = Model.initial () in
  let dt = 1.0 in
  let s' = Model.update s ~jump:false ~duck:false ~dt in

  let expected = int_of_float ((Model.initial_speed +. (5.0 *. dt)) *. dt) in

  assert_equal expected s'.Model.score ~printer:string_of_int

(* Update should do nothing if game is already over *)
let test_game_over_update _ =
  let s = { (Model.initial ()) with game_over = true; score = 100 } in
  let s' = Model.update s ~jump:true ~duck:false ~dt:1.0 in
  assert_equal 100 s'.Model.score;
  assert_bool "still game over" s'.Model.game_over

(* Obstacles off screen should be removed *)
let test_obstacle_pruning _ =
  let s = Model.initial () in
  (* Force an obstacle way off to the left *)
  let obs =
    Model.
      {
        x = -200.0;
        y = 0.0;
        variant = 0;
        inset = 0.0;
      }
  in
  let s = { s with obstacles = [ obs ] } in
  (* Update should prune it *)
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.1 in
  (* Note: update might spawn new obstacles, but our old one should be gone.
     Newly spawned obstacles will be at x=1024. *)
  let has_old_obs =
    List.exists (fun (o : Model.obstacle) -> o.Model.x < -100.0)
      s'.Model.obstacles
  in
  assert_bool "old obstacle removed" (not has_old_obs)

(* Test collision with vulture (variant 3) which has special y-offset logic *)
let test_collision_vulture _ =
  let s = Model.initial () in
  (* Place caml at ground *)
  let caml = { s.Model.caml with x = 100.0; y = 0.0 } in
  (* Place vulture at same x, but high up. Vulture y is ground_y usually, but
     rendering/collision logic shifts it.
     Vulture variant=3. y=0 in model means it's at ground level, but
     detect_overlap applies a y_offset of -36.0 for vultures.
     Wait, detect_overlap says: y + inset + y_offset.
     If vulture is at y=0, y_offset=-36.
     Camel is at y=0.
     They should collide if they are close enough. *)
  let vulture =
    Model.
      {
        x = 100.0;
        y = 0.0;
        variant = 3;
        inset = 5.0;
      }
  in
  let s = { s with caml; obstacles = [ vulture ] } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_bool "collision with vulture" s'.Model.game_over

(* Test high score I/O *)
let test_high_score_io _ =
  (* Use a temporary file to avoid interfering with real high score *)
  let temp_file = "test_highscore_temp.txt" in
  let old_file = !Model.high_score_file in
  Model.high_score_file := temp_file;

  (* 1. Write a fake high score *)
  let oc = open_out temp_file in
  Printf.fprintf oc "9999\n";
  close_out oc;

  (* 2. Initialize model, should load 9999 *)
  let s = Model.initial () in
  assert_equal 9999 s.Model.high_score;

  (* 3. Trigger a new high score by setting game_over and higher score *)
  let s = { s with score = 10000; game_over = false } in
  (* Simulate collision to trigger game over and high score save *)
  let caml = { s.Model.caml with x = 100.0; y = 0.0 } in
  let obs = Model.{ x = 100.0; y = 0.0; variant = 0; inset = 5.0 } in
  let s = { s with caml; obstacles = [ obs ]; score = 10000 } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_equal 10000 s'.Model.high_score;

  (* 4. Verify file content *)
  let ic = open_in temp_file in
  let line = input_line ic in
  close_in ic;
  assert_equal "10000" line;

  (* Cleanup *)
  Model.high_score_file := old_file;
  try Sys.remove temp_file with _ -> ()

let suite =
  "Model tests"
  >::: [
         "initial" >:: test_initial;
         "jump" >:: test_jump_from_ground;
         "landing" >:: test_landing;
         "speed increases" >:: test_speed_increases;
         "score increases" >:: test_score_increases;
         "game over update" >:: test_game_over_update;
         "obstacle pruning" >:: test_obstacle_pruning;
         "collision vulture" >:: test_collision_vulture;
         "high score io" >:: test_high_score_io;
       ]

let () = run_test_tt_main suite
