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
  let obs = Model.{ x = -200.0; y = 0.0; variant = 0; inset = 0.0 } in
  let s = { s with obstacles = [ obs ] } in
  (* Update should prune it *)
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.1 in
  (* Note: update might spawn new obstacles, but our old one should be gone.
     Newly spawned obstacles will be at x=1024. *)
  let has_old_obs =
    List.exists
      (fun (o : Model.obstacle) -> o.Model.x < -100.0)
      s'.Model.obstacles
  in
  assert_bool "old obstacle removed" (not has_old_obs)

(* Test collision with vulture (variant 3) which has special y-offset logic *)
let test_collision_vulture _ =
  let s = Model.initial () in
  (* Place caml at ground *)
  let caml = { s.Model.caml with x = 100.0; y = 0.0 } in
  (* Place vulture at same x, but high up. Vulture y is ground_y usually, but
     rendering/collision logic shifts it. Vulture variant=3. y=0 in model means
     it's at ground level, but detect_overlap applies a y_offset of -36.0 for
     vultures. Wait, detect_overlap says: y + inset + y_offset. If vulture is at
     y=0, y_offset=-36. Camel is at y=0. They should collide if they are close
     enough. *)
  let vulture = Model.{ x = 100.0; y = 0.0; variant = 3; inset = 5.0 } in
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

(* Power-up should spawn when score crosses threshold and none are on screen *)
let test_powerup_spawns _ =
  let s = Model.initial () in
  let s = { s with score = 1000; obstacles = []; powerups = [] } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_bool "powerup spawned at threshold" (List.length s'.Model.powerups = 1)

(* Power-up collection should add 500 and remove the powerup *)
let test_powerup_collects_and_scores _ =
  let s = Model.initial () in
  let powerup = Model.{ x = s.Model.caml.x; y = s.Model.caml.y; inset = 0.0 } in
  let s = { s with score = 2000; powerups = [ powerup ]; obstacles = [] } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_equal 0 (List.length s'.Model.powerups) ~printer:string_of_int;
  assert_equal (s.Model.score + 500) s'.Model.score ~printer:string_of_int;
  assert_bool "flash timer set" (s'.Model.powerup_flash > 0.0)

(* Power-up should not spawn if one is already present *)
let test_powerup_does_not_stack _ =
  let s = Model.initial () in
  let existing = Model.{ x = 200.0; y = 0.0; inset = 0.0 } in
  let s = { s with score = 10_000; powerups = [ existing ]; obstacles = [] } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_equal 1 (List.length s'.Model.powerups) ~printer:string_of_int

(* Power-up should not be collected if camel is nowhere near it *)
let test_powerup_not_collected_when_far _ =
  let s = Model.initial () in
  let powerup = Model.{ x = 900.0; y = 0.0; inset = 0.0 } in
  let s = { s with score = 3000; powerups = [ powerup ]; obstacles = [] } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_equal 1 (List.length s'.Model.powerups) ~printer:string_of_int;
  assert_equal s.Model.score s'.Model.score ~printer:string_of_int;
  assert_bool "flash timer unchanged"
    (s'.Model.powerup_flash <= s.Model.powerup_flash)

(* Power-up flash should decay over time when not refreshed *)
let test_powerup_flash_decays _ =
  let s = Model.initial () in
  let s = { s with powerup_flash = 1.0 } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.6 in
  assert_bool "flash reduced" (s'.Model.powerup_flash < s.Model.powerup_flash);
  assert_bool "flash non-negative" (s'.Model.powerup_flash >= 0.0)

(* Collecting a power-up should advance the threshold and step size *)
let test_powerup_advances_threshold _ =
  let s = Model.initial () in
  let powerup = Model.{ x = s.Model.caml.x; y = s.Model.caml.y; inset = 0.0 } in
  let s =
    {
      s with
      score = 1500;
      powerups = [ powerup ];
      next_powerup_score = 1000;
      powerup_step = 2000;
      obstacles = [];
    }
  in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_equal 3000 s'.Model.next_powerup_score;
  assert_bool "step grew" (s'.Model.powerup_step > s.Model.powerup_step);
  assert_equal (s.Model.score + 500) s'.Model.score ~printer:string_of_int

(* No power-up spawn when colliding this frame *)
let test_powerup_not_spawned_on_collision _ =
  let s = Model.initial () in
  let caml = { s.Model.caml with x = 100.0; y = 0.0 } in
  let blocking_ob = Model.{ x = 100.0; y = 0.0; variant = 0; inset = 5.0 } in
  let s =
    {
      s with
      caml;
      obstacles = [ blocking_ob ];
      powerups = [];
      score = 5000;
      next_powerup_score = 1000;
    }
  in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_bool "collision happened" s'.Model.game_over;
  assert_equal 0 (List.length s'.Model.powerups) ~printer:string_of_int

(* Ducking on ground should reduce inset *)
let test_duck_inset_ground _ =
  let s = Model.initial () in
  (* On ground by default *)
  let s' = Model.update s ~jump:false ~duck:true ~dt:0.01 in
  assert_bool "ducking on ground -> ducking inset"
    (float_eq s'.Model.caml.inset Model.caml_ducking_inset);
  assert_bool "ducking flag true" s'.Model.caml.duck

(* Ducking in air should NOT reduce inset *)
let test_duck_inset_air _ =
  let s = Model.initial () in
  (* Force caml into air *)
  let caml = { s.Model.caml with y = 100.0 } in
  let s = { s with caml } in
  let s' = Model.update s ~jump:false ~duck:true ~dt:0.01 in
  assert_bool "ducking in air -> standing inset"
    (float_eq s'.Model.caml.inset Model.caml_standing_inset);
  assert_bool "ducking flag false because in air" (not s'.Model.caml.duck)

(* Power-up off screen should be removed *)
let test_powerup_offscreen _ =
  let s = Model.initial () in
  let powerup = Model.{ x = 0.0; y = 0.0; inset = 0.0 } in
  let s = { s with powerups = [ powerup ] } in
  (* speed is approx 80. dt=2.0 -> moves 160 px left. 0 - 160 = -160. *)
  (* width is ~50. -160 + 50 = -110 < 0. Should be pruned. *)
  let s' = Model.update s ~jump:false ~duck:false ~dt:2.0 in
  assert_equal 0 (List.length s'.Model.powerups) ~printer:string_of_int

(* Test collision with standard cactus (variant 0, large inset) *)
let test_collision_variant_0 _ =
  let s = Model.initial () in
  let caml = { s.Model.caml with x = 100.0; y = 0.0 } in
  (* Variant 0 has inset 22.0. *)
  (* If we place it exactly at x=100.0, it should collide easily. *)
  let obs = Model.{ x = 100.0; y = 0.0; variant = 0; inset = 22.0 } in
  let s = { s with caml; obstacles = [ obs ] } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_bool "collision with variant 0" s'.Model.game_over

(* Test collision with small cactus (variant 1, small inset) *)
let test_collision_variant_1 _ =
  let s = Model.initial () in
  let caml = { s.Model.caml with x = 100.0; y = 0.0 } in
  (* Variant 1 has inset 6.0. Intended to be harder to hit? Or just tighter
     box. *)
  let obs = Model.{ x = 100.0; y = 0.0; variant = 1; inset = 6.0 } in
  let s = { s with caml; obstacles = [ obs ] } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_bool "collision with variant 1" s'.Model.game_over

(* Test corrupt high score file *)
let test_corrupt_highscore_file _ =
  let temp_file = "test_highscore_corrupt.txt" in
  let old_file = !Model.high_score_file in
  Model.high_score_file := temp_file;

  (* Write garbage *)
  let oc = open_out temp_file in
  Printf.fprintf oc "NotAnInteger\n";
  close_out oc;

  (* Should gracefully return 0 *)
  let s = Model.initial () in
  assert_equal 0 s.Model.high_score;

  Model.high_score_file := old_file;
  if Sys.file_exists temp_file then Sys.remove temp_file

(* Test save high score failure coverage *)
let test_save_high_score_failure _ =
  let old_file = !Model.high_score_file in
  (* Use a directory path to force open_out to fail *)
  Model.high_score_file := ".";
  (* Should catch exception and return unit *)
  (* Trigger save_high_score via update *)
  let s = Model.initial () in
  let caml = { s.Model.caml with x = 100.0; y = 0.0 } in
  let obs = Model.{ x = 100.0; y = 0.0; variant = 0; inset = 0.0 } in
  let s = { s with caml; obstacles = [ obs ]; score = 1000; high_score = 10 } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_bool "game over" s'.Model.game_over;
  assert_equal 1000 s'.Model.high_score;
  Model.high_score_file := old_file

(* Test is_game_over function wrapper *)
let test_is_game_over_func _ =
  let s = Model.initial () in
  assert_bool "not game over initially" (not (Model.is_game_over s));
  let s_over = { s with game_over = true } in
  assert_bool "game over now" (Model.is_game_over s_over)

(* Test powerup spawn blocked by obstacle *)
let test_powerup_spawn_blocked _ =
  let s = Model.initial () in
  (* Force conditions for spawn: score >= next_powerup_score, no powerups *)
  (* But we want spawn to be blocked by obstacles at x=1200. *)
  (* The spawn y is Random.float 80.0 (0..80). *)
  (* We need obstacles near x=1200 that cover all possible y values (0..80). *)
  (* powerup_spot_is_clear checks abs(o.y - y) < 10. *)
  (* So we need obstacles spaced < 20 apart. Let's place them every 15. *)
  let obstacles =
    [ 0.0; 15.0; 30.0; 45.0; 60.0; 75.0; 90.0 ]
    |> List.map (fun y -> Model.{ x = 1200.0; y; variant = 0; inset = 0.0 })
  in
  let s =
    {
      s with
      score = 2000;
      next_powerup_score = 1000;
      powerups = [];
      obstacles;
      obs_cooldown = 100.0 (* prevent random obstacles spawning *);
    }
  in
  (* Update should try to spawn, check obstacles, find it blocked, and return
     same powerups list (empty) *)
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.01 in
  assert_equal 0
    (List.length s'.Model.powerups)
    ~msg:"powerup spawn should be blocked by obstacles"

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
         "powerup spawns" >:: test_powerup_spawns;
         "powerup collects" >:: test_powerup_collects_and_scores;
         "powerup does not stack" >:: test_powerup_does_not_stack;
         "powerup not collected when far"
         >:: test_powerup_not_collected_when_far;
         "powerup flash decays" >:: test_powerup_flash_decays;
         "powerup advances threshold" >:: test_powerup_advances_threshold;
         "powerup not spawned on collision"
         >:: test_powerup_not_spawned_on_collision;
         "duck inset ground" >:: test_duck_inset_ground;
         "duck inset air" >:: test_duck_inset_air;
         "powerup offscreen" >:: test_powerup_offscreen;
         "collision variant 0" >:: test_collision_variant_0;
         "collision variant 1" >:: test_collision_variant_1;
         "corrupt highscore" >:: test_corrupt_highscore_file;
         "save highscore fail" >:: test_save_high_score_failure;
         "is game over func" >:: test_is_game_over_func;
         "powerup blocked" >:: test_powerup_spawn_blocked;
       ]

let () = run_test_tt_main suite
