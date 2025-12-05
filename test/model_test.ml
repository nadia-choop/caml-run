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

(* Malformed high score file should fall back to 0 *)
let test_high_score_malformed _ =
  let temp_file = "test_highscore_bad.txt" in
  let old_file = !Model.high_score_file in
  Model.high_score_file := temp_file;
  let oc = open_out temp_file in
  output_string oc "notanint\n";
  close_out oc;
  let s = Model.initial () in
  assert_equal 0 s.Model.high_score;
  Model.high_score_file := old_file;
  try Sys.remove temp_file with _ -> ()

(* Power-up should not spawn if blocked by a nearby obstacle at spawn spot *)
let test_powerup_blocked_by_obstacle _ =
  let s = Model.initial () in
  let blocker = Model.{ x = 1200.0; y = 0.0; variant = 0; inset = 0.0 } in
  let s =
    {
      s with
      score = 2000;
      obstacles = [ blocker ];
      powerups = [];
      next_powerup_score = 1000;
    }
  in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_equal 0 (List.length s'.Model.powerups) ~printer:string_of_int

(* Power-up spawn height should be within expected bounds when generated *)
let test_powerup_height_bounds _ =
  Random.init 42;
  let s = Model.initial () in
  let s =
    {
      s with
      score = 5000;
      obstacles = [];
      powerups = [];
      next_powerup_score = 0;
    }
  in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  match s'.Model.powerups with
  | [] -> assert_failure "expected a powerup to spawn"
  | p :: _ ->
      assert_bool "powerup y >= 0" (p.Model.y >= 0.0);
      assert_bool "powerup y <= 80" (p.Model.y <= 80.0)

(* Obstacle cooldown should reset and spawn a new obstacle when elapsed *)
let test_obstacle_spawn_resets_cooldown _ =
  let s = Model.initial () in
  let s = { s with obs_cooldown = -0.1; obstacles = []; elapsed_secs = 5.0 } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_bool "spawned obstacle" (List.length s'.Model.obstacles >= 1);
  assert_bool "cooldown reset positive" (s'.Model.obs_cooldown > 0.0)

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

(* Missing high score file should default to 0 without exception *)
let test_high_score_missing_file _ =
  let temp_file = "does_not_exist_hs.txt" in
  let old_file = !Model.high_score_file in
  if Sys.file_exists temp_file then Sys.remove temp_file;
  Model.high_score_file := temp_file;
  let s = Model.initial () in
  assert_equal 0 s.Model.high_score;
  Model.high_score_file := old_file

(* Score and timers stay frozen when game_over is true *)
let test_game_over_state_frozen _ =
  let s =
    {
      (Model.initial ()) with
      game_over = true;
      score = 1234;
      obstacles = [ Model.{ x = 10.0; y = 0.0; variant = 0; inset = 0.0 } ];
      powerups = [ Model.{ x = 20.0; y = 0.0; inset = 0.0 } ];
      obs_cooldown = 5.0;
      next_powerup_score = 500;
      powerup_flash = 1.0;
    }
  in
  let s' = Model.update s ~jump:true ~duck:true ~dt:1.0 in
  assert_equal s.Model.score s'.Model.score;
  assert_equal s.Model.game_over s'.Model.game_over;
  assert_equal (List.length s.Model.obstacles) (List.length s'.Model.obstacles);
  assert_equal (List.length s.Model.powerups) (List.length s'.Model.powerups);
  assert_bool "cooldown unchanged"
    (float_eq s.Model.obs_cooldown s'.Model.obs_cooldown);
  assert_equal s.Model.next_powerup_score s'.Model.next_powerup_score;
  assert_bool "powerup flash unchanged"
    (float_eq s.Model.powerup_flash s'.Model.powerup_flash)

(* Obstacle cooldown decreases but does not spawn when still positive *)
let test_obstacle_cooldown_decrements _ =
  let s = Model.initial () in
  let initial_count = List.length s.Model.obstacles in
  let s = { s with obs_cooldown = 1.0 } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.1 in
  assert_bool "obstacle count unchanged"
    (List.length s'.Model.obstacles = initial_count);
  assert_bool "cooldown decreased" (s'.Model.obs_cooldown < s.Model.obs_cooldown)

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

(* Ducking inset should reduce collision and possibly avoid edge contact *)
let test_duck_inset_reduces_collision _ =
  let s = Model.initial () in
  let caml =
    { s.Model.caml with x = 50.0; y = 0.0; inset = Model.caml_standing_inset }
  in
  let obstacle = Model.{ x = 86.0; y = 0.0; variant = 0; inset = 5.0 } in
  let s = { s with caml; obstacles = [ obstacle ]; score = 0 } in
  let s_standing = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  let s_ducking = Model.update s ~jump:false ~duck:true ~dt:0.0 in
  assert_bool "collision when standing" s_standing.Model.game_over;
  assert_bool "no collision when ducking" (not s_ducking.Model.game_over)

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

(* Duck flag should reset when airborne even if duck input is true *)
let test_duck_flag_resets_in_air _ =
  let s = Model.initial () in
  let caml = { s.Model.caml with y = 50.0 } in
  let s = { s with caml } in
  let s' = Model.update s ~jump:false ~duck:true ~dt:0.05 in
  assert_bool "duck flag false in air" (not s'.Model.caml.duck);
  assert_bool "inset remains standing"
    (float_eq s'.Model.caml.inset Model.caml_standing_inset)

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

(* Power-up threshold should grow geometrically over multiple collections *)
let test_powerup_threshold_growth _ =
  let s = Model.initial () in
  let powerup = Model.{ x = s.Model.caml.x; y = s.Model.caml.y; inset = 0.0 } in
  let s =
    {
      s with
      score = 2000;
      powerups = [ powerup ];
      next_powerup_score = 1000;
      powerup_step = 2000;
      obstacles = [];
    }
  in
  let s1 = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  let s1 = { s1 with powerups = [ powerup ]; score = s1.Model.score + 1000 } in
  let s2 = Model.update s1 ~jump:false ~duck:false ~dt:0.0 in
  assert_bool "threshold grew twice"
    (s2.Model.next_powerup_score > s1.Model.next_powerup_score);
  assert_bool "step grew twice" (s2.Model.powerup_step > s1.Model.powerup_step)

(* Power-up spawns to the right of existing obstacles (off-screen) *)
let test_powerup_spawns_offscreen _ =
  let s = Model.initial () in
  let obs = Model.{ x = 900.0; y = 0.0; variant = 0; inset = 5.0 } in
  let s =
    {
      s with
      obstacles = [ obs ];
      powerups = [];
      score = 5000;
      next_powerup_score = 0;
    }
  in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  match s'.Model.powerups with
  | [] -> assert_failure "expected a powerup to spawn"
  | p :: _ -> assert_bool "powerup spawns to the right" (p.Model.x > obs.Model.x)

(* Power-up flash should decay to zero after sufficient time *)
let test_powerup_flash_zero_after_decay _ =
  let base = Model.initial () in
  let s = { base with powerup_flash = 0.5 } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:2.0 in
  assert_bool "flash fully decayed" (float_eq s'.Model.powerup_flash 0.0)

(* Power-up spawn should not advance threshold if not collected *)
let test_powerup_threshold_static_without_collect _ =
  let s = Model.initial () in
  let s =
    {
      s with
      score = 5000;
      powerups = [];
      obstacles = [];
      next_powerup_score = 0;
      powerup_step = 2000;
    }
  in
  let s_spawn = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  let s_move = Model.update s_spawn ~jump:false ~duck:false ~dt:0.5 in
  assert_bool "powerup still present" (List.length s_spawn.Model.powerups = 1);
  assert_equal s.Model.next_powerup_score s_move.Model.next_powerup_score;
  assert_equal s.Model.powerup_step s_move.Model.powerup_step

(* Multiple powerups offscreen should all be pruned *)
let test_multiple_powerups_pruned_offscreen _ =
  let s = Model.initial () in
  let p1 = Model.{ x = 10.0; y = 0.0; inset = 0.0 } in
  let p2 = Model.{ x = 30.0; y = 20.0; inset = 0.0 } in
  let s = { s with powerups = [ p1; p2 ] } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:5.0 in
  assert_equal 0 (List.length s'.Model.powerups) ~printer:string_of_int

(* Score should not increase when game_over is true *)
let test_score_frozen_when_game_over _ =
  let base = Model.initial () in
  let s = { base with game_over = true; score = 200 } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:1.0 in
  assert_equal s.Model.score s'.Model.score ~printer:string_of_int

(* Score should remain unchanged when dt = 0 *)
let test_score_unchanged_with_zero_dt _ =
  let s = Model.initial () in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_equal s.Model.score s'.Model.score ~printer:string_of_int

(* Score over multiple frames approximates combined dt score gain *)
let test_score_accumulates_over_frames _ =
  let s = Model.initial () in
  let dt = 0.1 in
  let s1 = Model.update s ~jump:false ~duck:false ~dt in
  let s2 = Model.update s1 ~jump:false ~duck:false ~dt in
  let combined = Model.update s ~jump:false ~duck:false ~dt:(2. *. dt) in
  assert_bool "score accumulated similar"
    (abs (s2.Model.score - combined.Model.score) <= 5)

(* High score should not update if current score is lower on game over *)
let test_high_score_not_updated_when_lower _ =
  let s = Model.initial () in
  let s =
    {
      s with
      high_score = 1000;
      score = 500;
      caml = { s.Model.caml with x = 100.0; y = 0.0 };
      obstacles = [ Model.{ x = 100.0; y = 0.0; variant = 0; inset = 0.0 } ];
    }
  in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_bool "game over triggered" s'.Model.game_over;
  assert_equal 1000 s'.Model.high_score

(* Power-up blocked initially, then spawns after obstacle removed *)
let test_powerup_spawns_after_block_removed _ =
  Random.init 0;
  let s = Model.initial () in
  (* Cover all y values 0..80 with blockers spaced < 20 apart *)
  let blockers =
    [ 0.0; 15.0; 30.0; 45.0; 60.0; 75.0; 90.0 ]
    |> List.map (fun y -> Model.{ x = 1200.0; y; variant = 0; inset = 0.0 })
  in
  let s =
    {
      s with
      score = 3000;
      powerups = [];
      obstacles = blockers;
      next_powerup_score = 1000;
      obs_cooldown = 100.0;
    }
  in
  let s_blocked = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_equal 0 (List.length s_blocked.Model.powerups) ~printer:string_of_int;
  let s_unblocked = { s_blocked with obstacles = []; obs_cooldown = 100.0 } in
  let s_spawn = Model.update s_unblocked ~jump:false ~duck:false ~dt:0.0 in
  assert_bool "powerup spawned after unblock"
    (List.length s_spawn.Model.powerups = 1)

(* Power-up step/threshold unchanged when spawn is blocked *)
let test_powerup_threshold_static_when_blocked _ =
  let s = Model.initial () in
  (* Cover all y values 0..80 with blockers spaced < 20 apart *)
  let blockers =
    [ 0.0; 15.0; 30.0; 45.0; 60.0; 75.0; 90.0 ]
    |> List.map (fun y -> Model.{ x = 1200.0; y; variant = 0; inset = 0.0 })
  in
  let s =
    {
      s with
      score = 2000;
      powerups = [];
      obstacles = blockers;
      next_powerup_score = 1000;
      powerup_step = 2000;
    }
  in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_equal 0 (List.length s'.Model.powerups);
  assert_equal s.Model.next_powerup_score s'.Model.next_powerup_score;
  assert_equal s.Model.powerup_step s'.Model.powerup_step

(* New obstacle spawn should appear offscreen to the right after cooldown
   reset *)
let test_new_obstacle_spawn_position _ =
  let s = Model.initial () in
  let s =
    {
      s with
      obstacles = [];
      obs_cooldown = -0.1;
      elapsed_secs = 10.0;
      speed = Model.initial_speed;
    }
  in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  match s'.Model.obstacles with
  | [] -> assert_failure "expected obstacle spawn"
  | o :: _ -> assert_bool "spawned offscreen to the right" (o.Model.x >= 900.0)

(* Power-up spawns to the right of existing obstacles (off-screen) *)
let test_powerup_spawns_offscreen _ =
  let s = Model.initial () in
  let obs = Model.{ x = 900.0; y = 0.0; variant = 0; inset = 5.0 } in
  let s =
    {
      s with
      obstacles = [ obs ];
      powerups = [];
      score = 5000;
      next_powerup_score = 0;
    }
  in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  match s'.Model.powerups with
  | [] -> assert_failure "expected a powerup to spawn"
  | p :: _ -> assert_bool "powerup spawns to the right" (p.Model.x > obs.Model.x)

(* Gravity should decrease vertical velocity when airborne *)
let test_gravity_pulls_down _ =
  let s = Model.initial () in
  (* Start with positive velocity, in air *)
  let s = { s with caml = { s.Model.caml with y = 50.0; vy = 100.0 } } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.1 in
  assert_bool "vy decreased" (s'.Model.caml.vy < s.Model.caml.vy)

(* Velocity should cross zero at jump apex *)
let test_jump_apex _ =
  let s = Model.initial () in
  (* Start with small positive velocity, in air *)
  let s = { s with caml = { s.Model.caml with y = 1000.0; vy = 10.0 } } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.5 in
  assert_bool "vy became negative" (s'.Model.caml.vy < 0.0)

(* Test collision with variant 2 (similar to variant 1) *)
let test_collision_variant_2 _ =
  let s = Model.initial () in
  let caml = { s.Model.caml with x = 100.0; y = 0.0 } in
  (* Variant 2 has inset 6.0 *)
  let obs = Model.{ x = 100.0; y = 0.0; variant = 2; inset = 6.0 } in
  let s = { s with caml; obstacles = [ obs ] } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_bool "collision with variant 2" s'.Model.game_over

(* Test near miss on X axis (just to the right) *)
let test_near_miss_x _ =
  let s = Model.initial () in
  let caml = { s.Model.caml with x = 100.0; y = 0.0 } in
  (* Obstacle at x=200 is far enough away *)
  let obs = Model.{ x = 200.0; y = 0.0; variant = 0; inset = 0.0 } in
  let s = { s with caml; obstacles = [ obs ] } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_bool "no collision (x gap)" (not s'.Model.game_over)

(* Test near miss on Y axis *)
let test_near_miss_y _ =
  let s = Model.initial () in
  let caml = { s.Model.caml with x = 100.0; y = 0.0 } in
  (* Vulture high up. *)
  let obs = Model.{ x = 100.0; y = 100.0; variant = 3; inset = 8.0 } in
  let s = { s with caml; obstacles = [ obs ] } in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.0 in
  assert_bool "no collision (y gap)" (not s'.Model.game_over)

(* Verify vulture flies over ducking camel *)
let test_vulture_flyover _ =
  let s = Model.initial () in
  let caml = { s.Model.caml with x = 100.0; y = 0.0; inset = 24.0 } in
  let obs = Model.{ x = 100.0; y = 0.0; variant = 3; inset = 8.0 } in
  let s = { s with caml; obstacles = [ obs ] } in
  let s' = Model.update s ~jump:false ~duck:true ~dt:0.0 in
  assert_bool "vulture flies over" (not s'.Model.game_over)

(* Score accumulation with low dt *)
let test_score_low_dt _ =
  let s = Model.initial () in
  let s' = Model.update s ~jump:false ~duck:false ~dt:0.001 in
  assert_equal s.Model.score s'.Model.score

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
         "high score malformed" >:: test_high_score_malformed;
         "powerup spawns" >:: test_powerup_spawns;
         "powerup blocked" >:: test_powerup_spawn_blocked;
         "powerup height bounds" >:: test_powerup_height_bounds;
         "obstacle spawn resets cooldown"
         >:: test_obstacle_spawn_resets_cooldown;
         "powerup collects" >:: test_powerup_collects_and_scores;
         "powerup does not stack" >:: test_powerup_does_not_stack;
         "powerup not collected when far"
         >:: test_powerup_not_collected_when_far;
         "powerup flash decays" >:: test_powerup_flash_decays;
         "powerup flash zero after decay"
         >:: test_powerup_flash_zero_after_decay;
         "powerup advances threshold" >:: test_powerup_advances_threshold;
         "powerup not spawned on collision"
         >:: test_powerup_not_spawned_on_collision;
         "duck inset ground" >:: test_duck_inset_ground;
         "duck inset reduces collision" >:: test_duck_inset_reduces_collision;
         "duck inset air" >:: test_duck_inset_air;
         "duck flag resets in air" >:: test_duck_flag_resets_in_air;
         "powerup offscreen" >:: test_powerup_offscreen;
         "high score missing file" >:: test_high_score_missing_file;
         "game over state frozen" >:: test_game_over_state_frozen;
         "obstacle cooldown decrements" >:: test_obstacle_cooldown_decrements;
         "powerup threshold static without collect"
         >:: test_powerup_threshold_static_without_collect;
         "multiple powerups pruned offscreen"
         >:: test_multiple_powerups_pruned_offscreen;
         "score frozen when game over" >:: test_score_frozen_when_game_over;
         "score unchanged with zero dt" >:: test_score_unchanged_with_zero_dt;
         "score accumulates over frames" >:: test_score_accumulates_over_frames;
         "high score not updated when lower"
         >:: test_high_score_not_updated_when_lower;
         "powerup spawns after block removed"
         >:: test_powerup_spawns_after_block_removed;
         "powerup threshold static when blocked"
         >:: test_powerup_threshold_static_when_blocked;
         "new obstacle spawn position" >:: test_new_obstacle_spawn_position;
         "collision variant 0" >:: test_collision_variant_0;
         "collision variant 1" >:: test_collision_variant_1;
         "corrupt highscore" >:: test_corrupt_highscore_file;
         "save highscore fail" >:: test_save_high_score_failure;
         "is game over func" >:: test_is_game_over_func;
         "powerup threshold growth" >:: test_powerup_threshold_growth;
         "powerup spawns offscreen" >:: test_powerup_spawns_offscreen;
         "gravity pulls down" >:: test_gravity_pulls_down;
         "jump apex" >:: test_jump_apex;
         "collision variant 2" >:: test_collision_variant_2;
         "near miss x" >:: test_near_miss_x;
         "near miss y" >:: test_near_miss_y;
         "vulture flyover" >:: test_vulture_flyover;
         "score low dt" >:: test_score_low_dt;
       ]

let () = run_test_tt_main suite
