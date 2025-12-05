open OUnit2
module P = Project3110.Physics

let eps = 1e-6
let float_eq a b = abs_float (a -. b) < eps

(* Check that gravity and jump_speed are positive constants *)
let test_constants_positive _ =
  assert_bool "gravity > 0" (P.gravity > 0.);
  assert_bool "jump_speed > 0" (P.jump_speed > 0.)

(* Jumping from the ground should create upward velocity and increase height *)
let test_jump_from_ground _ =
  let y = 0.0 in
  let vy = 0.0 in
  let dt = 0.016 in
  let y', vy' = P.update_caml ~y ~vy ~jump:true ~dt in
  assert_bool "vy becomes upward" (vy' > 0.);
  assert_bool "y increases after jump" (y' > 0.)

(* Gravity should pull the jumper downward when in the air *)
let test_gravity_effect _ =
  let y = 50.0 in
  let vy = 0.0 in
  let dt = 0.016 in
  let _, vy' = P.update_caml ~y ~vy ~jump:false ~dt in
  assert_bool "gravity pulls velocity downward" (vy' < 0.)

(* Landing should clamp y=0 and vy=0 *)
let test_landing_clamp _ =
  let y = 1.0 in
  let vy = -500.0 in
  let dt = 0.1 in
  let y', vy' = P.update_caml ~y ~vy ~jump:false ~dt in
  assert_bool "y=0 after landing" (float_eq y' 0.0);
  assert_bool "vy=0 after landing" (float_eq vy' 0.0)

(* Jumping while in the air should be ignored (no double jump) *)
let test_jump_in_air _ =
  let y = 50.0 in
  let vy = 0.0 in
  let dt = 0.016 in
  let _, vy' = P.update_caml ~y ~vy ~jump:true ~dt in
  (* Should only have gravity applied, not jump speed *)
  assert_bool "no jump in air" (vy' < 0.)

(* No movement when dt=0 and no jump *)
let test_zero_dt_no_change _ =
  let y = 25.0 in
  let vy = -10.0 in
  let y', vy' = P.update_caml ~y ~vy ~jump:false ~dt:0.0 in
  assert_bool "y unchanged" (float_eq y y');
  assert_bool "vy unchanged" (float_eq vy vy')

(* Grounded with no jump should stay grounded *)
let test_ground_no_jump_stays_grounded _ =
  let y = 0.0 in
  let vy = 0.0 in
  let y', vy' = P.update_caml ~y ~vy ~jump:false ~dt:0.05 in
  assert_bool "y stays at ground" (float_eq y' 0.0);
  assert_bool "vy stays zero" (float_eq vy' 0.0)

(* Jump impulse should match formula on ground: vy' = jump_speed - g*dt *)
let test_jump_impulse_value _ =
  let y = 0.0 in
  let vy = 0.0 in
  let dt = 0.01 in
  let y', vy' = P.update_caml ~y ~vy ~jump:true ~dt in
  let expected_vy = P.jump_speed -. (P.gravity *. dt) in
  let expected_y = expected_vy *. dt in
  assert_bool "vy matches expected jump impulse" (float_eq vy' expected_vy);
  assert_bool "y matches expected jump displacement" (float_eq y' expected_y)

(* Very large dt should still clamp to ground and zero velocity on landing *)
let test_large_dt_clamps_ground _ =
  let y = 10.0 in
  let vy = -1000.0 in
  let dt = 1.0 in
  let y', vy' = P.update_caml ~y ~vy ~jump:false ~dt in
  assert_bool "y clamped to ground" (float_eq y' 0.0);
  assert_bool "vy clamped to zero" (float_eq vy' 0.0)

(* Two small steps should stay close to one larger step *)
let test_two_small_steps_vs_one_big _ =
  let y = 20.0 in
  let vy = -50.0 in
  let dt = 0.02 in
  let y_big, vy_big = P.update_caml ~y ~vy ~jump:false ~dt in
  let y_half, vy_half = P.update_caml ~y ~vy ~jump:false ~dt:(dt /. 2.) in
  let y_two, vy_two =
    P.update_caml ~y:y_half ~vy:vy_half ~jump:false ~dt:(dt /. 2.)
  in
  assert_bool "y close after two half steps" (float_eq y_big y_two);
  assert_bool "vy close after two half steps" (float_eq vy_big vy_two)

(* Negative dt should act as a no-op *)
let test_negative_dt_no_change _ =
  let y = 10.0 in
  let vy = 5.0 in
  let y', vy' = P.update_caml ~y ~vy ~jump:false ~dt:(-0.1) in
  assert_bool "y unchanged on negative dt" (float_eq y y');
  assert_bool "vy unchanged on negative dt" (float_eq vy vy')

(* Jump while ascending should not add another impulse *)
let test_jump_ignored_when_ascending _ =
  let y = 10.0 in
  let vy = 100.0 in
  let dt = 0.02 in
  let _, vy' = P.update_caml ~y ~vy ~jump:true ~dt in
  assert_bool "still decelerating due to gravity only" (vy' < vy)

let suite =
  "Physics tests"
  >::: [
         "constants_positive" >:: test_constants_positive;
         "jump_from_ground" >:: test_jump_from_ground;
         "gravity_effect" >:: test_gravity_effect;
         "landing_clamp" >:: test_landing_clamp;
         "jump_in_air" >:: test_jump_in_air;
         "zero dt no change" >:: test_zero_dt_no_change;
         "ground no jump stays grounded" >:: test_ground_no_jump_stays_grounded;
         "jump impulse value" >:: test_jump_impulse_value;
         "large dt clamps ground" >:: test_large_dt_clamps_ground;
         "jump ignored when ascending" >:: test_jump_ignored_when_ascending;
       ]

let () = run_test_tt_main suite
