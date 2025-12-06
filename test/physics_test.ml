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

(* Height should increase for several frames after jump until gravity cancels
   velocity *)
let test_height_rises_until_apex _ =
  let y = 0.0 in
  let vy = 0.0 in
  let dt = 0.01 in
  (* first frame jump *)
  let y1, vy1 = P.update_caml ~y ~vy ~jump:true ~dt in
  (* second frame, no jump, still rising *)
  let y2, vy2 = P.update_caml ~y:y1 ~vy:vy1 ~jump:false ~dt in
  assert_bool "y continued rising before apex" (y2 > y1);
  assert_bool "velocity still positive before apex" (vy2 > 0.)

(* Once velocity becomes negative, height must decrease on next frame *)
let test_height_drops_after_apex _ =
  let y = 50.0 in
  let vy = 5.0 in
  let dt = 0.1 in
  (* first update: vy becomes negative but y stays > 0 *)
  let y1, vy1 = P.update_caml ~y ~vy ~jump:false ~dt in
  assert_bool "first update still above ground" (y1 > 0.);
  assert_bool "velocity now downward" (vy1 < 0.);
  (* second update: should move downward *)
  let y2, _ = P.update_caml ~y:y1 ~vy:vy1 ~jump:false ~dt in
  assert_bool "height decreases after apex" (y2 < y1)

(* Repeated updates with no jump should produce monotonic downward
   acceleration *)
let test_monotonic_fall_velocity _ =
  let y = 300.0 in
  let vy = 0.0 in
  let dt = 0.05 in
  let _, v1 = P.update_caml ~y ~vy ~jump:false ~dt in
  let _, v2 = P.update_caml ~y:250.0 ~vy:v1 ~jump:false ~dt in
  assert_bool "falling accelerates" (v2 < v1)

(* Large negative velocity should still properly clamp on landing *)
let test_extreme_velocity_landing _ =
  let y = 5.0 in
  let vy = -5000.0 in
  let dt = 0.1 in
  let y', vy' = P.update_caml ~y ~vy ~jump:false ~dt in
  assert_bool "y clamps to ground" (float_eq y' 0.0);
  assert_bool "vy clamps to 0 on ground" (float_eq vy' 0.0)

(* Velocity should not exceed jump_speed immediately after ground jump *)
let test_no_overshoot_jump_speed _ =
  let y = 0.0 in
  let vy = 0.0 in
  let dt = 0.001 in
  let _, vy' = P.update_caml ~y ~vy ~jump:true ~dt in
  let upper_bound = P.jump_speed in
  assert_bool "jump velocity never exceeds jump_speed" (vy' <= upper_bound)

(* A small dt should produce a very small displacement *)
let test_small_dt_tiny_motion _ =
  let y = 100.0 in
  let vy = 20.0 in
  let dt = 0.0001 in
  let y', _ = P.update_caml ~y ~vy ~jump:false ~dt in
  assert_bool "small dt -> tiny movement" (abs_float (y' -. y) < 0.01)

(* Successive updates should accumulate gravity linearly *)
let test_gravity_linear_accumulation _ =
  let y = 100.0 in
  let vy = 0.0 in
  let dt = 0.1 in
  let _, vy1 = P.update_caml ~y ~vy ~jump:false ~dt in
  let _, vy2 = P.update_caml ~y:50.0 ~vy:vy1 ~jump:false ~dt in
  let expected_vy2 = vy1 -. (P.gravity *. dt) in
  assert_bool "gravity accumulates linearly" (float_eq vy2 expected_vy2)

(* Jump effect should be frame-local: two consecutive frames should only jump
   once *)
let test_jump_only_once_per_frame _ =
  let y = 0.0 in
  let vy = 0.0 in
  let dt = 0.02 in
  (* first frame jump triggers *)
  let _, vy1 = P.update_caml ~y ~vy ~jump:true ~dt in
  (* second frame with jump=true should NOT trigger since y>0 *)
  let _, vy2 = P.update_caml ~y:10.0 ~vy:vy1 ~jump:true ~dt in
  assert_bool "second jump ignored because in air" (vy2 < vy1)

(* Extremely high initial height should not affect fall logic *)
let test_extreme_initial_height _ =
  let y = 10000.0 in
  let vy = 0.0 in
  let dt = 0.1 in
  let y', vy' = P.update_caml ~y ~vy ~jump:false ~dt in
  assert_bool "still falling from extreme height" (vy' < 0.);
  assert_bool "height decreases from extreme height" (y' < y)

(* Zero gravity would produce no acceleration — test by temporarily simulating
   it *)
let test_zero_gravity_behavior _ =
  (* simulate zero gravity: manually compute expected outcome *)
  let y = 200.0 in
  let vy = 40.0 in
  let dt = 0.1 in
  let vy_no_grav = vy in
  let y_no_grav = y +. (vy *. dt) in

  (* simulate gravitational case for comparison—should differ *)
  let y', vy' = P.update_caml ~y ~vy ~jump:false ~dt in

  assert_bool "gravity changes velocity" (not (float_eq vy_no_grav vy'));
  assert_bool "gravity changes position" (not (float_eq y_no_grav y'))

(* A downward-moving camel should fall faster if dt is larger *)
let test_faster_fall_with_larger_dt _ =
  let y = 200.0 in
  let vy = -50.0 in
  let y_small, _ = P.update_caml ~y ~vy ~jump:false ~dt:0.01 in
  let y_large, _ = P.update_caml ~y ~vy ~jump:false ~dt:0.05 in
  assert_bool "larger dt produces bigger downward displacement" (y_large < y_small)

(* Velocity should decrease linearly with constant time steps *)
let test_linear_velocity_decay _ =
  let y = 200.0 in
  let vy = 100.0 in
  let dt = 0.02 in
  let _, vy1 = P.update_caml ~y ~vy ~jump:false ~dt in
  let _, vy2 = P.update_caml ~y ~vy:vy1 ~jump:false ~dt in
  assert_bool "velocities decrease linearly" (float_eq (vy2 -. vy1) (vy1 -. vy))

(* If vy is exactly zero in the air, the camel must begin falling *)
let test_zero_velocity_starting_fall _ =
  let y = 100.0 in
  let vy = 0.0 in
  let _, vy' = P.update_caml ~y ~vy ~jump:false ~dt:0.05 in
  assert_bool "zero velocity begins downward fall" (vy' < 0.)

(* If dt is extremely tiny, floating-point stability holds *)
let test_extremely_small_dt_stability _ =
  let y = 10.0 in
  let vy = 1.0 in
  let dt = 1e-9 in
  let y', vy' = P.update_caml ~y ~vy ~jump:false ~dt in
  assert_bool "y barely changes" (abs_float (y' -. y) < 1e-6);
  assert_bool "vy barely changes" (abs_float (vy' -. vy) < 1e-6)

(* Jump exactly at y=0 but with negative vy (should ignore negative vy) *)
let test_jump_from_ground_ignores_negative_vy _ =
  let y = 0.0 in
  let vy = -200.0 in
  let dt = 0.01 in
  let _, vy' = P.update_caml ~y ~vy ~jump:true ~dt in
  assert_bool "jump overrides negative velocity" (vy' > 0.)

let test_no_jump_when_near_ground _ =
  let y = 0.0001 in
  let vy = 0.0 in
  let dt = 0.02 in
  let y', vy' = P.update_caml ~y ~vy ~jump:true ~dt in
  assert_bool "jump ignored near ground" (vy' <= 0.0);
  assert_bool "clamped to ground" (float_eq y' 0.0);
  assert_bool "velocity zero on ground clamp" (float_eq vy' 0.0)

(* A huge upward velocity must decrease due to gravity but remain positive for one step *)
let test_huge_upward_velocity _ =
  let y = 0.0 in
  let vy = 2000.0 in
  let dt = 0.01 in
  let _, vy' = P.update_caml ~y ~vy ~jump:false ~dt in
  assert_bool "still rising after short time" (vy' > 0.)

(* If velocity is small upward, a sufficiently large dt should make the camel fall *)
let test_dt_controls_apex _ =
  let y = 100.0 in
  let vy = 10.0 in
  let small_dt = 0.005 in
  let large_dt = 0.2 in
  let _, vy_small = P.update_caml ~y ~vy ~jump:false ~dt:small_dt in
  let _, vy_large = P.update_caml ~y ~vy ~jump:false ~dt:large_dt in
  assert_bool "small dt keeps vy positive" (vy_small > 0.);
  assert_bool "large dt flips vy negative" (vy_large < 0.)

(* Symmetry test: two equal and opposite velocities should fall with equal magnitude change *)
let test_symmetric_velocity_decay _ =
  let y = 100.0 in
  let dt = 0.05 in
  let vy_up = 50.0 in
  let vy_down = -50.0 in
  let _, vy1 = P.update_caml ~y ~vy:vy_up ~jump:false ~dt in
  let _, vy2 = P.update_caml ~y ~vy:vy_down ~jump:false ~dt in
assert_bool "gravity applies same magnitude change"
  (float_eq (abs_float (vy1 -. vy_up)) (abs_float (vy2 -. vy_down)))

(* Repeated zero-dt updates should not change anything *)
let test_repeated_zero_dt_no_change _ =
  let y = 33.0 in
  let vy = -12.0 in
  let y1, vy1 = P.update_caml ~y ~vy ~jump:false ~dt:0.0 in
  let y2, vy2 = P.update_caml ~y:y1 ~vy:vy1 ~jump:false ~dt:0.0 in
  assert_bool "y unchanged" (float_eq y y2);
  assert_bool "vy unchanged" (float_eq vy vy2)

(* Jump immediately followed by an extremely large dt -> should land instantly *)
let test_jump_then_large_dt_causes_landing _ =
  let y = 0.0 in
  let vy = 0.0 in
  let dt1 = 0.01 in
  let dt2 = 2.0 in
  let y1, vy1 = P.update_caml ~y ~vy ~jump:true ~dt:dt1 in
  let y2, vy2 = P.update_caml ~y:y1 ~vy:vy1 ~jump:false ~dt:dt2 in
  assert_bool "landed after large dt" (float_eq y2 0.0 && float_eq vy2 0.0)

(* For extremely large dt starting in the air, camel always ends on ground *)
let test_extreme_dt_from_air _ =
  let y = 500.0 in
  let vy = 0.0 in
  let dt = 10.0 in
  let y', vy' = P.update_caml ~y ~vy ~jump:false ~dt in
  assert_bool "grounded" (float_eq y' 0.0);
  assert_bool "velocity zero after extreme dt" (float_eq vy' 0.0)

(* After reaching ground, further falling velocity never accumulates *)
let test_no_velocity_accumulation_on_ground _ =
  let y = 0.0 in
  let vy = -100.0 in
  let dt = 0.5 in
  let y1, vy1 = P.update_caml ~y ~vy ~jump:false ~dt in
  let y2, vy2 = P.update_caml ~y:y1 ~vy:vy1 ~jump:false ~dt in
  assert_bool "stay grounded" (float_eq y2 0.0);
  assert_bool "no additional downward accumulation" (float_eq vy2 0.0)

(* Jump followed by immediate small fall should keep y>0 *)
let test_jump_with_tiny_fall_after _ =
  let y = 0.0 in
  let vy = 0.0 in
  let dt_jump = 0.01 in
  let dt_fall = 0.005 in
  let y1, vy1 = P.update_caml ~y ~vy ~jump:true ~dt:dt_jump in
  let y2, _ = P.update_caml ~y:y1 ~vy:vy1 ~jump:false ~dt:dt_fall in
  assert_bool "still above ground after tiny fall" (y2 > 0.)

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
         "height rises until apex" >:: test_height_rises_until_apex;
         "height drops after apex" >:: test_height_drops_after_apex;
         "monotonic fall velocity" >:: test_monotonic_fall_velocity;
         "extreme velocity landing" >:: test_extreme_velocity_landing;
         "no overshoot jump speed" >:: test_no_overshoot_jump_speed;
         "small dt tiny motion" >:: test_small_dt_tiny_motion;
         "gravity linear accumulation" >:: test_gravity_linear_accumulation;
         "jump only once per frame" >:: test_jump_only_once_per_frame;
         "extreme initial height" >:: test_extreme_initial_height;
         "zero gravity comparison" >:: test_zero_gravity_behavior;
                  "faster fall with larger dt" >:: test_faster_fall_with_larger_dt;
         "linear velocity decay" >:: test_linear_velocity_decay;
         "zero velocity begins fall" >:: test_zero_velocity_starting_fall;
         "extremely small dt stability" >:: test_extremely_small_dt_stability;
         "jump from ground ignores negative vy" >:: test_jump_from_ground_ignores_negative_vy;
         "no jump when near ground" >:: test_no_jump_when_near_ground;
         "huge upward velocity still rising" >:: test_huge_upward_velocity;
         "dt controls apex" >:: test_dt_controls_apex;
         "symmetric velocity decay" >:: test_symmetric_velocity_decay;
         "repeated zero dt no change" >:: test_repeated_zero_dt_no_change;
         "jump then large dt causes landing" >:: test_jump_then_large_dt_causes_landing;
         "extreme dt from air grounds camel" >:: test_extreme_dt_from_air;
         "no velocity accumulation on ground" >:: test_no_velocity_accumulation_on_ground;
         "jump then tiny fall stays above ground" >:: test_jump_with_tiny_fall_after;

       ]

let () = run_test_tt_main suite
