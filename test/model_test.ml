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
  let s' = Model.update s ~jump:true ~dt:0.016 in
  assert_bool "caml y increased after jump" (s'.Model.caml.y > 0.);
  assert_bool "caml vy positive after jump" (s'.Model.caml.vy > 0.)

(* After enough simulation steps, camel should land back on y=0. *)
let test_landing _ =
  let rec sim state steps last_jump_step =
    if steps = 0 then state
    else
      let jump = steps = last_jump_step in
      let state' = Model.update state ~jump ~dt:0.02 in
      sim state' (steps - 1) last_jump_step
  in
  let final = sim (Model.initial ()) 200 190 in
  assert_bool "caml back on ground (y==0)" (float_eq final.Model.caml.y 0.0);
  assert_bool "caml vy zero on ground" (float_eq final.Model.caml.vy 0.0)

(* Speed should increase slightly every frame. *)
let test_speed_increases _ =
  let s = Model.initial () in
  let dt = 0.5 in
  let s' = Model.update s ~jump:false ~dt in
  assert_bool "speed should increase after update"
    (s'.Model.speed > s.Model.speed)

(* Score should increase as time passes. *)
let test_score_increases _ =
  let s = Model.initial () in
  let dt = 1.0 in
  let s' = Model.update s ~jump:false ~dt in

  let expected = int_of_float ((Model.initial_speed +. (5.0 *. dt)) *. dt) in

  assert_equal expected s'.Model.score ~printer:string_of_int

let suite =
  "Model tests"
  >::: [
         "initial" >:: test_initial;
         "jump" >:: test_jump_from_ground;
         "landing" >:: test_landing;
         "speed increases" >:: test_speed_increases;
         "score increases" >:: test_score_increases;
       ]

let () = run_test_tt_main suite
