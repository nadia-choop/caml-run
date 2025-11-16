open OUnit2
open Project3110

let eps = 1e-6
let float_eq a b = abs_float (a -. b) < eps

let test_initial _ =
  let s = Project3110.Model.initial () in
  assert_equal 0.0 s.Project3110.Model.dino.y ~printer:string_of_float;
  assert_equal 0.0 s.Project3110.Model.dino.vy ~printer:string_of_float

let test_jump_from_ground _ =
  let s = Project3110.Model.initial () in
  let s' = Project3110.Model.update s ~jump:true ~dt:0.016 in
  assert_bool "dino y increased after jump" (s'.Project3110.Model.dino.y > 0.);
  assert_bool "dino vy positive after jump" (s'.Project3110.Model.dino.vy > 0.)

let test_landing _ =
  let rec sim state steps last_jump_step =
    if steps = 0 then state
    else
      let jump = steps = last_jump_step in
      let state' = Project3110.Model.update state ~jump ~dt:0.02 in
      sim state' (steps - 1) last_jump_step
  in
  let final = sim (Project3110.Model.initial ()) 200 190 in
  assert_bool "dino back on ground (y==0)"
    (float_eq final.Project3110.Model.dino.y 0.0);
  assert_bool "dino vy zero on ground"
    (float_eq final.Project3110.Model.dino.vy 0.0)

let suite =
  "Model tests"
  >::: [
         "initial" >:: test_initial;
         "jump" >:: test_jump_from_ground;
         "landing" >:: test_landing;
       ]

let () = run_test_tt_main suite
