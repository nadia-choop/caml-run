open OUnit2
open Project3110

let test_constants _ =
  assert_equal 64.0 Constants.camel_w;
  assert_equal 64.0 Constants.camel_h;
  assert_equal 48.0 Constants.obstacle_w;
  assert_equal 64.0 Constants.obstacle_h

let test_dimensions_positive _ =
  assert_bool "camel_w > 0" (Constants.camel_w > 0.);
  assert_bool "camel_h > 0" (Constants.camel_h > 0.);
  assert_bool "obstacle_w > 0" (Constants.obstacle_w > 0.);
  assert_bool "obstacle_h > 0" (Constants.obstacle_h > 0.)

let test_camel_wider_than_obstacle _ =
  assert_bool "camel is wider than obstacle"
    (Constants.camel_w > Constants.obstacle_w)

(* Sanity check proportions: obstacle height roughly matches camel height *)
let test_obstacle_height_reasonable _ =
  assert_bool "obstacle height near camel height"
    (Constants.obstacle_h >= Constants.camel_h *. 0.8
    && Constants.obstacle_h <= Constants.camel_h *. 1.2)

let suite =
  "constants"
  >::: [
         "constants" >:: test_constants;
         "dimensions positive" >:: test_dimensions_positive;
         "camel wider" >:: test_camel_wider_than_obstacle;
         "obstacle height reasonable" >:: test_obstacle_height_reasonable;
       ]

let () = run_test_tt_main suite
