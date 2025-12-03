open OUnit2
open Project3110

let test_constants _ =
  assert_equal 64.0 Constants.camel_w;
  assert_equal 64.0 Constants.camel_h;
  assert_equal 48.0 Constants.obstacle_w;
  assert_equal 64.0 Constants.obstacle_h

let suite = "constants" >::: [ "constants" >:: test_constants ]
let () = run_test_tt_main suite
