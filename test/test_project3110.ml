open OUnit2
open Project3110

(* Placeholder test until modules are implemented *)
let test_placeholder _ = assert_equal 1 1
let suite = "Test Suite" >::: [ "test_placeholder" >:: test_placeholder ]
let () = run_test_tt_main suite
