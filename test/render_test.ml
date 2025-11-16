open OUnit2

(* We test the pure helper compute_draw_coords in Render. Use the wrapped module path.
   This test does not require initializing SDL.
*)

let test_coords _ =
  let dino = Project3110.Model.{ x = 100.0; y = 0.0; vy = 0.0 } in
  let (x, y, w, h) = Project3110.Render.compute_draw_coords dino in
  assert_equal 100 x;
  assert_equal (Project3110.Render.sprite_w) w;
  assert_equal (Project3110.Render.sprite_h) h

let suite = "Render tests" >::: [ "coords" >:: test_coords ]
let () = run_test_tt_main suite
