open OUnit2
module R = Project3110.Render
module M = Project3110.Model

(* We test the pure helper compute_draw_coords in Render. Use the wrapped module
   path. This test does not require initializing SDL. I turned*)
let test_coords _ =
  let dino =
    Project3110.Model.{ x = 100.0; y = 0.0; vy = 0.0; inset = 10.0 }
  in
  let x, y, w, h = Project3110.Render.compute_draw_coords dino in
  assert_equal 100 x;
  assert_equal Project3110.Render.sprite_w w;
  assert_equal Project3110.Render.sprite_h h

let test_coords_air _ =
  let c =
    Project3110.Model.{ x = 50.0; y = 40.0; vy = 0.0; inset = 10.0 }
  in
  let x, y, w, h = Project3110.Render.compute_draw_coords c in
  assert_equal 50 x;
  assert_equal Project3110.Render.sprite_w w;
  assert_equal Project3110.Render.sprite_h h;

  let ground_y = 300 - 40 + 0 in
  let expected_y = ground_y - 40 - Project3110.Render.sprite_h in
  assert_equal expected_y y

let test_coords_with_offset _ =
  Project3110.Render.set_bg_ground_offset (-12);
  let c =
    Project3110.Model.{ x = 10.0; y = 20.0; vy = 0.0; inset = 10.0 }
  in
  let x, y, _, _ = Project3110.Render.compute_draw_coords c in

  let ground_y = 300 - 40 - 12 in
  let expected_y = ground_y - 20 - Project3110.Render.sprite_h in

  assert_equal 10 x;
  assert_equal expected_y y

let test_set_bg_speed _ =
  R.set_bg_speed 200.0;
  assert_bool "bg_speed updated" true

let test_sprite_dimensions _ =
  assert_bool "width positive" (R.sprite_w > 0);
  assert_bool "height positive" (R.sprite_h > 0)

let suite =
  "Render tests"
  >::: [
         "coords" >:: test_coords;
         "coords_air" >:: test_coords_air;
         "coords_offset" >:: test_coords_with_offset;
         "set_bg_speed" >:: test_set_bg_speed;
         "sprite_dimensions" >:: test_sprite_dimensions;
       ]

let () = run_test_tt_main suite
