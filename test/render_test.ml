open OUnit2
module R = Project3110.Render
module M = Project3110.Model

(* Coordinate tests. *)
let test_coords_ground _ =
  let c = 
    { M.x = 100.0; y = 0.0; vy = 0.0; inset = 0.0; sprite_index = 0 } 
  in
  let x, y, w, h = R.compute_draw_coords c in
  assert_equal 100 x;
  assert_equal R.sprite_w w;
  assert_equal R.sprite_h h;
  let expected_y = 300 - 40 - R.sprite_h in
  assert_equal expected_y y

let test_coords_air _ =
  let c = 
    { M.x = 50.0; y = 30.0; vy = 0.0; inset = 0.0; sprite_index = 0 }
  in
  let x, y, _, _ = R.compute_draw_coords c in
  assert_equal 50 x;
  let expected_y = 300 - 40 - 30 - R.sprite_h in
  assert_equal expected_y y

let test_coords_with_offset _ =
  R.set_bg_ground_offset 20;
  let c = 
    { M.x = 10.0; y = 20.0; vy = 0.0; inset = 0.0; sprite_index = 0 }
  in
  let x, y, _, _ = R.compute_draw_coords c in
  assert_equal 10 x;
  let expected_y = 300 - 40 + 20 - 20 - R.sprite_h in
  assert_equal expected_y y

(* Obstacle coordinate helper test. *)
let test_coords_obs _ =
  let o = 
    { M.x = 80.0; y = 10.0; variant = 0; inset = 0.0 } 
  in
  let x, y, w, h = R.compute_draw_coords_obs o in
  assert_equal 80 x;
  assert_equal w R.sprite_w;
  assert_equal h R.sprite_h

(* Draw functions with no renderer. *)
let test_draw_caml_no_renderer _ =
  let c = 
    { M.x = 0.0; y = 0.0; vy = 0.0; inset = 0.0; sprite_index = 0 }
  in
  R.draw_caml c;
  assert_bool "draw_caml returned safely" true

let test_draw_caml_duck _ =
  let c = 
    { M.x = 0.0; y = 0.0; vy = 0.0; inset = 0.0; sprite_index = 0 }
  in
  let input = Project3110.Input.{ quit = false; jump = false; duck = true } in
  R.draw_caml_with_input ~input c;
  assert_bool "duck path executed" true

let test_draw_caml_normal _ =
  let c = 
    { M.x = 0.0; y = 0.0; vy = 0.0; inset = 0.0; sprite_index = 0 }
  in
  let input = Project3110.Input.{ quit = false; jump = false; duck = false } in
  R.draw_caml_with_input ~input c;
  assert_bool "normal path executed" true

(* Making obstacles with different variants. *)
let make_obs var = 
  { M.x = 0.0; y = 0.0; variant = var; inset = 0.0 }

let test_draw_obstacle _ =
  R.draw_obstacle (make_obs 0);
  R.draw_obstacle (make_obs 1);
  R.draw_obstacle (make_obs 2);
  R.draw_obstacle (make_obs 3);
  R.draw_obstacle (make_obs 99);
  assert_bool "all obstacles passed" true

(* Testing when renderer is none and font is none. *)
let test_present_no_renderer _ =
  R.present ();
  assert_bool "present returned" true

let test_draw_score_no_renderer _ =
  R.draw_score 123;
  assert_bool "score returned" true

let test_draw_banner_no_renderer _ =
  R.draw_banner "Hello" 50;
  assert_bool "banner returned" true

let test_draw_start_images _ =
  R.draw_start_images ();
  assert_bool "start images returned" true

let test_draw_game_over_images _ =
  R.draw_game_over_images 42;
  assert_bool "game over returned" true

let suite =
  "Render tests"
  >::: [
         "coords_ground" >:: test_coords_ground;
         "coords_air" >:: test_coords_air;
         "coords_offset" >:: test_coords_with_offset;
         "coords_obs" >:: test_coords_obs;
         "draw_caml" >:: test_draw_caml_no_renderer;
         "draw_caml_duck" >:: test_draw_caml_duck;
         "draw_caml_normal" >:: test_draw_caml_normal;
         "draw_obstacle" >:: test_draw_obstacle;
         "present_empty" >:: test_present_no_renderer;
         "score_empty" >:: test_draw_score_no_renderer;
         "banner_empty" >:: test_draw_banner_no_renderer;
         "start_images" >:: test_draw_start_images;
         "game_over_images" >:: test_draw_game_over_images;
       ]

let () = run_test_tt_main suite
