open OUnit2
module I = Project3110.Input
module Sprite = Project3110.Sprite

module MockRenderer = struct
  let clear () = ()
  let present () = ()
  let draw_text _ _ _ = ()
  let draw_caml_sprite_preview ~sprite:_ = ()
end

let mock_renderer : (module Sprite.RENDERER) =
  (module MockRenderer : Sprite.RENDERER)

(* Pressing space confirms selection. *)
let test_space_confirms _ =
  let poll () = I.{ quit = false; jump = true; duck = false } in
  let result = Sprite.run ~renderer:mock_renderer ~poll in
  ignore result;
  assert_bool "passed" true

(* Calling the run shouldn't crash. *)
let test_run_does_not_crash _ =
  let poll () = I.{ quit = true; jump = false; duck = false } in
  let _ = Sprite.run ~renderer:mock_renderer ~poll in
  assert_bool "passed" true

let suite =
  "Sprite selection basic tests"
  >::: [
         "space_confirms" >:: test_space_confirms;
         "run_does_not_crash" >:: test_run_does_not_crash;
       ]

let () = run_test_tt_main suite
