(* Game module - main game loop and logic *)

open Project3110
open Model

let init_game () = Model.initial ()

let step ~(state : Model.game_state) ~(input : Input.t) ~duck ~dt =
  Model.update state ~jump:input.Input.jump ~duck ~dt

let is_game_over = Model.is_game_over

(* Sprite selection screen. DOWN = next sprite UP = previous sprite (using jump
   key for now if needed) SPACE = confirm *)
let rec sprite_select state =
  let inp = Input.poll () in

  (* compute new sprite index *)
  let sprite_index =
    if inp.Input.duck then (state.sprite_index + 1) mod 6
    else if false (* placeholder for UP *) then (state.sprite_index + 5) mod 6
    else state.sprite_index
  in

  (* update state *)
  let state = { state with sprite_index } in

  (* draw preview *)
  Render.clear ();
  let variant = List.nth Model.all_sprites sprite_index in
  Render.draw_sprite_preview ~index:sprite_index ~sprite:variant;
  Render.draw_text "Use DOWN to choose camel" 200 40;
  Render.draw_text "Press SPACE to start" 240 80;
  Render.present ();

  (* confirm selection *)
  if inp.Input.jump then state else sprite_select state

(* Run loop with injected I/O functions so tests can mock them. *)
let run ?(cap_fps = 60.0) ~poll ~draw ~present ?max_frames () =
  let open Unix in
  let target = 1.0 /. cap_fps in
  let last_time = ref (Unix.gettimeofday ()) in
  let frames = ref 0 in

  let rec loop state =
    let input = poll () in
    if input.Input.quit then ()
    else
      let now = Unix.gettimeofday () in
      let dt = now -. !last_time in
      last_time := now;

      let state = step ~state ~input ~duck:input.Input.duck ~dt in
      draw state;
      present ();

      incr frames;
      match max_frames with
      | Some m when !frames >= m -> ()
      | _ ->
          let sleep_t = target -. dt in
          if sleep_t > 0. then Unix.sleepf sleep_t;
          loop state
  in
  loop (init_game ())
