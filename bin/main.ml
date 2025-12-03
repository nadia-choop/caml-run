(* Main entry point for the application *)

(* Commented out until modules are implemented let () = let renderer =
   Render.create () in let init_model = Model.initial () in

   let rec loop model last_time = let input = Input.poll () in let now =
   Unix.gettimeofday () in let dt = now -. last_time in

   let model = Game.update ~model ~input ~dt in

   Render.clear renderer; Render.draw renderer model; Render.present renderer;

   if not (Game.is_game_over model) then loop model now in

   loop init_model (Unix.gettimeofday ()); Render.close renderer *)

open Unix

let cap_frame dt =
  let target = 1.0 /. 60.0 in
  let sleep_t = target -. dt in
  if sleep_t > 0. then Unix.sleepf sleep_t else ()

let () =
  (* Initialize renderer *)
  Project3110.Render.create ();
  (* Tune ground alignment so the camel sits on the background ground line. *)
  (* Move up a bit: small negative offset shifts the camel upward. *)
  Project3110.Render.set_bg_ground_offset (-12);

  (* Use Game.run with injected I/O functions so logic lives in Game module *)
  let poll = Project3110.Input.poll in
  let last_input = ref Project3110.Input.empty in
  let draw state =
    let input = !last_input in
    Project3110.Render.clear ();
    List.iter Project3110.Render.draw_obstacle state.Project3110.Model.obstacles;
    Project3110.Render.draw_caml_with_input ~input state.Project3110.Model.caml;
    (* Draws the score in the corner. *)
    Project3110.Render.draw_score state.Project3110.Model.score
  in
  let present () = Project3110.Render.present () in

  (* Show start screen images until Space (jump) is pressed. While on the start
     screen the background should not move (speed = 0). *)
  let rec start_screen_loop () =
    let input = poll () in
    if input.Project3110.Input.quit then ()
    else (
      Project3110.Render.set_bg_speed 0.0;
      Project3110.Render.clear ();
      Project3110.Render.draw_start_images ();
      present ();
      if input.Project3110.Input.jump then ()
      else (
        (* cap framerate to avoid busy loop *)
        Unix.sleepf (1.0 /. 60.0);
        start_screen_loop ()))
  in

  start_screen_loop ();

  (* Wrap the game loop to capture input for rendering *)
  let cap_fps = 60.0 in
  let target = 1.0 /. cap_fps in
  
  (* Show game over screen until Space (jump) is pressed to restart. *)
  let rec game_over_loop final_state =
    let input = poll () in
    let score = final_state.Project3110.Model.score in
    if input.Project3110.Input.quit then ()
    else (
      Project3110.Render.set_bg_speed 0.0;
      Project3110.Render.clear ();
      Project3110.Render.draw_game_over_images score;
      present ();
      if input.Project3110.Input.jump then
        (* Immediately restart the game, skip start screen *)
        game_loop (Project3110.Game.init_game ())
      else (
        (* cap framerate to avoid busy loop *)
        Unix.sleepf (1.0 /. 60.0);
        game_over_loop final_state))
  
  and game_loop state =
    let last_time = ref (Unix.gettimeofday ()) in
    let frames = ref 0 in
    let rec loop state =
      let input = poll () in
      last_input := input;
      if input.Project3110.Input.quit then ()
      else
        let now = Unix.gettimeofday () in
        let dt = now -. !last_time in
        last_time := now;
        let next_state =
          if Project3110.Game.is_game_over state then state
          else Project3110.Game.step ~state ~input ~dt
        in
        let bg_speed =
          if Project3110.Game.is_game_over next_state then 0.0
          else next_state.Project3110.Model.speed
        in
        Project3110.Render.set_bg_speed bg_speed;
        draw next_state;
        present ();
        incr frames;
        let sleep_t = target -. dt in
        if sleep_t > 0. then Unix.sleepf sleep_t;
        if Project3110.Game.is_game_over next_state then
          game_over_loop next_state
        else loop next_state
    in
    loop state
  in
  
  game_loop (Project3110.Game.init_game ());

  Project3110.Render.close ()
