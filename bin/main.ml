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
module Sound = Project3110.Sound

let cap_frame dt =
  let target = 1.0 /. 60.0 in
  let sleep_t = target -. dt in
  if sleep_t > 0. then Unix.sleepf sleep_t else ()

let () =
  (* Initialize renderer *)
  Render.create ();
  Render.set_bg_ground_offset (-12);
  (* Initialize sound system (best-effort). Place sound files under
     assets/sounds/ (jump.wav, hit.wav). If missing, Sound will no-op.) *)
  Sound.init ();
  let snd_jump = Sound.load "assets/sounds/jump.wav" in
  let snd_hit = Sound.load "assets/sounds/hit.wav" in
  (* Swap out the file passed to [Sound.load] above if you want a different
     background track. Keep the loop running to retain ambient audio. *)

  let poll = Input.poll in
  let last_input = ref Input.empty in

  (* Wrapper needed because Render expects a sprite_variant, not an int *)
  let draw_caml_sprite_preview ~sprite =
    let variant = List.nth Project3110.Model.all_sprites sprite in
    Render.draw_sprite_preview ~index:sprite ~sprite:variant
  in

  (* 1. Start screen *)
  let rec start_screen_loop () =
    let input = poll () in
    if input.Input.quit then ()
    else (
      Render.set_bg_speed 0.0;
      Render.clear ();
      Render.draw_start_images ();
      Render.present ();
      if input.Input.jump then ()
      else (
        Unix.sleepf (1.0 /. 60.0);
        start_screen_loop ()))
  in
  start_screen_loop ();

  (* 2. Sprite selection using your Sprite module *)
  let selected_sprite =
    Sprite.run
      ~renderer:
        (module struct
          let clear = Render.clear
          let present = Render.present
          let draw_text = Render.draw_text
          let draw_caml_sprite_preview = draw_caml_sprite_preview
        end)
      ~poll
  in

  (* 3. Initialize game with chosen sprite *)
  let init_state =
    let st = Game.init_game () in
    {
      st with
      Project3110.Model.caml =
        { st.Project3110.Model.caml with sprite_index = selected_sprite };
    }
  in

  let draw state =
    let input = !last_input in
    Render.clear ();
    List.iter Render.draw_obstacle state.Project3110.Model.obstacles;
    Render.draw_caml_with_input ~input state.Project3110.Model.caml;
    Render.draw_score state.Project3110.Model.score
      state.Project3110.Model.high_score
  in

  let present () = Render.present () in

  (* 4. Game over loop (restart preserves chosen skin) *)
  let rec game_over_loop final_state =
    let input = poll () in
    let score = final_state.Project3110.Model.score in
    if input.Input.quit then ()
    else (
      Render.set_bg_speed 0.0;
      Render.clear ();
      Render.draw_game_over_images score;
      present ();
      if input.Input.jump then
        let st = Game.init_game () in
        let st =
          {
            st with
            Project3110.Model.caml =
              { st.Project3110.Model.caml with sprite_index = selected_sprite };
          }
        in
        game_loop st
      else (
        Unix.sleepf (1.0 /. 60.0);
        game_over_loop final_state))
  and game_loop state =
    let last_time = ref (Unix.gettimeofday ()) in
    let cap_fps = 60.0 in
    let target = 1.0 /. cap_fps in
    let rec loop state =
      let input = poll () in
      let prev_input = !last_input in
      (* update last_input for rendering/duck state *)
      last_input := input;
      if input.Input.quit then ()
      else
        let now = Unix.gettimeofday () in
        let dt = now -. !last_time in
        last_time := now;
        (* Play jump sound on rising edge of jump input *)
        if input.Input.jump && not prev_input.Input.jump then
          Sound.play snd_jump;
        let next_state =
          if Game.is_game_over state then state else Game.step ~state ~input ~dt
        in
        (* Play hit sound when transitioning into game-over *)
        if Game.is_game_over next_state && not (Game.is_game_over state) then
          Sound.play snd_hit;
        let bg_speed =
          if Game.is_game_over next_state then 0.0
          else next_state.Project3110.Model.speed
        in
        Render.set_bg_speed bg_speed;
        draw next_state;
        present ();
        let sleep_t = target -. dt in
        if sleep_t > 0. then Unix.sleepf sleep_t;
        if Game.is_game_over next_state then game_over_loop next_state
        else loop next_state
    in
    loop state
  in

  game_loop init_state;

  Sound.close ();
  Render.close ()
