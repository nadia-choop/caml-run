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

let tip_messages =
  [|
    "Remember: hydration is important. Unless you're a camel. Then it's kind \
     of your whole brand.";
    "Pro tip: If you hear footsteps behind you, it's either danger... or \
     another camel trying to steal your aesthetic.";
    "Fun fact: Camels don't actually store water in their humps. They store \
     disappointment in game developers.";
    "If your camel-dino starts running faster, don't question it. Fear is a \
     terrific motivator.";
    "Survival tip: Spit first, ask questions never.";
    "Stay calm. Stay focused. Pretend you're crossing the Sahara and every \
     cactus owes you money.";
    "Your hump is aerodynamic. Probably. Don't test it.";
    "If you trip, just say you were 'redistributing your center of gravity.' \
     Works every time.";
    "Jump like a camel who just realized sand is basically tiny knives.";
    "Beware of predators. And especially beware of thirsty tourists.";
    "Camel fact: You can drink 30 gallons of water in one go. Please don't try \
     this at home.";
    "Sandstorms build character. And respiratory issues.";
    "If you see a dinosaur, relax. You are one. Kind of. It's complicated.";
    "Run confidently. You have two humps full of emotional support.";
    "When in doubt, blame the heat.";
  |]

let tip_scroll_speed = 90.0
let screen_width = 1024

let measure_tip_width text =
  match Render.measure_text text with
  | Some (w, _) when w > 0 -> w
  | _ ->
      let fallback = String.length text * 10 in
      if fallback > 0 then fallback else 200

let cap_frame dt =
  let target = 1.0 /. 60.0 in
  let sleep_t = target -. dt in
  if sleep_t > 0. then Unix.sleepf sleep_t else ()

exception Return_to_title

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
  let paused = ref false in

  let tip_index = ref 0 in
  let tip_x = ref (float_of_int screen_width) in
  let tip_width = ref 0 in
  let last_tip_frame = ref (Unix.gettimeofday ()) in
  let celebrate_timer = ref 0.0 in
  let celebrate_duration = ref 6.5 in
  let celebrate_duration_decay = 0.9 in
  let celebrate_duration_min = 2.5 in
  let next_celebrate_score = ref 1000 in
  let celebrate_step = ref 2000 in
  let celebrate_step_growth_factor = 2.5 in

  let pick_next_tip current =
    if Array.length tip_messages <= 1 then current
    else
      let rec pick () =
        let candidate = Random.int (Array.length tip_messages) in
        if candidate = current then pick () else candidate
      in
      pick ()
  in

  let recalc_tip_metrics () =
    if Array.length tip_messages = 0 then ()
    else
      let msg = tip_messages.(!tip_index) in
      tip_width := measure_tip_width msg;
      tip_x := float_of_int screen_width
  in

  let initialize_tip () =
    if Array.length tip_messages > 0 then (
      tip_index := Random.int (Array.length tip_messages);
      recalc_tip_metrics ())
  in
  initialize_tip ();

  let advance_tip dt =
    if Array.length tip_messages = 0 then ()
    else (
      tip_x := !tip_x -. (tip_scroll_speed *. dt);
      if !tip_x +. float_of_int !tip_width < 0. then (
        tip_index := pick_next_tip !tip_index;
        recalc_tip_metrics ()))
  in

  let draw_tip_overlay () =
    if Array.length tip_messages > 0 then
      Render.draw_text tip_messages.(!tip_index) (int_of_float !tip_x) 20
  in

  (* Wrapper needed because Render expects a sprite_variant, not an int *)
  let draw_caml_sprite_preview ~sprite =
    let variant = List.nth Project3110.Model.all_sprites sprite in
    Render.draw_sprite_preview ~index:sprite ~sprite:variant
  in

  (* Simple practice updater so players can try jump/duck before starting. *)
  let update_practice_caml (caml : Project3110.Model.caml) (input : Input.t) dt
      =
    let y, vy =
      Project3110.Physics.update_caml ~y:caml.Project3110.Model.y
        ~vy:caml.Project3110.Model.vy ~jump:input.Input.jump ~dt
    in
    let ducking = input.Input.duck && y <= 0.0 in
    let inset =
      if ducking then Project3110.Model.caml_ducking_inset
      else Project3110.Model.caml_standing_inset
    in
    { caml with y; vy; duck = ducking; inset }
  in

  let practice_loop ~selected_sprite =
    let base = Game.init_game () in
    let caml =
      {
        base.Project3110.Model.caml with
        sprite_index = selected_sprite;
        y = 0.0;
        vy = 0.0;
        duck = false;
        inset = Project3110.Model.caml_standing_inset;
      }
    in
    let caml_ref = ref caml in
    let last_time = ref (Unix.gettimeofday ()) in
    let rec loop () =
      let input = poll () in
      last_input := input;
      if input.Input.quit then ()
      else
        let now = Unix.gettimeofday () in
        let dt = now -. !last_time in
        last_time := now;
        caml_ref := update_practice_caml !caml_ref input dt;
        Render.set_bg_speed 0.0;
        Render.clear ();
        Render.draw_text "Practice: SPACE to jump, hold DOWN to duck." 40 40;
        Render.draw_text
          "Avoid obstacles to survive, hit one and it's game over..." 40 80;
        Render.draw_text "Click anywhere to start the game." 40 120;
        Render.draw_text_small_italic
          "Stars give +500 when collected. Snag them when you see them." 420 150;
        Render.draw_caml_with_input ~input !caml_ref;
        Render.present ();
        cap_frame dt;
        if input.Input.mouse_click then () else loop ()
    in
    loop ()
  in

  let rec run_full_game () =
    (* 1. Start screen *)
    let rec start_screen_loop () =
      let input = poll () in
      let now = Unix.gettimeofday () in
      let dt = now -. !last_tip_frame in
      last_tip_frame := now;
      advance_tip dt;
      if input.Input.quit then ()
      else (
        Render.set_bg_speed 0.0;
        Render.clear ();
        Render.draw_start_images ();
        draw_tip_overlay ();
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

    (* 2.5 Instructions/practice loop *)
    practice_loop ~selected_sprite;

    (* 3. Initialize game with chosen sprite *)
    let init_state =
      let st = Game.init_game () in
      {
        st with
        Project3110.Model.caml =
          { st.Project3110.Model.caml with sprite_index = selected_sprite };
      }
    in

    let draw state paused_state =
      let input = !last_input in
      Render.clear ();
      List.iter Render.draw_obstacle state.Project3110.Model.obstacles;
      List.iter Render.draw_powerup state.Project3110.Model.powerups;
      Render.draw_caml_with_input ~input state.Project3110.Model.caml;
      Render.draw_score state.Project3110.Model.score
        state.Project3110.Model.high_score;
      if state.Project3110.Model.powerup_flash > 0.0 then
        Render.draw_text "+500! Power-up collected!" 360 60;
      if paused_state then Render.draw_paused_overlay ()
      else Render.draw_pause_button ();
      if !celebrate_timer > 0.0 then
        let denom = max 0.1 !celebrate_duration in
        let progress = (!celebrate_duration -. !celebrate_timer) /. denom in
        Render.draw_flying_camel_slide ~progress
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
        if
          input.Input.mouse_click
          && Render.is_point_in_quit_button ~x:input.Input.mouse_x
               ~y:input.Input.mouse_y
        then ()
        else if input.Input.jump then
          let st = Game.init_game () in
          let st =
            {
              st with
              Project3110.Model.caml =
                {
                  st.Project3110.Model.caml with
                  sprite_index = selected_sprite;
                };
            }
          in
          game_loop st
        else (
          Unix.sleepf (1.0 /. 60.0);
          game_over_loop final_state))
    and game_loop state =
      celebrate_timer := 0.0;
      next_celebrate_score := 1000;
      celebrate_step := 2000;
      celebrate_duration := 6.5;
      paused := false;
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
          if
            !paused
            && input.Input.mouse_click
            && Render.is_point_in_home_button ~x:input.Input.mouse_x
                 ~y:input.Input.mouse_y
          then raise Return_to_title;
          if
            input.Input.mouse_click
            && Render.is_point_in_pause_button ~x:input.Input.mouse_x
                 ~y:input.Input.mouse_y
          then paused := not !paused;
          (* Play jump sound on rising edge of jump input *)
          if input.Input.jump && (not prev_input.Input.jump) && not !paused then
            Sound.play snd_jump;
          let next_state =
            if Game.is_game_over state || !paused then state
            else Game.step ~state ~input ~duck:input.Input.duck ~dt
          in
          if !celebrate_timer > 0.0 then
            celebrate_timer := max 0.0 (!celebrate_timer -. dt);
          if
            (not !paused)
            && (not (Game.is_game_over next_state))
            && next_state.Project3110.Model.score >= !next_celebrate_score
          then (
            celebrate_timer := !celebrate_duration;
            next_celebrate_score := !next_celebrate_score + !celebrate_step;
            celebrate_step :=
              int_of_float
                (float_of_int !celebrate_step *. celebrate_step_growth_factor);
            celebrate_duration :=
              max celebrate_duration_min
                (!celebrate_duration *. celebrate_duration_decay));
          (* Play hit sound when transitioning into game-over *)
          if Game.is_game_over next_state && not (Game.is_game_over state) then
            Sound.play snd_hit;
          let bg_speed =
            if Game.is_game_over next_state || !paused then 0.0
            else next_state.Project3110.Model.speed
          in
          Render.set_bg_speed bg_speed;
          draw next_state !paused;
          present ();
          let sleep_t = target -. dt in
          if sleep_t > 0. then Unix.sleepf sleep_t;
          if Game.is_game_over next_state then game_over_loop next_state
          else loop next_state
      in
      loop state
    in
    try game_loop init_state with Return_to_title -> run_full_game ()
  in

  run_full_game ();

  Sound.close ();
  Render.close ()
