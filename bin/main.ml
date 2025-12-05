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
open Tsdl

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

type end_menu =
  | Restart
  | MainMenu
  | Stats
  | QuitGame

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

  (* End screen menu. *)
  let end_menu_items =
    [|
      (Restart, "Restart (SPACE)");
      (MainMenu, "Main Menu (M)");
      (Stats, "Statistics (S)");
      (QuitGame, "Quit (Q)");
    |]
  in

  let draw_end_menu selected =
    Render.draw_text "GAME OVER" 420 90;
    Array.iteri
      (fun i (_, label) ->
        let y = 150 + (i * 40) in
        let pulse =
          if i = selected then
            let t = Unix.gettimeofday () *. 4.0 in
            20 + int_of_float (10.0 *. sin t)
          else 20
        in
        Render.draw_text label (360 + pulse) y)
      end_menu_items
  in

  let handle_end_menu_input _selected input =
    if input.Input.jump then Some Restart
    else if input.mouse_click then Some Restart
    else if
      Sdl.get_keyboard_state () |> fun k ->
      Bigarray.Array1.get k (Obj.magic Sdl.Scancode.m) <> 0
    then Some MainMenu
    else if
      Sdl.get_keyboard_state () |> fun k ->
      Bigarray.Array1.get k (Obj.magic Sdl.Scancode.s) <> 0
    then Some Stats
    else if
      Sdl.get_keyboard_state () |> fun k ->
      Bigarray.Array1.get k (Obj.magic Sdl.Scancode.q) <> 0
    then Some QuitGame
    else None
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
        Render.draw_caml_with_input ~input !caml_ref;
        Render.present ();
        cap_frame dt;
        if input.Input.mouse_click then () else loop ()
    in
    loop ()
  in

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

  let draw state paused_state =
    let input = !last_input in
    Render.clear ();
    List.iter Render.draw_obstacle state.Project3110.Model.obstacles;
    Render.draw_caml_with_input ~input state.Project3110.Model.caml;
    Render.draw_score state.Project3110.Model.score
      state.Project3110.Model.high_score;
    if paused_state then Render.draw_paused_overlay ()
    else Render.draw_pause_button ()
  in

  let present () = Render.present () in

  (* 2–4: full game run: sprite select -> practice -> game loop *)
  let rec run_game () =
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

    game_loop selected_sprite init_state
  and game_over_loop selected_sprite final_state =
    (* 4. Game over loop (restart preserves chosen skin) *)
    let selected = ref 0 in
    let rec loop () =
      let input = poll () in
      Render.clear ();
      draw_end_menu !selected;
      Render.present ();
      match handle_end_menu_input !selected input with
      | Some Restart ->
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
          game_loop selected_sprite st
      | Some MainMenu ->
          (* Go back to start screen, then start a fresh run *)
          start_screen_loop ();
          run_game ()
      | Some Stats ->
          Render.clear ();
          Render.draw_text
            (Printf.sprintf "Score: %d" final_state.Project3110.Model.score)
            400 140;
          Render.draw_text "Press SPACE to return" 360 200;
          Render.present ();
          let rec stats_wait () =
            let i = poll () in
            if i.Input.jump then loop () else stats_wait ()
          in
          stats_wait ()
      | Some QuitGame -> ()
      | None ->
          Unix.sleepf (1.0 /. 60.0);
          loop ()
    in
    loop ()
  and game_loop selected_sprite state =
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
        if Game.is_game_over next_state then
          game_over_loop selected_sprite next_state
        else loop next_state
    in
    loop state
  in

  (* Initial flow: start screen, then one full game run. *)
  start_screen_loop ();
  run_game ();

  Sound.close ();
  Render.close ()
