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
  let state = Project3110.Model.initial () in
  let last_time = ref (gettimeofday ()) in

  let rec loop st =
    let input = Project3110.Input.poll () in
    if input.quit then (
      Project3110.Render.close ();
      exit 0)
    else
      let now = gettimeofday () in
      let dt = now -. !last_time in
      last_time := now;

      let st = Project3110.Model.update st ~jump:input.jump ~dt in

      Project3110.Render.clear ();
      Project3110.Render.draw_dino st.Project3110.Model.dino;
      Project3110.Render.present ();

      cap_frame dt;
      loop st
  in
  loop state
