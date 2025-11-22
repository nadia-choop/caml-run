(* Game module - main game loop and logic *)

open Model

let init_game () = Model.initial ()

let step ~(state : Model.game_state) ~(input : Input.t) ~dt =
  (* delegate to Model.update; input.jump is the flag we care about *)
  Model.update state ~jump:input.Input.jump ~dt

let is_game_over = Model.is_game_over

(* Run loop with injected I/O functions so tests can mock them. *)
let run ?(cap_fps = 60.0) ~poll ~draw ~present ?max_frames () =
  let open Unix in
  let target = 1.0 /. cap_fps in
  let last_time = ref (gettimeofday ()) in
  let frames = ref 0 in

  let rec loop state =
    let input = poll () in
    if input.Input.quit then ()
    else
      let now = gettimeofday () in
      let dt = now -. !last_time in
      last_time := now;
      let state = step ~state ~input ~dt in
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
