(* Model module - data structures and game state *)

(* Constants *)
let caml_standing_inset = 14.0
let caml_ducking_inset = 24.0
let powerup_inset = 6.0
let initial_powerup_target = 1000
let initial_powerup_step = 2000
let powerup_step_growth_factor = 2.5
let powerup_flash_duration = 2.0

(* Types for game objects *)
type powerup = {
  x : float;
  y : float;
  inset : float;
}

(* Character being played. *)
type caml = {
  x : float;
  y : float;
  vy : float; (* vertical velocity *)
  inset : float; (* inset for collision detection when caml *)
  sprite_index : int;
  duck : bool;
}

(** Sprite selection variants. *)
type sprite_variant =
  | Og
  | Hacker
  | Neon
  | Santa
  | Skater
  | Super

(** Ordered list of sprite variants used to cycle through in the start. *)
let all_sprites = [ Og; Hacker; Neon; Santa; Skater; Super ]

(* [obstacle] is a single obstacle that the caml needs to avoid at (x,y).

   RI: x >= 0.0 when it is on the screen and x < 0.0 when it is off the screen,
   y >= 0.0

   AF: Record {x; y} represents a hazardous obstacle at (x, y) *)
type obstacle = {
  x : float;
  y : float;
  variant : int; (* 0, 1, or 2 for cactus type *)
  inset : float; (* inset for collision detection, dependent on obstacle size *)
}

(* [game_state] is the game state at a single frame. *)
type game_state = {
  caml : caml;
  obstacles : obstacle list;
  powerups : powerup list;
  score : int;
  speed : float;
  obs_cooldown : float;
  game_over : bool;
  elapsed_secs : float;
  sprite_index : int;
  high_score : int;
  next_powerup_score : int;
  powerup_step : int;
  powerup_flash : float;
}

(* SCORE KEEPING *)
(* Name of the file that stores the highest score. *)
let high_score_file = ref "highscore.txt"

(* [load_high_score ()] tries to load the high score from disk. If the file does
   not exist or is corrupted, we safely return 0. *)
let load_high_score () =
  try
    let ic = open_in !high_score_file in
    let n = int_of_string (input_line ic) in
    close_in ic;
    n
  with _ ->
    (* File missing or unreadable → treat as no high score *)
    0

(* [save_high_score n] writes the integer [n] to the high score file. Errors are
   ignored so the game never crashes due to filesystem issues. *)
let save_high_score n =
  try
    let oc = open_out !high_score_file in
    Printf.fprintf oc "%d\n" n;
    close_out oc
  with _ -> ()

(* CREATING THE INTIAL GAME STATE *)

(* Height of the ground. *)
let ground_y = 0.0

(* Speed the caml has at the start in pixels/second. *)
let initial_speed = 80.0

(* Generates a random obstacle at position ([x], [y]) with given [speed] and
   [dt]. *)
let generate_random_obstacle (x : float) (y : float) (speed : float)
    (dt : float) : obstacle =
  let variant = Random.bits () land 3 in
  (* Make cactus variants 1 and 2 have a slightly larger collision area by using
     a smaller inset. Variant 3 is the vulture and keeps a small inset because
     it is visually smaller in the collision sense. Variant 0 keeps the original
     inset. *)
  let inset =
    if variant = 3 then 8.0
    else if variant = 1 || variant = 2 then 6.0
    else 22.0
  in
  { x = x -. (speed *. dt); y; variant; inset }

(* Generates a list of starting obstacles to fill the initial frame with given
   [min_distance] between each obstacle and [variance] of the distance for
   spacing randomization. *)
let generate_start_obstacles (min_distance : float) (variance : float)
    (frame_w : float) : obstacle list =
  let frame_width = ref frame_w in
  let lst = ref [] in
  while !frame_width > 0.0 do
    let gap = Random.float variance +. min_distance in
    frame_width := !frame_width -. gap;
    let new_ob = generate_random_obstacle (1024. -. !frame_width) 0.0 0.0 0.0 in
    lst := new_ob :: !lst
  done;
  !lst

(* Creates the initial game state .*)
let initial () =
  let hs = load_high_score () in
  (* Caml starts at x = 50 and y = 0. *)
  let d =
    {
      x = 50.0;
      y = 0.0;
      vy = 0.0;
      inset = caml_standing_inset;
      sprite_index = 0;
      duck = false;
    }
  in
  let obs = generate_start_obstacles 150.0 100.0 650.0 in
  {
    caml = d;
    obstacles = obs;
    powerups = [];
    score = 0;
    speed = initial_speed;
    obs_cooldown = Random.float 3.0 +. 1.5;
    game_over = false;
    elapsed_secs = 0.0;
    sprite_index = 0;
    high_score = hs;
    next_powerup_score = initial_powerup_target;
    powerup_step = initial_powerup_step;
    powerup_flash = 0.0;
  }

(* Delegate pure physics to Physics.update_caml which returns (y', vy'). *)

(* Helper for calculating obs_cooldown to make obstacles appear more rapidly
   with faster scrolling background*)
let get_obstacle_speed elapsed_secs =
  let time_to_cap =
    20.0
    (* seconds until we hit 1.3 minimum *)
  in
  let initial_avg = 3.0 in
  let k = (initial_avg -. 1.3) /. time_to_cap in
  max 0.7 (Random.float 3.0 +. 2.0 -. (k *. elapsed_secs))

(* Helper for detect_collisions, checking for overlap between caml [c] and
   obstacle [o].*)
let detect_overlap (c : caml) (o : obstacle) : bool =
  (* Modify camel_inset and obs_inset to reduce borders for obstacle and camel*)
  let camel_box (c : caml) =
    ( c.x +. c.inset,
      c.y +. c.inset,
      Constants.camel_w -. (2. *. c.inset),
      Constants.camel_h -. (2. *. c.inset) )
  in
  let obstacle_box (o : obstacle) =
    (* Apply y-offset for vultures to match rendering offset *)
    let y_offset = if o.variant = 3 then -36.0 else 0.0 in
    ( o.x +. o.inset,
      o.y +. o.inset +. y_offset,
      Constants.obstacle_w -. (2. *. o.inset),
      Constants.obstacle_h -. (2. *. o.inset) )
  in
  let boxes_overlap (x1, y1, w1, h1) (x2, y2, w2, h2) =
    not (x1 +. w1 < x2 || x2 +. w2 < x1 || y1 +. h1 < y2 || y2 +. h2 < y1)
  in
  boxes_overlap (camel_box c) (obstacle_box o)

(* Detects collisions with input caml [_c] and obstacle list [_obs]*)
let detect_collision (_c : caml) (_obs : obstacle list) : bool =
  List.exists (detect_overlap _c) _obs

let detect_powerup_collision (c : caml) (p : powerup) : bool =
  let camel_box =
    ( c.x +. c.inset,
      c.y +. c.inset,
      Constants.camel_w -. (2. *. c.inset),
      Constants.camel_h -. (2. *. c.inset) )
  in
  let powerup_box =
    ( p.x +. p.inset,
      p.y +. p.inset,
      Constants.obstacle_w -. (2. *. p.inset),
      Constants.obstacle_h -. (2. *. p.inset) )
  in
  let boxes_overlap (x1, y1, w1, h1) (x2, y2, w2, h2) =
    not (x1 +. w1 < x2 || x2 +. w2 < x1 || y1 +. h1 < y2 || y2 +. h2 < y1)
  in
  boxes_overlap camel_box powerup_box

(* Facilitates movement of obstacles in obstacle list with regard to [~speed]
   and [~dt]*)
let update_obstacles obstacles ~speed ~dt =
  let in_frame (obs : obstacle) = obs.x +. Constants.obstacle_w >= 0.0 in
  let moved =
    List.map
      (fun ob ->
        let new_ob =
          {
            x = ob.x -. (speed *. dt);
            y = ob.y;
            variant = ob.variant (* Preserve the variant! *);
            inset = ob.inset;
          }
        in
        new_ob)
      obstacles
  in
  List.filter in_frame moved

let update_powerups (powerups : powerup list) ~speed ~dt =
  let in_frame (p : powerup) = p.x +. Constants.obstacle_w >= 0.0 in
  let moved =
    List.map (fun (p : powerup) -> { p with x = p.x -. (speed *. dt) }) powerups
  in
  List.filter in_frame moved

let powerup_spot_is_clear obstacles x y =
  not
    (List.exists
       (fun o -> abs_float (o.x -. x) < 40.0 && abs_float (o.y -. y) < 10.0)
       obstacles)

(* [update_score] increases the speed as the time goes on and adds to the
   score. *)
let update_score score speed dt collided =
  let time_points = int_of_float (speed *. dt) in
  score + time_points

(* [update state ~jump ~dt] computes the next game state. *)
let update state ~jump ~duck ~dt =
  if state.game_over then state
  else
    let y, vy =
      Physics.update_caml ~y:state.caml.y ~vy:state.caml.vy ~jump ~dt
    in
    let ducking = duck && y <= 0.0 in
    let inset = if ducking then caml_ducking_inset else caml_standing_inset in
    let caml = { state.caml with y; vy; duck = ducking; inset } in
    let speed = state.speed +. (5.0 *. dt) in
    let collided = detect_collision caml state.obstacles in

    let score = update_score state.score speed dt collided in
    let obstacles = update_obstacles state.obstacles ~speed ~dt in
    let powerups = update_powerups state.powerups ~speed ~dt in
    let obs_cooldown = state.obs_cooldown -. dt in
    let obstacles, obs_cooldown =
      if obs_cooldown <= 0.0 then
        (* Obstacle generation speed also increases as background speeds up *)
        let obs_speed = get_obstacle_speed state.elapsed_secs in
        let new_ob = generate_random_obstacle 1024.0 0.0 speed dt in
        (new_ob :: obstacles, obs_speed)
      else (obstacles, obs_cooldown)
    in
    let powerups, next_powerup_score, powerup_step, score, got_powerup =
      let spawn =
        score >= state.next_powerup_score && powerups = [] && not collided
      in
      let powerups =
        if spawn then
          let x = 1200.0 in
          let y = Random.float 80.0 in
          if powerup_spot_is_clear obstacles x y then
            { x; y; inset = powerup_inset } :: powerups
          else powerups
        else powerups
      in
      let collected, remaining =
        List.partition (detect_powerup_collision caml) powerups
      in
      let bonus = if collected = [] then 0 else 500 in
      let got_powerup = bonus > 0 in
      (*if got_powerup then prerr_endline "Nice! Power-up collected for
        +500!";*)
      let next_target, next_step =
        if collected = [] then (state.next_powerup_score, state.powerup_step)
        else
          ( state.next_powerup_score + state.powerup_step,
            int_of_float
              (float_of_int state.powerup_step *. powerup_step_growth_factor) )
      in
      (remaining, next_target, next_step, score + bonus, got_powerup)
    in
    let game_over = collided in
    let elapsed_secs = state.elapsed_secs +. dt in
    let powerup_flash =
      let decayed = max 0.0 (state.powerup_flash -. dt) in
      if got_powerup then powerup_flash_duration else decayed
    in
    let new_high =
      if game_over && score > state.high_score then (
        save_high_score score;
        score)
      else state.high_score
    in
    {
      caml;
      obstacles;
      powerups;
      speed;
      score;
      obs_cooldown;
      game_over;
      elapsed_secs;
      sprite_index = state.sprite_index;
      high_score = new_high;
      next_powerup_score;
      powerup_step;
      powerup_flash;
    }

(* Represents the ending of the game. *)
let is_game_over state = state.game_over
