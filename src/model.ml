(* Model module - data structures and game state *)

(* Types for game objects *)

(* Character being played. *)
type caml = {
  x : float;
  y : float;
  vy : float; (* vertical velocity *)
}

(* [obstacle] is a single ostacle that the caml needs to avoid at (x,y).

   RI: x >= 0.0 when it is on the screen and x < 0.0 when it is off the screen,
   y >= 0.0

   AF: Record {x; y} represents a hazardous obstacle at (x, y) *)
type obstacle = {
  x : float;
  y : float;
}

(* [game_state] is the game state at a single frame. *)
type game_state = {
  caml : caml;
  obstacles : obstacle list;
  score : int;
  speed : float;
}

(* CREATING THE INTIAL GAME STATE *)

(* Height of the ground. *)
let ground_y = 0.0

(* Speed the caml has at the start in pixels/second. *)
let initial_speed = 200.0

(* Rate the game increases at over time, in pixels/second^2. *)
let growth_rate_of_speed = 0.5

(* Score gained for hitting an obstacle *)
let collision_bonus = 50

(* Creates the initial game state .*)
let initial () =
  (* Caml starts at x = 50 and y = 0. *)
  let d = { x = 50.0; y = 0.0; vy = 0.0 } in
  { caml = d; obstacles = []; score = 0; speed = initial_speed }

(* Delegate pure physics to Physics.update_caml which returns (y', vy'). *)

(* TODO: Sana and Nadia will implement actual collision logic *)
let detect_collision (_c : caml) (_obs : obstacle list) : bool = false

(* TODO: Sana and Nadia will implement obstacle movement *)
let update_obstacles obstacles ~dt = obstacles

(* [update_score] increases the speed as the time goes on and adds to the
   score. *)
let update_score score speed dt collided =
  let time_points = int_of_float (speed *. dt) in
  let collision_points = if collided then collision_bonus else 0 in
  score + time_points + collision_points

(* [update state ~jump ~dt] computes the next game state. *)
let update state ~jump ~dt =
  let y, vy = Physics.update_caml ~y:state.caml.y ~vy:state.caml.vy ~jump ~dt in
  let caml = { state.caml with y; vy } in
  let speed = state.speed +. (growth_rate_of_speed *. dt) in
  let collided = detect_collision caml state.obstacles in
  let score = update_score state.score speed dt collided in
  let obstacles = update_obstacles state.obstacles ~dt in
  { caml; obstacles; speed; score }

(* Represents the ending of the game. *)
let is_game_over _ = false
