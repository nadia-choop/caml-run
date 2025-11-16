(* Model module - data structures and game state *)

(* Types for game objects *)

type dino = {
  x : float;
  y : float;
  vy : float; (* vertical velocity *)
}

type obstacle = {
  x : float;
  y : float;
}

type t = {
  dino : dino;
  obstacles : obstacle list;
  score : int;
}

(* Create the initial game state *)
let ground_y = 0.0

let initial () =
  let d = { x = 50.0; y = 0.0; vy = 0.0 } in
  { dino = d; obstacles = []; score = 0 }


(* Delegate pure physics to Physics.update_dino which returns (y', vy') *)
let update_obstacles obstacles ~dt = obstacles

let update state ~jump ~dt =
  let (y, vy) = Physics.update_dino ~y:state.dino.y ~vy:state.dino.vy ~jump ~dt in
  let dino = { state.dino with y; vy } in
  let obstacles = update_obstacles state.obstacles ~dt in
  { state with dino; obstacles }

let is_game_over _ = false
