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
let initial () = ()

(* Update positions of dino/obstacles based on dt *)
let update_positions () = ()

(* Add new obstacles if needed *)
let spawn_obstacles () = ()

(* Remove obstacles that went off-screen *)
let cleanup_obstacles () = ()
