(* Model interface *)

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

(* Create and return the initial game state. *)
val initial : unit -> t

(* Update the game model for a single frame. - [t]: current model state -
   [jump]: whether a jump input occurred this frame - [dt]: elapsed time in
   seconds Returns the next model state with dino/obstacle positions and score
   updated. *)
val update : t -> jump:bool -> dt:float -> t

(* Returns true if the supplied model indicates the player has lost. *)
val is_game_over : t -> bool
