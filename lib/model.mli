(* Model interface *)

(* Types for game objects *)

type caml = {
  x : float;
  y : float;
  vy : float; (* vertical velocity *)
  inset : float;
  sprite_index : int;
  duck : bool;
}
(** [caml] is the character that the player controls that has a horizontal
    position [x], vertical position [y], and vertical velocity [vy]. *)

(** [sprite_variant] to choose which camel skin to use. *)
type sprite_variant =
  | Og
  | Hacker
  | Neon
  | Santa
  | Skater
  | Super

val all_sprites : sprite_variant list
(** List of all sprite variants in fixed order. *)

val initial_speed : float
(** [initial_speed] is the starting horizontal game speed in pixels/second. *)

val caml_standing_inset : float
(** Collision inset used when the camel is standing. *)

val caml_ducking_inset : float
(** Collision inset used when the camel is ducking. *)

val high_score_file : string ref
(** [high_score_file] is the name of the file used to persist the high score. *)

type obstacle = {
  x : float;
  y : float;
  variant : int;
  inset : float;
}
(** [obstacle] is a single ostacle that the caml needs to avoid, where [x] is
    the horizontal position, [y] is the vertical position, [variant] is the type
    of obstacle, and [inset] is for frame overlap allowance in obstacle
    detection. *)

type powerup = {
  x : float;
  y : float;
  inset : float;
}
(** [powerup] is a collectible star that boosts score when touched. *)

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
(** [game_state] is the game state at a specific frame, with information about
    the player character [caml], currently active obstacles [obstacles], current
    score [score], current game speed [speed], time left until next obstacle
    appears [obs_cooldown], whether the game is over or not [game_over], and the
    amount of time the game has been running for in seconds [elapsed_secs]. *)

val initial : unit -> game_state
(** [initial ()] creates and return the initial game state.

    Returns: A state where the camel is at the starting position, no obstacles,
    a score of 0, and a game speed that is the initial speed.

    Requires: nothing.

    Raises: nothing. *)

val update : game_state -> jump:bool -> duck:bool -> dt:float -> game_state
(** [update gs ~jump ~duck ~dt] updates the game state [gs] by [dt] seconds of
    time.

    Returns: The next game state that include the position and velocity of the
    caml according to the gravity and [jump], the updated obstacles according to
    the current speed, and a score that is updated by speed and time. When
    [duck] is true (and the camel is on the ground), the camel uses a smaller
    collision inset.

    Requires: [dt >= 0].

    Raises: nothing. *)

val is_game_over : game_state -> bool
(** [is_game_over gs] is whether the game state [gs] has ended or not.

    Returns: [true] if the supplied model indicates the player has lost or
    [false] otherwise.

    Requires: reads the game_over flag from [game_state].

    Raises: nothing. *)
