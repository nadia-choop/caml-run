(* Game interface: This module manages the game state, updates, and main game
   loop. *)

open Project3110
open Input

val init_game : unit -> Model.game_state
(** [init_game] creates a new starting game state. *)

val step :
  state:Model.game_state ->
  input:Input.t ->
  duck:bool ->
  dt:float ->
  Model.game_state
(** [step state input duck dt] updates the game for one frame and returns the
    new state. *)

val is_game_over : Model.game_state -> bool
(** [is_game_over state] is true when the game has ended. *)

val run :
  ?cap_fps:float ->
  poll:(unit -> Input.t) ->
  draw:(Model.game_state -> unit) ->
  present:(unit -> unit) ->
  ?max_frames:int ->
  unit ->
  unit
(** [run poll draw present] runs the main loop using the provided I/O handlers.
*)

val sprite_select : Model.game_state -> Model.game_state
(** [sprite_select state] shows the sprite-selection screen and returns the
    chosen state. *)
