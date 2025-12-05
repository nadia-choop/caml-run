(* Game interface *)

open Project3110
open Input

(* Create the initial game state. Returns a fresh [Model.game_state] with the
   dino, obstacles, and initial score. *)
val init_game : unit -> Model.game_state

(* Advance the game state by [dt] seconds using the provided [input]. - [state]:
   current game state - [input]: input sampled for this frame - [dt]: elapsed
   time in seconds Returns the updated [Model.game_state]. *)
val step :
  state:Model.game_state ->
  input:Input.t ->
  duck:bool ->
  dt:float ->
  Model.game_state

(* Return true if the given game state represents a terminal (game over)
   condition. *)
val is_game_over : Model.game_state -> bool

(* Run the main loop using injected I/O functions (useful for testing). -
   ?cap_fps: optional maximum frame rate (frames per second). - poll: function
   that returns the current [Input.t]. - draw: function that renders the given
   [Model.t]. - present: function that presents the rendered frame. -
   ?max_frames: optional limit to stop after N frames (test helper). The final
   [unit] argument is for optional labeled arguments compatibility. *)
val run :
  ?cap_fps:float ->
  poll:(unit -> Input.t) ->
  draw:(Model.game_state -> unit) ->
  present:(unit -> unit) ->
  ?max_frames:int ->
  unit ->
  unit

val sprite_select : Model.game_state -> Model.game_state
(** Sprite selection loop shown before game starts that lets the user scroll
    with up/down and press jump to confirm. *)
