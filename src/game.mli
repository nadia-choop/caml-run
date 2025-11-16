(* Game interface *)

(* Create the initial game state. Returns a fresh [Model.t] with the dino,
   obstacles, and initial score. *)
val init_game : unit -> Model.t

(* Advance the game state by [dt] seconds using the provided [input]. - [state]:
   current game state - [input]: input sampled for this frame - [dt]: elapsed
   time in seconds Returns the updated [Model.t]. *)
val step : state:Model.t -> input:Input.t -> dt:float -> Model.t

(* Return true if the given game state represents a terminal (game over)
   condition. *)
val is_game_over : Model.t -> bool

(* Run the main loop using injected I/O functions (useful for testing). -
   ?cap_fps: optional maximum frame rate (frames per second). - poll: function
   that returns the current [Input.t]. - draw: function that renders the given
   [Model.t]. - present: function that presents the rendered frame. -
   ?max_frames: optional limit to stop after N frames (test helper). The final
   [unit] argument is for optional labeled arguments compatibility. *)
val run :
  ?cap_fps:float ->
  poll:(unit -> Input.t) ->
  draw:(Model.t -> unit) ->
  present:(unit -> unit) ->
  ?max_frames:int ->
  unit ->
  unit
