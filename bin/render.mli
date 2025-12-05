(* Render interface (minimal surface matching current implementation) The
   implementation currently uses module-level refs and functions that don't
   return an explicit renderer value. Expose the unit-based API and the draw
   helper that exists in the implementation. *)

open Project3110

(* Initialize the rendering subsystem; creates the window/renderer and attempts
   to load sprites. Uses module-level refs in the current implementation. *)
val create : unit -> unit

(* Clear the current render target (prepare to draw a new frame). *)
val clear : unit -> unit

(* Update the background scrolling speed to match the game speed. *)
val set_bg_speed : float -> unit

(* Draw the given caml to the currently configured renderer. Only the caml
   rectangle or sprite is drawn; higher-level scene composition is the caller's
   responsibility. *)
val draw_caml : Model.caml -> unit

(* Draw a powerup collectible. *)
val draw_powerup : Model.powerup -> unit

val draw_text_small_italic : string -> int -> int -> unit
(** Draw smaller italic text (used for instructional sidenotes). *)

(* Draw the score in the top left corner of the window. *)
val draw_score : int -> int -> unit

val draw_pause_button : unit -> unit
(** Draw the pause button overlay in the bottom-left corner. *)

val draw_paused_overlay : unit -> unit
(** Draw the paused title centered with a pause button beneath it. *)

val is_point_in_pause_button : x:int -> y:int -> bool
(** Return [true] if the provided coordinates are inside the pause button. *)

val is_point_in_home_button : x:int -> y:int -> bool
(** Return [true] if coordinates are inside the home button while paused. *)

val is_point_in_quit_button : x:int -> y:int -> bool
(** Return [true] if the provided coordinates are inside the quit button. *)

(* Draw a centered banner showing [text] on the first line and the [num] below
   it. *)
val draw_banner : string -> int -> unit

(* Draw the default banner for when the game ends, showing [text] on the first
   line and the [score] below it. *)
val draw_game_over : int -> unit

(* Draw the given caml with input state (for state-dependent sprites like
   ducking). *)
val draw_caml_with_input : input:Input.t -> Model.caml -> unit

(* Draw the starter title and press prompt centered on screen. Used by the
   start-screen loop in the main entrypoint. *)
val draw_start_images : unit -> unit

(* Draw the game over screen and reset prompt centered on screen. Used by the
   game-over loop in the main entrypoint. *)
val draw_game_over_images : int -> unit

(* Compute the destination rectangle for drawing the caml. Returns (x, y, w, h)
   in integer pixels suitable for SDL rendering. [y] is computed from model y
   (height above ground) and renderer window geometry. *)
val compute_draw_coords : Model.caml -> int * int * int * int

(* Compute the destination rectangle for drawing the obstacle. Returns (x, y, w,
   h) in integer pixels suitable for SDL rendering. [y] is computed from model y
   (height above ground) and renderer window geometry. *)
val compute_draw_coords_obs : Model.obstacle -> int * int * int * int

(* Draw a single obstacle. *)
val draw_obstacle : Model.obstacle -> unit

(* Present the current backbuffer to the screen. *)
val present : unit -> unit

(* Shutdown the renderer and free related resources. *)
val close : unit -> unit

(* Logical sprite width/height (pixels) used by the renderer; exposed for tests
   and callers that need consistent collision and layout values. *)
val sprite_w : int
val sprite_h : int

(* Set the ground offset in pixels (how many pixels above the bottom of the
   window the ground line is). This helps align the caml to the background
   artwork. *)
val set_bg_ground_offset : int -> unit

val draw_sprite_preview : index:int -> sprite:Model.sprite_variant -> unit
(** Draw the camel in sprite select mode, which only shows the chosen one. *)

val draw_text : string -> int -> int -> unit
(** Draw the text to say use up/down to choose camel. *)

val measure_text : string -> (int * int) option
(** Return the pixel width/height of the rendered [text] when using the UI font.
*)

val draw_flying_camel_slide : progress:float -> unit
(** Draw flying_camel sliding left-to-right near the top. [progress] in [0,1].
*)
