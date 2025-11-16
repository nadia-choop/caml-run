(* Render interface (minimal surface matching current implementation) The
   implementation currently uses module-level refs and functions that don't
   return an explicit renderer value. Expose the unit-based API and the draw
   helper that exists in the implementation. *)

(* Initialize the rendering subsystem; creates the window/renderer and attempts
   to load sprites. Uses module-level refs in the current implementation. *)
val create : unit -> unit

(* Clear the current render target (prepare to draw a new frame). *)
val clear : unit -> unit

(* Draw the given dino to the currently configured renderer. Only the dino
   rectangle or sprite is drawn; higher-level scene composition is the caller's
   responsibility. *)
val draw_dino : Model.dino -> unit

(* Draw the given dino with input state (for state-dependent sprites like
   ducking). *)
val draw_dino_with_input : input:Input.t -> Model.dino -> unit

(* Compute the destination rectangle for drawing the dino. Returns (x, y, w, h)
   in integer pixels suitable for SDL rendering. [y] is computed from model y
   (height above ground) and renderer window geometry. *)
val compute_draw_coords : Model.dino -> int * int * int * int

(* Present the current backbuffer to the screen. *)
val present : unit -> unit

(* Shutdown the renderer and free related resources. *)
val close : unit -> unit

(* Logical sprite width/height (pixels) used by the renderer; exposed for tests
   and callers that need consistent collision and layout values. *)
val sprite_w : int
val sprite_h : int

(* Set the ground offset in pixels (how many pixels above the bottom of the
   window the ground line is). This helps align the dino to the background
   artwork. *)
val set_bg_ground_offset : int -> unit
