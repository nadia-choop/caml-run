(* Render interface: This module draws everything in the game: sprites, text,
   UI, and backgrounds. *)

open Project3110

val create : unit -> unit
(** [create ()] sets up the window, renderer, and sprites. *)

val clear : unit -> unit
(** [clear ()] wipes the screen for a new frame. *)

val set_bg_speed : float -> unit
(** [set_bg_speed v] updates how fast the background scrolls. *)

val draw_caml : Model.caml -> unit
(** [draw_caml caml] draws the main camel sprite. *)

val draw_powerup : Model.powerup -> unit
(** [draw_powerup p] draws a collectible power-up. *)

val draw_text_small_italic : string -> int -> int -> unit
(** [draw_text_small_italic s x y] draws smaller italic UI text. *)

val draw_score : int -> int -> unit
(** [draw_score score high] shows the score and high score. *)

val draw_pause_button : unit -> unit
(** [draw_pause_button ()] shows the pause icon. *)

val draw_paused_overlay : unit -> unit
(** [draw_paused_overlay ()] shows a full-screen pause message. *)

val is_point_in_pause_button : x:int -> y:int -> bool
(** [is_point_in_pause_button ~x ~y] is true if the point hits the pause button.
*)

val is_point_in_home_button : x:int -> y:int -> bool
(** [is_point_in_home_button ~x ~y] is true if the point hits the home button.
*)

val is_point_in_quit_button : x:int -> y:int -> bool
(** [is_point_in_quit_button ~x ~y] is true if the point hits the quit button.
*)

val draw_banner : string -> int -> unit
(** [draw_banner text n] draws a centered two-line banner. *)

val draw_game_over : int -> unit
(** [draw_game_over score] draws the basic game over banner. *)

val draw_caml_with_input : input:Input.t -> Model.caml -> unit
(** [draw_caml_with_input ~input caml] draws the camel using jump/duck state. *)

val draw_start_images : unit -> unit
(** [draw_start_images ()] draws the title screen UI. *)

val draw_game_over_images : int -> unit
(** [draw_game_over_images score] draws the full game-over screen UI. *)

val compute_draw_coords : Model.caml -> int * int * int * int
(** [compute_draw_coords caml] returns (x, y, w, h) for drawing the camel. *)

val compute_draw_coords_obs : Model.obstacle -> int * int * int * int
(** [compute_draw_coords_obs obs] returns draw rectangle for an obstacle. *)

val draw_obstacle : Model.obstacle -> unit
(** [draw_obstacle obs] draws one obstacle. *)

val present : unit -> unit
(** [present ()] swaps the render buffer to the screen. *)

val close : unit -> unit
(** [close ()] frees rendering resources. *)

val sprite_w : int
(** [sprite_w] and [sprite_h] are the logical sprite dimensions in pixels. *)

val sprite_h : int

val set_bg_ground_offset : int -> unit
(** [set_bg_ground_offset px] adjusts how high the ground sits on-screen. *)

val draw_sprite_preview : index:int -> sprite:Model.sprite_variant -> unit
(** [draw_sprite_preview ~index ~sprite] draws the sprite in selection mode. *)

val draw_text : string -> int -> int -> unit
(** [draw_text s x y] draws UI text at the given position. *)

val measure_text : string -> (int * int) option
(** [measure_text s] returns (width, height) of the rendered text. *)

val draw_flying_camel_slide : progress:float -> unit
(** [draw_flying_camel_slide ~progress] draws a camel sliding across the top. *)
