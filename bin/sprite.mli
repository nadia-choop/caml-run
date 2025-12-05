(* Sprite selection interface: This lets the player choose a camel skin before
   starting the game. *)

type t = int
(** [t] is the index of the selected sprite. *)

module type RENDERER = sig
  (** Functions used by the sprite selector to draw UI elements. *)

  val clear : unit -> unit
  (** Clear the screen. *)

  val present : unit -> unit
  (** Display the current frame. *)

  val draw_text : string -> int -> int -> unit
  (** Draw text at a given position. *)

  val draw_caml_sprite_preview : sprite:int -> unit
  (** Draw a preview of the camel sprite with the given index. *)
end

val run : renderer:(module RENDERER) -> poll:(unit -> Input.t) -> t
(** [run ~renderer ~poll] displays the sprite selection screen, lets the player
    scroll through options, and returns the chosen index. *)
