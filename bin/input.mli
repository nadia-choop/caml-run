(* Input interface: This module represents all player input gathered each
   frame. *)

type t = {
  quit : bool; (* [quit] is true when the player chooses to exit. *)
  jump : bool; (* [jump] is true when the jump key is pressed. *)
  duck : bool; (* [duck] is true while the down key is held. *)
  mouse_click : bool;
      (* [mouse_click] is true when the left mouse button is clicked. *)
  mouse_x : int; (* [mouse_x] is the current horizontal mouse position. *)
  mouse_y : int; (* [mouse_y] is the current vertical mouse position. *)
}
(** [t] is the full input state for a single frame. *)

val empty : t
(** [empty] is the input state with no actions pressed. *)

val poll : unit -> t
(** [poll ()] reads and returns the current frame’s input. *)

val process_command : t -> t
(** [process_command cmd] returns [cmd] unchanged. *)
