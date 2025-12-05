(* Input interface *)

(* Simple input state *)
type t = {
  quit : bool;
  jump : bool;
  duck : bool; (* down arrow held *)
  mouse_click : bool; (* left mouse button pressed this frame *)
  mouse_x : int;
  mouse_y : int;
}

(* [empty] is the no-input state: no quit requested and no action pressed. *)
val empty : t

(* [poll] reads and returns the current input state from the system (for
   example, polling SDL events). It should return a fresh [t] describing which
   controls were active during the current frame. *)
val poll : unit -> t

(* [process_command cmd] returns the same input state [cmd]. *)
val process_command : t -> t
