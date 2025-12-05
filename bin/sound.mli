(* Sound interface: This handles loading and playing short sound effects and
   loops. *)

type handle = string
(** A [handle] is a reference to a loaded sound file. *)

val init : unit -> unit
(** [init ()] sets up the sound system. If audio isn't available, later calls do
    nothing. *)

val load : string -> handle
(** [load path] loads a sound file and returns a playable handle. *)

val play : handle -> unit
(** [play h] plays a sound once without blocking. *)

val play_blocking : handle -> unit
(** [play_blocking h] plays a sound and waits for it to finish. *)

val play_loop : handle -> unit
(** [play_loop h] starts looping a sound in the background. *)

val stop_loop : unit -> unit
(** [stop_loop ()] stops the currently looping sound, if any. *)

val close : unit -> unit
(** [close ()] shuts down the sound system and stops loops. *)
