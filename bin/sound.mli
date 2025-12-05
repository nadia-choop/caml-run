type handle = string

val init : unit -> unit
(** Best-effort initialization of the sound backend. If no supported system
    player is found, future operations silently noop. *)

val load : string -> handle
(** [load path] verifies the file exists (printing a warning if not) and returns
    a handle that can be used for playback. *)

val play : handle -> unit
(** Fire-and-forget playback of the given sound effect. Missing players or
    assets are ignored so gameplay continues uninterrupted. *)

val play_blocking : handle -> unit
(** Play the sound to completion, blocking the caller until it finishes. *)

val play_loop : handle -> unit
(** Start looping the supplied sound in a background process. Calling this when
    a loop is already running is a no-op. *)

val stop_loop : unit -> unit
(** Stop the currently running loop, if any. *)

val close : unit -> unit
(** Cleanup function invoked when shutting down audio; currently just a wrapper
    around {!stop_loop}. *)
