(* Physics interface *)

(* [update_caml y vy ~jump dt] updates vertical position and velocity for the
   caml jumper. - [y]: current height above ground (pixels) - [vy]: current
   vertical velocity (pixels/sec, positive = upward) - [jump]: whether a jump
   input occurred this frame - [dt]: delta time in seconds Returns a pair [(y',
   vy')] of the new height and vertical velocity. *)
val update_caml : y:float -> vy:float -> jump:bool -> dt:float -> float * float

(* Gravity acceleration (pixels/sec^2). *)
val gravity : float

(* Upward speed applied when a jump is initiated (pixels/sec). *)
val jump_speed : float
