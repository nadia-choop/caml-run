(* Physics module - pure physics helpers used by Model *)

let gravity = 900.0

(* Increased jump speed to make the camel jump noticeably higher. *)
let jump_speed = 520.0

(* Update vertical position and velocity for a simple jumper. Inputs: - y :
   current height above ground (pixels) - vy: current vertical velocity
   (pixels/sec), positive = upward - jump: whether a jump input occurred this
   frame - dt: delta time in seconds Returns: (y', vy') new height and vertical
   velocity Behavior: if jump && on ground (y <= 0) then apply jump_speed.
   Gravity acts every frame. Landing clamps to y = 0, vy = 0. *)
let update_caml ~y ~vy ~jump ~dt =
  let vy = if jump && y <= 0.0 then jump_speed else vy in
  let vy = vy -. (gravity *. dt) in
  let y = y +. (vy *. dt) in
  if y <= 0.0 then (0.0, 0.0) else (y, vy)
(* Physics module - physics calculations and simulations *)

let apply_gravity () = ()
let update_position () = ()
