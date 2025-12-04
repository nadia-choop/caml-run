type t = int

module type RENDERER = sig
  val clear : unit -> unit
  val present : unit -> unit
  val draw_text : string -> int -> int -> unit
  val draw_caml_sprite_preview : sprite:int -> unit
end

val run :
  renderer:(module RENDERER) ->
  poll:(unit -> Input.t) ->
  t
