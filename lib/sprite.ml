open Input
open Tsdl

module type RENDERER = sig
  val clear : unit -> unit
  val present : unit -> unit
  val draw_text : string -> int -> int -> unit
  val draw_caml_sprite_preview : sprite:int -> unit
end

type t = int

let sprites = [| "Default"; "Hacker"; "Neon"; "Santa"; "Skater"; "Superhero" |]
let change_cooldown = 0.25 (* seconds between arrow key changes *)

let run ~(renderer : (module RENDERER)) ~(poll : unit -> Input.t) : t =
  let module R = (val renderer : RENDERER) in
  let index = ref 0 in
  let finished = ref false in
  let last_change_time = ref (Unix.gettimeofday ()) in

  while not !finished do
    let inp = poll () in

    if inp.quit then finished := true
    else begin
      let keys = Sdl.get_keyboard_state () in

      let left =
        Bigarray.Array1.get keys (Obj.magic Sdl.Scancode.left : int) <> 0
      in
      let right =
        Bigarray.Array1.get keys (Obj.magic Sdl.Scancode.right : int) <> 0
      in

      let now = Unix.gettimeofday () in
      let can_change = now -. !last_change_time >= change_cooldown in

      if can_change then begin
        if left then (
          index := (!index + Array.length sprites - 1) mod Array.length sprites;
          last_change_time := now);
        if right then (
          index := (!index + 1) mod Array.length sprites;
          last_change_time := now)
      end;

      (* SPACE confirms selection *)
      if inp.jump then finished := true;

      R.clear ();
      R.draw_text "Choose Your Camel Skin" 340 100;
      R.draw_text "Use LEFT / RIGHT arrows to scroll" 300 140;
      R.draw_text "Press SPACE to confirm and start" 300 180;

      R.draw_caml_sprite_preview ~sprite:!index;

      R.draw_text sprites.(!index) 145 200;

      R.present ();

      Unix.sleepf (1.0 /. 30.0)
    end
  done;

  !index
