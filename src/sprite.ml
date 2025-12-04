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

let run ~(renderer : (module RENDERER)) ~(poll : unit -> Input.t) : t =
  let module R = (val renderer : RENDERER) in
  let index = ref 0 in
  let finished = ref false in

  while not !finished do
    let inp = poll () in

    if inp.quit then finished := true
    else begin
      (* Left/right selection *)
      let keys = Sdl.get_keyboard_state () in
      let left =
        Bigarray.Array1.get keys (Obj.magic Sdl.Scancode.left : int) <> 0
      in
      let right =
        Bigarray.Array1.get keys (Obj.magic Sdl.Scancode.right : int) <> 0
      in

      if left then
        index := (!index + Array.length sprites - 1) mod Array.length sprites;
      if right then index := (!index + 1) mod Array.length sprites;

      (* Confirm selection with space/jump *)
      if inp.jump then finished := true;

      (* Render preview *)
      R.clear ();
      R.draw_text "Choose Your Camel Skin" 340 40;
      R.draw_text "Use the <left> and <right> arrows to scroll" 340 100;
      R.draw_text "Then press SPACE to start!" 340 160;
      R.draw_caml_sprite_preview ~sprite:!index;
      R.draw_text sprites.(!index) 450 240;
      R.present ();

      Unix.sleepf (1.0 /. 30.0)
    end
  done;

  !index
