(* Sprite selection and backstory viewer. Scroll with arrows, L for lore, SPACE
   to select. *)

open Input
open Tsdl

module type RENDERER = sig
  val clear : unit -> unit
  val present : unit -> unit
  val draw_text : string -> int -> int -> unit
  val draw_caml_sprite_preview : sprite:int -> unit
end

type t = int

(* Sprite names *)
let sprites = [| "Default"; "Hacker"; "Neon"; "Santa"; "Skater"; "Superhero" |]

(* Backstories for each sprite *)
let sprite_backstory =
  [|
    "The original camel is super duper tough, loyal, and forged by endless \
     deserts and fun CS3110 lectures! Press the up arrow to go back to \
     selection.";
    "A cyber camel who escaped a dataprison by writing test cases to figure \
     out a loophole. Press the up arrow to go back to selection.";
    "A neon soaked runner raised under the glowing vines of Baker 200. Press \
     the up arrow to go back to selection.";
    "A festive camel who once filled in for reindeer during a blizzard strike. \
     Still came to class when it was 5 degrees. Press the up arrow to go back \
     to selection.";
    "A rebellious dune skater who treats sand dunes like half pipes. Dune \
     warrior, knows every command by heart. Press the up arrow to go back to \
     selection.";
    "A superhero camel who gained powers from radioactive cactus juice. Saves \
     his 3110 final project from crashing 5 minutes before the deadline. Press \
     the up arrow to go back to selection.";
  |]

let change_cooldown = 0.25 (* seconds between arrow key changes *)

let rec show_backstory ~(renderer : (module RENDERER)) ~(poll : unit -> Input.t)
    index =
  let module R = (val renderer : RENDERER) in
  let description = sprite_backstory.(index) in

  let running = ref true in

  while !running do
    let inp = poll () in
    let keys = Sdl.get_keyboard_state () in

    (* SPACE or ESC to go back *)
    if inp.jump || Bigarray.Array1.get keys (Obj.magic Sdl.Scancode.escape) <> 0
    then running := false;

    R.clear ();

    R.draw_text "Camel Backstory" 360 80;

    (* Sprite preview *)
    R.draw_caml_sprite_preview ~sprite:index;

    (* Backstory text (split into lines every ~40 chars) *)
    let words = String.split_on_char ' ' description in
    let rec print_lines ws x y line =
      match ws with
      | [] -> R.draw_text line x y
      | w :: rest ->
          if String.length line + String.length w + 1 > 40 then (
            R.draw_text line x y;
            print_lines rest x (y + 24) w)
          else print_lines rest x y (line ^ " " ^ w)
    in
    print_lines words 250 150 "";

    R.draw_text "Press SPACE to return" 250 300;

    R.present ();
    Unix.sleepf (1.0 /. 60.0)
  done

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
      let lore =
        Bigarray.Array1.get keys (Obj.magic Sdl.Scancode.l : int) <> 0
      in

      let now = Unix.gettimeofday () in
      let can_change = now -. !last_change_time >= change_cooldown in

      (* Arrow key navigation *)
      if can_change then begin
        if left then (
          index := (!index + Array.length sprites - 1) mod Array.length sprites;
          last_change_time := now);
        if right then (
          index := (!index + 1) mod Array.length sprites;
          last_change_time := now)
      end;

      (* L = learn backstory *)
      if lore then show_backstory ~renderer ~poll !index;

      (* SPACE = confirm *)
      if inp.jump then finished := true;

      (* Draw selection screen *)
      R.clear ();
      R.draw_text "Choose Your Camel Skin" 340 100;
      R.draw_text "Use LEFT / RIGHT arrows to scroll" 300 140;
      R.draw_text "Press SPACE to confirm" 330 170;
      R.draw_text "Press L to learn its backstory" 300 200;

      (* Sprite preview *)
      R.draw_caml_sprite_preview ~sprite:!index;

      (* Sprite name *)
      R.draw_text sprites.(!index) 145 220;

      R.present ();
      Unix.sleepf (1.0 /. 30.0)
    end
  done;

  !index
