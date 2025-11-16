(* Input module - handle user input using Tsdl *)
open Tsdl

type t = {
  quit : bool;
  jump : bool; (* pressed this frame *)
}

let empty = { quit = false; jump = false }

let poll () =
  let ev = Sdl.Event.create () in
  let rec loop acc =
    match Sdl.poll_event (Some ev) with
    | false -> acc
    | true -> begin
        match Sdl.Event.(get ev typ) with
        | t when t = Sdl.Event.quit -> loop { acc with quit = true }
        | t when t = Sdl.Event.key_down ->
            let sc = Sdl.Event.(get ev keyboard_scancode) in
            if sc = Sdl.Scancode.space || sc = Sdl.Scancode.up then
              loop { acc with jump = true }
            else loop acc
        | _ -> loop acc
      end
  in
  loop empty

let process_command cmd = cmd
