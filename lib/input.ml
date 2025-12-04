(* Input module - handle user input using Tsdl *)
open Tsdl

type t = {
  quit : bool;
  jump : bool; (* pressed this frame *)
  duck : bool; (* down arrow held *)
}

let empty = { quit = false; jump = false; duck = false }

let poll () =
  let ev = Sdl.Event.create () in
  let jump = ref false in
  let quit = ref false in
  let rec loop () =
    match Sdl.poll_event (Some ev) with
    | false -> ()
    | true -> begin
        match Sdl.Event.(get ev typ) with
        | t when t = Sdl.Event.quit ->
            quit := true;
            loop ()
        | t when t = Sdl.Event.key_down ->
            let sc = Sdl.Event.(get ev keyboard_scancode) in
            if sc = Sdl.Scancode.space || sc = Sdl.Scancode.up then jump := true;
            loop ()
        | _ -> loop ()
      end
  in
  loop ();
  (* Check keyboard state for held keys (duck) using get_keyboard_state *)
  let key_state = Sdl.get_keyboard_state () in
  let down_code = Sdl.Scancode.down in
  let duck =
    try Bigarray.Array1.get key_state (Obj.magic down_code : int) <> 0
    with _ -> false
  in
  { quit = !quit; jump = !jump; duck }

let process_command cmd = cmd
