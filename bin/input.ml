(* Input module - handle user input using Tsdl *)
open Tsdl

type t = {
  quit : bool;
  jump : bool; (* pressed this frame *)
  duck : bool; (* down arrow held *)
  mouse_click : bool; (* left click pressed this frame *)
  mouse_x : int;
  mouse_y : int;
}

let empty =
  { quit = false; jump = false; duck = false; mouse_click = false; mouse_x = 0; mouse_y = 0 }

let poll () =
  let ev = Sdl.Event.create () in
  let jump = ref false in
  let quit = ref false in
  let mouse_click = ref false in
  let click_x = ref 0 in
  let click_y = ref 0 in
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
        | t when t = Sdl.Event.mouse_button_down ->
            let button = Sdl.Event.(get ev mouse_button_button) in
            if button = Sdl.Button.left then (
              mouse_click := true;
              click_x := Sdl.Event.(get ev mouse_button_x);
              click_y := Sdl.Event.(get ev mouse_button_y));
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
  let _, (mx, my) = Sdl.get_mouse_state () in
  let mouse_x = if !mouse_click then !click_x else mx in
  let mouse_y = if !mouse_click then !click_y else my in
  { quit = !quit; jump = !jump; duck; mouse_click = !mouse_click; mouse_x; mouse_y }

let process_command cmd = cmd
