(* Render module - simple rectangle renderer using Tsdl. This implementation
   currently draws a filled rectangle as the dino. Sprite loading (camel.png)
   will be added later; for now rectangle and the pure helper
   `compute_draw_coords` are available and tested. *)

open Tsdl

let window : Sdl.window option ref = ref None
let renderer : Sdl.renderer option ref = ref None
let texture : Sdl.texture option ref = ref None
let width = 800
let height = 200

(* Logical sprite size (width x height) used for both sprite and rectangle. Keep
   this consistent so collision bounds match whether texture is used. *)
let sprite_w = 64
let sprite_h = 64

let create () =
  match Sdl.init Sdl.Init.video with
  | Error (`Msg e) -> failwith ("Sdl.init error: " ^ e)
  | Ok () -> (
      match Sdl.create_window ~w:width ~h:height "Dino" Sdl.Window.windowed with
      | Error (`Msg e) -> failwith ("create_window: " ^ e)
      | Ok w -> (
          match
            Sdl.create_renderer w ~index:(-1) ~flags:Sdl.Renderer.(accelerated)
          with
          | Error (`Msg e) -> failwith ("create_renderer: " ^ e)
          | Ok r ->
              window := Some w;
              renderer := Some r;
              (* Try to load sprite texture (fallback to rectangle if it
                 fails). *)
              (* Initialize SDL_image for PNG support and try loading texture
                 directly. *)
              ignore (Tsdl_image.Image.init Tsdl_image.Image.Init.png);
              begin match
                Tsdl_image.Image.load_texture r "assets/images/camel.png"
              with
              | Error (`Msg e) ->
                  prerr_endline ("warning: failed to load texture: " ^ e);
                  texture := None
              | Ok tex -> texture := Some tex
              end))

let close () =
  begin match !renderer with
  | Some r -> Sdl.destroy_renderer r
  | None -> ()
  end;
  begin match !window with
  | Some w -> Sdl.destroy_window w
  | None -> ()
  end;
  Sdl.quit ()

let clear () =
  match !renderer with
  | None -> ()
  | Some r ->
      let _ = Sdl.set_render_draw_color r 255 255 255 255 in
      ignore (Sdl.render_clear r)

(* compute_draw_coords: given model dino (x: float, y: float height above
   ground) compute destination rectangle (x, y, w, h) in integer pixels suitable
   for SDL rendering. ground is at bottom of window (height), model y is height
   above ground. *)
let compute_draw_coords (dino : Model.dino) : int * int * int * int =
  let ground_y = height - 40 in
  let draw_x = int_of_float dino.x in
  let draw_y = ground_y - int_of_float dino.y - sprite_h in
  (draw_x, draw_y, sprite_w, sprite_h)

let draw_dino (dino : Model.dino) =
  match !renderer with
  | None -> ()
  | Some r ->
      let x, y, w, h = compute_draw_coords dino in
      let rect = Sdl.Rect.create ~x ~y ~w ~h in
      begin match !texture with
      | Some t -> ignore (Sdl.render_copy r t ~dst:rect)
      | None ->
          let _ = Sdl.set_render_draw_color r 0 0 0 255 in
          ignore (Sdl.render_fill_rect r (Some rect))
      end

let present () =
  match !renderer with
  | None -> ()
  | Some r -> Sdl.render_present r
