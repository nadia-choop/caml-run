(* Render module - simple rectangle renderer using Tsdl. This implementation
   currently draws a filled rectangle as the caml. Sprite loading (camel.png)
   will be added later; for now rectangle and the pure helper
   `compute_draw_coords` are available and tested. *)

open Tsdl
open Tsdl_ttf
open Unix

let window : Sdl.window option ref = ref None
let renderer : Sdl.renderer option ref = ref None
let texture : Sdl.texture option ref = ref None
let texture_duck : Sdl.texture option ref = ref None
let texture_start : Sdl.texture option ref = ref None
let texture_press : Sdl.texture option ref = ref None
let texture_game_over : Sdl.texture option ref = ref None
let texture_cactus1 : Sdl.texture option ref = ref None
let texture_cactus2 : Sdl.texture option ref = ref None
let texture_cactus3 : Sdl.texture option ref = ref None
let texture_vulture : Sdl.texture option ref = ref None
let obstacle_variants : (int, int) Hashtbl.t = Hashtbl.create 10
let bg_texture : Sdl.texture option ref = ref None
let bg_texture2 : Sdl.texture option ref = ref None
let bg_tex_w : int ref = ref 0
let bg_tex_h : int ref = ref 0
let bg_offset : float ref = ref 0.0
let bg_speed : float ref = ref 80.0 (* pixels per second *)
let bg_last_time : float ref = ref 0.0
let font : Ttf.font option ref = ref None

(* Custom camel sprites *)
(* Custom camel sprites + ducking versions *)
let tex_default : Sdl.texture option ref = ref None
let tex_default_duck : Sdl.texture option ref = ref None
let tex_hacker : Sdl.texture option ref = ref None
let tex_hacker_duck : Sdl.texture option ref = ref None
let tex_neon : Sdl.texture option ref = ref None
let tex_neon_duck : Sdl.texture option ref = ref None
let tex_santa : Sdl.texture option ref = ref None
let tex_santa_duck : Sdl.texture option ref = ref None
let tex_skater : Sdl.texture option ref = ref None
let tex_skater_duck : Sdl.texture option ref = ref None
let tex_super : Sdl.texture option ref = ref None
let tex_super_duck : Sdl.texture option ref = ref None

let bg_ground_offset : int ref =
  ref 0 (* pixels above bottom where ground sits; 0==bottom *)

let width = 1024
let height = 300

(* Logical sprite size (width x height) used for both sprite and rectangle. Keep
   this consistent so collision bounds match whether texture is used. *)
let sprite_w = 64
let sprite_h = 64
let obs_w = 64
let obs_h = 64

(** [set_bg_speed] allows the game to change the background speed. *)
let set_bg_speed v = bg_speed := v

(* Helper function to load textures gracefully. *)
let load_opt r path ref_tex =
  match Tsdl_image.Image.load_texture r path with
  | Ok t -> ref_tex := Some t
  | Error (`Msg e) ->
      prerr_endline ("warning: failed to load " ^ path ^ ": " ^ e);
      ref_tex := None

(* Load all the camel skins. *)
let load_all_camels r =
  load_opt r "assets/images/camel.png" tex_default;
  load_opt r "assets/images/camel_ducking.png" tex_default_duck;

  load_opt r "assets/images/hacker_camel.png" tex_hacker;
  load_opt r "assets/images/hacker_camel_ducking.png" tex_hacker_duck;

  load_opt r "assets/images/neon_camel.png" tex_neon;
  load_opt r "assets/images/neon_camel_ducking.png" tex_neon_duck;

  load_opt r "assets/images/santa_camel.png" tex_santa;
  load_opt r "assets/images/santa_camel_ducking.png" tex_santa_duck;

  load_opt r "assets/images/skater_camel.png" tex_skater;
  load_opt r "assets/images/skater_camel_ducking.png" tex_skater_duck;

  load_opt r "assets/images/superhero_camel.png" tex_super;
  load_opt r "assets/images/superhero_camel_ducking.png" tex_super_duck

(* Pick the sprite using the variant and whether its ducking. *)
let get_camel_texture sprite duck =
  match (sprite, duck) with
  | 0, false -> !tex_default
  | 0, true -> !tex_default_duck
  | 1, false -> !tex_hacker
  | 1, true -> !tex_hacker_duck
  | 2, false -> !tex_neon
  | 2, true -> !tex_neon_duck
  | 3, false -> !tex_santa
  | 3, true -> !tex_santa_duck
  | 4, false -> !tex_skater
  | 4, true -> !tex_skater_duck
  | 5, false -> !tex_super
  | 5, true -> !tex_super_duck
  | _ -> !tex_default

let create () =
  match Sdl.init Sdl.Init.video with
  | Error (`Msg e) -> failwith ("Sdl.init error: " ^ e)
  | Ok () -> begin
      match Sdl.create_window ~w:width ~h:height "caml" Sdl.Window.windowed with
      | Error (`Msg e) -> failwith ("create_window: " ^ e)
      | Ok w -> begin
          match
            Sdl.create_renderer w ~index:(-1) ~flags:Sdl.Renderer.(accelerated)
          with
          | Error (`Msg e) -> failwith ("create_renderer: " ^ e)
          | Ok r ->
              window := Some w;
              renderer := Some r;
              (* initialize background timing reference *)
              bg_last_time := Unix.gettimeofday ();
              (* Initialize SDL_image for PNG support and try loading
                 textures *)
              ignore (Tsdl_image.Image.init Tsdl_image.Image.Init.png);
              load_all_camels r;
              (* Load sprite texture (fallback to rectangle if it fails). *)
              begin
                match
                  Tsdl_image.Image.load_texture r "assets/images/camel.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load texture: " ^ e);
                    texture := None
                | Ok tex -> texture := Some tex
              end;
              (* Load ducking sprite texture. *)
              begin
                match
                  Tsdl_image.Image.load_texture r
                    "assets/images/camel_ducking.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load camel_ducking: " ^ e);
                    texture_duck := None
                | Ok tex -> texture_duck := Some tex
              end;
              (* Load obstacle texture (cactus). *)
              (*begin match
                Tsdl_image.Image.load_texture r "assets/images/cactus_1.png"
              with
              | Error (`Msg e) ->
                  prerr_endline ("warning: failed to load cactus_1: " ^ e);
                  texture_cactus := None
              | Ok tex -> texture_cactus := Some tex
              end;*)
              (* Load obstacle texture (cactus1). *)
              begin
                match
                  Tsdl_image.Image.load_texture r "assets/images/cactus_1.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load cactus_1: " ^ e);
                    texture_cactus1 := None
                | Ok tex -> texture_cactus1 := Some tex
              end;
              (* Load obstacle texture (cactus2). *)
              begin
                match
                  Tsdl_image.Image.load_texture r "assets/images/cactus_2.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load cactus_2: " ^ e);
                    texture_cactus2 := None
                | Ok tex -> texture_cactus2 := Some tex
              end;
              (* Load obstacle texture (cactus3). *)
              begin
                match
                  Tsdl_image.Image.load_texture r "assets/images/cactus_3.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load cactus_3: " ^ e);
                    texture_cactus3 := None
                | Ok tex -> texture_cactus3 := Some tex
              end;
              (* Load obstacle texture (vulture). *)
              begin
                match
                  Tsdl_image.Image.load_texture r "assets/images/vulture.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load vulture: " ^ e);
                    texture_vulture := None
                | Ok tex -> texture_vulture := Some tex
              end;
              (* Try to load background textures (optional). Keep game working
                 if missing.) *)
              begin
                match
                  Tsdl_image.Image.load_texture r
                    "assets/images/background1.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load background1: " ^ e);
                    bg_texture := None
                | Ok btex ->
                    bg_texture := Some btex;
                    prerr_endline "info: loaded background1.png"
              end;
              (* Load start screen images (optional). *)
              begin
                match
                  Tsdl_image.Image.load_texture r "assets/images/startgame.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load startgame: " ^ e);
                    texture_start := None
                | Ok tex -> texture_start := Some tex
              end;
              begin
                match
                  Tsdl_image.Image.load_texture r "assets/images/pressspace.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load pressspace: " ^ e);
                    texture_press := None
                | Ok tex -> texture_press := Some tex
              end;
              (* Load game over screen images (optional). *)
              begin
                match
                  Tsdl_image.Image.load_texture r "assets/images/game_over.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load game_over: " ^ e);
                    texture_game_over := None
                | Ok tex -> texture_game_over := Some tex
              end;
              begin
                match
                  Tsdl_image.Image.load_texture r
                    "assets/images/background1.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load background1: " ^ e);
                    bg_texture2 := None
                | Ok btex ->
                    bg_texture2 := Some btex;
                    prerr_endline "info: loaded background1.png"
              end;
              (* Use the window size for tiling destination to keep things
                 simple. *)
              bg_tex_w := width;
              bg_tex_h := height;

              (* Load the font used for text. *)
              begin
                match Ttf.init () with
                | Error (`Msg e) ->
                    prerr_endline ("TTF init error: " ^ e);
                    font := None
                | Ok () -> (
                    match Ttf.open_font "assets/fonts/Roboto.ttf" 24 with
                    | Ok f -> font := Some f
                    | Error (`Msg e) ->
                        prerr_endline ("Failed to load font: " ^ e);
                        font := None)
              end
        end
    end

(* Allow runtime adjustment of where the ground line is (pixels above bottom).
   This helps align the caml with the ground drawn in background images. *)
let set_bg_ground_offset n = bg_ground_offset := n

let close () =
  begin
    match !renderer with
    | Some r -> Sdl.destroy_renderer r
    | None -> ()
  end;
  begin
    match !window with
    | Some w -> Sdl.destroy_window w
    | None -> ()
  end;
  Sdl.quit ()

let clear () =
  match !renderer with
  | None -> ()
  | Some r ->
      let _ = Sdl.set_render_draw_color r 255 255 255 255 in
      ignore (Sdl.render_clear r);
      (* Draw scrolling background (if available). Update offset by elapsed time
         so scrolling is frame-rate independent. *)
      begin
        match !bg_texture with
        | None -> ()
        | Some btex ->
            let now = Unix.gettimeofday () in
            let dt = now -. !bg_last_time in
            bg_last_time := now;

            (* Uses the changed background speed *)
            let o = !bg_offset +. (!bg_speed *. dt) in

            (* Advance offset and wrap around texture width. *)
            let w = !bg_tex_w in
            if w > 0 then begin
              let o =
                if o >= float_of_int w then
                  let r = mod_float o (float_of_int w) in
                  r
                else o
              in
              bg_offset := o;
              let start_x = -int_of_float o in
              let x = ref start_x in
              while !x < width do
                let dst = Sdl.Rect.create ~x:!x ~y:0 ~w ~h:height in
                ignore (Sdl.render_copy r btex ~dst);
                x := !x + w
              done
            end
      end

(* compute_draw_coords: given model caml (x: float, y: float height above
   ground) compute destination rectangle (x, y, w, h) in integer pixels suitable
   for SDL rendering. ground is at bottom of window (height), model y is height
   above ground. *)
let compute_draw_coords (caml : Model.caml) : int * int * int * int =
  (* ground_y can be adjusted with set_bg_ground_offset to align with background
     artwork; positive offset moves the ground (and camel) down. *)
  let ground_y = height - 40 + !bg_ground_offset in
  let draw_x = int_of_float caml.x in
  let draw_y = ground_y - int_of_float caml.y - sprite_h in
  (draw_x, draw_y, sprite_w, sprite_h)

(* compute_draw_coords: given model obstacle (x: float, y: float height above
   ground) compute destination rectangle (x, y, w, h) in integer pixels suitable
   for SDL rendering. ground is at bottom of window (height), model y is height
   above ground. *)
let compute_draw_coords_obs (obs : Model.obstacle) : int * int * int * int =
  (* ground_y can be adjusted with set_bg_ground_offset to align with background
     artwork; positive offset moves the ground (and camel) down. *)
  let ground_y = height - 40 + !bg_ground_offset in
  let draw_x = int_of_float obs.x in
  let draw_y = ground_y - int_of_float obs.y - sprite_h in
  (draw_x, draw_y, sprite_w, sprite_h)

let draw_caml (caml : Model.caml) =
  match !renderer with
  | None -> ()
  | Some r ->
      let x, y, w, h = compute_draw_coords caml in
      let rect = Sdl.Rect.create ~x ~y ~w ~h in
      begin
        match !texture with
        | Some t -> ignore (Sdl.render_copy r t ~dst:rect)
        | None ->
            let _ = Sdl.set_render_draw_color r 0 0 0 255 in
            ignore (Sdl.render_fill_rect r (Some rect))
      end

let draw_caml_with_input ~input (caml : Model.caml) =
  match !renderer with
  | None -> ()
  | Some r -> (
      let x, y, w, h = compute_draw_coords caml in
      let rect = Sdl.Rect.create ~x ~y ~w ~h in

      (* NEW: choose correct texture based on selected sprite and ducking *)
      let tex =
        if input.Input.duck then get_camel_texture caml.sprite_index true
        else get_camel_texture caml.sprite_index false
      in

      match tex with
      | Some t -> ignore (Sdl.render_copy r t ~dst:rect)
      | None ->
          Sdl.set_render_draw_color r 0 0 0 255 |> ignore;
          Sdl.render_fill_rect r (Some rect) |> ignore)

(* Draw a preview of a sprite during selection screen *)
let draw_sprite_preview ~index ~sprite =
  match !renderer with
  | None -> ()
  | Some r -> (
      let tex =
        match sprite with
        | Model.Og -> !tex_default
        | Hacker -> !tex_hacker
        | Neon -> !tex_neon
        | Santa -> !tex_santa
        | Skater -> !tex_skater
        | Super -> !tex_super
      in

      (* Center the preview on the screen *)
      let w = 128 in
      let h = 128 in
      let x = ((1024 - w) / 2) - 320 in
      let y = (300 - h) / 2 in

      let rect = Sdl.Rect.create ~x ~y ~w ~h in
      match tex with
      | Some t -> ignore (Sdl.render_copy r t ~dst:rect)
      | None ->
          Sdl.set_render_draw_color r 0 0 0 255 |> ignore;
          Sdl.render_fill_rect r (Some rect) |> ignore)

let draw_obstacle (obs : Model.obstacle) =
  match !renderer with
  | None -> ()
  | Some r ->
      let x, y, w, h = compute_draw_coords_obs obs in
      (* Vultures (variant 3) should be positioned higher in the air *)
      let y = if obs.variant = 3 then y - 32 else y in
      let rect = Sdl.Rect.create ~x ~y ~w ~h in

      (* Use the obstacle's stored variant field *)
      let chosen_texture =
        match obs.variant with
        | 0 -> !texture_cactus1
        | 1 -> !texture_cactus2
        | 2 -> !texture_cactus3
        | 3 -> !texture_vulture
        | _ -> !texture_cactus3 (* fallback to cactus3 for any other value *)
      in

      begin
        match chosen_texture with
        | Some t -> ignore (Sdl.render_copy r t ~dst:rect)
        | None ->
            let _ = Sdl.set_render_draw_color r 0 0 0 255 in
            ignore (Sdl.render_fill_rect r (Some rect))
      end

(* [draw_text text x y] renders the given string at position (x,y). *)
let draw_text text x y =
  match (!renderer, !font) with
  | Some r, Some f -> begin
      match
        Ttf.render_text_solid f text (Sdl.Color.create ~r:0 ~g:0 ~b:0 ~a:255)
      with
      | Error _ -> ()
      | Ok surface ->
          let w, h = Sdl.get_surface_size surface in
          begin
            match Sdl.create_texture_from_surface r surface with
            | Ok tex ->
                let dst = Sdl.Rect.create ~x ~y ~w ~h in
                Sdl.render_copy r tex ~dst |> ignore;
                Sdl.destroy_texture tex
            | Error _ -> ()
          end;
          Sdl.free_surface surface
    end
  | _ -> ()

(* Draw the score in the top-left corner of the window. *)
let draw_score (score : int) = draw_text ("Score: " ^ string_of_int score) 20 20

(* Draw a centered banner with text and score, sized to roughly 1/4 of the
   window. *)
let draw_banner text num =
  match (!renderer, !font) with
  | Some r, Some f ->
      let banner_w = width / 2 in
      let banner_h = height / 2 in
      let banner_x = (width - banner_w) / 2 in
      let banner_y = (height - banner_h) / 2 in
      let border_thickness = 4 in

      let outer =
        Sdl.Rect.create ~x:banner_x ~y:banner_y ~w:banner_w ~h:banner_h
      in
      let inner =
        Sdl.Rect.create
          ~x:(banner_x + border_thickness)
          ~y:(banner_y + border_thickness)
          ~w:(banner_w - (2 * border_thickness))
          ~h:(banner_h - (2 * border_thickness))
      in
      (* Border *)
      let _ = Sdl.set_render_draw_color r 0 0 0 255 in
      ignore (Sdl.render_fill_rect r (Some outer));
      (* Fill *)
      let _ = Sdl.set_render_draw_color r 255 255 255 255 in
      ignore (Sdl.render_fill_rect r (Some inner));

      (* Center text and score inside the banner. *)
      let center_text_y offset str =
        match Ttf.size_text f str with
        | Ok (tw, th) ->
            let tx = banner_x + ((banner_w - tw) / 2) in
            let ty = banner_y + offset - (th / 2) in
            draw_text str tx ty
        | Error _ -> ()
      in
      center_text_y ((banner_h / 2) - 12) text;
      center_text_y ((banner_h / 2) + 18) ("Score: " ^ string_of_int num)
  | _ -> ()

let draw_game_over score = draw_banner "Game Over :(" score

let present () =
  match !renderer with
  | None -> ()
  | Some r -> Sdl.render_present r

(* Draw start screen images (title and press prompt) centered. This computes
   target sizes on the fly from the texture native size and preserves the aspect
   ratio (fits inside a max box). Centers both images towards the middle with
   title on top and prompt below. *)
let draw_start_images () =
  match !renderer with
  | None -> ()
  | Some r -> (
      (* Compute target sizes for both textures, preserving aspect ratio. *)
      let compute_size tex max_w max_h fallback_w fallback_h =
        match Sdl.query_texture tex with
        | Ok (_, _, (tw, th)) ->
            let fw = float_of_int tw in
            let fh = float_of_int th in
            let scale_w = float_of_int max_w /. fw in
            let scale_h = float_of_int max_h /. fh in
            let scale = min scale_w scale_h in
            let scale = if scale <= 0. then 1. else scale in
            (int_of_float (fw *. scale), int_of_float (fh *. scale))
        | Error _ -> (fallback_w, fallback_h)
      in

      match (!texture_start, !texture_press) with
      | Some t1, Some t2 ->
          (* Make both images very large *)
          let max_w1 = width * 120 / 100 in
          let max_h1 = height * 80 / 100 in
          let max_w2 = width * 105 / 100 in
          let max_h2 = height * 60 / 100 in
          let fw1, fh1 = compute_size t1 max_w1 max_h1 max_w1 max_h1 in
          let fw2, fh2 = compute_size t2 max_w2 max_h2 max_w2 max_h2 in
          (* Position title fixed, and move press prompt upward by reducing
             gap *)
          let gap = -120 in
          let x1 = (width - fw1) / 2 in
          let y1 = ((height - fh1) / 2) + 20 in
          let x2 = (width - fw2) / 2 in
          let y2 = y1 + fh1 + gap in
          ignore
            (Sdl.render_copy r t1
               ~dst:(Sdl.Rect.create ~x:x1 ~y:y1 ~w:fw1 ~h:fh1));
          ignore
            (Sdl.render_copy r t2
               ~dst:(Sdl.Rect.create ~x:x2 ~y:y2 ~w:fw2 ~h:fh2))
      | Some t1, None ->
          let max_w1 = width * 90 / 100 in
          let max_h1 = height * 50 / 100 in
          let w1, h1 = compute_size t1 max_w1 max_h1 max_w1 max_h1 in
          let x = (width - w1) / 2 in
          let y = (height - h1) / 2 in
          ignore (Sdl.render_copy r t1 ~dst:(Sdl.Rect.create ~x ~y ~w:w1 ~h:h1))
      | None, Some t2 ->
          let max_w2 = width * 85 / 100 in
          let max_h2 = height * 40 / 100 in
          let w2, h2 = compute_size t2 max_w2 max_h2 max_w2 max_h2 in
          let x = (width - w2) / 2 in
          let y = (height - h2) / 2 in
          ignore (Sdl.render_copy r t2 ~dst:(Sdl.Rect.create ~x ~y ~w:w2 ~h:h2))
      | None, None -> ())

let draw_game_over_images score =
  match !renderer with
  | None -> ()
  | Some r -> (
      (* Compute target sizes for both textures, preserving aspect ratio. *)
      let compute_size tex max_w max_h fallback_w fallback_h =
        match Sdl.query_texture tex with
        | Ok (_, _, (tw, th)) ->
            let fw = float_of_int tw in
            let fh = float_of_int th in
            let scale_w = float_of_int max_w /. fw in
            let scale_h = float_of_int max_h /. fh in
            let scale = min scale_w scale_h in
            let scale = if scale <= 0. then 1. else scale in
            (int_of_float (fw *. scale), int_of_float (fh *. scale))
        | Error _ -> (fallback_w, fallback_h)
      in

      match (!texture_game_over, !texture_press) with
      | Some t1, Some t2 ->
          (* Make both images large, similar to start screen *)
          let max_w1 = width * 120 / 100 in
          let max_h1 = height * 80 / 100 in
          let max_w2 = width * 105 / 100 in
          let max_h2 = height * 60 / 100 in
          let fw1, fh1 = compute_size t1 max_w1 max_h1 max_w1 max_h1 in
          let fw2, fh2 = compute_size t2 max_w2 max_h2 max_w2 max_h2 in
          (* Position game_over and pressspace with gap, move both upwards *)
          let gap = -120 in
          let x1 = (width - fw1) / 2 in
          let y1 = ((height - fh1) / 2) - 40 in
          let x2 = (width - fw2) / 2 in
          let y2 = y1 + fh1 + gap in
          ignore
            (Sdl.render_copy r t1
               ~dst:(Sdl.Rect.create ~x:x1 ~y:y1 ~w:fw1 ~h:fh1));
          ignore
            (Sdl.render_copy r t2
               ~dst:(Sdl.Rect.create ~x:x2 ~y:y2 ~w:fw2 ~h:fh2));
          (* Draw the score in the top right corner *)
          draw_score score
      | Some t1, None ->
          let max_w1 = width * 90 / 100 in
          let max_h1 = height * 50 / 100 in
          let w1, h1 = compute_size t1 max_w1 max_h1 max_w1 max_h1 in
          let x = (width - w1) / 2 in
          let y = (height - h1) / 2 in
          ignore (Sdl.render_copy r t1 ~dst:(Sdl.Rect.create ~x ~y ~w:w1 ~h:h1));
          draw_score score
      | None, Some t2 ->
          let max_w2 = width * 85 / 100 in
          let max_h2 = height * 40 / 100 in
          let w2, h2 = compute_size t2 max_w2 max_h2 max_w2 max_h2 in
          let x = (width - w2) / 2 in
          let y = (height - h2) / 2 in
          ignore (Sdl.render_copy r t2 ~dst:(Sdl.Rect.create ~x ~y ~w:w2 ~h:h2));
          draw_score score
      | None, None -> draw_score score)
