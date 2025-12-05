(* Render module - simple rectangle renderer using Tsdl. This implementation
   currently draws a filled rectangle as the caml. Sprite loading (camel.png)
   will be added later; for now rectangle and the pure helper
   `compute_draw_coords` are available and tested. *)

open Project3110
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
let texture_quit_button : Sdl.texture option ref = ref None
let texture_pause_button : Sdl.texture option ref = ref None
let texture_paused_title : Sdl.texture option ref = ref None
let pause_button_rect : (int * int * int * int) option ref = ref None
let texture_home_button : Sdl.texture option ref = ref None
let home_button_rect : (int * int * int * int) option ref = ref None
let quit_button_rect : (int * int * int * int) option ref = ref None
let texture_cactus1 : Sdl.texture option ref = ref None
let texture_cactus2 : Sdl.texture option ref = ref None
let texture_cactus3 : Sdl.texture option ref = ref None
let texture_vulture : Sdl.texture option ref = ref None
let texture_flying_camel : Sdl.texture option ref = ref None
let texture_powerup : Sdl.texture option ref = ref None
let obstacle_variants : (int, int) Hashtbl.t = Hashtbl.create 10
let bg_texture : Sdl.texture option ref = ref None
let bg_texture2 : Sdl.texture option ref = ref None
let bg_tex_w : int ref = ref 0
let bg_tex_h : int ref = ref 0
let bg_offset : float ref = ref 0.0
let bg_speed : float ref = ref 80.0 (* pixels per second *)
let bg_last_time : float ref = ref 0.0
let font : Ttf.font option ref = ref None
let font_small_italic : Ttf.font option ref = ref None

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

(* Logical sprite size (width x height) used for both sprite and rectangle. *)
let sprite_w = 64
let sprite_h = 64
let obs_w = 64
let obs_h = 64

(** [set_bg_speed] allows the game to change the background speed. *)
let set_bg_speed v = bg_speed := v

let compute_button_dims texture_ref target_h =
  match !texture_ref with
  | Some tex -> (
      match Sdl.query_texture tex with
      | Ok (_, _, (tw, th)) ->
          let scale =
            if th <= 0 then 1.0 else float_of_int target_h /. float_of_int th
          in
          let target_w =
            if tw <= 0 || th <= 0 then target_h
            else max 1 (int_of_float (float_of_int tw *. scale))
          in
          Some (tex, target_w, target_h)
      | Error _ -> None)
  | None -> None

let compute_pause_button_dims target_h =
  compute_button_dims texture_pause_button target_h

let compute_home_button_dims target_h =
  compute_button_dims texture_home_button target_h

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

(* Pick the sprite using the variant and whether it’s ducking. *)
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
              bg_last_time := Unix.gettimeofday ();

              ignore (Tsdl_image.Image.init Tsdl_image.Image.Init.png);
              load_all_camels r;

              (* Base camel *)
              begin
                match
                  Tsdl_image.Image.load_texture r "assets/images/camel.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load texture: " ^ e);
                    texture := None
                | Ok tex -> texture := Some tex
              end;

              (* Ducking camel *)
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

              (* Obstacles *)
              begin
                match
                  Tsdl_image.Image.load_texture r "assets/images/cactus_1.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load cactus_1: " ^ e);
                    texture_cactus1 := None
                | Ok tex -> texture_cactus1 := Some tex
              end;
              begin
                match
                  Tsdl_image.Image.load_texture r "assets/images/cactus_2.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load cactus_2: " ^ e);
                    texture_cactus2 := None
                | Ok tex -> texture_cactus2 := Some tex
              end;
              begin
                match
                  Tsdl_image.Image.load_texture r "assets/images/cactus_3.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load cactus_3: " ^ e);
                    texture_cactus3 := None
                | Ok tex -> texture_cactus3 := Some tex
              end;
              begin
                match
                  Tsdl_image.Image.load_texture r "assets/images/vulture.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load vulture: " ^ e);
                    texture_vulture := None
                | Ok tex -> texture_vulture := Some tex
              end;
              begin
                match
                  Tsdl_image.Image.load_texture r
                    "assets/images/flying_camel.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load flying_camel: " ^ e);
                    texture_flying_camel := None
                | Ok tex -> texture_flying_camel := Some tex
              end;
              begin
                match
                  Tsdl_image.Image.load_texture r
                    "assets/images/powerup_star.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load powerup_star: " ^ e);
                    texture_powerup := None
                | Ok tex -> texture_powerup := Some tex
              end;
              (* Backgrounds *)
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
                    prerr_endline "info: loaded background1.png (2)"
              end;

              bg_tex_w := width;
              bg_tex_h := height;

              (* Start / press / game over *)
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
                    "assets/images/quit_button.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load quit_button: " ^ e);
                    texture_quit_button := None
                | Ok tex -> texture_quit_button := Some tex
              end;
              begin
                match
                  Tsdl_image.Image.load_texture r
                    "assets/images/pause_button.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load pause_button: " ^ e);
                    texture_pause_button := None
                | Ok tex -> texture_pause_button := Some tex
              end;
              begin
                match
                  Tsdl_image.Image.load_texture r
                    "assets/images/home_button.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load home_button: " ^ e);
                    texture_home_button := None
                | Ok tex -> texture_home_button := Some tex
              end;
              begin
                match
                  Tsdl_image.Image.load_texture r
                    "assets/images/paused_title.png"
                with
                | Error (`Msg e) ->
                    prerr_endline ("warning: failed to load paused_title: " ^ e);
                    texture_paused_title := None
                | Ok tex -> texture_paused_title := Some tex
              end;

              (* Font *)
              begin
                match Ttf.init () with
                | Error (`Msg e) ->
                    prerr_endline ("TTF init error: " ^ e);
                    font := None;
                    font_small_italic := None
                | Ok () ->
                    (match Ttf.open_font "assets/fonts/Roboto.ttf" 24 with
                    | Ok f -> font := Some f
                    | Error (`Msg e) ->
                        prerr_endline ("Failed to load font: " ^ e);
                        font := None);
                    (match Ttf.open_font "assets/fonts/Roboto.ttf" 14 with
                    | Ok f ->
                        Ttf.set_font_style f Ttf.Style.italic;
                        font_small_italic := Some f
                    | Error (`Msg e) ->
                        prerr_endline ("Failed to load small italic font: " ^ e);
                        font_small_italic := None);
                    ()
              end
        end
    end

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

      (* Scroll background *)
      begin
        match !bg_texture with
        | None -> ()
        | Some btex ->
            let now = Unix.gettimeofday () in
            let dt = now -. !bg_last_time in
            bg_last_time := now;

            let o = !bg_offset +. (!bg_speed *. dt) in
            let w = !bg_tex_w in
            if w > 0 then begin
              let o =
                if o >= float_of_int w then mod_float o (float_of_int w) else o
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
   ground) compute destination rectangle (x, y, w, h). *)
let compute_draw_coords (caml : Model.caml) : int * int * int * int =
  let ground_y = height - 40 + !bg_ground_offset in
  let draw_x = int_of_float caml.x in
  let draw_y = ground_y - int_of_float caml.y - sprite_h in
  (draw_x, draw_y, sprite_w, sprite_h)

(* compute_draw_coords_obs: same but for obstacles. *)
let compute_draw_coords_obs (obs : Model.obstacle) : int * int * int * int =
  let ground_y = height - 40 + !bg_ground_offset in
  let draw_x = int_of_float obs.x in
  let draw_y = ground_y - int_of_float obs.y - sprite_h in
  (draw_x, draw_y, sprite_w, sprite_h)

let draw_caml (caml : Model.caml) =
  match !renderer with
  | None -> ()
  | Some r -> (
      let x, y, w, h = compute_draw_coords caml in
      let rect = Sdl.Rect.create ~x ~y ~w ~h in
      match !texture with
      | Some t -> ignore (Sdl.render_copy r t ~dst:rect)
      | None ->
          Sdl.set_render_draw_color r 0 0 0 255 |> ignore;
          Sdl.render_fill_rect r (Some rect) |> ignore)

let draw_caml_with_input ~input:_ (caml : Model.caml) =
  match !renderer with
  | None -> ()
  | Some r -> (
      let x, y, w, h = compute_draw_coords caml in
      let rect = Sdl.Rect.create ~x ~y ~w ~h in
      let tex =
        (* Model carries duck state; input is unused here. *)
        if caml.duck then get_camel_texture caml.sprite_index true
        else get_camel_texture caml.sprite_index false
      in
      match tex with
      | Some t -> ignore (Sdl.render_copy r t ~dst:rect)
      | None ->
          Sdl.set_render_draw_color r 0 0 0 255 |> ignore;
          Sdl.render_fill_rect r (Some rect) |> ignore)

(* Draw a preview of a sprite during selection screen *)
let draw_sprite_preview ~index:_ ~sprite =
  match !renderer with
  | None -> ()
  | Some r -> (
      let tex =
        match sprite with
        | Model.Og -> !tex_default
        | Model.Hacker -> !tex_hacker
        | Model.Neon -> !tex_neon
        | Model.Santa -> !tex_santa
        | Model.Skater -> !tex_skater
        | Model.Super -> !tex_super
      in
      let w = 128 in
      let h = 128 in
      let x = ((width - w) / 2) - 320 in
      let y = (height - h) / 2 in
      let rect = Sdl.Rect.create ~x ~y ~w ~h in
      match tex with
      | Some t -> ignore (Sdl.render_copy r t ~dst:rect)
      | None ->
          Sdl.set_render_draw_color r 0 0 0 255 |> ignore;
          Sdl.render_fill_rect r (Some rect) |> ignore)

let draw_obstacle (obs : Model.obstacle) =
  match !renderer with
  | None -> ()
  | Some r -> (
      let x, y0, w, h = compute_draw_coords_obs obs in
      let y = if obs.variant = 3 then y0 - 32 else y0 in
      let rect = Sdl.Rect.create ~x ~y ~w ~h in
      let chosen_texture =
        match obs.variant with
        | 0 -> !texture_cactus1
        | 1 -> !texture_cactus2
        | 2 -> !texture_cactus3
        | 3 -> !texture_vulture
        | _ -> !texture_cactus3
      in
      match chosen_texture with
      | Some t -> ignore (Sdl.render_copy r t ~dst:rect)
      | None ->
          Sdl.set_render_draw_color r 0 0 0 255 |> ignore;
          Sdl.render_fill_rect r (Some rect) |> ignore)

let draw_powerup (p : Model.powerup) =
  match !renderer with
  | None -> ()
  | Some r -> (
      match !texture_powerup with
      | Some tex ->
          let ground_y = height - 40 + !bg_ground_offset in
          let x = int_of_float p.x in
          let y = ground_y - int_of_float p.y - sprite_h in
          let target_h = max 32 (sprite_h * 3 / 4) in
          let target_w = max 32 (sprite_w * 3 / 4) in
          let rect = Sdl.Rect.create ~x ~y ~w:target_w ~h:target_h in
          ignore (Sdl.render_copy r tex ~dst:rect)
      | None -> ())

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

let draw_text_small_italic text x y =
  match (!renderer, !font_small_italic) with
  | Some r, Some f -> begin
      match
        Ttf.render_text_solid f text (Sdl.Color.create ~r:0 ~g:0 ~b:0 ~a:220)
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

let measure_text text =
  match !font with
  | None -> None
  | Some f -> (
      match Ttf.size_text f text with
      | Ok (w, h) -> Some (w, h)
      | Error _ -> None)

let draw_flying_camel_slide ~progress =
  match (!renderer, !texture_flying_camel) with
  | Some r, Some tex -> (
      match Sdl.query_texture tex with
      | Ok (_, _, (tw, th)) ->
          let target_h = 110 in
          let scale =
            if th <= 0 then 1.0 else float_of_int target_h /. float_of_int th
          in
          let target_w =
            if tw <= 0 || th <= 0 then target_h
            else max 1 (int_of_float (float_of_int tw *. scale))
          in
          let clamped = min 1.0 (max 0.0 progress) in
          let x_start = width in
          let x_end = -target_w in
          let x =
            x_start + int_of_float (float_of_int (x_end - x_start) *. clamped)
          in
          let y = height / 10 in
          let dst = Sdl.Rect.create ~x ~y ~w:target_w ~h:target_h in
          ignore (Sdl.render_copy r tex ~dst)
      | Error _ -> ())
  | _ -> ()

(* Draw the score + high score in the top-left corner. *)
let draw_score (score : int) (high_score : int) =
  draw_text ("Score: " ^ string_of_int score) 20 20;
  draw_text (Printf.sprintf "Highest Score Ever: %d" high_score) 700 20

let draw_pause_button () =
  home_button_rect := None;
  match (!renderer, compute_pause_button_dims 55) with
  | Some r, Some (tex, target_w, target_h) ->
      let margin = 5 in
      let x = margin in
      let y = height - target_h - margin in
      let dst = Sdl.Rect.create ~x ~y ~w:target_w ~h:target_h in
      pause_button_rect := Some (x, y, target_w, target_h);
      ignore (Sdl.render_copy r tex ~dst)
  | _ -> ()

let is_point_in_pause_button ~x ~y =
  match !pause_button_rect with
  | Some (px, py, pw, ph) -> x >= px && x <= px + pw && y >= py && y <= py + ph
  | None -> false

let is_point_in_home_button ~x ~y =
  match !home_button_rect with
  | Some (hx, hy, hw, hh) -> x >= hx && x <= hx + hw && y >= hy && y <= hy + hh
  | None -> false

let is_point_in_quit_button ~x ~y =
  match !quit_button_rect with
  | Some (qx, qy, qw, qh) -> x >= qx && x <= qx + qw && y >= qy && y <= qy + qh
  | None -> false

let draw_paused_overlay () =
  match !renderer with
  | None -> ()
  | Some r ->
      (* Dim the scene slightly for contrast. *)
      Sdl.set_render_draw_blend_mode r Sdl.Blend.mode_blend |> ignore;
      Sdl.set_render_draw_color r 0 0 0 120 |> ignore;
      let screen_rect = Sdl.Rect.create ~x:0 ~y:0 ~w:width ~h:height in
      Sdl.render_fill_rect r (Some screen_rect) |> ignore;
      Sdl.set_render_draw_blend_mode r Sdl.Blend.mode_none |> ignore;

      let button_top =
        match !texture_paused_title with
        | Some tex -> (
            match Sdl.query_texture tex with
            | Ok (_, _, (tw, th)) ->
                let max_w = width * 90 / 100 in
                let max_h = height * 5 / 6 in
                let scale_w =
                  if tw = 0 then 1. else float_of_int max_w /. float_of_int tw
                in
                let scale_h =
                  if th = 0 then 1. else float_of_int max_h /. float_of_int th
                in
                let scale = min scale_w scale_h |> max 0.1 in
                let w = max 1 (int_of_float (float_of_int tw *. scale)) in
                let h = max 1 (int_of_float (float_of_int th *. scale)) in
                let x = (width - w) / 2 in
                let y = ((height - h) / 2) - 10 in
                let rect = Sdl.Rect.create ~x ~y ~w ~h in
                ignore (Sdl.render_copy r tex ~dst:rect);
                y + h + 5
            | Error _ -> height / 2)
        | None -> height / 2
      in

      let overlay_button_height = 80 in
      let button_lift = 90 in
      let button_y = max 0 (button_top - button_lift) in
      let pause_dims = compute_pause_button_dims overlay_button_height in
      let home_dims = compute_home_button_dims overlay_button_height in
      let gap =
        match (pause_dims, home_dims) with
        | Some _, Some _ -> 20
        | _ -> 0
      in
      let total_w =
        (match pause_dims with
        | Some (_, w, _) -> w
        | None -> 0)
        + (match home_dims with
          | Some (_, w, _) -> w
          | None -> 0)
        + gap
      in
      let start_x = (width - total_w) / 2 in
      let next_x = ref start_x in
      begin
        match pause_dims with
        | Some (tex, target_w, target_h) -> (
            let x = !next_x in
            let rect = Sdl.Rect.create ~x ~y:button_y ~w:target_w ~h:target_h in
            pause_button_rect := Some (x, button_y, target_w, target_h);
            ignore (Sdl.render_copy r tex ~dst:rect);
            next_x :=
              !next_x + target_w
              +
              match home_dims with
              | Some _ -> gap
              | None -> 0)
        | None -> pause_button_rect := None
      end;
      begin
        match home_dims with
        | Some (tex, target_w, target_h) ->
            let x = !next_x in
            let rect = Sdl.Rect.create ~x ~y:button_y ~w:target_w ~h:target_h in
            home_button_rect := Some (x, button_y, target_w, target_h);
            ignore (Sdl.render_copy r tex ~dst:rect);
            next_x := !next_x + target_w
        | None -> home_button_rect := None
      end

(* Draw a centered banner with text and score. *)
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
      Sdl.set_render_draw_color r 0 0 0 255 |> ignore;
      Sdl.render_fill_rect r (Some outer) |> ignore;
      Sdl.set_render_draw_color r 255 255 255 255 |> ignore;
      Sdl.render_fill_rect r (Some inner) |> ignore;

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

(* Draw start screen images (title and press prompt). *)
let draw_start_images () =
  match !renderer with
  | None -> ()
  | Some r -> (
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
          let max_w1 = width * 120 / 100 in
          let max_h1 = height * 80 / 100 in
          let max_w2 = width * 105 / 100 in
          let max_h2 = height * 60 / 100 in
          let fw1, fh1 = compute_size t1 max_w1 max_h1 max_w1 max_h1 in
          let fw2, fh2 = compute_size t2 max_w2 max_h2 max_w2 max_h2 in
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

(* Game-over screen. Only shows the *final score* here. High score is shown
   during gameplay via [draw_score]. *)
let draw_game_over_images score =
  match !renderer with
  | None -> ()
  | Some r ->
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
      (match (!texture_game_over, !texture_press) with
      | Some t1, Some t2 ->
          let max_w1 = width * 120 / 100 in
          let max_h1 = height * 80 / 100 in
          let max_w2 = width * 105 / 100 in
          let max_h2 = height * 60 / 100 in
          let fw1, fh1 = compute_size t1 max_w1 max_h1 max_w1 max_h1 in
          let fw2, fh2 = compute_size t2 max_w2 max_h2 max_w2 max_h2 in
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
      | None, None -> ());

      (* Quit button in the top-left corner on the game-over screen. *)
      (match !texture_quit_button with
      | Some t_quit ->
          let max_w = width / 8 in
          let max_h = height / 4 in
          let w, h = compute_size t_quit max_w max_h max_w max_h in
          let margin = 8 in
          let dst = Sdl.Rect.create ~x:margin ~y:margin ~w ~h in
          quit_button_rect := Some (margin, margin, w, h);
          ignore (Sdl.render_copy r t_quit ~dst)
      | None -> quit_button_rect := None);

      (* Show final score in the corner *)
      let score_text = Printf.sprintf "Score: %d" score in
      draw_text score_text (width - 200) 20
