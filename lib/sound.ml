(* Convenience Sound module that shells out to native players (afplay/aplay).
   If no player is found we silently no-op so gameplay continues unhindered. *)

open Unix

let player : string option ref = ref None

let detect_player () =
  let candidates = [ "/usr/bin/afplay"; "/usr/local/bin/afplay"; "/usr/bin/aplay" ] in
  let rec find = function
    | [] -> None
    | p :: ps -> if Sys.file_exists p then Some p else find ps
  in
  find candidates

let init () =
  match detect_player () with
  | Some p -> player := Some p
  | None ->
      prerr_endline
        "sound: no system audio player found (afplay/aplay); audio disabled";
      player := None

type handle = string

let load path =
  if not (Sys.file_exists path) then
    prerr_endline ("sound: warning: missing audio asset: " ^ path);
  path

let spawn_process ?(extra = []) (path : string) =
  match !player with
  | None -> None
  | Some p ->
      if not (Sys.file_exists path) then (
        prerr_endline ("sound: file not found: " ^ path);
        None)
      else
        let dev_null = openfile "/dev/null" [ O_RDONLY ] 0 in
        let out_null = openfile "/dev/null" [ O_WRONLY ] 0 in
        let argv = Array.of_list (p :: extra @ [ path ]) in
        let result =
          try Ok (create_process p argv dev_null out_null out_null)
          with e -> Error e
        in
        Unix.close dev_null;
        Unix.close out_null;
        match result with
        | Ok pid -> Some pid
        | Error e ->
            prerr_endline
              ("sound: failed to spawn player: " ^ Printexc.to_string e);
            None

let play (h : handle) = ignore (spawn_process h)

let play_blocking (h : handle) =
  match spawn_process h with
  | None -> ()
  | Some pid -> ignore (waitpid [] pid)

(* Background loop --------------------------------------------------------- *)

let loop_pid : int option ref = ref None

let play_loop (h : handle) =
  match !loop_pid with
  | Some _ -> ()
  | None -> (
      match !player with
      | None -> ()
      | Some _ -> (
          match fork () with
          | 0 ->
              (* child: loop forever, bail if asset missing *)
              let rec loop () =
                if Sys.file_exists h then (
                  play_blocking h;
                  loop ())
                else
                  exit 0
              in
              ( try loop () with _ -> () );
              exit 0
          | pid -> loop_pid := Some pid))

let stop_loop () =
  match !loop_pid with
  | None -> ()
  | Some pid ->
      loop_pid := None;
      (try Unix.kill pid Sys.sigterm with _ -> ());
      (try ignore (waitpid [] pid) with _ -> ())

let close () = stop_loop ()
