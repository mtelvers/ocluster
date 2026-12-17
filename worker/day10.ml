open Lwt.Infix

let log_src = Logs.Src.create "cluster_worker.day10_cache" ~doc:"day10 cache manager"

module Log = (val Logs.src_log log_src : Logs.LOG)

type t = {
  cache_dir : string;
  max_size : string option;             (* [day10 prune --max-size] target; [--percent 50] if unset *)
  mutable pruning : bool;               (* true while a prune pass is running (new builds wait) *)
  mutable rebasing : bool;              (* true while base images are being replaced (new builds wait) *)
  cond : unit Lwt_condition.t;          (* fires when a prune pass finishes / space is fine *)
}

(* A platform directory in the cache is named distribution-version-arch, as
   day10's [Config.os_key] writes it: the architecture after the last dash and
   the distribution before the first, the version between (debian-testing,
   opensuse-tumbleweed). *)
let split_os_key key =
  match String.index_opt key '-', String.rindex_opt key '-' with
  | Some first, Some last when first < last ->
    Some (String.sub key 0 first, String.sub key (first + 1) (last - first - 1), String.sub key (last + 1) (String.length key - last - 1))
  | _ -> None

(* The platforms that have a base, with when each base was built: the mtime of
   its build log, which day10 writes as it builds the base and renames into
   place with it. *)
let bases t =
  match Sys.readdir t.cache_dir with
  | exception Sys_error _ -> []
  | names ->
    Array.to_list names
    |> List.filter_map (fun key ->
        match Unix.stat (Filename.concat t.cache_dir (Filename.concat key (Filename.concat "base" "build.log"))) with
        | { Unix.st_mtime; _ } -> Option.map (fun parts -> (key, parts, st_mtime)) (split_os_key key)
        | exception Unix.Unix_error _ -> None)

(* Versions compared component by component, numerically where both are
   numbers, which is enough to pick the newest of a package's releases. *)
let compare_versions a b =
  let parts v = String.split_on_char '.' v in
  let rec go = function
    | [], [] -> 0
    | [], _ -> -1
    | _, [] -> 1
    | x :: xs, y :: ys ->
      let c = match int_of_string_opt x, int_of_string_opt y with
        | Some x, Some y -> compare x y
        | _ -> compare x y
      in
      if c <> 0 then c else go (xs, ys)
  in
  go (parts a, parts b)

let capture ?cwd argv =
  Lwt_process.pread ?cwd ~stderr:`Dev_null ("", Array.of_list argv) >|= String.trim

(* The host's OS as day10's --os names it: a cache holds the host's own
   platforms, whose directory names give distribution, version and
   architecture but not the OS. *)
let host_os () =
  if Sys.win32 then Lwt.return "win32"
  else
    capture [ "uname"; "-s" ] >|= function
    | "FreeBSD" -> "freebsd"
    | "Darwin" -> "macos"
    | "OpenBSD" -> "openbsd"
    | _ -> "linux"

(* The package a warm-up builds: one with a system dependency (gmp), so the
   base's depext handling is exercised, and the compiler's layers are warmed
   for the jobs that follow. *)
let warm_package = "zarith"
let warm_ocaml = "ocaml.5.5.2"

(* Build [platform]'s base again, by running a health-check of [warm_package]
   on it, against the newest commit the worker's opam-repository mirror has
   fetched: the base build fetches every depext the repository names
   (--prefetch-base), while the worker is idle rather than in the first real
   job's time.  A real job for the same platform meanwhile waits on day10's own
   lock for the base, as it would for any base build. *)
let warm t ~mirror (key, (distribution, version, arch), _) =
  host_os () >>= fun os ->
  capture ~cwd:mirror [ "git"; "rev-parse"; "refs/remotes/origin/master" ] >>= fun commit ->
  capture ~cwd:mirror [ "git"; "ls-tree"; "--name-only"; commit ^ ":packages/" ^ warm_package ] >>= fun listing ->
  let prefix = warm_package ^ "." in
  let versions =
    String.split_on_char '\n' listing
    |> List.filter_map (fun l ->
        if String.length l > String.length prefix && String.sub l 0 (String.length prefix) = prefix
        then Some (String.sub l (String.length prefix) (String.length l - String.length prefix)) else None)
  in
  match List.sort (fun a b -> compare_versions b a) versions, commit with
  | [], _ | _, "" ->
    Log.warn (fun f -> f "Not warming %s: no %s in the opam-repository mirror %s" key warm_package mirror);
    Lwt.return_unit
  | newest :: _, _ ->
    let argv =
      [ "day10"; "health-check"; "--cache-dir"; t.cache_dir; "--opam-repository"; mirror ^ ":" ^ commit;
        "--ocaml-version"; warm_ocaml; "--os"; os; "--arch"; arch;
        "--os-distribution"; distribution; "--os-version"; version; "--prefetch-base"; prefix ^ newest ]
    in
    Log.info (fun f -> f "Warming the %s base: %s" key (String.concat " " argv));
    let t0 = Unix.gettimeofday () in
    Lwt_process.exec ~stdout:`Dev_null ~stderr:`Dev_null ("", Array.of_list argv) >|= fun status ->
    let took = Unix.gettimeofday () -. t0 in
    match status with
    | Unix.WEXITED 0 when Sys.file_exists (Filename.concat t.cache_dir (Filename.concat key "base")) ->
      Log.info (fun f -> f "Warmed the %s base in %.0fs" key took)
    | Unix.WEXITED n -> Log.warn (fun f -> f "Warming the %s base exited with code %d after %.0fs" key n took)
    | Unix.WSIGNALED _ | Unix.WSTOPPED _ -> Log.warn (fun f -> f "Warming the %s base was killed by a signal" key)

(* One step of keeping the bases current: the single oldest base built more
   than [days] days ago, replaced.  One at a time, so that a worker's bases,
   however many were built together, come due and are rebuilt apart, and
   chosen by each base's own age, so that restarting the worker postpones
   nothing.  The base and the layers that installed system packages on it are
   deleted as [day10 prune --base] deletes them, with nothing building, and the
   base is then built again at once by [warm], in the background.  Returns
   whether a base was replaced, for the caller to know that a warm-up is now
   running. *)
let refresh_oldest t ~mirror ~days =
  let cutoff = Unix.gettimeofday () -. (float_of_int days *. 86400.0) in
  match List.filter (fun (_, _, built) -> built < cutoff) (bases t)
        |> List.sort (fun (_, _, a) (_, _, b) -> compare a b) with
  | [] ->
    Log.info (fun f -> f "No day10 base built more than %d day(s) ago" days);
    Lwt.return None
  | ((key, (distribution, version, arch), _) as oldest) :: rest ->
    let argv = [| "day10"; "prune"; "--cache-dir"; t.cache_dir; "--base"; "--temp"; "--days"; string_of_int days;
                  "--os-distribution"; distribution; "--os-version"; version; "--arch"; arch |] in
    Log.info (fun f -> f "Replacing the %s base (%d more due): %s" key (List.length rest) (String.concat " " (Array.to_list argv)));
    t.rebasing <- true;
    Lwt.finalize
      (fun () ->
         Lwt_process.exec ("", argv) >|= function
         | Unix.WEXITED 0 -> ()
         | Unix.WEXITED n -> Log.warn (fun f -> f "day10 prune --base exited with code %d" n)
         | Unix.WSIGNALED _ | Unix.WSTOPPED _ -> Log.warn (fun f -> f "day10 prune --base was killed by a signal"))
      (fun () ->
         t.rebasing <- false;
         Lwt_condition.broadcast t.cond ();
         Lwt.return_unit)
    >|= fun () -> Some (match mirror with Some mirror -> warm t ~mirror oldest | None -> Lwt.return_unit)

let prune t =
  let policy = match t.max_size with
    | Some size -> [ "--max-size"; size ]
    | None -> [ "--percent"; "90" ]
  in
  let argv = Array.of_list ("day10" :: "prune" :: "--cache-dir" :: t.cache_dir :: policy) in
  Log.info (fun f -> f "Pruning day10 cache: %s" (String.concat " " (Array.to_list argv)));
  Lwt_process.exec ("", argv) >|= function
  | Unix.WEXITED 0 -> ()
  | Unix.WEXITED n -> Log.warn (fun f -> f "day10 prune exited with code %d" n)
  | Unix.WSIGNALED _ | Unix.WSTOPPED _ -> Log.warn (fun f -> f "day10 prune was killed by a signal")

let create ?prune_threshold ?max_size cache_dir =
  let t = { cache_dir; max_size; pruning = false; rebasing = false; cond = Lwt_condition.create () } in
  begin match prune_threshold with
    | None ->
      Log.info (fun f -> f "day10 cache %S: no prune threshold set; automatic pruning disabled" cache_dir)
    | Some threshold ->
      Log.info (fun f ->
          f "day10 cache %S: pruning when partition free space < %.0f%% (%s)"
            cache_dir threshold
            (match max_size with Some s -> "to " ^ s | None -> "keep newest 90%"));
      Lwt.async (fun () ->
          let rec loop () =
            let free = Df.free_space_percent cache_dir in
            Log.info (fun f -> f "day10 cache partition: %.0f%% free" free);
            Prometheus.Gauge.set Metrics.day10_space_free free;
            if free > threshold then (
              t.pruning <- false;
              Lwt_condition.broadcast t.cond ();   (* release any waiting builds *)
              Lwt_unix.sleep 30.0 >>= loop
            ) else (
              t.pruning <- true;
              prune t >>= fun () ->
              Lwt_unix.sleep 30.0 >>= loop
            )
          in
          loop ())
  end;
  t

(* Checked again after every wake-up: the space loop broadcasts whenever it finds
   space fine, which says nothing about a base replacement still in progress. *)
let run t ~state_dir ~switch ~log ~src custom =
  let rec wait () =
    if t.pruning || t.rebasing then Lwt_condition.wait t.cond >>= wait
    else Lwt.return_unit
  in
  wait () >>= fun () ->
  Day10_dispatch.run ~cache_dir:t.cache_dir ~state_dir ~switch ~log ~src custom
