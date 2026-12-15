(** Ephemeral Git worktree isolation for parallel write subagents. *)

type t = {
  repo_root : string;
  path      : string;
}

let counter = ref 0

let sanitize_label s =
  let buf = Buffer.create (String.length s) in
  String.iter (function
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' as c -> Buffer.add_char buf c
    | _ -> Buffer.add_char buf '-') s;
  let out = Buffer.contents buf in
  if out = "" then "worker" else String.sub out 0 (min 32 (String.length out))

let run_git args =
  let (r_fd, w_fd) = Unix.pipe ~cloexec:true () in
  let devnull = Unix.openfile "/dev/null" [Unix.O_RDONLY] 0 in
  let argv = Array.of_list ("git" :: args) in
  let pid =
    Fun.protect
      ~finally:(fun () ->
        List.iter (fun fd -> try Unix.close fd with _ -> ()) [w_fd; devnull])
      (fun () -> Unix.create_process "git" argv devnull w_fd w_fd)
  in
  let buf = Buffer.create 512 in
  let chunk = Bytes.create 1024 in
  Fun.protect
    ~finally:(fun () -> try Unix.close r_fd with _ -> ())
    (fun () ->
       let rec drain () =
         match Unix.read r_fd chunk 0 (Bytes.length chunk) with
         | 0 -> ()
         | n -> Buffer.add_subbytes buf chunk 0 n; drain ()
         | exception Unix.Unix_error (Unix.EINTR, _, _) -> drain ()
       in
       drain ());
  let (_, status) = Unix.waitpid [] pid in
  let out = String.trim (Buffer.contents buf) in
  match status with
  | Unix.WEXITED 0 -> Ok out
  | Unix.WEXITED c -> Error (Printf.sprintf "git exited %d: %s" c out)
  | _ -> Error ("git terminated abnormally: " ^ out)

let create ~repo_root ~label () =
  incr counter;
  let safe = sanitize_label label in
  let dir =
    Filename.concat (Filename.get_temp_dir_name ())
      (Printf.sprintf "caravan-wt-%s-%d-%d" safe (Unix.getpid ()) !counter)
  in
  match run_git ["-C"; repo_root; "worktree"; "add"; "--detach"; dir; "HEAD"] with
  | Ok _ -> Ok { repo_root; path = dir }
  | Error _ as e -> e

let summary wt =
  let st =
    match run_git ["-C"; wt.path; "status"; "--short"] with
    | Ok s when s <> "" -> s
    | _ -> "(clean)"
  in
  let diff =
    match run_git ["-C"; wt.path; "diff"; "--stat"] with
    | Ok s when s <> "" -> "\n" ^ s
    | _ -> ""
  in
  st ^ diff

let remove wt =
  match run_git ["-C"; wt.repo_root; "worktree"; "remove"; "--force"; wt.path] with
  | Ok _ ->
    ignore (run_git ["-C"; wt.repo_root; "worktree"; "prune"]);
    Ok ()
  | Error _ as e -> e

let with_worktree ?(keep = false) ~repo_root ~label f =
  match create ~repo_root ~label () with
  | Error _ as e -> e
  | Ok wt ->
    Fun.protect
      ~finally:(fun () -> if not keep then ignore (remove wt))
      (fun () -> Ok (f wt))
