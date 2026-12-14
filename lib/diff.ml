(** Pure-OCaml line diffing and unified diff formatting. *)

type op =
  | Equal  of string
  | Delete of string
  | Insert of string

type stats = {
  added   : int;
  removed : int;
}

type hunk = {
  old_start : int;
  old_count : int;
  new_start : int;
  new_count : int;
  ops       : op list;
}

let split_lines s =
  let len = String.length s in
  if len = 0 then [||]
  else
    let s =
      if s.[len - 1] = '\n' then String.sub s 0 (len - 1) else s
    in
    Array.of_list (String.split_on_char '\n' s)

(* Upper bound on DP cells (m * n) to guarantee bounded memory even on
   enormous completely-rewritten files. *)
let max_dp_cells = 2_500_000

let lcs_ops a a_off m b b_off n =
  if m = 0 then
    List.init n (fun j -> Insert b.(b_off + j))
  else if n = 0 then
    List.init m (fun i -> Delete a.(a_off + i))
  else if m * n > max_dp_cells then
    List.init m (fun i -> Delete a.(a_off + i))
    @ List.init n (fun j -> Insert b.(b_off + j))
  else begin
    let cols = n + 1 in
    let dp = Array.make ((m + 1) * cols) 0 in
    for i = m - 1 downto 0 do
      let ai = a.(a_off + i) in
      let row = i * cols in
      let next_row = (i + 1) * cols in
      for j = n - 1 downto 0 do
        if ai = b.(b_off + j) then
          dp.(row + j) <- dp.(next_row + j + 1) + 1
        else
          let down = dp.(next_row + j) in
          let right = dp.(row + j + 1) in
          dp.(row + j) <- if down >= right then down else right
      done
    done;
    let rec backtrack i j acc =
      if i = m && j = n then List.rev acc
      else if i = m then backtrack i (j + 1) (Insert b.(b_off + j) :: acc)
      else if j = n then backtrack (i + 1) j (Delete a.(a_off + i) :: acc)
      else if a.(a_off + i) = b.(b_off + j) then
        backtrack (i + 1) (j + 1) (Equal a.(a_off + i) :: acc)
      else if dp.(((i + 1) * cols) + j) >= dp.((i * cols) + j + 1) then
        backtrack (i + 1) j (Delete a.(a_off + i) :: acc)
      else
        backtrack i (j + 1) (Insert b.(b_off + j) :: acc)
    in
    backtrack 0 0 []
  end

let diff_lines a b =
  let len_a = Array.length a in
  let len_b = Array.length b in
  (* Fast path: strip common prefix and suffix in O(N). *)
  let prefix = ref 0 in
  while !prefix < len_a && !prefix < len_b && a.(!prefix) = b.(!prefix) do
    incr prefix
  done;
  let suffix = ref 0 in
  while !suffix < len_a - !prefix
     && !suffix < len_b - !prefix
     && a.(len_a - 1 - !suffix) = b.(len_b - 1 - !suffix) do
    incr suffix
  done;
  let pre_ops = List.init !prefix (fun i -> Equal a.(i)) in
  let mid_m = len_a - !prefix - !suffix in
  let mid_n = len_b - !prefix - !suffix in
  let mid_ops = lcs_ops a !prefix mid_m b !prefix mid_n in
  let suf_ops =
    List.init !suffix (fun k -> Equal a.(len_a - !suffix + k))
  in
  pre_ops @ mid_ops @ suf_ops

let is_change = function
  | Equal _ -> false
  | Delete _ | Insert _ -> true

(* Annotate each op with its 1-based (old_line, new_line) position. *)
let index_ops ops =
  let rec go old_l new_l acc = function
    | [] -> Array.of_list (List.rev acc)
    | Equal _ as op :: rest ->
      go (old_l + 1) (new_l + 1) ((old_l, new_l, op) :: acc) rest
    | Delete _ as op :: rest ->
      go (old_l + 1) new_l ((old_l, new_l, op) :: acc) rest
    | Insert _ as op :: rest ->
      go old_l (new_l + 1) ((old_l, new_l, op) :: acc) rest
  in
  go 1 1 [] ops

let hunks ?(context = 3) before after =
  let context = max 0 context in
  let a = split_lines before in
  let b = split_lines after in
  let indexed = index_ops (diff_lines a b) in
  let total = Array.length indexed in
  (* Find index ranges [lo, hi] around every changed op, then merge overlaps. *)
  let raw_ranges =
    let rec scan i acc =
      if i >= total then List.rev acc
      else
        let (_, _, op) = indexed.(i) in
        if is_change op then
          let lo = max 0 (i - context) in
          let hi = min (total - 1) (i + context) in
          scan (i + 1) ((lo, hi) :: acc)
        else
          scan (i + 1) acc
    in
    scan 0 []
  in
  let merged =
    List.fold_left
      (fun acc (lo, hi) ->
         match acc with
         | (prev_lo, prev_hi) :: rest when lo <= prev_hi + 1 ->
           (prev_lo, max prev_hi hi) :: rest
         | _ -> (lo, hi) :: acc)
      [] raw_ranges
    |> List.rev
  in
  List.map
    (fun (lo, hi) ->
       let (o0, n0, _) = indexed.(lo) in
       let ops = ref [] in
       let old_count = ref 0 in
       let new_count = ref 0 in
       for k = lo to hi do
         let (_, _, op) = indexed.(k) in
         ops := op :: !ops;
         (match op with
          | Equal _  -> incr old_count; incr new_count
          | Delete _ -> incr old_count
          | Insert _ -> incr new_count)
       done;
       let old_start = if !old_count = 0 then o0 - 1 else o0 in
       let new_start = if !new_count = 0 then n0 - 1 else n0 in
       { old_start; old_count = !old_count;
         new_start; new_count = !new_count;
         ops = List.rev !ops })
    merged

let stats_of_hunks hs =
  List.fold_left
    (fun acc h ->
       List.fold_left
         (fun s -> function
            | Equal _  -> s
            | Insert _ -> { s with added = s.added + 1 }
            | Delete _ -> { s with removed = s.removed + 1 })
         acc h.ops)
    { added = 0; removed = 0 } hs

let format_range start count =
  if count = 1 then string_of_int start
  else Printf.sprintf "%d,%d" start count

let unified ?(context = 3) ?(old_label = "a") ?(new_label = "b") before after =
  match hunks ~context before after with
  | [] -> ""
  | hs ->
    let buf = Buffer.create 512 in
    Buffer.add_string buf (Printf.sprintf "--- %s\n+++ %s\n" old_label new_label);
    List.iter
      (fun h ->
         Buffer.add_string buf
           (Printf.sprintf "@@ -%s +%s @@\n"
              (format_range h.old_start h.old_count)
              (format_range h.new_start h.new_count));
         List.iter
           (fun op ->
              let prefix, line =
                match op with
                | Equal l  -> (' ', l)
                | Delete l -> ('-', l)
                | Insert l -> ('+', l)
              in
              Buffer.add_char buf prefix;
              Buffer.add_string buf line;
              Buffer.add_char buf '\n')
           h.ops)
      hs;
    let s = Buffer.contents buf in
    if String.length s > 0 && s.[String.length s - 1] = '\n' then
      String.sub s 0 (String.length s - 1)
    else s
