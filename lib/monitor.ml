(** LLM resource metric helpers: throughput, prompt-cache hits, and indicative cost. *)

open Types

let toks_per_sec (u : usage) : float option =
  match u.total_duration with
  | Some d when d > 0.0 -> Some (float_of_int u.completion_tokens /. d)
  | _ -> None

let format_usage (meta : 'a result_with_meta) : string =
  let turn_str = match meta.turn_count with
    | Some t -> Printf.sprintf "Turn %d | " t
    | None -> ""
  in
  match meta.usage with
  | None -> turn_str ^ "Usage: unknown"
  | Some u ->
    let cache_str =
      match u.cached_tokens with
      | Some c when c > 0 && u.prompt_tokens > 0 ->
        let pct = (100 * c) / u.prompt_tokens in
        Printf.sprintf " (%d%% cached)" pct
      | _ -> ""
    in
    let tps =
      match toks_per_sec u with
      | Some s -> Printf.sprintf " (%.2f toks/s)" s
      | None -> ""
    in
    let cost_str =
      match Capability.estimate_cost_usd ~model:meta.model u with
      | Some usd when usd >= 0.0001 -> Printf.sprintf " · ~$%.4f" usd
      | _ -> ""
    in
    Printf.sprintf "%sTokens: %d in%s, %d out%s%s"
      turn_str u.prompt_tokens cache_str u.completion_tokens tps cost_str
