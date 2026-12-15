# 🐫 Caravan

**A typed, verifiable CLI coding agent and LLM orchestration harness written in OCaml 5.**

Single native binary · OCaml 5 algebraic effects & Eio · Zero-SQL pure-OCaml session search · Spatiotemporal plugin runtime · 16 LLM providers (native Anthropic prompt caching + local & cloud OpenAI-compatible).

[Quick Start](#quick-start) · [Capabilities](#capabilities) · [CLI & REPL](#cli--repl) · [Configuration](#configuration) · [OCaml Library](#ocaml-library) · [Docs](https://adukhan99.github.io/Caravan/) · [API](https://adukhan99.github.io/Caravan/api/)

```text
╭────────────────────────────────────────╮
│ ☾ C A R A V A N                        │
│ typed agentic harness · OCaml 5 + Eio  │
╰────────────────────────────────────────╯

anthropic/claude-sonnet-5 · turn 4 · ▲14.2k ▼680 tok · ctx 8% · cache 88% · ~$0.014 [accept-edits]
❯ /agent fix the failing diff edge case and run tests

⏺ glob({"pattern": "lib/**/*.ml"})
  ⎿ lib/diff.ml (+34 lines) [0.0s]
⏺ edit_file({"path": "lib/diff.ml", "old_string": "…", "new_string": "…"})
  ⎿ Edited lib/diff.ml (1 replacement, +3/-1 lines) (+9 lines) [0.0s]
⏺ bash({"command": "dune runtest"})
  ⎿ (no output, exit 0) [1.4s]
  ✔ All tests pass.
```

---

## Why Caravan?

Most CLI agents are sprawling Node/Python runtimes with ad-hoc hook arrays and opaque state. Caravan takes an ML-style approach: **strong types, pure data structures, algebraic effects, and full offline verifiability**.

- **Zero runtime bloat** — compiles to one native binary; runs happily non-root on laptops, containers, and HPC clusters.
- **Pure-OCaml verifiable core** — Myers/LCS diffing, `.gitignore`-aware glob/grep, Okapi BM25 session search, atomic file rewinds, and TOML splicing are written in pure OCaml with zero C/SQL glue and verified via `ppx_expect` + offline mock tests.
- **OCaml 5 effects & Eio** — permissions, lifecycle hooks, file-snapshot rewind, and cooperative timeouts/cancellation (`Ctrl-C` aborts active streams and subprocesses cleanly) compose as effect handlers and structured Eio fibers.
- **Spatiotemporal plugin runtime** — [`Caravan.Plugin`](lib/plugin.mli) implements typed generative service keys, reactive `inject`/`provide` fibers, LIFO revertible disposers, and isolated toolset realms for subagent sandboxes.
- **Frontier & local-model ready** — native Anthropic `/v1/messages` with explicit `cache_control` breakpoints alongside 15 local/cloud backends, capability-scaled tool profiles, tiered compaction, and text tool-call recovery for small local weights.

---

## Quick Start

### Install (one-liner, no root required)

```bash
curl -fsSL https://raw.githubusercontent.com/adukhan99/Caravan/main/scripts/install.sh | bash
caravan init      # guided setup: provider, model, 0600 API key
caravan doctor    # verify config, keys, and endpoint reachability
caravan           # launch interactive REPL
```

<details>
<summary><b>Manual build from source</b> (requires opam ≥ 2.1, OCaml ≥ 5.1, libssl-dev, libgmp-dev)</summary>

```bash
git clone https://github.com/adukhan99/Caravan.git && cd Caravan
opam install . --deps-only --with-test -y
dune build
dune runtest            # full offline suite, zero network calls
dune exec caravan -- init
```

</details>

### Everyday usage

```bash
caravan                                       # interactive REPL
caravan --plan                                # start in read-only Plan Mode
caravan --resume <session-id>                 # resume any saved session
caravan run "add tests for Path_filter"       # one-shot autonomous agent
git diff | caravan run "review this" --json   # pipe stdin, emit structured JSON
caravan web --port 8787                       # self-contained localhost web cockpit
```

---

## Capabilities

### 1. Coding & Shell Ergonomics
| Tool | Highlights |
|---|---|
| `edit_file` | Exact literal `old_string` → `new_string`, uniqueness check with conflicting line numbers, `replace_all`, indentation hints, atomic rename, unified diff output |
| `read_file` | 1-based line numbers, `offset`/`limit` slicing (default 250 lines), binary & directory guards |
| `glob` / `grep` | Pure-OCaml recursive traversal, scoped `.gitignore` + default ignores (`.git`, `_build`, `node_modules`), `{a,b}`/`**` globs, PCRE regex, `-C` context lines |
| `bash` | Cooperative `Eio.Process.spawn` with per-call `timeout_s` (default 120s), `cwd`, 16 KiB head+tail capping with full-log spill, instant `Ctrl-C` cancellation |
| `write_file` | Auto-creates parent directories, atomic temp+rename write preserving permissions |
| `delegate` / `todo` | Built-in `explore` (read-only) & `worker` subagents with optional ephemeral git `worktree` isolation, plus structured checklist tracking |

### 2. Project Context, Skills & Persistent Memory
- **Auto-loaded project instructions** ([`Project_context`](lib/project_context.mli)) — walks git root → `cwd` loading `CARAVAN.md`, `AGENTS.md`, and `CLAUDE.md` (plus `~/.caravan/CARAVAN.md`), deduplicated and scaled to the model's context window.
- **Progressive-disclosure Skills** ([`Skills`](lib/skills.mli)) — discovers `SKILL.md` workflows in `.caravan/skills/` and `~/.caravan/skills/`. Injects only a compact index; full instructions load on demand via `skill_load`, and the agent can codify reusable procedures via `skill_manage`.
- **Curated `MEMORY.md`** ([`Persistent_memory`](lib/persistent_memory.mli)) — bounded user (`~/.caravan/MEMORY.md`) and project (`.caravan/MEMORY.md`) bullet stores editable by the `memory` tool.
- **Verifiable Session Store & BM25 Search** ([`Session_store`](lib/session_store.mli)) — every session persists atomically under `~/.caravan/sessions/` and is searchable via a pure-OCaml Okapi BM25 inverted index (`/sessions search <query>` or the `session_search` tool).

### 3. Safety, Hooks & Rewind
- **5 permission modes + rule patterns** ([`Permission`](lib/permission.mli)) — `auto`, `accept-edits`, `ask`, `plan` (read-only planning), and `readonly`, layered with `allow` / `ask` / `deny` pattern rules (e.g. `bash:dune *`, `read:.env*`, `bash:rm -rf *`). Deny rules win unconditionally. Interactive approvals use a raw-mode TUI picker with session-scoped pattern approvals.
- **Declarative lifecycle hooks** ([`Hooks`](lib/hooks.mli)) — built on `Plugin.Event` (`pre_tool`, `post_tool`). Configure `[[plugins]]` with `plugin = "hooks.shell"` (exit `2` blocks a tool call with feedback to the model); disabling a hook via `/plugins` cleanly unsubscribes it via LIFO disposers.
- **Turn & file `/rewind`** ([`Rewind`](lib/rewind.mli)) — snapshots modified/created files before mutating turns so `/rewind` atomically restores both conversation history and files on disk.

### 4. Native Prompt Caching, Vision, Modern MCP & Live Web UI
- **Native Anthropic `/v1/messages`** ([`Anthropic`](lib/providers/anthropic.ml)) — places explicit `cache_control: {"type": "ephemeral"}` breakpoints on the system prompt, tool schemas, and trailing turn boundary, with native SSE tool-use and signed `<thought>` streaming.
- **Multimodal `@image` attachments** ([`Types`](lib/types.ml)) — reference `@path/to/screenshot.png` directly in REPL prompts (PNG/JPEG/GIF/WEBP with pure-OCaml Base64 encoding for both Anthropic & OpenAI vision wire formats).
- **Streamable HTTP & Stdio MCP** ([`Mcp`](lib/mcp.ml)) — supports `stdio` and Streamable HTTP/SSE servers, respects `annotations.readOnlyHint` for accurate `is_mutating` permissions, and speaks `resources/*` and `prompts/*`.
- **Live HUD & SSE Web Cockpit** — status bar displays model, turns, tokens, context fill (`ctx 14%`), cache hit rate (`cache 88%`), indicative cost (`~$0.014`), and mode badge (`[PLAN]`); `caravan web` streams tokens and live tool cards over `POST /api/stream`.

---

## CLI & REPL

### Subcommands

| Command | Purpose |
|---|---|
| `caravan` / `caravan repl` | Interactive REPL (`--plan`, `--resume <id>`, `-p`, `-m`, `-v`) |
| `caravan agent "<task>"` (`run`) | Autonomous loop (`--max-turns`, `--plan`, `--resume`, `--quiet`, `--json`; accepts piped `stdin`) |
| `caravan complete "<prompt>"` | Single completion (accepts piped `stdin`) |
| `caravan providers [--ladder]` | Provider table, live key detection, and model-by-weight suggestions |
| `caravan models` | Query available models on the active provider |
| `caravan config [keys\|get\|set\|edit\|check]` | Schema-checked, comment-preserving TOML configuration |
| `caravan mcp [list\|add\|get\|remove]` | Manage stdio MCP tool servers (with startup probing) |
| `caravan doctor [--fix\|--json]` | Self-diagnostics with interactive and automatic fixes |
| `caravan web [--port 8787]` | Embedded localhost web UI (no external assets) |

### Key REPL Slash Commands

| Group | Commands |
|---|---|
| **Autonomy** | `/agent <task>` · `/plan` · `/nudge <text>` · `/lisp <expr>` |
| **Sessions & Undo** | `/sessions [search\|fork\|delete]` · `/rewind [id]` · `/resume [id\|file]` · `/summarise` · `/clear` |
| **Safety & Tuning** | `/permissions [mode]` · `/model` · `/provider` · `/key` · `/temp` `/max_tokens` `/memory` |
| **Extensions** | `/skills [name]` · `/tools` · `/plugins [enable\|disable]` · `/mcp` · `/subagents` · `/config` · `/doctor` |

---

## Configuration

Settings resolve **CLI flag → `CARAVAN_*` env var → `~/.caravan/config.toml` → registry defaults** (with optional project overrides in `.caravan/settings.toml`).

<details>
<summary><b>Example <code>~/.caravan/config.toml</code></b> (0600, comment-preserving)</summary>

```toml
provider    = "anthropic"
model       = "claude-sonnet-5"
permissions = "accept-edits"   # auto | accept-edits | ask | plan | readonly
stream      = true
max_turns   = 24
nudge       = true
transcript  = true             # JSONL audit logs in ~/.caravan/logs/

[permission_rules]
allow = ["bash:dune *", "bash:git status*"]
ask   = ["bash:git push *"]
deny  = ["bash:rm -rf *", "read:.env*"]

[api_keys]                     # env vars always take precedence
anthropic = "sk-ant-…"

[[mcp.servers]]
name      = "filesystem"
transport = "stdio"
command   = "npx"
args      = ["-y", "@modelcontextprotocol/server-filesystem", "."]

[[plugins]]
id      = "hook-no-secrets"
plugin  = "hooks.shell"
event   = "pre_tool"
match   = "edit_file"
command = "echo \"$CARAVAN_TOOL_ARGS\" | grep -q 'sk-' && { echo 'API key detected'; exit 2; } || exit 0"
```

</details>

<details>
<summary><b>Supported Providers (16 built-in + any OpenAI-compatible <code>--base-url</code>)</b></summary>

| Provider | Kind | Protocol | Key env | Default model |
|---|---|---|---|---|
| `anthropic` (`claude`) | cloud | **Native `/v1/messages`** (caching) | `ANTHROPIC_API_KEY` | `claude-sonnet-5` |
| `openai` (`oai`) | cloud | OpenAI-compatible | `OPENAI_API_KEY` | `gpt-4o-mini` |
| `gemini` (`google`) | cloud | OpenAI-compatible | `GEMINI_API_KEY` | `gemini-2.0-flash` |
| `deepseek` | cloud | OpenAI-compatible | `DEEPSEEK_API_KEY` | `deepseek-chat` |
| `groq` | cloud | OpenAI-compatible | `GROQ_API_KEY` | `llama-3.3-70b-versatile` |
| `openrouter` (`or`) | cloud | OpenAI-compatible | `OPENROUTER_API_KEY` | `meta-llama/llama-3.3-70b-instruct` |
| `cerebras` | cloud | OpenAI-compatible | `CEREBRAS_API_KEY` | `llama-3.3-70b` |
| `github_models` (`gh`) | cloud | OpenAI-compatible | `GITHUB_TOKEN` | `openai/gpt-4o-mini` |
| `nvidia` (`nim`) | cloud | OpenAI-compatible | `NVIDIA_API_KEY` | `meta/llama-3.3-70b-instruct` |
| `together` | cloud | OpenAI-compatible | `TOGETHER_API_KEY` | `meta-llama/Llama-3.3-70B-Instruct-Turbo` |
| `mistral` | cloud | OpenAI-compatible | `MISTRAL_API_KEY` | `mistral-small-latest` |
| `xai` (`grok`) | cloud | OpenAI-compatible | `XAI_API_KEY` | `grok-3-mini` |
| `ollama` (`local`) | local | OpenAI-compatible | — | `llama3.2` |
| `llama_cpp` | local | OpenAI-compatible | — | loaded GGUF |
| `vllm` | local | OpenAI-compatible | — | served model |
| `lmstudio` | local | OpenAI-compatible | — | loaded model |

</details>

---

## OCaml Library

Caravan is also a composable library (`Caravan`, `CaravanProviders`, `CaravanTools`):

```ocaml
open Caravan
open Caravan.Chain

let fact_chain net provider =
  prompt_template "List 3 concise facts about {{topic}}."
  |>> llm net provider
  |>> parse Parser.numbered_list

let () =
  Eio_main.run @@ fun env ->
  Effects.with_env env @@ fun () ->
  let provider = CaravanProviders.Ollama.make_provider ~model:"llama3.2" () in
  match run (fact_chain env#net provider) [("topic", "OCaml 5 effects")] with
  | Ok facts -> List.iter (Printf.printf "- %s\n") facts
  | Error e  -> Printf.eprintf "Error: %s\n" e
```

### Architecture

```mermaid
flowchart LR
  CLI["cli/ (REPL · Editor · Picker · Web)"] --> Agent["Agent & Session (immutable)"]
  Agent --> Effects["OCaml 5 Effects (Permission · Hooks · Rewind · Eio Env)"]
  Effects --> Tools["CaravanTools (edit · read · glob · grep · bash · search · skills · memory · delegate)"]
  Agent --> Context["Context Layers (Project_context · Skills · Persistent_memory · Compaction)"]
  Agent --> Store["Session_store (JSON + pure-OCaml BM25) & Trace (JSONL)"]
  Agent --> Providers["CaravanProviders (Native Anthropic + OpenAI-compatible)"]
  Plugin["Plugin Runtime (Fibers · Realms · Events · LIFO Disposers)"] -.-> Tools
  Plugin -.-> Effects
```

---

## Development

```bash
dune build          # zero warnings expected
dune runtest        # full offline ppx_expect + inline test suite
dune build @doc     # odoc API reference
```

See [AGENTS.md](AGENTS.md) for coding idioms and [docs/COMPOSABILITY_NOTES.md](docs/COMPOSABILITY_NOTES.md) for plugin runtime design notes.

## License

GPL-3.0-or-later
