# llama.cpp control (`llamactl`)

`llamactl` is a single-file Python program (standard library only) that
replaces the parts of Llama.app I used: managing the local llama.cpp router
service, adding/listing/removing preset models with detected parameters,
and loading/unloading models. Requires `llama` on `PATH` (Homebrew
`llama.cpp`) and Python 3.9+.

Files in this directory:

| File | Purpose |
|---|---|
| `llamactl` | The program. Symlink it somewhere on `PATH`, e.g. `~/bin/llamactl`, or run it directly. |
| `README.md` | This document. |

Runtime state stays where llama.cpp expects it; nothing here is read from
the dotfiles directory at runtime:

- Preset: `~/.config/llama/models.ini` (override with `--preset`)
- macOS service: LaunchAgent `local.llamactl.router`, plist at
  `~/Library/LaunchAgents/local.llamactl.router.plist`, log at
  `~/Library/Logs/llamactl/router.log`
- Linux service: systemd user unit `llamactl-router.service` at
  `${XDG_CONFIG_HOME:-~/.config}/systemd/user/llamactl-router.service`,
  logged via `journalctl --user -u llamactl-router.service`
- Model cache: `LLAMA_CACHE`, then `HF_HUB_CACHE`, then
  `HUGGINGFACE_HUB_CACHE`, then `$HF_HOME/hub`, then
  `$XDG_CACHE_HOME/huggingface/hub`, else `~/.cache/huggingface/hub/`
  (the same precedence llama.cpp uses).

`~/.config/llama.cpp/` belongs to the legacy `llama service` daemon;
`llamactl` stops that daemon when it finds it, but otherwise does not use
that directory.

## Service management

`service init` installs the router as a user service (macOS LaunchAgent or
Linux systemd user unit) with the given configuration. It does not start
the router.

```sh
# Install with defaults (replicates the old Llama.app launch)
llamactl service init

# Install/update, overriding pieces:
llamactl service init --host 127.0.0.1 --port 9931 \
    --preset ~/.config/llama/models.ini \
    --models-max 0 --models-memory-margin 1024 --fit-target 1024 \
    --sleep-idle-seconds 300            # add --no-spec-default to drop --spec-default

llamactl service start     # start the installed service and wait for /health
llamactl service status    # service state + models registered on the port
llamactl service restart   # reuse the installed arguments and restart
llamactl service stop      # stop the router (and any legacy llama service)
```

`init` options and defaults:

| Option | Default | Meaning |
|---|---|---|
| `--host` | `127.0.0.1` | Bind address. Wildcard binds are reached via loopback for health checks. |
| `--port` | `9931` | Router port. |
| `--preset` | `~/.config/llama/models.ini` | Preset INI passed as `--models-preset`. |
| `--models-max` | `0` | Max loaded models; `0` = unlimited (memory is the real limit). |
| `--models-memory-margin` | `1024` | MiB headroom kept free per device; the router evicts LRU models to maintain it. |
| `--fit-target` | `1024` | MiB margin for `--fit` per device. |
| `--sleep-idle-seconds` | `300` | Unload a model after 5 min idle; next request reloads it. |
| `--spec-default` / `--no-spec-default` | enabled | Enable default speculative decoding. |

Notes:

- Re-run `service init` to change configuration; `start`, `stop`, and
  `restart` use the arguments saved in the plist/unit and do not take
  `--host`/`--port`. `status` and all `model` commands can override the
  router address with `--host`/`--port` (defaulting to the installed
  service address, else `127.0.0.1:9931`).
- `service init` on macOS unloads an existing agent, writes the plist, and
  loads it (without starting the router). On Linux it stops an existing
  unit, writes the unit file, and runs `systemctl --user daemon-reload`.
- `start` requires a prior `init`. It stops any legacy `llama service`
  daemon, checks that the port is free, starts the unit/agent, and waits up
  to 30 seconds for `/health`. `restart` reuses the installed configuration
  and waits for `/health` too.
- `status` prints the LaunchAgent state/pid/last exit code (macOS) or
  active state (Linux), then lists models from `/v1/models` with their
  current status. It returns non-zero when the service is not loaded/active.
- The service does **not** auto-start at login/reboot. The macOS plist has
  `RunAtLoad` disabled, and Linux `init` does not enable the unit. Start it
  manually after reboot. On Linux, user services stop when your last
  session ends unless you run `loginctl enable-linger` once (`init` prints
  a hint); you can also opt in to auto-start with
  `systemctl --user enable llamactl-router.service`.
- A macOS LaunchAgent needs a logged-in desktop session.
- Environment variables present at `init` time that start with `LLAMA_` or
  `HF_` (e.g. `HF_TOKEN`, `LLAMA_API_KEY`) are saved into the plist/unit,
  except the model-selecting vars `LLAMA_ARG_MODEL`,
  `LLAMA_ARG_MODEL_URL`, `LLAMA_ARG_HF_REPO`, and
  `LLAMA_ARG_DOCKER_REPO`. The files are written mode `0600` because they
  may contain secrets. Re-run `init` after changing these variables.
  `llamactl` reads `LLAMA_API_KEY` (and `HF_TOKEN`) from the current
  environment first, falling back to the value saved in the installed
  service file. The saved `LLAMA_API_KEY` is only used when the target
  router address matches the installed service host and port.

## The preset (`models.ini`)

One section per model; the section header is the llama.cpp cache ID
`{org}/{repo}:{QUANT}`. Only `ctx-size` is required — the router resolves
the weights, `mmproj`, and (with an explicit `spec-type`) the MTP/DFlash
draft sidecar from the HF cache by that ID:

```ini
[ggml-org/gemma-4-12B-it-GGUF:Q4_0]
ctx-size = 65536
spec-type = draft-mtp
spec-draft-n-max = 3

[ggml-org/Qwen2.5-Coder-7B-Q8_0-GGUF:Q8_0]
ctx-size = 8192
```

A `[*]` section is llama.cpp's global defaults section: `llamactl` keeps
it in place and does not treat it as a model (it is not listed as a model
or removable). Comment lines (`#` or `;`) are never treated as section
content; removing a section preserves comments (and blank lines) directly
above the following section, so a comment attached to `[c/d]` stays with
`[c/d]` when `[a/b]` is removed.

If you prefer belt-and-braces, add explicit `model =`, `mmproj =`, and
`spec-draft-model =` absolute paths (`llamactl model add --explicit-paths`
writes them). CLI options beat preset options for the *router* flags above;
for per-model options the preset is the source. `llama` itself never reads
this file automatically — it only takes effect via `--models-preset`.

## Adding, listing, and removing models

```sh
# Download (mmproj auto, --mtp/--dflash when the repo ships them), detect
# parameters, append the section, and reload the router if it is running:
llamactl model add ggml-org/gemma-4-12B-it-GGUF:Q4_0

# Useful variations:
llamactl model add Qwen/Qwen2.5-Coder-7B-Instruct-GGUF:Q8_0 --ctx 8192   # pin ctx
llamactl model add {org}/{repo}:{QUANT} --largest       # largest tier that fits (default prefers 32k cap)
llamactl model add {org}/{repo}:{QUANT} --dry-run       # detect + print, write nothing
llamactl model add {org}/{repo}:{QUANT} --skip-download # parameter detection only (already cached)
llamactl model add {org}/{repo}:{QUANT} --explicit-paths

# Show preset sections with router status (and router-only models):
llamactl model list

# Remove a preset section (full ID or short alias) and reload the router:
llamactl model remove Qwen2.5-Coder
```

Other `model add` options: `--fit-target-mib` (memory budget margin;
defaults to the installed service's `--fit-target`, else `1024`),
`--preset` (defaults to the installed service's `--preset`, else
`~/.config/llama/models.ini`), and `--host`/`--port` (router address used
for memory measurements and reload).

`model list` reads the preset (default: the installed service's `--preset`,
else `~/.config/llama/models.ini`, override with `--preset`) and queries
the router for each section's status. If the router is not running it still
lists the preset sections as `[router not running]`; models registered with
the router but absent from the preset are listed separately.

`model remove` reads the same default preset (`--preset` overrides it),
resolves against preset sections using the same full-ID or case-insensitive
short-alias rules as `load`/`unload`, removes the whole section, and
reloads the router (`GET /models?reload=1`) if it is running.
Otherwise the change applies on the next service start. Weights stay in the
HF cache; nothing is deleted.

How detection works (mirrors what Llama.app did):

1. **Download / inventory**: runs `llama download -hf <repo>[:quant]`, adding
   `--mtp`/`--dflash` when the HF repo API lists matching `mtp-*`/`dflash-*`
   files (`mmproj` downloads automatically, and `HF_TOKEN` is sent for
   gated/private repos). It then looks recursively in the newest HF cache
   snapshot with a GGUF (including quant subfolders): main GGUF (+shards),
   `mmproj-*` projector, and `mtp-*`/`dflash-*` draft sidecars (`eagle3-*`
   is ignored as a main file). Quant tag is parsed from the filename or a
   quant-named parent folder using known quant prefixes (`IQ`, `TQ`, `Q`,
   `BF`, `FP`, `F`, `MXFP`), with `-`, `_`, or `.` separators (for example
   `Q4_K_M` or `mxfp4`); if several quantizations are cached and none is
   specified, it errors.
2. **GGUF header** is read by a small built-in parser (GGUF v2/v3, scalar
   metadata): `{arch}.context_length` gives the trained context ceiling
   (falling back to any `*.context_length` key, then 131072); draft/MTP-related
   key names reveal an embedded draft head.
3. **Memory probes**: runs `llama fit-params -m <gguf> -c <ctx> -fitp on`
   at 4096 tokens and at `min(131072, native_ctx)` tokens, fitting
   `mem(ctx) = resident + MiB-per-1k·ctx`. File sizes of cached `mmproj`
   and draft sidecar weights are added to the resident estimate; sidecar
   runtime overhead is covered by `--fit-target`.
4. **Budget**: `min(working_set − fit-target, RAM − 4096 MiB)`. Working set
   comes from the running router's memory measurements if available.
   Otherwise on macOS it is 75% of `sysctl -n hw.memsize`; on Linux it uses
   detected discrete-GPU VRAM (`nvidia-smi` or DRM sysfs) when present,
   else 75% of `/proc/meminfo` `MemTotal`.
5. **Ctx tier**: powers of two from 4096 up to the native ceiling that fit
   the budget (using the native value itself if it is below 4096); default
   prefers the largest ≤ 32k (if no fitting tier is within that cap, uses a
   larger fitting tier; if none fit at all, falls back to 4096 or the
   native context if smaller, with a warning), `--largest` removes the 32k
   preference, and `--ctx` pins an exact value (errors above native
   context, warns if estimated over budget). It prints the estimate for
   every tier.
6. **Draft wiring**: `dflash-*` present → `spec-type=draft-dflash`,
   `spec-draft-n-max=7`; else `mtp-*` present or embedded →
   `spec-type=draft-mtp`, `spec-draft-n-max=3`. With `--explicit-paths`,
   `model=`, `mmproj=`, and `spec-draft-model=` paths are also written; by
   default the section is minimal and paths are resolved from the HF cache.

After writing, if a router is healthy on the target host/port it reloads
the preset (`GET /models?reload=1`): the new model appears unloaded and
loads on first request. Otherwise it prints the `llamactl service init
--preset <path>` / `llamactl service start` commands to run. Duplicate
sections are rejected; `--dry-run` prints the proposed section and writes
nothing.

**OpenCode:** adding a model to the preset is not enough for OpenCode —
also add it under `providers.llamacpp.models` in
`~/.config/opencode/opencode.json` with `modelID` set to the section ID,
capabilities (text/image/audio inputs, tools) matching the model, and
`limit.context` equal to the preset's `ctx-size`.

## Loading / unloading a model

Load or unload a registered model in the running router without changing
the preset:

```sh
llamactl model load   Qwen2.5-Coder        # short alias, case-insensitive
llamactl model unload ggml-org/Qwen2.5-Coder-7B-Q8_0-GGUF:Q8_0
```

The argument can be a full router model ID (case-insensitive) or a short
alias derived from the model ID: strip the org, `:quant`, trailing `-GGUF`,
and the first size marker (`-7B`, `-35B`, …) and everything after it, e.g.
`ggml-org/Qwen2.5-Coder-7B-Q8_0-GGUF:Q8_0` → `Qwen2.5-Coder` and
`ggml-org/gemma-4-26B-A4B-it-GGUF:Q4_0` → `gemma-4`. Ambiguous aliases
list all matches; unknown names list available models.

Models are resolved via `/v1/models`; `load` returns once accepted while
`unload` waits (`?wait=1`, up to 600s). All router requests from
`llamactl` (`status`, `model list`, memory probes, reloads, and
`load`/`unload`) send the first comma-separated value of `LLAMA_API_KEY`
as a Bearer token when it is set; the key is read from the environment,
falling back to the installed service plist/unit only when the target
host and port match the installed service. Host/port default to the
installed service address and can be overridden with `--host`/`--port`.
These commands do not modify the preset. The underlying API is
`POST /models/load` / `POST /models/unload` with `{"model": "<id>"}`.

## Verifying

```sh
llamactl service status
curl -s -H "Authorization: Bearer $LLAMA_API_KEY" localhost:9931/v1/models | python3 -m json.tool   # ids, source=preset, memory
curl -s -H "Authorization: Bearer $LLAMA_API_KEY" 'localhost:9931/props?model=<id>' | python3 -m json.tool  # effective n_ctx, modalities
tail -f ~/Library/Logs/llamactl/router.log                 # macOS: spawns, mmproj/draft loading
journalctl --user -u llamactl-router.service -f           # Linux
```

## Troubleshooting

- **First request right after (re)start fails with `500 Compute error`** —
  a Metal OOM race while the router's memory-measurement child is still
  running. Wait until `/v1/models` shows `memory.status: measured` for all
  models, then retry.
- **`context_length` in `/v1/models` is larger than your `ctx-size`** —
  that field is the trained maximum; the *effective* context is the pinned
  `ctx-size` (see `memory.effective.n_ctx` / `/props` once loaded).
- **Draft model not used** — check the log for `loading draft model …`.
  `--spec-default` alone does not attach an MTP head; the preset needs
  `spec-type = draft-mtp` (auto-resolved from the cached `mtp-*.gguf`).
- **Two models won't stay loaded together** — on my ~16 GB Mac (these
  specific numbers are hardware-specific; other machines may differ) this
  is by design: `--models-max 0` allows it, but the memory margin evicts
  the idle model (LRU) when the second loads. Lowering `ctx-size` frees KV
  memory (~57 KB/token for Qwen2.5-Coder-7B) but won't make Gemma+Qwen
  co-resident.
- **`llamactl service start` says the port is already in use** — another
  process (including a legacy `llama service` daemon) is holding the port;
  check `lsof -i :9931`. `start`/`stop` already attempt `llama service
  stop` to clear a legacy daemon.
- **`launchctl load failed` on macOS** — a LaunchAgent requires a logged-in
  desktop (GUI) session; run `service init` from such a session.
- **`systemd` stops the router when you log out** — user services end with
  your last session; run `loginctl enable-linger` once.
