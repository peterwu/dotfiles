# Approval policy

Always ask for the user's explicit review and approval before doing
anything that might modify files or system state. This includes, but is
not limited to:

- creating, editing, writing, renaming, moving, or deleting files
- applying patches or formatting/linting that rewrites files
- changing permissions or ownership
- running git commands that modify state (commit, reset, checkout,
  clean, rebase, etc.)
- installing/removing packages or changing configuration
- running shell commands with side effects

Before acting, show the user what will change (files and a summary or
diff) and wait for approval. Read-only inspection and analysis are
allowed without approval. Only skip approval when the user has
explicitly approved that specific action.

# Test sandboxing

Always run tests, builds, linters, and any other verification command that
may create files or otherwise mutate state inside a disposable sandbox.
Never run them directly against the host or the real working tree.

Use the first usable option available:

1. A sandbox/devcontainer/container setup provided by the repository.
2. On Linux: `podman` (expected on Fedora), then `bwrap`.
3. On macOS: Apple `container` (default), then `sandbox-exec`, then
   `podman`.
4. Any other installed OS-level sandboxing tool that provides equivalent
   isolation.

Avoid Docker. Use it only as a last resort, and ask the user first.

If no sandbox tool is usable, do not run the tests unsandboxed. Tell the
user which tool is needed and ask them to install it. Podman is the
recommended fallback on both Linux and macOS; `bubblewrap` (`bwrap`) is
also a lightweight option on Linux.

Rules for sandboxed runs:

- Put a copy of the workspace, or a read-only mount of it, inside the
  sandbox; never give the sandbox read-write access to the real working
  tree.
- Point all writable state (`HOME`, `TMPDIR`, `XDG_*`, build caches, tool
  history) inside the sandbox.
- For Vim/Neovim runs, also use `-i NONE`, `-n`, `noswapfile`, `noundofile`,
  `nowritebackup`, and keep tool history inside the sandbox (for netrw,
  set `g:netrw_home` inside the sandbox and/or `g:netrw_dirhistmax = 0`).
- Keep network access disabled unless the test genuinely needs it.
- Delete the sandbox when finished and verify the real working tree and
  system files are unchanged; only explicitly approved changes should
  remain.

Efficient sandboxed test workflow:

- Build the sandbox and full test harness in one command: setup, smoke
  check, assertions, outside-write probe, and cleanup trap. Prefer one
  parameterized run over repeatedly rebuilding a sandbox for diagnostics.
- Mirror real startup as closely as possible. If normal use reads config
  through XDG (for example `$HOME/.config/vim/vimrc`), copy it into the
  sandbox there and start normally instead of forcing `-u`.
- For interactive TUI programs, especially Vim/Neovim and netrw, use a
  real PTY (`python3` with `pty.fork`/`select`) to send actual key
  sequences. Do not rely on headless or piped input:
  - `vim -es` changes Ex command semantics; for example netrw's `1` is
    treated as `:print` and fails with `E749: Empty buffer`.
  - `--not-a-term` with `/dev/null` stdin exits with "Error reading
    input".
  - `:normal` and `feedkeys()` are not a reliable substitute for plugin
    key mappings; actual keys through the PTY are.
- Synchronize the PTY harness by waiting for a ready marker file before
  sending keys; use explicit timeouts and a `trap` that deletes the
  sandbox.
- In Vim/Neovim tests, first assert startup state (`&cpoptions`,
  `&compatible`, `$MYVIMRC`, runtimepath, `exists(':Command')`) and check
  `maparg()` before testing plugin mappings. Do not use `vim -u` unless
  testing `-u` itself: with Vim9 configs, `-u` can leave `&cpoptions` at
  the Vi-compatible value and prevent `<SID>` expansion in mappings
  (`E81`), producing misleading failures unrelated to the code under
  test.
- Run one minimal smoke check (startup state plus one mapped action)
  before broad assertions; if it fails, inspect startup state before
  blaming the code under test.

# Git commits

When writing a git commit message, wrap all lines to textwidth=80
characters (subject and body). Keep the subject concise and put details in
the body. Always follow the commit message conventions used in the
repository's git log (such as prefix style, capitalization, mood, and
level of detail).
