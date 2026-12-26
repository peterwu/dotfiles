# Peter’s Linux and macOS setup

Configuration files and helper scripts for my shell,
editors, terminals, command-line tools and system setup notes.

## dotsync

`dotsync.py` keeps the files in this repo in sync with their real locations.
`dotsync.ini` lists what it manages; anything not listed, such as the system
files in `etc/` and `systemd/`, is left for you to install by hand.
It copies files (no symlinks), skips anything matched by the repo's
`.gitignore`, and needs only Python 3 and its standard library.

### Setup

1. Clone this repo and set its location in `dotsync.ini`:

   ```ini
   [general]
   repo = ~/Projects/mine/dotfiles
   ```

2. From the repo, see how it compares with this machine:

   ```bash
   ./dotsync.py status
   ./dotsync.py diff
   ```

3. Install the tool itself to `~/.local/bin/dotsync`:

   ```bash
   ./dotsync.py push dotsync
   ```

With `~/.local/bin` on your `PATH`, you can then run `dotsync` from anywhere.

### Commands

| Command | What it does |
|---|---|
| `dotsync status` | List files that differ, which side changed, and masked entries |
| `dotsync diff` | Show differences (`-` system, `+` repo) |
| `dotsync push` | Copy repo → system |
| `dotsync pull` | Copy system → repo |
| `dotsync mask NAME…` | Hide NAME(s) from syncing on this machine (local only) |
| `dotsync unmask NAME…` | Show NAME(s) again |
| `dotsync purge NAME…` | Delete NAME(s) from repo, system and `dotsync.ini` (backed up first) |

| Option | What it does |
|---|---|
| `-n`, `--dry-run` | Preview `push`/`pull`, or show what `purge` would delete |
| `-f`, `--force` | Overwrite even if changes on the other side would be lost; for `purge`, skip the confirmation |
| `-x TEXT`, `--exclude TEXT` | Skip every path containing `TEXT` (repeatable) |
| `-h`, `--help` | Show help |

Words after `status`/`diff`/`push`/`pull` limit it to paths containing any
of them; both filters match repo paths and system paths. Words after
`mask`/`unmask`/`purge` are ini keys, such as `bat/config` or a folder
like `kitty`.

```bash
dotsync push bashrc tmux          # only these
dotsync push -x kitty -x foot     # everything except these
dotsync push -n                   # preview
dotsync mask bat                  # stop syncing bat on this machine
dotsync -n purge ghostty          # preview a purge
```

### Status meanings

| Status | Meaning | Copied without `-f` by |
|---|---|---|
| `repo-changed` | Only the repo copy changed | `push` |
| `system-changed` | Only the system copy changed | `pull` |
| `missing` | Not on the system yet | `push` |
| `conflicted` | Both changed, or they differ and were never synced | neither |
| `symlinked` | The system path is a symlink | neither; `push -f` replaces the link, and any symlinked directories down to the destination root, with real files |
| `masked` | Masked on this machine, see below | neither, even with `-f` |

Files that are `identical` are not listed.

To resolve a `conflicted` file, check `diff`, then pick a side:

```bash
dotsync push vim/vimrc -f     # keep the repo copy
dotsync pull vim/vimrc -f     # keep the system copy
```

### Masking

`mask` hides entries from syncing on this machine only — useful when one
machine should not touch a component:

```bash
dotsync mask bat          # hide bat/config here
dotsync unmask bat        # show it again
```

A name masks the ini key itself, or everything under a folder: masking
`kitty` covers all `kitty/...` entries. Masked entries are skipped by
every command, even with `-f`. `status` lists them as `masked`; masks
that currently cover nothing appear as `masked (unused)`.

Masks are stored per machine in `$XDG_STATE_HOME/dotsync/masks.json`
(default `~/.local/state/dotsync/masks.json`), never in the repo, so the
checked-in `dotsync.ini` stays shared.

### Configuration

`dotsync.ini` maps each repo path to its system path:

```ini
[all]
bash/bashrc = ~/.bashrc
kitty       = ~/.config/kitty

[linux]
foot/foot.ini = ~/.config/foot/foot.ini

[macos]
devel/vscode-settings.json = ~/Library/Application Support/Code/User/settings.json
```

- `[all]` applies everywhere; `[linux]` and `[macos]` only on that system.
- A folder entry covers every file in the repo folder.
- A more specific entry overrides its folder's entry, for example to limit one script to Linux.
- Put comments on their own lines. Paths with spaces need no quotes.

`dotsync` uses the `dotsync.ini` next to the script, otherwise
`$XDG_CONFIG_HOME/dotsync/dotsync.ini` (default `~/.config`).
The `repo` setting is used only in the second case.

#### Adding a file

- **In a listed folder:** copy it into the matching repo folder.
- **Anywhere else:** copy it into the repo and add a line to `dotsync.ini`.
  If only the system side exists yet, `pull` imports it into the repo;
  for a file deleted from the repo after an earlier sync, `pull -f`
  brings it back.

After editing `dotsync.ini` or `dotsync.py` in the repo, update the installed copy:

```bash
dotsync push dotsync
```

### Removing a component

`purge` deletes a component from the repo, the system and `dotsync.ini`:

```bash
dotsync -n purge ghostty     # show the plan
dotsync purge ghostty        # asks "proceed? [y/N]" first
```

Nothing is permanently deleted: content is moved to
`~/.local/state/dotsync/backups/<timestamp>/purge/` first, and symlinks
are moved as links, never followed. Purging a folder drops its ini lines;
purging one file inside a mapped folder keeps the line, since it still
maps the other files. Commit the `dotsync.ini` change afterwards so other
machines stop listing the component.

### Safety

- `push` and `pull` never delete anything. `purge` moves content to the
  backups folder before deleting it.
- Before `push` overwrites a system file, it saves a backup under
  `~/.local/state/dotsync/backups/`.
- `pull` makes no backups, so commit your repo changes first.
- Review `git diff` before committing, and keep passwords and tokens out of the repo.

## License

[BSD 3-Clause](LICENSE)
