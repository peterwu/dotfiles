#!/usr/bin/env python3
"""Sync dotfiles between this repo and their real locations, per dotsync.ini.

  status    list files that differ, which side changed, and masked entries
  diff      show differences (- system, + repo)
  push      copy repo -> system
  pull      copy system -> repo
  mask      hide NAME(s) from syncing on this machine (local only)
  unmask    show NAME(s) again
  add       copy a system file or folder into the repo and map it in dotsync.ini
  purge     delete NAME(s) from repo and system, and from dotsync.ini

Nothing is ever permanently deleted: push/pull never delete anything, and
purge first moves content to the backups folder. Files changed on both
sides (or never synced and different) are skipped unless you pass --force.
Masks are per-machine and stored outside the repo, so the checked-in
dotsync.ini stays shared.
"""
import argparse
import configparser
import difflib
import fnmatch
import hashlib
import json
import os
import platform
import shutil
import sys
import tempfile
import time
from pathlib import Path

SECTIONS = ("all", "linux", "macos")
STATE_DIR = Path.home() / ".local/state/dotsync"
STATE = STATE_DIR / "state.json"
MASKS = Path(os.environ.get("XDG_STATE_HOME") or Path.home() / ".local/state") / "dotsync/masks.json"
OS = {"Darwin": "macos", "Linux": "linux"}.get(platform.system(), "other")


class CaseParser(configparser.ConfigParser):
    def optionxform(self, optionstr: str) -> str:
        return optionstr  # keep file names case-sensitive


def find_config():
    """dotsync.ini next to this script, else in $XDG_CONFIG_HOME/dotsync."""
    local = Path(__file__).resolve().parent / "dotsync.ini"
    xdg = Path(os.environ.get("XDG_CONFIG_HOME") or Path.home() / ".config")
    for path in (local, xdg / "dotsync/dotsync.ini"):
        if path.is_file():
            return path
    sys.exit(f"no dotsync.ini at {local} or {xdg / 'dotsync/dotsync.ini'}")


def read_ini(path):
    parser = CaseParser(delimiters=("=",), interpolation=None,
                        default_section="")
    try:
        with path.open(encoding="utf-8") as f:
            parser.read_file(f)
    except configparser.Error as e:
        sys.exit(f"{path}: {e}")
    return parser


def find_repo(path):
    """The config's own folder if it sits by the script, else its repo setting."""
    if path.parent == Path(__file__).resolve().parent:
        return path.parent
    repo = read_ini(path).get("general", "repo", fallback="")
    if not repo:
        sys.exit(f"{path}: add 'repo = /path/to/dotfiles' under [general]")
    return Path(repo).expanduser().resolve()


CONFIG = find_config()
REPO = find_repo(CONFIG)


def load_ignores():
    """Gitignore patterns of the repo; empty when it has no .gitignore."""
    path = REPO / ".gitignore"
    if not path.is_file():
        return []
    pats = []
    for line in path.read_text(encoding="utf-8").splitlines():
        line = line.strip()
        if not line or line.startswith("#"):
            continue
        pats.append((line.startswith("!"), line.lstrip("!")))
    return pats


IGNORES = load_ignores()


def match_ignore(pat, rel):
    """One gitignore-style pattern against a path relative to the walk root.

    Patterns with a slash are anchored to the root; the rest match a basename
    or directory component at any level. fnmatch's * also crosses /, slightly
    looser than git.
    """
    pat = pat.rstrip("/")
    if not pat:
        return False
    if "/" in pat:
        return fnmatch.fnmatch(rel, pat)
    return any(fnmatch.fnmatch(part, pat) for part in Path(rel).parts)


def is_ignored(rel):
    """True if rel is skipped: last matching .gitignore pattern wins,
    !pattern re-includes. A repo without .gitignore ignores nothing."""
    ignored = False
    for negate, pat in IGNORES:
        if match_ignore(pat, rel):
            ignored = not negate
    return ignored


def walk(root):
    """Files under root, minus .gitignore matches.

    Note: on the system side the repo's patterns are matched against paths
    relative to the destination root, so unanchored patterns like *.swp work
    on both sides while anchored ones are only meaningful for the repo.
    """
    return [p for p in sorted(root.rglob("*"))
            if p.is_file() and not is_ignored(str(p.relative_to(root)))]


def load_config():
    parser = read_ini(CONFIG)
    unknown = set(parser.sections()) - {*SECTIONS, "general"}
    if unknown:
        sys.exit(f"{CONFIG}: unknown section(s): {', '.join(sorted(unknown))}")
    cfg = {s: dict(parser[s]) if s in parser else {} for s in SECTIONS}
    empty = [name for rows in cfg.values() for name, dest in rows.items() if not dest]
    if empty:
        sys.exit(f"{CONFIG}: no destination for {', '.join(empty)}")
    return cfg


def expand(path):
    return Path(os.path.expanduser(path))


def load_entries():
    """Return {destination: (repo_file, destination_root)}; most specific wins."""
    cfg = load_config()
    rows = [(name, dest, s) for s in SECTIONS for name, dest in cfg[s].items()]
    rows.sort(key=lambda row: len(Path(row[0]).parts))
    found = {}
    for name, dest, section in rows:
        src, root = REPO / name, expand(dest)
        here = section in ("all", OS)
        if src.is_dir():
            rels = {p.relative_to(src) for p in walk(src)}
            for rel in rels:
                found[root / rel] = (src / rel, root, here)
        elif src.is_file():
            found[root] = (src, root, here)
        elif here and root.is_file():
            # Repo side missing but system side exists: keep the entry so
            # pull can create it (copy() makes the parent dirs). classify()
            # yields system-changed for brand-new entries, repo-changed
            # for previously synced ones, so -f is still needed to
            # resurrect a deleted repo file.
            found[root] = (src, root, here)
        elif here and root.is_dir():
            # Same, for a whole directory missing from the repo: import
            # each file under the system destination.
            for rel in {p.relative_to(root) for p in walk(root)}:
                found[root / rel] = (src / rel, root, here)
        elif here:
            print(f"warning: {name} is listed but not in the repo", file=sys.stderr)
    return {d: (src, root) for d, (src, root, here)
            in sorted(found.items()) if here}


def normalize_name(name):
    """Canonical form of an ini key: strip a leading ./ and trailing /."""
    name = name.strip()
    if name.startswith("./"):
        name = name[2:]
    return name.rstrip("/")


def is_masked(name, masks):
    """True if name is exactly masked or lies under a masked directory."""
    parts = Path(name).parts
    for m in masks:
        if name == m:
            return True
        mparts = Path(m).parts
        if len(parts) > len(mparts) and parts[:len(mparts)] == mparts:
            return True
    return False


def load_masks():
    """Masked names for this machine; an absent file means nothing masked."""
    if not MASKS.is_file():
        return set()
    try:
        data = json.loads(MASKS.read_text())
    except (OSError, ValueError) as e:
        sys.exit(f"{MASKS}: {e}")
    if not isinstance(data, list):
        sys.exit(f"{MASKS}: expected a JSON list of names")
    return {normalize_name(str(n)) for n in data}


def save_masks(masks):
    MASKS.parent.mkdir(parents=True, exist_ok=True)
    MASKS.write_text(json.dumps(sorted(masks), indent=1) + "\n")


def all_entry_names():
    """Every repo-side name in the ini, across all sections."""
    cfg = load_config()
    return sorted({name for rows in cfg.values() for name in rows})


def covers(mask, name):
    """True if a mask applies to an ini entry: equal, or one is under the other."""
    mparts, nparts = Path(mask).parts, Path(name).parts
    n = min(len(mparts), len(nparts))
    return mparts[:n] == nparts[:n] and (len(mparts) == n or len(nparts) == n)


def set_masks(add, names):
    masks = load_masks()
    entries = all_entry_names()
    for raw in names:
        name = normalize_name(raw)
        if not name:
            print("warning: ignoring empty name", file=sys.stderr)
            continue
        if not any(covers(name, e) for e in entries):
            print(f"warning: {name} matches no dotsync.ini entry (typo?)",
                  file=sys.stderr)
        if add:
            masks.add(name)
        elif name not in masks:
            print(f"warning: {name} is not masked", file=sys.stderr)
        else:
            masks.discard(name)
    save_masks(masks)
    verb = "masked" if add else "unmasked"
    for name in sorted(filter(None, map(normalize_name, names))):
        print(f"{verb}: {name}")


def stash(path, dest):
    """Move path to dest without ever following a symlink."""
    dest.parent.mkdir(parents=True, exist_ok=True)
    if path.is_symlink():
        os.symlink(os.readlink(path), dest)
        os.unlink(path)
    else:
        shutil.move(str(path), str(dest))


def ini_copies():
    """Repo dotsync.ini plus installed copy, if any; require them to match."""
    repo_ini = REPO / "dotsync.ini"
    xdg = Path(os.environ.get("XDG_CONFIG_HOME") or Path.home() / ".config")
    installed = xdg / "dotsync/dotsync.ini"
    if not repo_ini.is_file():
        sys.exit(f"{repo_ini}: repo dotsync.ini missing; reconcile it with {installed}")
    copies = [repo_ini]
    if installed.is_file() and installed.resolve() != repo_ini.resolve():
        if installed.read_bytes() != repo_ini.read_bytes():
            sys.exit(
                f"dotsync.ini copies differ; reconcile them first:\n"
                f"  repo:      {repo_ini}\n"
                f"  installed: {installed}")
        copies.append(installed)
    return copies


def remove_ini_lines(keys):
    """Drop the lines for keys from the repo ini first, then installed copy."""
    if not keys:
        return
    copies = ini_copies()
    kept = []
    for line in copies[0].read_text(encoding="utf-8").splitlines(keepends=True):
        stripped = line.strip()
        if ("=" in stripped and not stripped.startswith(("#", ";", "["))
                and stripped.split("=", 1)[0].strip() in keys):
            continue
        kept.append(line)
    text = "".join(kept)
    for path in copies:
        path.write_text(text, encoding="utf-8")


def purge_entries(names, force=False, dry_run=False):
    """Delete components from repo, system and dotsync.ini (backed up first)."""
    ini_copies()
    cfg = load_config()
    rows = [(name, dest) for s in SECTIONS for name, dest in cfg[s].items()]
    masks = load_masks()
    targets, ini_drop = [], set()
    for raw in names:
        name = normalize_name(raw)
        if not name:
            print("warning: ignoring empty name", file=sys.stderr)
            continue
        matched = False
        for key, dest in rows:
            if key == name or key.startswith(name + "/"):
                # Whole component: delete repo/NAME and the mapped dest,
                # and drop the ini lines for it.
                matched = True
                ini_drop.update((key, name))
                targets.append((name, REPO / name, expand(dest)))
            elif name.startswith(key + "/"):
                # Only part of a mapped directory: delete just the
                # subpath; the ini line still maps the other files.
                matched = True
                targets.append((name, REPO / name,
                                expand(dest) / Path(name).relative_to(key)))
        if not matched:
            print(f"warning: {name} matches no dotsync.ini entry", file=sys.stderr)
        elif is_masked(name, masks):
            print(f"note: {name} is masked on this machine")

    seen, plan = set(), []
    for name, repo_path, sys_path in targets:
        if (repo_path, sys_path) not in seen:
            seen.add((repo_path, sys_path))
            plan.append((name, repo_path, sys_path))
    if not plan:
        return

    print("would purge:" if dry_run else "will purge:")
    for name, repo_path, sys_path in plan:
        r = "exists" if repo_path.is_symlink() or repo_path.exists() else "missing"
        s = "exists" if sys_path.is_symlink() or sys_path.exists() else "missing"
        print(f"  {name}: repo {repo_path} [{r}], system {sys_path} [{s}]")
    if ini_drop:
        print(f"  ini lines to remove: {', '.join(sorted(ini_drop))}")
    if dry_run:
        return
    if not force:
        try:
            answer = input("proceed? [y/N] ")
        except EOFError:
            answer = ""
        if answer.strip().lower() not in ("y", "yes"):
            print("aborted")
            return

    backup = STATE_DIR / "backups" / time.strftime("%Y%m%d-%H%M%S") / "purge"
    state = json.loads(STATE.read_text()) if STATE.exists() else {}
    dropped = 0
    for name, repo_path, sys_path in plan:
        if repo_path.is_symlink() or repo_path.exists():
            stash(repo_path, backup / "repo" / name)
        if sys_path.is_symlink() or sys_path.exists():
            stash(sys_path, backup / "system" / str(sys_path).lstrip("/"))
        print(f"purged: {name}")
        dropped += 1

    stale = [k for k in state if any(
        k == str(s) or k.startswith(str(s) + os.sep) for _, _, s in plan)]
    for k in stale:
        del state[k]
    if stale:
        STATE_DIR.mkdir(parents=True, exist_ok=True)
        STATE.write_text(json.dumps(state, indent=1, sort_keys=True))
    remove_ini_lines(ini_drop)
    print(f"{dropped} purged, backed up to {backup}")


def ini_text_with_line(text, key, dest, section):
    """Insert key = dest at the end of [section], adding the section if needed."""
    lines = text.splitlines(keepends=True)
    start = None
    for i, line in enumerate(lines):
        if line.strip() == f"[{section}]":
            start = i
            break
    if start is None:
        if text and not text.endswith("\n"):
            text += "\n"
        if text and not text.endswith("\n\n"):
            text += "\n"
        return text + f"[{section}]\n{key} = {dest}\n"
    end = len(lines)
    for i in range(start + 1, len(lines)):
        stripped = lines[i].strip()
        if stripped.startswith("[") and stripped.endswith("]"):
            end = i
            break
    insert = end
    while insert > start + 1 and not lines[insert - 1].strip():
        insert -= 1
    if insert > 0 and not lines[insert - 1].endswith(("\n", "\r")):
        lines[insert - 1] += "\n"
    lines.insert(insert, f"{key} = {dest}\n")
    return "".join(lines)


def add_ini_line(key, dest, section):
    copies = ini_copies()
    text = ini_text_with_line(copies[0].read_text(encoding="utf-8"),
                              key, dest, section)
    for path in copies:
        path.write_text(text, encoding="utf-8")


def absolute_path(path):
    return Path(os.path.abspath(os.path.expanduser(str(path))))


def ini_path(path):
    home = Path.home()
    if is_within(path, home):
        rel = path.relative_to(home).as_posix()
        return "~" if rel == "." else f"~/{rel}"
    return str(path)


def clean_repo_path(raw):
    name = normalize_name(raw)
    p = Path(name)
    if (not name or p.is_absolute() or ".." in p.parts
            or "=" in name or name[0] in "#;["
            or any(c in name for c in "\r\n\0")):
        sys.exit(f"{raw}: invalid repo path")
    return p.as_posix()


def check_repo_target(source, target):
    if target == source:
        sys.exit(f"{target}: source and repo path are the same")
    if source.is_dir():
        if target.is_symlink() or target.exists():
            sys.exit(f"{target}: repo path already exists")
        return
    if target.is_symlink() or target.is_dir():
        sys.exit(f"{target}: repo path already exists")
    if target.exists():
        if not target.is_file() or target.read_bytes() != source.read_bytes():
            sys.exit(f"{target}: repo path already exists; refusing to overwrite")


def check_add_tree(source):
    for entry in os.scandir(source):
        path = Path(entry.path)
        if entry.is_symlink():
            sys.exit(f"{path}: symlinks are not supported")
        if entry.is_dir(follow_symlinks=False):
            check_add_tree(path)
        elif not entry.is_file(follow_symlinks=False):
            sys.exit(f"{path}: not a regular file or directory")


def copy_to_repo(source, target):
    try:
        if source.is_dir():
            target.parent.mkdir(parents=True, exist_ok=True)
            tmp = Path(tempfile.mkdtemp(
                dir=target.parent, prefix=f".{target.name}.dotsync-tmp-"))
            try:
                copy_tree_contents(source, tmp, (), source)
                try:
                    shutil.copystat(source, tmp)
                except OSError:
                    pass
                os.rename(tmp, target)
            except BaseException:
                shutil.rmtree(tmp, ignore_errors=True)
                raise
        else:
            copy(source, target, None, None)
    except OSError as e:
        sys.exit(f"{target}: {e}")


def add_entry(raw_system, raw_to, for_section, dry_run=False):
    """Copy a system file or folder into the repo and add its ini line."""
    ini_copies()
    cfg = load_config()
    source = absolute_path(raw_system)
    if source.is_symlink():
        sys.exit(f"{raw_system}: symlink source is not supported")
    if not (source.is_file() or source.is_dir()):
        sys.exit(f"{raw_system}: not a file or directory")
    if any(c in str(source) for c in "\r\n\0"):
        sys.exit(f"{raw_system}: invalid system path")
    links = symlinked_dirs(source, source)
    if links:
        sys.exit(f"{raw_system}: symlinked path is not supported ({links[0]})")
    repo_abs = absolute_path(REPO)
    source_real = Path(os.path.realpath(source))
    repo_real = Path(os.path.realpath(REPO))
    if is_within(source, repo_abs) or is_within(source_real, repo_real):
        sys.exit(f"{raw_system}: source is inside the repo")
    if source.is_dir():
        if is_within(repo_abs, source) or is_within(repo_real, source_real):
            sys.exit(f"{raw_system}: source contains the repo")
        for section in SECTIONS:
            for name, dest in cfg[section].items():
                if is_within(absolute_path(dest), source):
                    sys.exit(f"{raw_system}: folder contains listed path "
                             f"{name} = {dest}")
        check_add_tree(source)
    to = clean_repo_path(raw_to)

    active = []
    for section in ("all", OS):
        for name, dest in cfg[section].items():
            active.append((normalize_name(name), absolute_path(dest)))
    for name, root in active:
        if source == root:
            sys.exit(f"{source} is already listed as {name} = {root}")

    folders = []
    for name, root in active:
        if source == root or not is_within(source, root):
            continue
        if (REPO / name).is_dir() or root.is_dir():
            expected = (Path(name) / source.relative_to(root)).as_posix()
            folders.append((len(root.parts), name, expected))
    if folders:
        depth = max(d for d, _, _ in folders)
        best = {expected: name for d, name, expected in folders if d == depth}
        if len(best) > 1:
            sys.exit(f"{source}: matches multiple folder mappings: "
                     f"{', '.join(sorted(best.values()))}")
        expected, folder = next(iter(best.items()))
        if for_section is not None:
            sys.exit(f"{source} is covered by folder mapping {folder}; "
                     f"omit --for (expected --to {expected})")
        if to != expected:
            sys.exit(f"{source} is covered by folder mapping {folder}; "
                     f"expected --to {expected}")
        target = REPO / expected
        check_repo_target(source, target)
        print("would copy" if dry_run else "copy", source, "->", target)
        print(f"covered by folder mapping {folder}; no ini line added")
        if not dry_run:
            copy_to_repo(source, target)
        return

    section = for_section or "all"
    if to in cfg[section]:
        sys.exit(f"{to} is already listed in [{section}] as {cfg[section][to]}")
    target = REPO / to
    check_repo_target(source, target)
    dest = ini_path(source)
    print("would copy" if dry_run else "copy", source, "->", target)
    print("would add" if dry_run else "add", f"{to} = {dest}", f"under [{section}]")
    if dry_run:
        return
    copy_to_repo(source, target)
    add_ini_line(to, dest, section)


def digest(path):
    if not path.is_file():
        return None
    mode = "x" if os.access(path, os.X_OK) else "-"
    return mode + hashlib.sha256(path.read_bytes()).hexdigest()


def is_within(path, base):
    try:
        path.relative_to(base)
        return True
    except ValueError:
        return False


def symlinked_dirs(dst, root):
    """Symlinked directories on the way to dst, highest first.

    Under $HOME every ancestor below $HOME is inspected; $HOME itself is
    never inspected. Paths elsewhere use the listed destination root.
    """
    home = Path.home()
    dirs = []
    p = dst.parent
    if is_within(dst, home):
        while p != home and p != p.parent and is_within(p, home):
            dirs.append(p)
            p = p.parent
        dirs.reverse()
    else:
        boundary = root if root != dst and is_within(dst, root) else dst.parent
        while True:
            dirs.append(p)
            if p == boundary or p == p.parent:
                break
            p = p.parent
        dirs.reverse()
    return [p for p in dirs if p != home and p.is_symlink()]


def resolves_into_repo(path):
    target = Path(os.path.realpath(path))
    return target == REPO or is_within(target, REPO)


def replaceable(path, root):
    """True if a symlinked directory path may be replaced by push -f."""
    if path == Path.home():
        return False
    if root is not None and (path == root or is_within(path, root)):
        return True
    return resolves_into_repo(path)


def blocked_symlinks(dst, root):
    return [p for p in symlinked_dirs(dst, root) if not replaceable(p, root)]


def classify(src, dst, base, root=None):
    if dst.is_symlink() or (root is not None and symlinked_dirs(dst, root)):
        return "symlinked"
    r, s = digest(src), digest(dst)
    if r == s:
        return "identical"
    if s is None:
        return "missing"
    if base == r:
        return "system-changed"
    if base == s:
        return "repo-changed"
    return "conflicted"


def save_link(path, backup):
    if backup is None:
        return
    keep = backup / "links" / path.relative_to(path.anchor)
    keep.parent.mkdir(parents=True, exist_ok=True)
    if keep.is_symlink() or keep.exists():
        keep.unlink()
    os.symlink(os.readlink(path), keep)


def copy_tree_contents(src, dst, skip=(), source_root=None):
    if source_root is None:
        source_root = src
    for entry in os.scandir(src):
        path = Path(entry.path)
        if path in skip:
            continue
        target = dst / entry.name
        if entry.is_symlink():
            raw = os.readlink(path)
            if os.path.isabs(raw):
                link = raw
            else:
                resolved = Path(os.path.normpath(os.path.join(path.parent, raw)))
                link = raw if is_within(resolved, source_root) else str(resolved)
            os.symlink(link, target)
        elif entry.is_dir(follow_symlinks=False):
            target.mkdir()
            copy_tree_contents(path, target, skip, source_root)
            try:
                shutil.copystat(path, target)
            except OSError:
                pass
        elif entry.is_file(follow_symlinks=False):
            shutil.copy2(path, target)


def materialize_symlink_dir(path, backup):
    """Replace directory symlink path with a real dir holding its contents."""
    target = Path(os.path.realpath(path))
    base = path.parent / f".{path.name}.dotsync-tmp"
    tmp, i = base, 0
    while tmp.exists() or tmp.is_symlink():
        i += 1
        tmp = Path(f"{base}-{i}")
    tmp.mkdir()
    try:
        if target.is_dir():
            copy_tree_contents(target, tmp, {
                tmp.resolve(), Path(os.path.abspath(path))})
            try:
                shutil.copystat(target, tmp)
            except OSError:
                pass
        save_link(path, backup)
        original = os.readlink(path)
        path.unlink()
        try:
            os.rename(tmp, path)
        except OSError:
            try:
                os.symlink(original, path)
            except OSError:
                pass
            raise
    except BaseException:
        if tmp.is_dir() and not tmp.is_symlink():
            shutil.rmtree(tmp, ignore_errors=True)
        raise


def copy(src, dst, backup, root=None):
    if root is not None:
        while True:
            links = symlinked_dirs(dst, root)
            if not links:
                break
            if not replaceable(links[0], root):
                raise OSError(f"refusing to replace symlink {links[0]}")
            materialize_symlink_dir(links[0], backup)
    dst.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp_name = tempfile.mkstemp(
        dir=dst.parent, prefix=f".{dst.name}.dotsync-tmp-")
    os.close(fd)
    tmp = Path(tmp_name)
    try:
        shutil.copyfile(src, tmp)
        if backup and (dst.exists() or dst.is_symlink()):
            keep = backup / dst.relative_to(dst.anchor)
            keep.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(dst, keep, follow_symlinks=False)  # keep links as links
        existed = dst.exists() and not dst.is_symlink()
        mode = (dst if existed else src).stat().st_mode & 0o777
        exe = 0o111 if os.access(src, os.X_OK) else 0
        os.chmod(tmp, (mode & ~0o111) | exe)
        os.replace(tmp, dst)
    except BaseException:
        try:
            tmp.unlink()
        except OSError:
            pass
        raise


def show_diff(src, dst):
    def lines(p):
        if not p.is_file():
            return []
        return p.read_text(errors="replace").splitlines(keepends=True)
    for line in difflib.unified_diff(lines(dst), lines(src), str(dst), str(src)):
        sys.stdout.write(line if line.endswith("\n") else line + "\n")
    if src.is_file() and dst.is_file() and src.read_bytes() == dst.read_bytes():
        print(f"{dst}: executable bit differs")


def main():
    ap = argparse.ArgumentParser(description=__doc__,
                                 formatter_class=argparse.RawDescriptionHelpFormatter,
                                 usage="%(prog)s {status,diff,push,pull,mask,unmask,add,purge} "
                                       "[arg ...] [-h|--help] [-n|--dry-run] "
                                       "[-f|--force] [-x|--exclude TEXT]")
    ap.add_argument("command",
                    choices=["status", "diff", "push", "pull",
                             "mask", "unmask", "add", "purge"])
    ap.add_argument("filter", nargs="*", metavar="arg",
                    help="path filter for status/diff/push/pull; "
                         "SYSTEM_PATH for add; NAME(s) to mask/unmask/purge "
                         "(ini keys, e.g. bat/config)")
    ap.add_argument("--to", metavar="REPO_PATH",
                    help="repo path for add, relative to the repo")
    ap.add_argument("--for", dest="for_section", choices=["linux", "macos"],
                    metavar="{linux,macos}",
                    help="ini section for add (default: all)")
    ap.add_argument("-n", "--dry-run", action="store_true",
                    help="show what push, pull or add would do, or what purge "
                         "would delete, without doing it")
    ap.add_argument("-f", "--force", action="store_true",
                    help="overwrite even if the other side would lose changes; "
                         "for purge, skip the confirmation prompt")
    ap.add_argument("-x", "--exclude", action="append", default=[], metavar="TEXT",
                    help="skip every path containing TEXT; "
                         "repeat the option for each TEXT")
    if len(sys.argv) == 1:
        return ap.print_help()
    args = ap.parse_intermixed_args()

    if args.command in ("mask", "unmask"):
        return set_masks(args.command == "mask", args.filter)
    if args.command == "add":
        if len(args.filter) != 1:
            ap.error("add takes exactly one SYSTEM_PATH")
        if not args.to:
            ap.error("add requires --to REPO_PATH")
        return add_entry(args.filter[0], args.to, args.for_section,
                         dry_run=args.dry_run)
    if args.command == "purge":
        return purge_entries(args.filter, force=args.force,
                             dry_run=args.dry_run)

    masks = load_masks()
    state = json.loads(STATE.read_text()) if STATE.exists() else {}
    backup = STATE_DIR / "backups" / time.strftime("%Y%m%d-%H%M%S")
    done = skipped = 0

    entries = load_entries()
    masked_names = set()
    for dst, (src, root) in entries.items():
        name = str(src.relative_to(REPO))
        if is_masked(name, masks):
            masked_names.add(name)
            if args.command == "status":
                print(f"{'masked':15} {name} <-> {dst}")
            continue
        if args.filter and not any(f in name or f in str(dst) for f in args.filter):
            continue
        if any(x in name or x in str(dst) for x in args.exclude):
            continue
        kind = classify(src, dst, state.get(str(dst)), root)
        if kind == "identical":
            state[str(dst)] = digest(src)
            continue
        label = f"{kind:15} {name} <-> {dst}"
        if args.command == "status":
            print(label)
        elif kind == "symlinked" and not (args.command == "push" and args.force):
            print("skip", label)
            skipped += 1
        elif (kind == "symlinked" and args.command == "push"
              and blocked_symlinks(dst, root)):
            print("skip", label)
            skipped += 1
        elif args.command == "diff":
            print(label)
            show_diff(src, dst)
        else:
            to_system = args.command == "push"
            safe = {"repo-changed", "missing"} if to_system else {"system-changed"}
            source, target = (src, dst) if to_system else (dst, src)
            if not source.is_file() or (kind not in safe and not args.force):
                print("skip", label)
                skipped += 1
                continue
            print("would copy" if args.dry_run else "copy", source, "->", target)
            if not args.dry_run:
                # git already versions the repo side; back up only system files
                try:
                    copy(source, target, backup if to_system else None,
                         root if to_system else None)
                except OSError as e:
                    print("skip", label, f"({e})")
                    skipped += 1
                    continue
                state[str(dst)] = digest(source)
                done += 1

    if args.command == "status":
        # Masks that currently cover nothing (entry missing on both sides,
        # or a typo): surface them so they don't linger unnoticed.
        for m in sorted(masks):
            if not any(is_masked(n, {m}) for n in masked_names):
                print(f"{'masked (unused)':15} {m}")

    if not args.dry_run:
        STATE_DIR.mkdir(parents=True, exist_ok=True)
        STATE.write_text(json.dumps(state, indent=1, sort_keys=True))
    if args.command in ("push", "pull"):
        print(f"{done} copied, {skipped} skipped")


if __name__ == "__main__":
    main()
