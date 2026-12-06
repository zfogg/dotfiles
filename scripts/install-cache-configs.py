"""Install the compiler cache configurations in their native user locations."""

import argparse
import datetime
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import tempfile


def environment_path(name, fallback):
    value = os.environ.get(name)
    return Path(value) if value and Path(value).is_absolute() else fallback


def repos_below(directory, depth):
    if not directory.is_dir() or directory.is_symlink():
        return
    if (directory / ".git").exists():
        yield directory
    elif depth:
        for child in sorted(directory.iterdir()):
            if not child.name.startswith("."):
                yield from repos_below(child, depth - 1)


def worktree_paths(repo):
    if not shutil.which("git"):
        return
    command = ["git", "-C", str(repo), "worktree", "list", "--porcelain"]
    result = subprocess.run(command + ["-z"], capture_output=True, check=False)
    if result.returncode == 0:
        fields = result.stdout.split(b"\0")
    else:
        # Older Git versions support porcelain worktree listings without NUL delimiters.
        result = subprocess.run(command, capture_output=True, check=False)
        fields = result.stdout.splitlines()
    if result.returncode == 0:
        for field in fields:
            if field.startswith(b"worktree "):
                tree = Path(os.fsdecode(field[9:]))
                if tree.is_dir():
                    yield tree


def base_paths(platform, home):
    codex = environment_path("CODEX_HOME", home / ".codex") / "worktrees"
    claude = environment_path("CLAUDE_CONFIG_DIR", home / ".claude") / "worktrees"
    sources = [home / name for name in ("src", "src.tmp", "temp")]
    parents = sources + [codex, claude]
    if platform == "windows":
        local_data = environment_path("LOCALAPPDATA", home / "AppData/Local")
        parents += [environment_path("SystemRoot", Path("C:/Windows")) / "Temp", local_data / "Temp"]
    else:
        parents += [Path("/tmp")]
        if platform == "macos":
            parents += [Path("/private/tmp")]
            if Path("/Volumes/Euka").is_mount():
                parents += [Path("/Volumes/Euka")]
    for variable in ("TMPDIR", "TEMP", "TMP"):
        if value := os.environ.get(variable):
            parents.append(Path(value))

    paths = list(parents)
    for directory in sources + [codex]:
        for repo in repos_below(directory, 3):
            paths.extend([repo, repo / ".claude/worktrees"])
            paths.extend(worktree_paths(repo))

    unique = {}
    for path in paths:
        if path.is_absolute() and path != Path(path.anchor):
            key = os.path.normcase(os.path.normpath(path))
            unique[key] = str(path)
    return list(unique.values())


def ccache_has_path_list():
    binary = shutil.which("ccache")
    if binary is None:
        return False
    result = subprocess.run([binary, "--version"], capture_output=True, text=True, check=False)
    match = re.search(r"ccache version (\d+)\.(\d+)", result.stdout)
    return bool(match and tuple(map(int, match.groups())) >= (4, 14))


def destinations(platform, home):
    xdg = environment_path("XDG_CONFIG_HOME", home / ".config")
    legacy = home / ".ccache"
    if platform == "windows":
        local = environment_path("LOCALAPPDATA", home / "AppData/Local")
        roaming = environment_path("APPDATA", home / "AppData/Roaming")
        ccache_dir = local / "ccache"
        sccache_dir = roaming / "Mozilla/sccache/config"
    elif platform == "macos":
        ccache_dir = environment_path("XDG_CONFIG_HOME", home / "Library/Preferences") / "ccache"
        sccache_dir = home / "Library/Application Support/Mozilla.sccache"
    else:
        ccache_dir = xdg / "ccache"
        sccache_dir = xdg / "sccache"

    # An existing legacy directory takes precedence on ccache releases that support it.
    ccache_link = environment_path("CCACHE_CONFIGPATH", ccache_dir / "ccache.conf")
    if "CCACHE_CONFIGPATH" not in os.environ:
        if cache_dir := os.environ.get("CCACHE_DIR"):
            directory = Path(cache_dir)
            if directory.is_absolute():
                ccache_link = directory / "ccache.conf"
        elif legacy.is_dir():
            ccache_link = legacy / "ccache.conf"

    sccache_link = environment_path("SCCACHE_CONF", sccache_dir / "config")
    return ccache_dir, ccache_link, sccache_link


def replace_text(path, content):
    if path.is_symlink():
        raise RuntimeError(f"Refusing to overwrite a generated file through a symlink: {path}")
    if path.is_file() and path.read_text(encoding="utf-8") == content:
        return
    path.parent.mkdir(parents=True, exist_ok=True)
    with tempfile.NamedTemporaryFile(
        mode="w", encoding="utf-8", newline="\n", dir=path.parent, delete=False
    ) as temp:
        pending = Path(temp.name)
        temp.write(content)
    try:
        pending.replace(path)
    finally:
        pending.unlink(missing_ok=True)


def ensure_link(link, target):
    if link.resolve() == target.resolve():
        return
    link.parent.mkdir(parents=True, exist_ok=True)
    backup = None
    if os.path.lexists(link):
        stamp = datetime.datetime.now().strftime("%Y%m%d_%H%M%S_%f")
        backup = link.with_name(f"{link.name}.backup.{stamp}")
        link.rename(backup)
    try:
        link.symlink_to(target.name if target.parent == link.parent else target)
    except OSError:
        if backup is not None:
            backup.rename(link)
        raise


def install(repo, home, platform):
    paths = base_paths(platform, home)
    separator = ";" if platform == "windows" else ":"
    ccache_paths = [path for path in paths if separator not in path] if ccache_has_path_list() else [
        str(home / "src")
    ]
    ccache_dir, ccache_link, sccache_link = destinations(platform, home)
    ccache = f"ccache-{platform}.conf"
    sccache = f"config-{platform}.toml"
    ccache_template = (repo / ".config/ccache" / ccache).read_text(encoding="utf-8")
    sccache_template = (repo / ".config/sccache" / sccache).read_text(encoding="utf-8")
    ccache_target = ccache_dir / ccache.replace(".conf", ".local.conf")
    sccache_target = sccache_link.with_name(sccache.replace(".toml", ".local.toml"))
    replace_text(ccache_target, ccache_template.replace("base_dir =", f"base_dir = {separator.join(ccache_paths)}"))
    replace_text(sccache_target, sccache_template.replace("basedirs = []", f"basedirs = {json.dumps(paths)}"))
    ensure_link(ccache_dir / "ccache.conf", ccache_target)
    ensure_link(ccache_link, ccache_target)
    ensure_link(sccache_link, sccache_target)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("platform", choices=["windows", "linux", "macos"])
    parser.add_argument("home", type=Path)
    args = parser.parse_args()
    install(Path(__file__).resolve().parent.parent, args.home.resolve(), args.platform)
