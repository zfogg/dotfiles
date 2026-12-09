"""Install the compiler cache configurations in their native user locations."""

import argparse
from concurrent.futures import ThreadPoolExecutor
import datetime
import json
import os
from pathlib import Path
import shutil
import subprocess
import tempfile


def environment_path(name, fallback):
    value = os.environ.get(name)
    return Path(value) if value and Path(value).is_absolute() else fallback


def repos_below(directory, depth):
    if not directory.is_dir() or directory.is_symlink() or getattr(directory, "is_junction", lambda: False)():
        return
    if (directory / ".git").exists():
        yield directory
    elif depth is None or depth:
        try:
            children = sorted(directory.iterdir())
        except OSError:
            return
        for child in children:
            if not child.name.startswith(".") and child.name not in {"node_modules", "target", "build", "vendor"}:
                yield from repos_below(child, None if depth is None else depth - 1)


def worktree_paths(repo):
    if not shutil.which("git"):
        return
    command = ["git", "-C", str(repo), "worktree", "list", "--porcelain"]
    # pythonw has no console, so Git would otherwise create a visible console
    # for every repository when the scheduled refresh runs on Windows.
    options = {"capture_output": True, "check": False}
    if os.name == "nt":
        options["creationflags"] = subprocess.CREATE_NO_WINDOW
    result = subprocess.run(command + ["-z"], **options)
    if result.returncode == 0:
        fields = result.stdout.split(b"\0")
    else:
        # Older Git versions support porcelain worktree listings without NUL delimiters.
        result = subprocess.run(command, **options)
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
    repos = [repo for directory in sources + [codex]
             for repo in repos_below(directory, None if directory == home / "src" else 3)]
    # Git process startup dominates the refresh; keep the number of simultaneous
    # processes bounded while preserving the original order of the generated config.
    with ThreadPoolExecutor(max_workers=min(16, os.cpu_count() or 1)) as pool:
        for repo, trees in zip(repos, pool.map(lambda repo: list(worktree_paths(repo)), repos)):
            paths.extend([repo, repo / ".claude/worktrees"])
            paths.extend(trees)

    unique = {}
    for path in paths:
        if path.is_absolute() and path != Path(path.anchor):
            key = os.path.normcase(os.path.normpath(path))
            unique[key] = str(path)
    return list(unique.values())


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
    ccache_config = environment_path("CCACHE_CONFIGPATH", ccache_dir / "ccache.conf")
    if "CCACHE_CONFIGPATH" not in os.environ:
        if cache_dir := os.environ.get("CCACHE_DIR"):
            directory = Path(cache_dir)
            if directory.is_absolute():
                ccache_config = directory / "ccache.conf"
        elif legacy.is_dir():
            ccache_config = legacy / "ccache.conf"

    sccache_link = environment_path("SCCACHE_CONF", sccache_dir / "config")
    return ccache_dir, ccache_config, sccache_link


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


def backup_config(path):
    if os.path.lexists(path):
        stamp = datetime.datetime.now().strftime("%Y%m%d_%H%M%S_%f")
        backup = path.with_name(f"{path.name}.backup.{stamp}")
        path.rename(backup)
        return backup
    return None


def ensure_link(link, target):
    if link.resolve() == target.resolve():
        return
    link.parent.mkdir(parents=True, exist_ok=True)
    backup = backup_config(link)
    try:
        link.symlink_to(target.name if target.parent == link.parent else target)
    except OSError:
        if backup is not None:
            backup.rename(link)
        raise


def install_ccache(repo, home, platform):
    ccache_dir, ccache_config, _ = destinations(platform, home)
    template = repo / ".config/ccache" / f"ccache-{platform}.conf"
    content = template.read_text(encoding="utf-8").replace("base_dir =", f"base_dir = {home / 'src'}")
    encoded = content.encode("utf-8")
    for path in (ccache_dir / "ccache.conf", ccache_config):
        if not path.is_symlink() and path.is_file() and path.read_bytes() == encoded:
            continue
        backup = backup_config(path)
        try:
            replace_text(path, content)
        except OSError:
            if backup is not None:
                backup.rename(path)
            raise


def install_gocachez(repo, home, platform):
    if platform == "windows":
        config_home = environment_path("APPDATA", home / "AppData/Roaming")
    elif platform == "macos":
        config_home = home / "Library/Application Support"
    else:
        config_home = environment_path("XDG_CONFIG_HOME", home / ".config")
    ensure_link(config_home / "gocachez/config.json", repo / ".config/gocachez/config.json")


def install_sccache(repo, home, platform):
    paths = base_paths(platform, home)
    _, _, sccache_link = destinations(platform, home)
    sccache = f"config-{platform}.toml"
    sccache_template = (repo / ".config/sccache" / sccache).read_text(encoding="utf-8")
    sccache_target = sccache_link.with_name(sccache.replace(".toml", ".local.toml"))
    content = sccache_template.replace("basedirs = []", f"basedirs = {json.dumps(paths)}")
    if platform == "windows":
        local = environment_path("LOCALAPPDATA", home / "AppData/Local")
        cache_dir = local / "Mozilla/sccache/cache"
    elif platform == "macos":
        cache_dir = home / "Library/Caches/Mozilla.sccache"
    else:
        cache_dir = environment_path("XDG_CACHE_HOME", home / ".cache") / "sccache"
    content = content.replace("[cache.disk]", f"[cache.disk]\ndir = {json.dumps(str(cache_dir))}")
    replace_text(sccache_target, content)
    ensure_link(sccache_link, sccache_target)


def install(repo, home, platform):
    install_ccache(repo, home, platform)
    install_gocachez(repo, home, platform)
    install_sccache(repo, home, platform)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("platform", choices=["windows", "linux", "macos"])
    parser.add_argument("home", type=Path)
    args = parser.parse_args()
    install(Path(__file__).resolve().parent.parent, args.home.resolve(), args.platform)
