#!/usr/bin/env python3
"""Prune superseded Cargo artifacts across local checkouts."""
import argparse
import fcntl
import os
from pathlib import Path
import re
import stat
import subprocess
import tempfile
from datetime import datetime

GIB = 1 << 30
MIB = 1 << 20
TAG = b"Signature: 8a477f597d28d172789f06886806bc55"
LOCKS = (".cargo-lock", ".cargo-build-lock", ".cargo-artifact-lock")
EXCLUDED = {
    ".git", "node_modules", ".deps-cache", ".local", "tmp", ".tmp",
    "doc", "docs", "include", "web", "typescript", "cmake", "scripts", "test", "tests",
}


def children(directory):
    return (p for p in directory.iterdir()
            if not p.is_symlink() and p.is_dir() and p.name.lower() not in EXCLUDED)


def lock_paths(profile):
    return [profile / name for name in LOCKS if (profile / name).is_file()]


def profiles(directory):
    for child in children(directory):
        if (child / "CACHEDIR.TAG").exists():
            continue
        if lock_paths(child):
            yield child
        elif not child.name.lower().startswith("build"):
            yield from (profile for profile in children(child) if lock_paths(profile))


def cargo_target(directory):
    tag = directory / "CACHEDIR.TAG"
    if not tag.is_file():
        return False
    with tag.open("rb") as contents:
        if contents.readline(128).strip() != TAG:
            return False
    return (directory / ".rustc_info.json").is_file() or (
        not directory.name.lower().startswith("build") and any(profiles(directory))
    )


def discover(roots, max_depth, report):
    pending = [(root, 0) for root in roots]
    found = set()
    while pending:
        directory, depth = pending.pop()
        try:
            if directory.is_symlink() or not directory.is_dir():
                continue
            if cargo_target(directory):
                found.add(directory)
                if depth < max_depth and not directory.name.lower().startswith("build"):
                    found.update(child for child in children(directory) if cargo_target(child))
            elif depth < max_depth and not directory.name.lower().startswith("build"):
                pending.extend((child, depth + 1) for child in children(directory))
        except OSError as error:
            report(f"Discovery skipped {directory}: {error}")
    return sorted(found)


def busy(cargo_profiles):
    for profile in cargo_profiles:
        for lock in lock_paths(profile):
            try:
                with lock.open("rb") as handle:
                    fcntl.flock(handle, fcntl.LOCK_EX | fcntl.LOCK_NB)
            except (BlockingIOError, FileNotFoundError):
                return True
    return False


def size(directory):
    total = 0
    pending = [directory]
    while pending:
        with os.scandir(pending.pop()) as entries:
            for entry in entries:
                if entry.is_dir(follow_symlinks=False):
                    if not (Path(entry.path) / "CACHEDIR.TAG").is_file():
                        pending.append(entry.path)
                elif entry.is_file(follow_symlinks=False):
                    total += entry.stat(follow_symlinks=False).st_size
    return total


def format_size(count):
    if count >= GIB:
        return f"{count / GIB:.2f} GiB"
    if count >= MIB:
        return f"{count / MIB:.2f} MiB"
    return f"{count:,} B"


def prune(executable, cargo_profiles, preview=False):
    command = [str(executable), "autoprune", "--grace", "3600", *map(str, cargo_profiles)]
    if preview:
        command.append("--dry-run")
    result = subprocess.run(command, text=True, capture_output=True, check=True)
    if result.stderr.strip():
        raise RuntimeError(result.stderr.strip())
    if ": busy (" in result.stdout:
        return None, result.stdout.rstrip()
    match = re.search(r"^total: ([0-9.]+)\s*(B|KiB|MiB|GiB|TiB)$", result.stdout, re.MULTILINE)
    if not match:
        raise RuntimeError("Pruner did not report reclaimed size")
    units = ("B", "KiB", "MiB", "GiB", "TiB")
    return round(float(match[1]) * 1024 ** units.index(match[2])), result.stdout.rstrip()


def run(args, report):
    targets = discover(args.root, args.max_depth, report)
    report(f"Found {len(targets)} Cargo cache directories.")
    before = after = reclaimed = count = failures = 0
    for target in targets:
        if args.list_only:
            report(str(target))
            continue
        try:
            cargo_profiles = list(profiles(target))
            if not cargo_profiles:
                report(f"{target}: no Cargo profiles.")
                continue
            if busy(cargo_profiles):
                report(f"{target}: Cargo is busy. Deferred to the next pass.")
                continue
            initial = size(target)
            left = initial
            if initial >= args.trigger_bytes:
                estimate, _ = prune(args.pruner, cargo_profiles, preview=True)
                if estimate is None:
                    report(f"{target}: Cargo became busy. Deferred to the next pass.")
                elif estimate >= args.minimum_reclaim_bytes:
                    removed, output = prune(args.pruner, cargo_profiles)
                    report(output)
                    reclaimed += removed or 0
                    left = size(target)
            before += initial
            after += left
            count += 1
            report(f"{target}: {format_size(initial)} before, {format_size(left)} left.")
        except (OSError, RuntimeError, subprocess.CalledProcessError) as error:
            report(f"{target}: cleanup failed: {error}")
            failures += 1
    if not args.list_only:
        report(f"Measured {count}/{len(targets)} caches. Before: {format_size(before)}. "
               f"Reclaimed (pruner estimate): {format_size(reclaimed)}. Left: {format_size(after)}.")
    return int(failures > 0)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--pruner", type=Path, required=True)
    parser.add_argument("--root", type=Path, action="append")
    parser.add_argument("--max-depth", type=int, default=5)
    parser.add_argument("--trigger-bytes", type=int, default=8 * GIB)
    parser.add_argument("--minimum-reclaim-bytes", type=int, default=128 * MIB)
    parser.add_argument("--log-dir", type=Path, default=Path(tempfile.gettempdir()) / f"cargo-build-cache-{os.getuid()}")
    parser.add_argument("--list-only", action="store_true")
    args = parser.parse_args()
    args.root = args.root or [Path.home() / "src", Path.home() / ".codex/worktrees"]

    args.log_dir.mkdir(mode=0o700, parents=True, exist_ok=True)
    info = args.log_dir.lstat()
    if not stat.S_ISDIR(info.st_mode) or info.st_uid != os.getuid() or info.st_mode & 0o077:
        parser.error(f"log directory must be private and owned by this user: {args.log_dir}")

    with (args.log_dir / "run.lock").open("a") as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            return 0
        lines = [datetime.now().astimezone().isoformat(timespec="seconds")]

        def report(message):
            print(message, flush=True)
            lines.append(message)

        status = run(args, report)
        log = "\n".join(lines) + "\n"
        latest = args.log_dir / "last-run.tmp"
        latest.write_text(log, encoding="utf-8")
        latest.replace(args.log_dir / "last-run.txt")
        history = args.log_dir / "history.log"
        if history.exists() and history.stat().st_size >= MIB:
            history.replace(args.log_dir / "history.previous.log")
        with history.open("a", encoding="utf-8") as stream:
            stream.write(log + "\n")
    return status


if __name__ == "__main__":
    raise SystemExit(main())
