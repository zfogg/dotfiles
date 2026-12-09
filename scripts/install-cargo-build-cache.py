#!/usr/bin/env python3
"""Install or uninstall the per-user Unix Cargo build cache scheduler."""
import argparse
import json
import os
from pathlib import Path
import platform
import plistlib
import shutil
import subprocess
import sys
import tempfile

VERSION = "0.1.2"
UNIT = "dotfiles-cargo-build-cache"
LABEL = "gg.zfo.cargo-build-cache"


def command(*args, check=True, quiet=False):
    return subprocess.run(args, check=check, stdout=subprocess.DEVNULL if quiet else None,
                          stderr=subprocess.DEVNULL if quiet else None)


def available(*args):
    return command(*args, check=False, quiet=True).returncode == 0


def pruner(state):
    installed = shutil.which("cargo-autoprune")
    managed = state / "bin/cargo-autoprune"
    for candidate in (managed, Path(installed) if installed else None):
        if candidate and candidate.is_file():
            result = subprocess.run([candidate, "--version"], text=True, capture_output=True)
            if result.returncode == 0 and result.stdout.strip() == f"cargo-autoprune {VERSION}":
                return candidate
    cargo = shutil.which("cargo")
    if cargo is None:
        return None
    subprocess.run([cargo, "install", "cargo-autoprune", "--version", f"={VERSION}",
                    "--locked", "--root", state], cwd=state, check=True)
    return managed


def systemd_args(arguments):
    return " ".join(json.dumps(str(arg).replace("%", "%%").replace("$", "$$"), ensure_ascii=False)
                    for arg in arguments)


def install_linux(arguments, unit_dir, description="Prune stale Cargo build artifacts"):
    unit_dir.mkdir(parents=True, exist_ok=True)
    (unit_dir / f"{UNIT}.service").write_text(
        f"[Unit]\nDescription={description}\n\n"
        f"[Service]\nType=oneshot\nExecStart={systemd_args(arguments)}\nTimeoutStartSec=25min\n",
        encoding="utf-8",
    )
    (unit_dir / f"{UNIT}.timer").write_text(
        f"[Unit]\nDescription=Periodically {description.lower()}\n\n"
        "[Timer]\nOnStartupSec=30s\nOnUnitInactiveSec=15min\n\n"
        "[Install]\nWantedBy=timers.target\n", encoding="utf-8",
    )
    if not available("systemctl", "--user", "show-environment"):
        wants = unit_dir / "timers.target.wants"
        wants.mkdir(exist_ok=True)
        link = wants / f"{UNIT}.timer"
        if not link.is_symlink():
            link.symlink_to(f"../{UNIT}.timer")
        print("Installed the systemd user timer. It will start at the next user session.")
        return
    command("systemctl", "--user", "daemon-reload")
    command("systemctl", "--user", "enable", "--now", f"{UNIT}.timer")
    command("systemctl", "--user", "start", "--no-block", f"{UNIT}.service")


def install_macos(arguments, path, domain):
    path.parent.mkdir(parents=True, exist_ok=True)
    contents = plistlib.dumps({
        "Label": LABEL,
        "ProgramArguments": [str(arg) for arg in arguments],
        "RunAtLoad": True,
        "StartInterval": 900,
    })
    loaded = available("launchctl", "print", f"{domain}/{LABEL}")
    if loaded and path.is_file() and path.read_bytes() == contents:
        return
    if loaded:
        command("launchctl", "bootout", f"{domain}/{LABEL}")
    path.write_bytes(contents)
    if not available("launchctl", "print", domain):
        print("Installed LaunchAgent. It will start at the next graphical sign-in.")
        return
    command("launchctl", "enable", f"{domain}/{LABEL}")
    command("launchctl", "bootstrap", domain, path)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--uninstall", action="store_true")
    args = parser.parse_args()
    home = Path.home()
    data = Path(os.environ.get("XDG_DATA_HOME") or home / ".local/share")
    config = Path(os.environ.get("XDG_CONFIG_HOME") or home / ".config")
    state = data / "dotfiles/cargo-build-cache"
    unit_dir = config / "systemd/user"
    agent = home / "Library/LaunchAgents" / f"{LABEL}.plist"
    domain = f"gui/{os.getuid()}"
    system = platform.system()
    if system not in {"Linux", "Darwin"} or (system == "Linux" and not shutil.which("systemctl")):
        print("Cargo build cache cleanup requires systemd on Linux or launchd on macOS.")
        return

    if args.uninstall:
        if system == "Linux":
            online = available("systemctl", "--user", "show-environment")
            if online and (unit_dir / f"{UNIT}.timer").exists():
                command("systemctl", "--user", "disable", "--now", f"{UNIT}.timer")
                command("systemctl", "--user", "stop", f"{UNIT}.service")
            (unit_dir / f"timers.target.wants/{UNIT}.timer").unlink(missing_ok=True)
            for extension in ("timer", "service"):
                (unit_dir / f"{UNIT}.{extension}").unlink(missing_ok=True)
            if online:
                command("systemctl", "--user", "daemon-reload")
        else:
            if available("launchctl", "print", f"{domain}/{LABEL}"):
                command("launchctl", "bootout", f"{domain}/{LABEL}")
            agent.unlink(missing_ok=True)
        if state.exists():
            shutil.rmtree(state)
        print("Removed the Cargo build cache job and its managed files.")
        return

    if not shutil.which("cargo") and not shutil.which("cargo-autoprune") and not (state / "bin/cargo-autoprune").is_file():
        print("Skipping Cargo build cache cleanup until Cargo is installed.")
        return

    state.mkdir(parents=True, exist_ok=True)
    executable = pruner(state)
    if executable is None:
        raise SystemExit(f"Install Cargo to provision cargo-autoprune {VERSION}.")
    worker = state / "prune.py"
    incoming = worker.with_suffix(".tmp")
    shutil.copyfile(Path(__file__).with_name("prune-cargo-build-cache.py"), incoming)
    incoming.replace(worker)
    temporary = Path(tempfile.gettempdir())
    if system == "Darwin" and not os.environ.get("TMPDIR"):
        result = subprocess.run(["getconf", "DARWIN_USER_TEMP_DIR"], text=True, capture_output=True)
        if result.returncode == 0 and result.stdout.strip():
            temporary = Path(result.stdout.strip())
    logs = temporary / f"cargo-build-cache-{os.getuid()}"
    arguments = [sys.executable, worker, "--pruner", executable, "--log-dir", logs]
    if system == "Linux":
        install_linux(arguments, unit_dir)
    else:
        install_macos(arguments, agent, domain)
    print(f"Cargo build cache logs: {logs}")


if __name__ == "__main__":
    main()
