#!/usr/bin/env python3
"""Install the Unix per-user sccache root refresh scheduler."""
import importlib.util
import os
from pathlib import Path
import platform
import shutil
import subprocess
import sys

spec = importlib.util.spec_from_file_location("scheduler", Path(__file__).with_name("install-cargo-build-cache.py"))
scheduler = importlib.util.module_from_spec(spec)
spec.loader.exec_module(scheduler)
scheduler.UNIT = "dotfiles-sccache-roots"
scheduler.LABEL = "gg.zfo.sccache-roots"

worker = Path(__file__).with_name("refresh-sccache-roots.py").resolve()
arguments = [sys.executable, worker]
subprocess.run(arguments, check=True)
if platform.system() == "Linux" and shutil.which("systemctl"):
    config = Path(os.environ.get("XDG_CONFIG_HOME") or Path.home() / ".config")
    scheduler.install_linux(arguments, config / "systemd/user", "Refresh sccache checkout roots")
elif platform.system() == "Darwin":
    scheduler.install_macos(arguments, Path.home() / "Library/LaunchAgents/gg.zfo.sccache-roots.plist",
                            f"gui/{os.getuid()}")
else:
    print("sccache roots refreshed; no supported user scheduler found.")
