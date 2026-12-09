#!/usr/bin/env python3
"""Refresh the managed sccache config without interrupting running builds."""
import argparse
import importlib.util
from pathlib import Path
import platform

spec = importlib.util.spec_from_file_location("cache_configs", Path(__file__).with_name("install-cache-configs.py"))
cache_configs = importlib.util.module_from_spec(spec)
spec.loader.exec_module(cache_configs)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--home", type=Path, default=Path.home())
    parser.add_argument("--platform", choices=("windows", "linux", "macos"),
                        default={"Windows": "windows", "Linux": "linux", "Darwin": "macos"}.get(platform.system()))
    args = parser.parse_args()
    if not args.platform:
        parser.error("unsupported platform")
    cache_configs.install_sccache(Path(__file__).resolve().parent.parent, args.home.resolve(), args.platform)


if __name__ == "__main__":
    main()
