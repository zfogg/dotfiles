"""Build a small, local-only home fixture from safe portions of a real home."""

import argparse
import os
from pathlib import Path
import re
import shutil
import stat
import unicodedata


MARKER = ".completed"
MAX_BYTES = 1_000_000
ROOT_FILES = {
    ".bashrc", ".editorconfig", ".gitattributes", ".gitignore", ".ignore",
    ".inputrc", ".profile", ".vimrc", ".zshenv", ".zshrc",
}
CONFIG_DIRS = {"ccache", "grep", "nvim", "ripgrep", "sccache", "zsh"}
CONFIG_FILES = {
    ("ccache", "ccache.conf"),
    ("grep", "ignore"),
    ("ripgrep", "config"),
}
DOCUMENT_DIRS = {"PowerShell", "WindowsPowerShell"}
CREDENTIAL = re.compile(
    r"(?i)secret|token|passw|credential|authorization|api.?key|private[ -]?key|"
    r"cookie|Bearer\s|://[^/\s]+@|[A-Za-z0-9+/=_-]{32,}"
)
SHELL_LINE = re.compile(
    r"[ \t]*(?:#(?:[ \t][A-Za-z0-9 .,'()/-]{0,72})?|"
    r"(?:export[ \t]+)?(?:EDITOR|VISUAL|PAGER|LANG|LC_ALL|TERM)=[A-Za-z0-9_.-]{1,32})?[ \t]*"
)


def allowed(rel, directory):
    parts = rel.parts
    if not 1 <= len(parts) <= 3:
        return False
    if parts[0] == ".config":
        return (directory and (len(parts) == 1 or parts[1] in CONFIG_DIRS)) or parts[1:] in CONFIG_FILES
    if parts[0] == "Documents":
        return directory and (len(parts) == 1 or parts[1] in DOCUMENT_DIRS)
    if parts[0] in {".vim", ".zsh"}:
        return directory and len(parts) <= 2
    return not directory and len(parts) == 1 and parts[0] in ROOT_FILES


def safe_text(path, attrs):
    if attrs.st_mode & 0o111 or attrs.st_size > MAX_BYTES:
        return None
    flags = os.O_RDONLY | getattr(os, "O_BINARY", 0) | getattr(os, "O_NOFOLLOW", 0)
    with os.fdopen(os.open(path, flags), "rb") as source:
        opened = os.fstat(source.fileno())
        if (opened.st_dev, opened.st_ino) != (attrs.st_dev, attrs.st_ino):
            return None
        data = source.read(MAX_BYTES + 1)
    if len(data) > MAX_BYTES or any(byte < 32 and byte not in (9, 10, 13) for byte in data):
        return None
    try:
        text = data.decode("utf-8", errors="strict")
    except UnicodeDecodeError:
        return None
    if any(unicodedata.category(char) in {"Cc", "Cf"} and char not in "\r\n\t" for char in text):
        return None
    if CREDENTIAL.search(text):
        return None
    if path.name in {".profile", ".bashrc", ".zshrc", ".zshenv"}:
        if any(not SHELL_LINE.fullmatch(line) for line in text.splitlines()):
            return None
    return data


def populate(home, destination, rel=Path()):
    for path in sorted((home / rel).iterdir()):
        child = rel / path.name
        if len(child.parts) > 3 or path.is_symlink() or path.is_junction():
            continue
        attrs = path.lstat()
        directory = stat.S_ISDIR(attrs.st_mode)
        if not allowed(child, directory):
            continue
        target = destination / child
        if directory:
            if os.path.lexists(path / ".git"):
                continue
            target.mkdir()
            if len(child.parts) < 3:
                populate(home, destination, child)
        elif stat.S_ISREG(attrs.st_mode):
            data = safe_text(path, attrs)
            if data is not None:
                target.write_bytes(data)


def ensure_fixture(home, fixture_parent):
    home = home.resolve(strict=True)
    fixture_parent.mkdir(parents=True, exist_ok=True)
    parent = fixture_parent.resolve(strict=True)
    fixture = parent / "this-machine"
    if fixture.is_symlink() or fixture.is_junction() or home.is_relative_to(fixture):
        raise RuntimeError(f"Unsafe generated fixture directory: {fixture}")
    if fixture.exists() and not fixture.is_dir():
        raise RuntimeError(f"Generated fixture path is not a directory: {fixture}")
    marker = fixture / MARKER
    if marker.is_file() and not marker.is_symlink():
        return fixture

    # An existing unfinished directory already counts as the first failed attempt.
    attempts = 1 if fixture.exists() else 2
    for attempt in range(attempts):
        try:
            if fixture.exists():
                if fixture.resolve(strict=True).parent != parent or fixture.is_junction():
                    raise RuntimeError(f"Unsafe generated fixture directory: {fixture}")
                shutil.rmtree(fixture)
            fixture.mkdir()
            populate(home, fixture)
            marker.write_text("complete\n", encoding="utf-8")
            return fixture
        except OSError as error:
            if attempt + 1 == attempts:
                raise RuntimeError("Home fixture generation failed on retry") from error
    raise AssertionError("unreachable")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--home", type=Path, default=Path.home())
    parser.add_argument("--fixture-parent", type=Path, default=Path("tests/fixtures/homedirs"))
    args = parser.parse_args()
    ensure_fixture(args.home, args.fixture_parent)


if __name__ == "__main__":
    main()
