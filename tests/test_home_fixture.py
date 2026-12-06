import os
from pathlib import Path
import socket
import tempfile

import pytest

from zfogg_dotfiles import home_fixture


def write(home, name, content):
    path = home / name
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(content)
    return path


def test_generator_only_copies_safe_text_and_keeps_home(tmp_path):
    home = tmp_path / "home"
    home.mkdir()
    original = {
        ".profile": b"# Personal defaults\nexport EDITOR=vim\n",
        ".config/grep/ignore": "cache-\xe9/\n".encode(),
        ".editorconfig": b"root = true\n",
        ".bashrc": b"export GITHUB_TOKEN=test-token-not-for-fixture\n",
        ".zshenv": b"\xff\xfe invalid",
        ".ignore": b"0\x00binary",
        ".gitignore": b"z" * (home_fixture.MAX_BYTES + 1),
        ".config/ripgrep/config": b"option",
        ".ssh/id_ed25519": b"private SSH fixture",
        ".gnupg/data": b"GPG fixture",
        ".dotfiles/.config/grep/ignore": b"recursive",
        ".config/sccache/cache/large": b"cache",
        ".config/zsh/deep/not-copied": b"four levels",
        "Music/song.mp3": b"music",
        "Pictures/Photos Library.photoslibrary/item": b"photo",
        "Library/Application Support/example/item": b"application data",
    }
    for name, content in original.items():
        write(home, name, content)
    (home / ".config/ripgrep/.git").mkdir()
    if os.name != "nt":
        write(home, ".vimrc", b"set number\n").chmod(0o755)
    (home / ".config/ccache").mkdir()
    (home / ".config/ccache/ccache.conf").symlink_to(home / ".ssh/id_ed25519")

    fixture = home_fixture.ensure_fixture(home, tmp_path / "fixtures")
    assert (fixture / home_fixture.MARKER).is_file()
    assert {path.relative_to(fixture).as_posix() for path in fixture.rglob("*") if path.is_file()} == {
        home_fixture.MARKER, ".profile", ".config/grep/ignore", ".editorconfig"
    }
    assert not (fixture / ".config/ripgrep").exists()
    for name in (".profile", ".config/grep/ignore", ".editorconfig"):
        assert (fixture / name).read_bytes() == original[name]
    for name, content in original.items():
        assert (home / name).read_bytes() == content
    assert home_fixture.ensure_fixture(home, fixture.parent) == fixture


def test_incomplete_fixture_is_rebuilt(tmp_path):
    home = tmp_path / "home"
    home.mkdir()
    write(home, ".profile", b"export EDITOR=vi\n")
    fixture = tmp_path / "fixtures/this-machine"
    fixture.mkdir(parents=True)
    write(fixture, "leftover", b"incomplete")
    result = home_fixture.ensure_fixture(home, fixture.parent)
    assert result == fixture
    assert (result / home_fixture.MARKER).is_file()
    assert not (result / "leftover").exists()
    assert (result / ".profile").read_bytes() == (home / ".profile").read_bytes()


def test_failure_retries_then_hard_errors(tmp_path, monkeypatch):
    home = tmp_path / "home"
    home.mkdir()
    parent = tmp_path / "fixtures"
    attempts = []

    def fail(source, destination):
        attempts.append(destination)
        write(destination, "partial", b"in progress")
        raise OSError("simulated write failure")

    monkeypatch.setattr(home_fixture, "populate", fail)
    with pytest.raises(RuntimeError, match="failed on retry"):
        home_fixture.ensure_fixture(home, parent)
    assert len(attempts) == 2
    assert not (parent / "this-machine" / home_fixture.MARKER).exists()
    with pytest.raises(RuntimeError, match="failed on retry"):
        home_fixture.ensure_fixture(home, parent)
    assert len(attempts) == 3


def test_never_deletes_a_link_to_another_home(tmp_path):
    real = tmp_path / "home"
    real.mkdir()
    sentinel = write(real, ".profile", b"export EDITOR=vi\n")
    parent = tmp_path / "fixtures"
    parent.mkdir()
    (parent / "this-machine").symlink_to(real, target_is_directory=True)
    with pytest.raises(RuntimeError, match="Unsafe"):
        home_fixture.ensure_fixture(real, parent)
    assert sentinel.is_file()


@pytest.mark.skipif(not hasattr(socket, "AF_UNIX") or os.name == "nt",
                    reason="Unix domain socket fixture")
def test_socket_is_ignored(tmp_path):
    with tempfile.TemporaryDirectory(dir="/tmp") as directory, socket.socket(socket.AF_UNIX) as server:
        home = Path(directory)
        server.bind(str(home / ".profile"))
        fixture = home_fixture.ensure_fixture(home, tmp_path / "f")
        assert not (fixture / ".profile").exists()
