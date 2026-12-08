import json
import os
from pathlib import Path
import shutil
import subprocess
import sys
import tomllib

import pytest

from zfogg_dotfiles.home_fixture import MARKER, ensure_fixture


ROOT = Path(__file__).resolve().parent.parent
FIXTURES = ROOT / "tests/fixtures/homedirs"
WINDOWS = os.name == "nt"
PLATFORM = "windows" if WINDOWS else ("macos" if sys.platform == "darwin" else "linux")


@pytest.fixture(scope="session")
def machine_home():
    return ensure_fixture(Path.home(), FIXTURES)


@pytest.fixture
def installer_repo(tmp_path):
    repo = tmp_path / "dotfiles"
    repo.mkdir()
    for name in ("install.sh", "install.ps1", ".profile", ".bashrc", ".hyper.js", ".ignore"):
        source = ROOT / name
        shutil.copy2(source, repo / name)
    for name in ("ccache", "gocachez", "sccache", "grep"):
        shutil.copytree(ROOT / ".config" / name, repo / ".config" / name, ignore=shutil.ignore_patterns(
            "*.local.conf", "*.local.toml", "ccache.conf", "config", "*.backup.*"
        ))
    shutil.copytree(ROOT / "scripts", repo / "scripts")
    for name in ("PowerShell", "WindowsPowerShell"):
        relative = Path("Documents") / name / "Microsoft.PowerShell_profile.ps1"
        (repo / relative).parent.mkdir(parents=True)
        shutil.copy2(ROOT / relative, repo / relative)
    return repo


@pytest.fixture(params=["fresh", "existing", "this-machine"])
def home(request, tmp_path):
    destination = tmp_path / "Fixture Home"
    if request.param == "fresh":
        shutil.copytree(FIXTURES / "fresh", destination, ignore=shutil.ignore_patterns(".gitkeep"))
        assert not any(destination.iterdir())
    elif request.param == "this-machine":
        source = request.getfixturevalue("machine_home")
        assert (source / MARKER).is_file()
        shutil.copytree(source, destination, ignore=shutil.ignore_patterns(MARKER))
    else:
        shutil.copytree(FIXTURES / request.param, destination)
    return destination


def run_installer(repo, home):
    env = dict(os.environ)
    for key in list(env):
        if key.startswith(("XDG_", "CCACHE_", "SCCACHE_", "CLAUDE_")) or key == "CODEX_HOME":
            del env[key]
    temp = home.parent / "Installer Temp"
    temp.mkdir(exist_ok=True)
    env.update(
        HOME=str(home), USERPROFILE=str(home), DOTFILES_PYTHON=sys.executable,
        TMPDIR=str(temp), TEMP=str(temp), TMP=str(temp),
        LOCALAPPDATA=str(home / "AppData/Local"), APPDATA=str(home / "AppData/Roaming"),
    )
    if WINDOWS:
        powershell = shutil.which("pwsh") or shutil.which("powershell")
        command = [powershell, "-NoProfile", "-NonInteractive", "-ExecutionPolicy", "Bypass",
                   "-File", str(repo / "install.ps1"), "-HomeDirectory", str(home), "-SkipBootstrap"]
    else:
        command = ["bash", str(repo / "install.sh"), "--skip-bootstrap"]
    subprocess.run(command, env=env, cwd=repo, check=True)


def backup_candidates(home, name):
    if WINDOWS:
        return list(home.glob(f".dotfiles-backup-*/{name}*"))
    if name == "grep":
        return list((home / ".config").glob("grep.backup.*"))
    return list(home.glob(f"{name}.backup.*"))


def test_install_links_and_backups(installer_repo, home):
    repo = installer_repo
    previous = {name: (home / name).read_bytes() for name in (".profile", ".bashrc") if (home / name).is_file()}
    old_ignore = home / ".config/grep/ignore"
    if old_ignore.is_file():
        previous["grep"] = old_ignore.read_bytes()

    run_installer(repo, home)
    assert (home / ".dotfiles").samefile(repo)
    for name in (".profile", ".bashrc", ".config/grep/ignore"):
        assert (home / name).samefile(repo / name)
    for name, content in previous.items():
        backups = backup_candidates(home, name)
        assert len(backups) == 1, (name, backups)
        original = backups[0] / "ignore" if name == "grep" else backups[0]
        assert original.read_bytes() == content

    if WINDOWS:
        ccache = home / "AppData/Local/ccache/ccache.conf"
        sccache = home / "AppData/Roaming/Mozilla/sccache/config/config"
        gocachez = home / "AppData/Roaming/gocachez/config.json"
        for name in ("PowerShell", "WindowsPowerShell"):
            relative = Path("Documents") / name / "Microsoft.PowerShell_profile.ps1"
            assert (home / relative).samefile(repo / relative)
    elif PLATFORM == "macos":
        ccache = home / "Library/Preferences/ccache/ccache.conf"
        sccache = home / "Library/Application Support/Mozilla.sccache/config"
        gocachez = home / "Library/Application Support/gocachez/config.json"
    else:
        ccache = home / ".config/ccache/ccache.conf"
        sccache = home / ".config/sccache/config"
        gocachez = home / ".config/gocachez/config.json"

    assert ccache.is_file() and not ccache.is_symlink()
    assert sccache.is_symlink() and sccache.resolve().name == f"config-{PLATFORM}.local.toml"
    assert gocachez.is_symlink() and gocachez.samefile(repo / ".config/gocachez/config.json")
    assert json.loads(gocachez.read_text(encoding="utf-8")) == {
        "maxSize": "16GiB", "maxAge": "7d", "verbose": False,
    }
    cc_text = ccache.read_text(encoding="utf-8")
    assert f'compression_level = {3 if PLATFORM == "macos" else 6}' in cc_text
    assert str(home / "src") in cc_text
    settings = tomllib.loads(sccache.read_text(encoding="utf-8"))
    assert settings["cache"]["disk"]["size"] == 16 * 2**30
    assert str(home / ".codex/worktrees") in settings["basedirs"]
    assert str(home / ".claude/worktrees") in settings["basedirs"]
    assert str(home.parent / "Installer Temp") in settings["basedirs"]
    assert "@BASE_DIRS@" not in cc_text

    run_installer(repo, home)
    for name in (".profile", ".bashrc", "grep"):
        assert len(backup_candidates(home, name)) == int(name in previous)
    assert not list(ccache.parent.glob("ccache.conf.backup.*"))
    assert not list(sccache.parent.glob("config.backup.*"))
    assert not list(gocachez.parent.glob("config.json.backup.*"))


def test_registered_worktrees_are_added_as_exact_roots(installer_repo, tmp_path):
    home = tmp_path / "Other Home"
    repository = home / "src/project"
    repository.mkdir(parents=True)
    git_env = dict(os.environ, GIT_CONFIG_NOSYSTEM="1", GIT_CONFIG_GLOBAL=os.devnull)
    subprocess.run(["git", "init", "-q", str(repository)], env=git_env, check=True)
    subprocess.run(
        ["git", "-C", str(repository), "-c", "user.name=Fixture", "-c",
         "user.email=fixture@example.invalid", "commit", "--no-gpg-sign", "--allow-empty", "-qm", "fixture"],
        env=git_env, check=True,
    )
    linked = [repository / ".claude/worktrees/probe", home / ".codex/worktrees/probe/project"]
    for checkout in linked:
        checkout.parent.mkdir(parents=True, exist_ok=True)
        subprocess.run(["git", "-C", str(repository), "worktree", "add", "-qd", str(checkout)], env=git_env, check=True)
    run_installer(installer_repo, home)
    locations = {
        "windows": "AppData/Roaming/Mozilla/sccache/config/config",
        "macos": "Library/Application Support/Mozilla.sccache/config",
        "linux": ".config/sccache/config",
    }
    with (home / locations[PLATFORM]).open("rb") as handle:
        settings = tomllib.load(handle)
    for checkout in [repository, *linked]:
        assert str(checkout) in settings["basedirs"]
