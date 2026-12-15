"""Tests for Testing/ContinuousIntegration/changed_modules.py."""

import importlib.util
import pathlib
import subprocess
import sys

import pytest

HERE = pathlib.Path(__file__).resolve().parent
spec = importlib.util.spec_from_file_location(
    "changed_modules", HERE / "changed_modules.py"
)
cm = importlib.util.module_from_spec(spec)
spec.loader.exec_module(cm)


def git(*args):
    subprocess.run(["git", *args], check=True, capture_output=True)


@pytest.fixture
def repo(tmp_path, monkeypatch):
    monkeypatch.chdir(tmp_path)
    # Set inside git hooks; would point these commands at the real repository.
    for var in ("GIT_DIR", "GIT_WORK_TREE", "GIT_INDEX_FILE"):
        monkeypatch.delenv(var, raising=False)
    modules = {
        "Core/Common": "itk_module(\n  ITKCommon\n  DEPENDS ITKVNL\n)",
        "Filtering/Smoothing": "itk_module(ITKSmoothing)",
        "Filtering/Extra": "itk_module(Extra EXCLUDE_FROM_DEFAULT)",
        "ThirdParty/ZLIB": "itk_module(ITKZLIB)",
    }
    for directory, text in modules.items():
        path = tmp_path / "Modules" / directory
        (path / "test").mkdir(parents=True)
        (path / "itk-module.cmake").write_text(text)
        (path / "test" / "a.cxx").write_text(f"// {directory}\n")
    (tmp_path / "CMakeLists.txt").write_text("")
    git("init", "-q")
    git("add", ".")
    git("-c", "user.name=t", "-c", "user.email=t@t", "commit", "-qm", "base")
    return tmp_path


def select(monkeypatch, capsys, *changed):
    for path in changed:
        pathlib.Path(path).write_text("changed")
    git("add", ".")
    git("-c", "user.name=t", "-c", "user.email=t@t", "commit", "-qm", "change")
    monkeypatch.setattr(sys, "argv", ["changed_modules.py", "HEAD^1"])
    cm.main()
    return capsys.readouterr().out.splitlines()


def test_changed_module_enabled_others_disabled(repo, monkeypatch, capsys):
    out = select(monkeypatch, capsys, "Modules/Core/Common/test/a.cxx")
    assert out == [
        "ITK_BUILD_DEFAULT_MODULES:BOOL=OFF",
        "ITKGroup_Core:BOOL=OFF",
        "BUILD_EXAMPLES:BOOL=OFF",
        "Module_ITKCommon:BOOL=ON",
        "Module_Extra:BOOL=OFF",
        "Module_ITKSmoothing:BOOL=OFF",
        "Module_ITKZLIB:BOOL=OFF",
    ]


def test_move_selects_both_modules(repo, monkeypatch, capsys):
    git("mv", "Modules/Core/Common/test/a.cxx", "Modules/Filtering/Smoothing/moved.cxx")
    out = select(monkeypatch, capsys)
    assert "Module_ITKCommon:BOOL=ON" in out
    assert "Module_ITKSmoothing:BOOL=ON" in out


@pytest.mark.parametrize(
    "changed",
    [
        ("CMakeLists.txt", "Modules/Core/Common/test/a.cxx"),
        ("Modules/Filtering/Extra/test/a.cxx",),
        ("Modules/ThirdParty/ZLIB/test/a.cxx",),
        ("README.md",),
    ],
)
def test_full_build_prints_nothing(repo, monkeypatch, capsys, changed):
    assert select(monkeypatch, capsys, *changed) == []
