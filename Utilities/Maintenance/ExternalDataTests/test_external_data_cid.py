"""Tests for CID computation and verification in CMake/ExternalData.cmake."""

import importlib.util
import pathlib
import shutil
import subprocess

import pytest

ROOT = pathlib.Path(__file__).resolve().parents[3]
spec = importlib.util.spec_from_file_location(
    "ExternalData_cid", ROOT / "CMake" / "ExternalData_cid.py"
)
cid = importlib.util.module_from_spec(spec)
spec.loader.exec_module(cid)

MIB = 1 << 20
PATTERN = bytes(range(256)) * (MIB // 256)


class PatternStream:
    """Reads `size` bytes of PATTERN repeated, without holding them in memory."""

    def __init__(self, size):
        self.left = size

    def read(self, n):
        n = min(n, self.left, MIB)
        self.left -= n
        return PATTERN[:n]


# Expected values computed with `ipfs-car pack --no-wrap` 3.1.0.
@pytest.mark.parametrize(
    "size,expected",
    [
        (0, "bafkreihdwdcefgh4dqkjv67uzcmw7ojee6xedzdetojuzjevtenxquvyku"),
        (1, "bafkreidogqfzz75tpkmjzjke425xqcrmpcib2p5tg44hnbirumdbpl5adu"),
        (MIB, "bafkreih3xkzit57zjmsxg3cyxzdktfgeih6qevjmyybcguxd3bws7k34qm"),
        (MIB + 1, "bafybeidilpoket5zygjfcrvh76gvmez7iwgzmf55stwnofqxvprkyjlf7y"),
        (1024 * MIB, "bafybeig3oil6g67uoqh2qvlkuj6dwuguchiabk2niv7gl2den2qu2avhoa"),
        (1025 * MIB, "bafybeibpatjeml3hpj32mpypj7da6hr2jru7xt6kh74frywllaln33gxkq"),
    ],
)
def test_stream_cid_matches_ipfs_car(size, expected):
    assert cid.stream_cid(PatternStream(size)) == expected


def write_project(tmp_path, links, cmake_dir=ROOT / "CMake"):
    """A project fetching `links` ({name: (cid, good bytes)}) via a bad then a good store."""
    src = tmp_path / "src"
    (src / "data").mkdir(parents=True)
    for store in ("bad", "good"):
        (tmp_path / store / "CID").mkdir(parents=True)
    for name, (link, data) in links.items():
        (src / "data" / f"{name}.cid").write_text(link + "\n")
        (tmp_path / "good" / "CID" / link).write_bytes(data)
        (tmp_path / "bad" / "CID" / link).write_bytes(b"x" + data[1:])
    args = " ".join(f"DATA{{data/{name}}}" for name in links)
    (src / "CMakeLists.txt").write_text(
        f"""cmake_minimum_required(VERSION 3.28.3)
project(ExternalDataCIDTest NONE)
include("{(cmake_dir / 'ExternalData.cmake').as_posix()}")
set(ExternalData_URL_TEMPLATES
  "file:///{(tmp_path / 'bad').as_posix()}/%(algo)/%(hash)"
  "file:///{(tmp_path / 'good').as_posix()}/%(algo)/%(hash)")
set(ExternalData_OBJECT_STORES "{(tmp_path / 'store').as_posix()}")
ExternalData_Expand_Arguments(Data files {args})
ExternalData_Add_Target(Data)
"""
    )
    return src


def build(src, build_dir):
    generator = ["-G", "Ninja"] if shutil.which("ninja") else []
    subprocess.run(["cmake", "-S", src, "-B", build_dir, *generator], check=True)
    return subprocess.run(
        ["cmake", "--build", build_dir], capture_output=True, text=True
    )


@pytest.mark.skipif(not shutil.which("cmake"), reason="cmake not found")
def test_corrupt_download_falls_through_to_next_template(tmp_path):
    small = PATTERN[:1000]
    large = PATTERN + b"\0"
    links = {
        "small.bin": (cid.stream_cid(PatternStream(1000)), small),
        "large.bin": (cid.stream_cid(PatternStream(MIB + 1)), large),
    }
    src = write_project(tmp_path, links)
    result = build(src, tmp_path / "build")
    assert result.returncode == 0, result.stdout + result.stderr
    for name, (_, data) in links.items():
        assert (tmp_path / "build" / "data" / name).read_bytes() == data


@pytest.mark.skipif(not shutil.which("cmake"), reason="cmake not found")
def test_corrupt_download_fails_without_good_template(tmp_path):
    link = cid.stream_cid(PatternStream(MIB + 1))
    src = write_project(tmp_path, {"large.bin": (link, PATTERN + b"\0")})
    (tmp_path / "good" / "CID" / link).unlink()
    result = build(src, tmp_path / "build")
    assert result.returncode != 0
    assert "wrong hash CID=" in result.stdout + result.stderr


@pytest.mark.skipif(not shutil.which("cmake"), reason="cmake not found")
def test_helper_failure_fails_fetch(tmp_path):
    cmake_dir = tmp_path / "cmake"
    cmake_dir.mkdir()
    for name in ("ExternalData.cmake", "ExternalData_config.cmake.in"):
        shutil.copy(ROOT / "CMake" / name, cmake_dir)
    (cmake_dir / "ExternalData_cid.py").write_text(
        'import sys\nsys.exit("helper exploded")\n'
    )
    link = cid.stream_cid(PatternStream(MIB + 1))
    src = write_project(tmp_path, {"large.bin": (link, PATTERN + b"\0")}, cmake_dir)
    result = build(src, tmp_path / "build")
    output = result.stdout + result.stderr
    assert result.returncode != 0, output
    assert "helper exploded" in output, output
    assert not [p for p in (tmp_path / "store").rglob("*") if p.is_file()]
