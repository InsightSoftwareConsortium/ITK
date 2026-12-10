#!/usr/bin/env python3
# ==========================================================================
#
#   Copyright NumFOCUS
#
#   Licensed under the Apache License, Version 2.0 (the "License");
#   you may not use this file except in compliance with the License.
#   You may obtain a copy of the License at
#
#          https://www.apache.org/licenses/LICENSE-2.0.txt
#
#   Unless required by applicable law or agreed to in writing, software
#   distributed under the License is distributed on an "AS IS" BASIS,
#   WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
#   See the License for the specific language governing permissions and
#   limitations under the License.
#
# ==========================================================================*/
"""Cache SWIG outputs, keyed on the SWIG binary, its arguments and its
preprocessed input.

ccache cannot cache SWIG, so this launcher stores the generated files in
an ``itk-swig`` directory next to ccache's own cache, which CI already
persists between runs.

Usage::

    swig_cache.py [--ccache EXE] [--base-dir DIR]... --output FILE...
                  -- SWIG_EXECUTABLE SWIG_ARGS...
    swig_cache.py [--ccache EXE] {--show-stats | --zero-stats |
                  --evict-older-than DAYS}

The cache directory is ``$ITK_SWIG_CACHE_DIR`` if set, otherwise
``<ccache cache_dir>/itk-swig``. Without either, SWIG runs uncached.
"""

import argparse
import hashlib
import os
import shutil
import subprocess
import sys
import tempfile
import time
import uuid
import zlib

_KEY_VERSION = b"itk-swig-cache-1"
_BASE_DIR_TOKEN = b"<ITK_SWIG_CACHE_BASE_DIR>"
_EVENTS = ("hit", "miss", "uncacheable", "error")


def _cache_root(ccache):
    root = os.environ.get("ITK_SWIG_CACHE_DIR")
    if root:
        return root
    if not ccache:
        return None
    try:
        ccache_dir = subprocess.run(
            [ccache, "--get-config", "cache_dir"],
            capture_output=True,
            text=True,
            check=True,
        ).stdout.strip()
    except (OSError, subprocess.CalledProcessError):
        return None
    return os.path.join(ccache_dir, "itk-swig") if ccache_dir else None


def _record(root, event):
    # One file per event, because appends from parallel builds are lost on Windows.
    try:
        stats = os.path.join(root, "stats")
        os.makedirs(stats, exist_ok=True)
        open(os.path.join(stats, f"{event}-{uuid.uuid4().hex}"), "x").close()
    except OSError:
        pass


def _file_digest(path):
    h = hashlib.sha256()
    with open(path, "rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.digest()


def _normalize(data, base_dirs):
    for base_dir in base_dirs:
        data = data.replace(base_dir, _BASE_DIR_TOKEN)
    return data


def _cache_key(swig, swig_args, outputs, base_dirs):
    # SWIG writes -o to the output file even with -E.
    pp_args = []
    skip = False
    for arg in swig_args:
        if skip:
            skip = False
        elif arg == "-o":
            skip = True
        else:
            pp_args.append(arg)
    preprocessed = subprocess.run(
        [swig, "-E", *pp_args], capture_output=True, check=True
    ).stdout

    h = hashlib.sha256(_KEY_VERSION)
    h.update(_file_digest(shutil.which(swig) or swig))
    h.update(os.environ.get("SWIG_LIB", "").encode())
    for arg in swig_args:
        h.update(_normalize(os.fsencode(arg), base_dirs) + b"\0")
    for output in outputs:
        h.update(os.fsencode(os.path.basename(output)) + b"\0")
    h.update(_normalize(preprocessed, base_dirs))
    return h.hexdigest()


def _restore(entry, outputs):
    for index, output in enumerate(outputs):
        with open(os.path.join(entry, str(index)), "rb") as f:
            data = zlib.decompress(f.read())
        try:
            with open(output, "rb") as f:
                if f.read() == data:
                    # Unchanged content keeps its timestamp for Ninja's restat.
                    continue
        except OSError:
            pass
        with open(output, "wb") as f:
            f.write(data)
    os.utime(entry)


def _store(root, entry, outputs, base_dirs):
    contents = []
    for output in outputs:
        with open(output, "rb") as f:
            data = f.read()
        if any(base_dir in data for base_dir in base_dirs):
            return False
        contents.append(data)
    os.makedirs(os.path.dirname(entry), exist_ok=True)
    tmp = tempfile.mkdtemp(dir=root, prefix="tmp-")
    try:
        for index, data in enumerate(contents):
            with open(os.path.join(tmp, str(index)), "wb") as f:
                f.write(zlib.compress(data, 6))
        os.replace(tmp, entry)
    except OSError:
        shutil.rmtree(tmp, ignore_errors=True)
        # Another process may have stored the same entry first.
        if not os.path.isdir(entry):
            raise
    return True


def _run_cached(root, base_dirs, outputs, command):
    swig, swig_args = command[0], command[1:]
    try:
        os.makedirs(root, exist_ok=True)
        key = _cache_key(swig, swig_args, outputs, base_dirs)
    except (OSError, subprocess.CalledProcessError):
        _record(root, "error")
        return subprocess.call(command)

    entry = os.path.join(root, key[:2], key)
    if os.path.isdir(entry):
        try:
            _restore(entry, outputs)
            _record(root, "hit")
            return 0
        except (OSError, zlib.error):
            pass

    returncode = subprocess.call(command)
    if returncode == 0:
        try:
            event = "miss" if _store(root, entry, outputs, base_dirs) else "uncacheable"
        except OSError:
            event = "error"
        _record(root, event)
    return returncode


def _show_stats(root):
    counts = dict.fromkeys(_EVENTS, 0)
    try:
        for name in os.listdir(os.path.join(root, "stats")):
            event = name.partition("-")[0]
            if event in counts:
                counts[event] += 1
    except OSError:
        pass
    total = counts["hit"] + counts["miss"]
    rate = 100.0 * counts["hit"] / total if total else 0.0
    print(f"SWIG cache: {root}")
    print(f"  Hits:        {counts['hit']} / {total} ({rate:.2f}%)")
    print(f"  Misses:      {counts['miss']}")
    print(f"  Uncacheable: {counts['uncacheable']}")
    print(f"  Errors:      {counts['error']}")


def _evict_older_than(root, days):
    cutoff = time.time() - days * 86400
    removed = 0
    for bucket in os.scandir(root):
        if not bucket.is_dir() or bucket.name == "stats":
            continue
        is_tmp = bucket.name.startswith("tmp-")
        if is_tmp:
            if bucket.stat().st_mtime < cutoff:
                shutil.rmtree(bucket.path, ignore_errors=True)
            continue
        for entry in os.scandir(bucket.path):
            if entry.stat().st_mtime < cutoff:
                shutil.rmtree(entry.path, ignore_errors=True)
                removed += 1
    print(f"Evicted {removed} SWIG cache entries from {root}")


def main(argv):
    try:
        separator = argv.index("--")
    except ValueError:
        separator = len(argv)
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--ccache", help="ccache executable that locates the cache")
    parser.add_argument("--base-dir", action="append", default=[])
    parser.add_argument("--output", action="append", default=[])
    parser.add_argument("--show-stats", action="store_true")
    parser.add_argument("--zero-stats", action="store_true")
    parser.add_argument("--evict-older-than", type=float, metavar="DAYS")
    args = parser.parse_args(argv[:separator])
    command = argv[separator + 1 :]

    root = _cache_root(args.ccache)
    if not command:
        if root is None:
            parser.error("no cache directory")
        os.makedirs(root, exist_ok=True)
        if args.zero_stats:
            shutil.rmtree(os.path.join(root, "stats"), ignore_errors=True)
        if args.evict_older_than is not None:
            _evict_older_than(root, args.evict_older_than)
        if args.show_stats:
            _show_stats(root)
        return 0

    if root is None or not args.output:
        return subprocess.call(command)
    # On Windows, CMake passes forward slashes and swig -E escapes backslashes.
    spellings = set()
    for base_dir in map(os.path.abspath, args.base_dir):
        spellings.add(base_dir)
        spellings.add(base_dir.replace("\\", "/"))
        spellings.add(base_dir.replace("\\", "\\\\"))
    base_dirs = sorted(map(os.fsencode, spellings), key=len, reverse=True)
    return _run_cached(root, base_dirs, args.output, command)


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
