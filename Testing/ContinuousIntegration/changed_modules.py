#!/usr/bin/env python3
"""Print CMake cache entries that limit a build to the modules a change touches.

Each output line is NAME:TYPE=VALUE. Nothing is printed, meaning build
everything, when a changed file lies outside every module, in a ThirdParty
module, or in a module excluded from the default build.

Usage:
    python changed_modules.py <base-commit>
"""

import re
import subprocess
import sys
from pathlib import Path


def module_dir(path):
    for parent in Path(path).parents:
        if (parent / "itk-module.cmake").is_file():
            return parent
    return None


def main():
    diff = subprocess.run(
        ["git", "diff", "--name-only", "--no-renames", "-z", sys.argv[1], "HEAD"],
        check=True,
        capture_output=True,
        text=True,
    ).stdout
    changed = set()
    for path in filter(None, diff.split("\0")):
        if path.endswith(".md") or path.startswith("Documentation/"):
            continue
        directory = module_dir(path)
        # Vendored libraries are tested through the modules that use them.
        if directory is None or path.startswith("Modules/ThirdParty/"):
            return
        # Non-default modules may need external libraries or build only as a dependency.
        text = (directory / "itk-module.cmake").read_text(encoding="utf-8")
        if "EXCLUDE_FROM_DEFAULT" in text:
            return
        changed.add(directory)
    if not changed:
        return

    print("ITK_BUILD_DEFAULT_MODULES:BOOL=OFF")
    print("ITKGroup_Core:BOOL=OFF")
    print("BUILD_EXAMPLES:BOOL=OFF")
    for module_file in sorted(Path("Modules").rglob("itk-module.cmake")):
        text = module_file.read_text(encoding="utf-8")
        name = re.search(r"^\s*itk_module\(\s*([\w-]+)", text, re.M).group(1)
        state = "ON" if module_file.parent in changed else "OFF"
        print(f"Module_{name}:BOOL={state}")


if __name__ == "__main__":
    main()
