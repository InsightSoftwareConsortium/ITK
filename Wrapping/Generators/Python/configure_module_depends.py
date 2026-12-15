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
"""Write the Python dependencies of a wrapped module.

The dependencies are the modules providing the types used by the wrapping of
the module, as listed by igenerator.py, and the modules required at run time
only. They replace a placeholder in the module configuration file
(<module>Config.py) and in the SWIG extension file of the module
(<module>_ext.i), which are configured by CMake with the placeholders.
"""

import argparse
from collections.abc import Sequence
from pathlib import Path

DEPENDS_PLACEHOLDER = "__ITK_WRAP_PYTHON_CONFIGURATION_DEPENDS__"
IMPORTS_PLACEHOLDER = "__ITK_WRAP_PYTHON_DEPENDS_IMPORTS__"


def write_if_changed(path: Path, content: str) -> None:
    """Write content to path unless path already holds it.

    An unchanged file keeps its time stamp, so that the build system (restat
    with Ninja) does not run SWIG and recompile the module again.
    """
    if not path.exists() or path.read_text(encoding="utf-8") != content:
        path.write_text(content, encoding="utf-8")


def module_depends(
    module: str, used_modules: Sequence[str], runtime_depends: Sequence[str]
) -> list[str]:
    """Return the Python dependencies of module, ITKPyBase first."""
    depends = sorted((set(used_modules) | set(runtime_depends)) - {module, "ITKPyBase"})
    if module != "ITKPyBase":
        depends.insert(0, "ITKPyBase")
    return depends


def main(argv: Sequence[str] | None = None) -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--module", required=True)
    parser.add_argument("--used-modules-file", required=True, type=Path)
    parser.add_argument(
        "--runtime-depends",
        default="",
        help="Semicolon-separated list of modules required at run time only",
    )
    parser.add_argument("--config-in", required=True, type=Path)
    parser.add_argument("--config-out", required=True, type=Path)
    parser.add_argument("--ext-in", required=True, type=Path)
    parser.add_argument("--ext-out", required=True, type=Path)
    args = parser.parse_args(argv)

    depends = module_depends(
        args.module,
        args.used_modules_file.read_text(encoding="utf-8").split(),
        [m for m in args.runtime_depends.split(";") if m],
    )

    config = args.config_in.read_text(encoding="utf-8").replace(
        DEPENDS_PLACEHOLDER, "".join(f"'{m}', " for m in depends)
    )
    write_if_changed(args.config_out, config)

    ext = args.ext_in.read_text(encoding="utf-8").replace(
        IMPORTS_PLACEHOLDER, "\n".join(f"import itk.{m}Python" for m in depends)
    )
    write_if_changed(args.ext_out, ext)


if __name__ == "__main__":
    main()
