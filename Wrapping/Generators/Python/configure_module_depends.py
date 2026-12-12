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
from pathlib import Path

DEPENDS_PLACEHOLDER = "__ITK_WRAP_PYTHON_CONFIGURATION_DEPENDS__"
IMPORTS_PLACEHOLDER = "__ITK_WRAP_PYTHON_DEPENDS_IMPORTS__"


def write_if_different(path: Path, content: str) -> None:
    if not path.exists() or path.read_text() != content:
        path.write_text(content)
    else:
        # Update the time stamp for the build system
        path.touch()


def main() -> None:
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
    args = parser.parse_args()

    used_modules = args.used_modules_file.read_text().split()
    runtime_depends = [m for m in args.runtime_depends.split(";") if m]
    depends = sorted(set(used_modules + runtime_depends) - {args.module, "ITKPyBase"})
    if args.module != "ITKPyBase":
        depends.insert(0, "ITKPyBase")

    config = args.config_in.read_text().replace(
        DEPENDS_PLACEHOLDER, "".join(f"'{m}', " for m in depends)
    )
    write_if_different(args.config_out, config)

    ext = args.ext_in.read_text().replace(
        IMPORTS_PLACEHOLDER, "\n".join(f"import itk.{m}Python" for m in depends)
    )
    write_if_different(args.ext_out, ext)


if __name__ == "__main__":
    main()
