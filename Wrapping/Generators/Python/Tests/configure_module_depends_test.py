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
# ==========================================================================

# Usage: configure_module_depends_test.py <path to configure_module_depends.py>

import importlib.util
import os
import sys
import tempfile
from pathlib import Path

spec = importlib.util.spec_from_file_location("configure_module_depends", sys.argv[1])
configure_module_depends = importlib.util.module_from_spec(spec)
spec.loader.exec_module(configure_module_depends)


def run(module, used_modules, runtime_depends):
    """Run the script on placeholder files, return (config, ext) contents."""
    with tempfile.TemporaryDirectory() as tmp:
        tmp = Path(tmp)
        (tmp / "used_modules").write_text("".join(f"{m}\n" for m in used_modules))
        (tmp / "Config.py.in").write_text(
            f"depends = ({configure_module_depends.DEPENDS_PLACEHOLDER})\n"
        )
        (tmp / "_ext.i.in").write_text(
            f"{configure_module_depends.IMPORTS_PLACEHOLDER}\nimport other\n"
        )
        configure_module_depends.main(
            [
                f"--module={module}",
                f"--used-modules-file={tmp / 'used_modules'}",
                f"--runtime-depends={';'.join(runtime_depends)}",
                f"--config-in={tmp / 'Config.py.in'}",
                f"--config-out={tmp / 'Config.py'}",
                f"--ext-in={tmp / '_ext.i.in'}",
                f"--ext-out={tmp / '_ext.i'}",
            ]
        )
        return (tmp / "Config.py").read_text(), (tmp / "_ext.i").read_text()


def check(module, used_modules, runtime_depends, expected):
    config, ext = run(module, used_modules, runtime_depends)
    namespace = {}
    exec(config, namespace)
    if list(namespace["depends"]) != expected:
        print(f"{module}: depends {namespace['depends']}, expected {expected}")
        sys.exit(1)
    expected_ext = "\n".join(f"import itk.{m}Python" for m in expected)
    expected_ext += "\nimport other\n"
    if ext != expected_ext:
        print(f"{module}: _ext.i\n{ext}\nexpected\n{expected_ext}")
        sys.exit(1)


# ITKPyBase first, then sorted and without duplicates.
check(
    "ITKSmoothing",
    ["ITKImageFilterBase", "ITKCommon"],
    ["ITKFFT", "ITKCommon"],
    ["ITKPyBase", "ITKCommon", "ITKFFT", "ITKImageFilterBase"],
)
# The module itself and an explicit ITKPyBase are not duplicated.
check(
    "ITKSmoothing",
    ["ITKPyBase", "ITKSmoothing", "ITKCommon"],
    ["ITKSmoothing"],
    ["ITKPyBase", "ITKCommon"],
)
# No used module and no runtime dependency.
check("ITKCommon", [], [], ["ITKPyBase"])
# Runtime dependencies only.
check("ITKTestKernel", [], ["ITKIOPNG", "ITKFFT"], ["ITKPyBase", "ITKFFT", "ITKIOPNG"])
# ITKPyBase does not depend on itself.
check("ITKPyBase", [], [], [])

# An unchanged file keeps its time stamp, a changed one is rewritten.
with tempfile.TemporaryDirectory() as tmp:
    path = Path(tmp) / "out"
    old_ns = 1_000_000_000_000_000_000
    configure_module_depends.write_if_changed(path, "a\n")
    os.utime(path, ns=(old_ns, old_ns))
    configure_module_depends.write_if_changed(path, "a\n")
    if path.stat().st_mtime_ns != old_ns:
        print("write_if_changed rewrote an unchanged file")
        sys.exit(1)
    configure_module_depends.write_if_changed(path, "b\n")
    if path.read_text(encoding="utf-8") != "b\n" or path.stat().st_mtime_ns == old_ns:
        print("write_if_changed did not rewrite a changed file")
        sys.exit(1)
