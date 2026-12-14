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

# `import itk` must not import IPython, but must register its completer in a running shell.

import os
import subprocess
import sys
import tempfile

_NOT_LOADED = """
import sys
import itk
assert "IPython" not in sys.modules, sys.modules["IPython"].__file__
"""

_STUB_SHELL = """
import sys
import types

shell = types.SimpleNamespace(Completer=types.SimpleNamespace(matchers=[]))
stub = types.ModuleType("IPython")
stub.get_ipython = lambda: shell
sys.modules["IPython"] = stub

import itk

matchers = shell.Completer.matchers
assert [m.__name__ for m in matchers] == ["ipython_kw_matches"], matchers
"""


def run_fresh(code, env):
    subprocess.run([sys.executable, "-c", code], check=True, env=env)


with tempfile.TemporaryDirectory() as stub_dir:
    # An importable IPython that is never loaded unless something imports it.
    os.mkdir(os.path.join(stub_dir, "IPython"))
    with open(os.path.join(stub_dir, "IPython", "__init__.py"), "w") as f:
        f.write("def get_ipython():\n    return None\n")
    env = dict(os.environ)
    env["PYTHONPATH"] = os.pathsep.join(
        p for p in (stub_dir, env.get("PYTHONPATH")) if p
    )
    run_fresh(_NOT_LOADED, env)

run_fresh(_STUB_SHELL, dict(os.environ))
print("IPython completer: OK")
