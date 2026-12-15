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

# Each wrapped module loads in Python only the modules providing the types of
# its wrapping, plus the modules registering factories among its transitive
# DEPENDS. Each check runs in a fresh process, so that modules loaded by an
# earlier check cannot hide a missing dependency.

import subprocess
import sys
import textwrap

import itk.support.base as base


def run_fresh(code):
    result = subprocess.run(
        [sys.executable, "-c", textwrap.dedent(code)],
        capture_output=True,
        text=True,
    )
    if result.returncode != 0:
        print(code)
        print(result.stdout)
        print(result.stderr)
        sys.exit(1)


def wrapped(module):
    return module in base.itk_base_global_module_data


# A representative wrapped template runs with only its own dependencies loaded.
run_fresh(
    """
    import itk
    image_type = itk.Image[itk.F, 2]
    image = image_type.New(regions=[8, 8])
    image.Allocate()
    image.FillBuffer(1.0)
    median = itk.MedianImageFilter[image_type, image_type].New(image, radius=1)
    median.Update()
    assert median.GetOutput().GetPixel([4, 4]) == 1.0
"""
)

# Loading a module registers the factories of its transitive DEPENDS, although
# its wrapping uses no type of the modules declaring them: ITKFFT reaches
# ITKRegistrationMethodsv4 through ITKMetricsv4, ITKRegistrationCommon and
# ITKSmoothing, and ITKIOImageBase reaches ITKIOSpatialObjects through ITKIOXML.
for module, factory in (
    ("ITKRegistrationMethodsv4", "FFTImageFilterInit"),
    ("ITKIOSpatialObjects", "ImageIO"),
):
    if not wrapped(module):
        print(f"{module} is not wrapped, skipping its factory check")
        continue
    run_fresh(
        f"""
        from itk.support.base import itk_load_swig_module, _factories_loaded
        itk_load_swig_module("{module}", {{}})
        assert "{factory}" in _factories_loaded, _factories_loaded
    """
    )
