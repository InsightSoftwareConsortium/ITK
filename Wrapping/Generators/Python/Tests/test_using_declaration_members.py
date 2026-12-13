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

import itk
import unittest


class UsingDeclarationMembersTestCase(unittest.TestCase):
    """Tests that base members exposed by a class-scope using declaration are
    wrapped, as listed in the usings attribute of CastXML output 1.4.1"""

    def test_protected_base_method_made_public(self) -> None:
        """ImageToImageFilter's `using Superclass::SetInput` makes the
        protected ProcessObject::SetInput(key, input) public"""
        ImageType = itk.Image[itk.F, 2]
        image = ImageType.New()
        median_filter = itk.MedianImageFilter[ImageType, ImageType].New()
        median_filter.SetInput("Primary", image)
        self.assertEqual(median_filter.GetInput(), image)

    def test_hidden_base_overload_restored(self) -> None:
        """BSplineTransform's own TransformPoint overload hides the base
        TransformPoint(point); `using Superclass::TransformPoint` restores it"""
        transform = itk.BSplineTransform[itk.D, 2, 3].New()
        transform.SetIdentity()
        point = itk.Point[itk.D, 2]([1.5, 2.5])
        self.assertEqual(list(transform.TransformPoint(point)), [1.5, 2.5])


if __name__ == "__main__":
    unittest.main()
