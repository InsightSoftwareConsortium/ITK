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
import numpy as np


class PointSetTestCase(unittest.TestCase):
    """Tests itk.PointSet"""

    def test_SetPointsByCoordinates_from_NumPy_array(self) -> None:
        """Tests the SetPointsByCoordinates method, having a NumPy array as input"""

        # The pixel type is irrelevant for this test, just use unsigned char.
        PixelType = itk.UC

        # Test the most common dimensions, and a few different numbers as number of points.
        for dimension in [2, 3]:
            for number_of_points in [1, 4, 9]:
                point_set = itk.PointSet[PixelType, dimension].New()

                # Create a NumPy array of random coordinates between -1.0 and 1.0
                np_array = 2.0 * np.random.rand(number_of_points * dimension) - 1.0

                # Set with flat array
                point_set.SetPointsByCoordinates(np_array)

                np_array = np.reshape(np_array, (number_of_points, dimension))
                points = point_set.GetPointsByCoordinates()
                np.testing.assert_allclose(np_array, points)

                # Set with reshaped array
                point_set.SetPointsByCoordinates(np_array)

                points = point_set.GetPointsByCoordinates()
                self.assertEqual(points.shape[0], number_of_points)
                np.testing.assert_allclose(np_array, points)

    def test_pointset_from_dict(self) -> None:
        """Tests that pointset_from_dict stores points in a container of PointType"""

        def rtti_typeinfo(container) -> str:
            return next(
                line.strip()
                for line in str(container).splitlines()
                if "RTTI typeinfo" in line
            )

        number_of_points = 4

        for dimension in [2, 3]:
            with self.subTest(dimension=dimension):
                point_set = itk.PointSet[itk.F, dimension].New()
                coordinates = np.arange(number_of_points * dimension, dtype=np.float64)
                point_set.SetPointsByCoordinates(coordinates)
                point_data = np.arange(number_of_points, dtype=np.float32)
                point_set.SetPointData(itk.vector_container_from_array(point_data))

                result = itk.pointset_from_dict(itk.dict_from_pointset(point_set))

                self.assertEqual(result.GetNumberOfPoints(), number_of_points)
                np.testing.assert_array_equal(
                    result.GetPointsByCoordinates(),
                    coordinates.reshape(number_of_points, dimension),
                )
                np.testing.assert_array_equal(
                    itk.array_from_vector_container(result.GetPointData()), point_data
                )

                # Coordinates read back correctly even from a container of the wrong type.
                points = result.GetPoints()
                self.assertEqual(
                    rtti_typeinfo(points), rtti_typeinfo(type(points).New())
                )


if __name__ == "__main__":
    unittest.main()
