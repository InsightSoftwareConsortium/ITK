/*=========================================================================
 *
 *  Copyright NumFOCUS
 *
 *  Licensed under the Apache License, Version 2.0 (the "License");
 *  you may not use this file except in compliance with the License.
 *  You may obtain a copy of the License at
 *
 *         https://www.apache.org/licenses/LICENSE-2.0.txt
 *
 *  Unless required by applicable law or agreed to in writing, software
 *  distributed under the License is distributed on an "AS IS" BASIS,
 *  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 *  See the License for the specific language governing permissions and
 *  limitations under the License.
 *
 *=========================================================================*/

// Keeps the deprecated vnl spellings declared and silent in every legacy configuration.
#define ITK_LEGACY_TEST
#include "vnl/vnl_matrix.h"
#include "vnl/vnl_vector.h"
#include "vnl/vnl_vector_fixed.h"
#include "vnl/vnl_vector_fixed_ref.h"
#include <gtest/gtest.h>

static_assert(VNL_DECLARE_DEPRECATED_REDUCTIONS == 1, "ITK_LEGACY_TEST must declare the deprecated reductions");

TEST(VnlReductionDeprecation, VectorForwardersMatchDetail)
{
  vnl_vector<double> a(4);
  vnl_vector<double> b(4);
  for (unsigned int i = 0; i < 4; ++i)
  {
    a[i] = 0.1 * (i + 1);
    b[i] = 1.0 / (i + 3);
  }
  EXPECT_EQ(inner_product(a, b), vnl_detail::inner_product(a, b));
  EXPECT_EQ(dot_product(a, b), vnl_detail::dot_product(a, b));
}

TEST(VnlReductionDeprecation, MatrixForwardersMatchDetail)
{
  vnl_matrix<float> a(2, 3);
  vnl_matrix<float> b(2, 3);
  for (unsigned int i = 0; i < 2; ++i)
  {
    for (unsigned int j = 0; j < 3; ++j)
    {
      a(i, j) = 0.5f * (i + 1) + 0.25f * j;
      b(i, j) = 1.0f / (i + j + 2);
    }
  }
  EXPECT_EQ(inner_product(a, b), vnl_detail::inner_product(a, b));
  EXPECT_EQ(dot_product(a, b), vnl_detail::dot_product(a, b));
}

TEST(VnlReductionDeprecation, FixedForwardersMatchDetail)
{
  const vnl_vector_fixed<double, 3> a(0.3, -1.2, 2.5);
  const vnl_vector_fixed<double, 3> b(1.1, 0.4, -0.7);
  const vnl_vector<double>          dynamic = b.as_vector();
  const double                      expected = vnl_detail::dot_product(a.as_ref(), b.as_ref());
  EXPECT_EQ(dot_product(a, b), expected);
  EXPECT_EQ(dot_product(a, dynamic), expected);
  EXPECT_EQ(dot_product(dynamic, a), vnl_detail::dot_product(dynamic, a.as_ref()));

  const vnl_vector_fixed_ref_const<double, 3> aRef(a.data_block());
  const vnl_vector_fixed_ref_const<double, 3> bRef(b.data_block());
  EXPECT_EQ(dot_product(aRef, bRef), expected);
  EXPECT_EQ(dot_product(aRef, dynamic), expected);
  EXPECT_EQ(dot_product(dynamic, aRef), vnl_detail::dot_product(dynamic, a.as_ref()));
}
