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
#include "itkCompensatedSummation.h"
#include "itkGTest.h"

// Adding one accumulator to another must preserve its compensation, so that the merged
// accumulator keeps summing as accurately as the original did.
TEST(CompensatedSummation, AddCompensatedSummationPreservesCompensation)
{
  using CompensatedSummationType = itk::CompensatedSummation<double>;

  // Near 1e16 the spacing of doubles is 2, so 0.75 is lost from the sum and kept in the compensation.
  constexpr double large{ 1e16 };
  constexpr double small{ 0.75 };
  constexpr double next{ 1.0 };

  CompensatedSummationType original;
  original += large;
  original += small;

  CompensatedSummationType merged;
  merged += original;

  // 1e16 + 0.75 + 1.0 = 1e16 + 1.75, which rounds to 1e16 + 2.
  original += next;
  merged += next;
  EXPECT_EQ(original.GetSum(), large + 2.0);
  EXPECT_EQ(merged.GetSum(), original.GetSum());
}

TEST(CompensatedSummation, AddSelfPreservesCompensation)
{
  using CompensatedSummationType = itk::CompensatedSummation<double>;

  CompensatedSummationType accumulator;
  accumulator += 1e16;
  accumulator += 0.75;

  CompensatedSummationType       expected = accumulator;
  const CompensatedSummationType copy = accumulator;
  expected += copy;

  accumulator += accumulator;

  // 2e16 + 1.5 + 2.0 = 2e16 + 3.5, which rounds to 2e16 + 4 (spacing of doubles is 4 here).
  accumulator += 2.0;
  expected += 2.0;
  EXPECT_EQ(expected.GetSum(), 2e16 + 4.0);
  EXPECT_EQ(accumulator.GetSum(), expected.GetSum());
}

// Compensated summation is only valid when the running sum is at least as large as the value added to it,
// so merging a large accumulator into a small one must not lose the large one's compensation.
TEST(CompensatedSummation, AddLargerCompensatedSummationToSmaller)
{
  using CompensatedSummationType = itk::CompensatedSummation<double>;

  CompensatedSummationType small;
  small += 1.0;

  // Near 1e16 the spacing of doubles is 2, so the second 1.0 is held in the compensation.
  CompensatedSummationType large;
  large += 1e16;
  large += 1.0;

  // 1e16 + 2 is exactly representable.
  constexpr double expected{ 1e16 + 2.0 };

  CompensatedSummationType smallIntoLarge = large;
  smallIntoLarge += small;
  EXPECT_EQ(smallIntoLarge.GetSum(), expected);

  CompensatedSummationType largeIntoSmall = small;
  largeIntoSmall += large;
  EXPECT_EQ(largeIntoSmall.GetSum(), expected);
}
