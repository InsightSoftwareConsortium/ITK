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

#include "itkGTest.h"

#include "itkImage.h"
#include "itkLabelStatisticsImageFilter.h"

#include <cmath>

// One pixel of 1e16 followed by many pixels of 1: adding 1 to 1e16 is lost to
// rounding by a naive double accumulator, but is recovered by compensated summation.
// The exact sum must be recovered regardless of how threads and streamed regions are merged.
TEST(LabelStatisticsImageFilter, CompensatedSummationOfLargeAndSmallValues)
{
  using ImageType = itk::Image<double, 2>;
  using LabelImageType = itk::Image<unsigned char, 2>;
  using FilterType = itk::LabelStatisticsImageFilter<ImageType, LabelImageType>;

  constexpr double largeValue = 1e16;
  // An odd number of pixels leaves an even number of unit pixels, so the exact sum is representable.
  const auto size = ImageType::SizeType::Filled(101);

  auto image = ImageType::New();
  image->SetRegions(size);
  image->Allocate();
  image->FillBuffer(1.0);
  image->SetPixel({ { 0, 0 } }, largeValue);

  auto labels = LabelImageType::New();
  labels->SetRegions(size);
  labels->Allocate();
  labels->FillBuffer(1);

  const auto numberOfPixels = static_cast<double>(size[0] * size[1]);
  const auto expectedSum = largeValue + (numberOfPixels - 1.0);

  for (const unsigned int numberOfWorkUnits : { 1u, 4u, 16u, 64u })
  {
    for (const unsigned int numberOfStreamDivisions : { 1u, 3u })
    {
      auto filter = FilterType::New();
      filter->SetInput(image);
      filter->SetLabelInput(labels);
      filter->SetNumberOfWorkUnits(numberOfWorkUnits);
      filter->SetNumberOfStreamDivisions(numberOfStreamDivisions);
      filter->Update();

      EXPECT_EQ(filter->GetCount(1), size[0] * size[1]);
      EXPECT_EQ(filter->GetSum(1), expectedSum)
        << "work units: " << numberOfWorkUnits << ", stream divisions: " << numberOfStreamDivisions;
      EXPECT_EQ(filter->GetMean(1), expectedSum / numberOfPixels);
    }
  }
}

// One pixel of 1e8 followed by many pixels of 1: the square of the large pixel is 1e16, so a naive
// accumulator loses every unit square, which shifts the variance by 1.
TEST(LabelStatisticsImageFilter, CompensatedSummationOfSquares)
{
  using ImageType = itk::Image<double, 2>;
  using LabelImageType = itk::Image<unsigned char, 2>;
  using FilterType = itk::LabelStatisticsImageFilter<ImageType, LabelImageType>;

  constexpr double largeValue = 1e8;
  const auto       size = ImageType::SizeType::Filled(101);

  auto image = ImageType::New();
  image->SetRegions(size);
  image->Allocate();
  image->FillBuffer(1.0);
  image->SetPixel({ { 0, 0 } }, largeValue);

  auto labels = LabelImageType::New();
  labels->SetRegions(size);
  labels->Allocate();
  labels->FillBuffer(1);

  // For one value a and n - 1 values of 1, the unbiased variance is (a - 1)^2 / n.
  const auto numberOfPixels = static_cast<double>(size[0] * size[1]);
  const auto expectedVariance = (largeValue - 1.0) * (largeValue - 1.0) / numberOfPixels;

  for (const unsigned int numberOfWorkUnits : { 1u, 4u, 16u, 64u })
  {
    for (const unsigned int numberOfStreamDivisions : { 1u, 3u })
    {
      auto filter = FilterType::New();
      filter->SetInput(image);
      filter->SetLabelInput(labels);
      filter->SetNumberOfWorkUnits(numberOfWorkUnits);
      filter->SetNumberOfStreamDivisions(numberOfStreamDivisions);
      filter->Update();

      EXPECT_NEAR(filter->GetVariance(1), expectedVariance, 0.05)
        << "work units: " << numberOfWorkUnits << ", stream divisions: " << numberOfStreamDivisions;
      EXPECT_NEAR(filter->GetSigma(1), std::sqrt(expectedVariance), 1e-6);
    }
  }
}
