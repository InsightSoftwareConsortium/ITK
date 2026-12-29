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

#include "itkGradientAnisotropicDiffusionImageFilter.h"
#include "itkGradientNDAnisotropicDiffusionFunction.h"

#include "itkImage.h"
#include "itkImageRegionConstIteratorWithIndex.h"
#include "itkImageRegionIterator.h"

#include <gtest/gtest.h>

#include <algorithm>
#include <random>

namespace
{
template <typename TImage>
typename TImage::Pointer
MakeRandomImage(const typename TImage::IndexType & index,
                const typename TImage::SizeType &  size,
                bool                               integerValues = true)
{
  auto image = TImage::New();
  image->SetRegions(typename TImage::RegionType{ index, size });
  image->Allocate();
  // Integer values keep the float pixel differences exact; real values make the sums round.
  std::mt19937                           generator(42);
  std::uniform_int_distribution<int>     integerDistribution(0, 1000);
  std::uniform_real_distribution<double> realDistribution(0.0, 1000.0);
  for (itk::ImageRegionIterator<TImage> it(image, image->GetBufferedRegion()); !it.IsAtEnd(); ++it)
  {
    it.Set(static_cast<typename TImage::PixelType>(integerValues ? integerDistribution(generator)
                                                                 : realDistribution(generator)));
  }
  return image;
}

// Mean squared central-difference gradient, with neighbor indices clamped at the image border.
template <typename TImage>
double
ExpectedAverage(const TImage * image)
{
  const auto & region = image->GetBufferedRegion();
  double       sum = 0.0;
  for (itk::ImageRegionConstIteratorWithIndex<TImage> it(image, region); !it.IsAtEnd(); ++it)
  {
    for (unsigned int d = 0; d < TImage::ImageDimension; ++d)
    {
      auto previous = it.GetIndex();
      auto next = it.GetIndex();
      previous[d] = std::max(previous[d] - 1, region.GetIndex(d));
      next[d] = std::min(next[d] + 1, region.GetUpperIndex()[d]);
      const double derivative =
        (static_cast<double>(image->GetPixel(next)) - static_cast<double>(image->GetPixel(previous))) / 2.0;
      sum += derivative * derivative;
    }
  }
  return sum / region.GetNumberOfPixels();
}

template <typename TImage>
double
ComputeAverage(TImage * image, itk::ThreadIdType numberOfWorkUnits)
{
  auto function = itk::GradientNDAnisotropicDiffusionFunction<TImage>::New();
  function->SetNumberOfWorkUnits(numberOfWorkUnits);
  function->CalculateAverageGradientMagnitudeSquared(image);
  return function->GetAverageGradientMagnitudeSquared();
}

template <typename TImage>
void
CheckAverage(const typename TImage::IndexType & index, const typename TImage::SizeType & size)
{
  const auto   image = MakeRandomImage<TImage>(index, size);
  const double expected = ExpectedAverage(image.GetPointer());
  const double singleThreaded = ComputeAverage(image.GetPointer(), 1);
  EXPECT_NEAR(singleThreaded, expected, 1e-12 * expected);
  for (const itk::ThreadIdType numberOfWorkUnits : { 2, 3, 8 })
  {
    EXPECT_EQ(ComputeAverage(image.GetPointer(), numberOfWorkUnits), singleThreaded)
      << numberOfWorkUnits << " work units";
  }
}
} // namespace

TEST(ScalarAnisotropicDiffusionFunction, AverageGradientIsCorrectForAnyNumberOfThreads)
{
  CheckAverage<itk::Image<float, 2>>({ { 5, -3 } }, { { 37, 29 } });
  CheckAverage<itk::Image<float, 3>>({ { 5, -3, 2 } }, { { 23, 19, 17 } });
  CheckAverage<itk::Image<float, 3>>({ { 0, 0, 0 } }, { { 16, 16, 1 } });
}

TEST(ScalarAnisotropicDiffusionFunction, AverageGradientWithRoundingIsIndependentOfThreads)
{
  using ImageType = itk::Image<float, 3>;
  const auto   image = MakeRandomImage<ImageType>({ { 0, 0, 0 } }, { { 23, 19, 17 } }, false);
  const double singleThreaded = ComputeAverage(image.GetPointer(), 1);
  for (const itk::ThreadIdType numberOfWorkUnits : { 2, 3, 8 })
  {
    EXPECT_EQ(ComputeAverage(image.GetPointer(), numberOfWorkUnits), singleThreaded)
      << numberOfWorkUnits << " work units";
  }
}

TEST(ScalarAnisotropicDiffusionFunction, FilterPassesItsNumberOfWorkUnits)
{
  using ImageType = itk::Image<float, 2>;
  auto filter = itk::GradientAnisotropicDiffusionImageFilter<ImageType, ImageType>::New();
  filter->SetInput(MakeRandomImage<ImageType>({ { 0, 0 } }, { { 8, 8 } }));
  filter->SetNumberOfWorkUnits(2);
  filter->Update();
  const auto * function =
    dynamic_cast<const itk::AnisotropicDiffusionFunction<ImageType> *>(filter->GetDifferenceFunction().GetPointer());
  ASSERT_NE(function, nullptr);
  EXPECT_EQ(function->GetNumberOfWorkUnits(), filter->GetNumberOfWorkUnits());
}
