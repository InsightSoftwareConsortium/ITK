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

// Test the default arithmetic; the test build of this module defines WITH_DOUBLE.
#undef WITH_DOUBLE
#include "itkSmoothingRecursiveYvvGaussianImageFilter.h"

#include "itkImage.h"
#include "itkImageRegionConstIteratorWithIndex.h"
#include "itkImageRegionIteratorWithIndex.h"

#include <gtest/gtest.h>

#include <algorithm>
#include <cmath>
#include <limits>
#include <type_traits>

namespace
{
// The third-order recursion approximates a Gaussian; its error on a smooth blob is about 2% per filtered axis.
constexpr double tolerancePerAxis{ 0.02 };

// Unit-peak Gaussian of width blobSigma at the image center, after smoothing with a Gaussian of width smoothingSigma.
template <typename TImage>
double
SmoothedBlobValue(const TImage *                     image,
                  const typename TImage::IndexType & index,
                  double                             blobSigma,
                  double                             smoothingSigma)
{
  const double variance = blobSigma * blobSigma + smoothingSigma * smoothingSigma;
  double       value = 1.0;
  for (unsigned int d = 0; d < TImage::ImageDimension; ++d)
  {
    const double x =
      (index[d] - static_cast<double>(image->GetBufferedRegion().GetSize(d) / 2)) * image->GetSpacing()[d];
    value *= blobSigma / std::sqrt(variance) * std::exp(-0.5 * x * x / variance);
  }
  return value;
}

template <typename TImage>
double
MaximumErrorRelativeToPeak(const typename TImage::SizeType &    size,
                           const typename TImage::SpacingType & spacing,
                           double                               blobSigma,
                           double                               smoothingSigma)
{
  auto image = TImage::New();
  image->SetRegions(size);
  image->SetSpacing(spacing);
  image->Allocate();
  for (itk::ImageRegionIteratorWithIndex<TImage> it(image, image->GetBufferedRegion()); !it.IsAtEnd(); ++it)
  {
    it.Set(
      static_cast<typename TImage::PixelType>(SmoothedBlobValue(image.GetPointer(), it.GetIndex(), blobSigma, 0.0)));
  }

  auto filter = itk::SmoothingRecursiveYvvGaussianImageFilter<TImage, TImage>::New();
  filter->SetInput(image);
  filter->SetSigma(smoothingSigma);
  filter->Update();

  double maximumError = 0.0;
  double peak = 0.0;
  for (itk::ImageRegionConstIteratorWithIndex<TImage> it(filter->GetOutput(), image->GetBufferedRegion());
       !it.IsAtEnd();
       ++it)
  {
    if (!std::isfinite(it.Get()))
    {
      return std::numeric_limits<double>::infinity();
    }
    const double expected = SmoothedBlobValue(image.GetPointer(), it.GetIndex(), blobSigma, smoothingSigma);
    peak = std::max(peak, expected);
    maximumError = std::max(maximumError, std::abs(it.Get() - expected));
  }
  return maximumError / peak;
}

template <typename TPixel>
class SmoothingRecursiveYvvGaussianImageFilter : public ::testing::Test
{};
using PixelTypes = ::testing::Types<float, double>;
} // namespace

TYPED_TEST_SUITE(SmoothingRecursiveYvvGaussianImageFilter, PixelTypes);

TYPED_TEST(SmoothingRecursiveYvvGaussianImageFilter, MatchesAnalyticGaussian2D)
{
  using ImageType = itk::Image<TypeParam, 2>;
  for (const double sigma : { 1.0, 2.0, 4.0, 8.0 })
  {
    const double error = MaximumErrorRelativeToPeak<ImageType>({ { 160, 128 } }, itk::MakeVector(1.0, 1.0), 4.0, sigma);
    EXPECT_LT(error, ImageType::ImageDimension * tolerancePerAxis) << "sigma " << sigma;
  }
}

TYPED_TEST(SmoothingRecursiveYvvGaussianImageFilter, MatchesAnalyticGaussianAnisotropicSpacing3D)
{
  using ImageType = itk::Image<TypeParam, 3>;
  for (const double sigma : { 2.0, 4.0 })
  {
    const double error =
      MaximumErrorRelativeToPeak<ImageType>({ { 96, 80, 48 } }, itk::MakeVector(0.8, 1.0, 2.0), 4.0, sigma);
    EXPECT_LT(error, ImageType::ImageDimension * tolerancePerAxis) << "sigma " << sigma;
  }
}

TYPED_TEST(SmoothingRecursiveYvvGaussianImageFilter, PreservesConstantImage)
{
  using ImageType = itk::Image<TypeParam, 3>;
  // 100.1 is not representable in float, so float storage of double pixels exceeds the double tolerance.
  constexpr auto   value = static_cast<TypeParam>(100.1);
  constexpr double relativeTolerance = std::is_same_v<TypeParam, double> ? 1e-12 : 1e-4;
  auto             image = ImageType::New();
  image->SetRegions(typename ImageType::SizeType{ { 32, 24, 16 } });
  image->Allocate();
  image->FillBuffer(value);

  auto filter = itk::SmoothingRecursiveYvvGaussianImageFilter<ImageType, ImageType>::New();
  filter->SetInput(image);
  filter->SetSigma(3.0);
  filter->Update();

  for (itk::ImageRegionConstIteratorWithIndex<ImageType> it(filter->GetOutput(), image->GetBufferedRegion());
       !it.IsAtEnd();
       ++it)
  {
    ASSERT_NEAR(it.Get(), value, relativeTolerance * value) << it.GetIndex();
  }
}

TYPED_TEST(SmoothingRecursiveYvvGaussianImageFilter, KeepsInputAndRepeatsWhenNotInPlace)
{
  using ImageType = itk::Image<TypeParam, 2>;
  auto image = ImageType::New();
  image->SetRegions(typename ImageType::SizeType{ { 32, 24 } });
  image->AllocateInitialized();
  const typename ImageType::IndexType center{ { 16, 12 } };
  image->SetPixel(center, 1);

  auto filter = itk::SmoothingRecursiveYvvGaussianImageFilter<ImageType, ImageType>::New();
  filter->SetInput(image);
  filter->SetSigma(2.0);
  filter->Update();
  const TypeParam firstResult = filter->GetOutput()->GetPixel(center);
  EXPECT_GT(firstResult, 0);
  EXPECT_LT(firstResult, 1);
  ASSERT_EQ(image->GetBufferedRegion(), image->GetLargestPossibleRegion());
  EXPECT_EQ(image->GetPixel(center), 1);

  image->Modified();
  filter->Update();
  EXPECT_EQ(filter->GetOutput()->GetPixel(center), firstResult);
}
