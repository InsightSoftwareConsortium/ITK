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

// The header file to be tested:
#include "itkResampleImageFilter.h"

#include "itkAffineTransform.h"
#include "itkBSplineInterpolateImageFunction.h"
#include "itkCastImageFilter.h"
#include "itkGaussianInterpolateImageFunction.h"
#include "itkImage.h"
#include "itkImageRegionIterator.h"
#include "itkImageRegionIteratorWithIndex.h"
#include "itkStreamingImageFilter.h"

// Google Test header file:
#include <gtest/gtest.h>

// Standard C++ header files:
#include <limits>
#include <random>
#include <vector>


namespace
{

// Returns the first pixel value from the output image of a ResampleImageFilter
// whose input is a 1x1 image, having the specified input pixel value. The
// filter uses a default interpolator and a default (identity) transform.
template <typename TPixel>
TPixel
GetFirstPixelFromFilterOutput(const TPixel inputPixel)
{
  using ImageType = itk::Image<TPixel>;

  const auto                         image = ImageType::New();
  const typename ImageType::SizeType imageSize = { { 1, 1 } };
  image->SetRegions(imageSize);
  image->Allocate();
  image->SetPixel({ { 0, 0 } }, inputPixel);

  const auto filter = itk::ResampleImageFilter<ImageType, ImageType>::New();
  filter->SetInput(image);
  filter->SetSize(imageSize);
  filter->Update();

  return filter->GetOutput()->GetPixel({ { 0, 0 } });
}


// Test if the resample image filter has a valid output region defined
// A common mistake is to use SetReferenceImage without setting UseReferenceImageOn
// which results in the default output image size of 0,0,0.
template <typename TPixel>
TPixel
TestThrowErrorOnEmptyResampleSpace(const TPixel inputPixel, const bool setUseReferenceImageMemberFunction)
{
  using ImageType = itk::Image<TPixel>;

  const auto                         image = ImageType::New();
  const typename ImageType::SizeType imageSize = { { 1, 1 } };
  image->SetRegions(imageSize);
  image->Allocate();
  image->SetPixel({ { 0, 0 } }, inputPixel);

  const auto filter = itk::ResampleImageFilter<ImageType, ImageType>::New();
  filter->SetInput(image);
  // NOTE: One might incorrectly assume that SetReferenceImage(image) has the same as effect as SetSize(imageSize)
  //       BUT in addition to SetUseReferenceImage(image), we must also specify UseReferenceImageOn()
  filter->SetReferenceImage(image);
  if (setUseReferenceImageMemberFunction)
  {
    filter->UseReferenceImageOn();
  }
  filter->Update();
  const typename ImageType::ConstPointer filterOutputImage = filter->GetOutput();
  if (filterOutputImage->GetLargestPossibleRegion().GetNumberOfPixels() == 0)
  {
    return itk::NumericTraits<TPixel>::max();
  }
  return filterOutputImage->GetPixel({ { 0, 0 } });
}


// Tests that the value of the pixel from the 1x1 ResampleImageFilter output
// image is equal to the specified input pixel value, when the filter just
// uses default settings.
template <typename TPixel>
void
Expect_ResampleImageFilter_preserves_pixel_value(const TPixel inputPixel)
{
  EXPECT_EQ(GetFirstPixelFromFilterOutput(inputPixel), inputPixel);
}


// Tests that a useful diagnostic is provided via a thrown exception if the
// resample image filter has used "SetReferenceImage()" but not "UseReferenceImageOn()".
template <typename TPixel>
void
Expect_ResampleImageFilter_thows_on_incomplete_configuration(const TPixel inputPixel)
{
  EXPECT_THROW(TestThrowErrorOnEmptyResampleSpace(inputPixel, false), itk::ExceptionObject);
  EXPECT_EQ(TestThrowErrorOnEmptyResampleSpace(inputPixel, true), inputPixel);
}

} // namespace

// Compile time check of mixing transform and precision types
template class itk::ResampleImageFilter<itk::Image<int>, itk::Image<int>, float, float>;
template class itk::ResampleImageFilter<itk::Image<int>, itk::Image<int>, double, float>;
template class itk::ResampleImageFilter<itk::Image<int>, itk::Image<int>, float, double>;
template class itk::ResampleImageFilter<itk::Image<int>, itk::Image<int>, double, double>;

TEST(ResampleImageFilter, FilterPreservesAnyDoublePixelValueByDefault)
{
  using NumericLimits = std::numeric_limits<double>;

  Expect_ResampleImageFilter_preserves_pixel_value(0.0);
  Expect_ResampleImageFilter_preserves_pixel_value(1.0);
  Expect_ResampleImageFilter_preserves_pixel_value(-1.0);
  Expect_ResampleImageFilter_preserves_pixel_value(NumericLimits::lowest());
  Expect_ResampleImageFilter_preserves_pixel_value(NumericLimits::denorm_min());
  Expect_ResampleImageFilter_preserves_pixel_value(NumericLimits::min());
  Expect_ResampleImageFilter_preserves_pixel_value(NumericLimits::epsilon());
  Expect_ResampleImageFilter_preserves_pixel_value(NumericLimits::max());

  // Note: The following two expectations would fail on ITK version <= 4.13.1:
  Expect_ResampleImageFilter_preserves_pixel_value(NumericLimits::infinity());
  Expect_ResampleImageFilter_preserves_pixel_value(-NumericLimits::infinity());

  // Not A Number as input should yield Not A Number as output.
  EXPECT_TRUE(std::isnan(GetFirstPixelFromFilterOutput(NumericLimits::quiet_NaN())));

  // Check that the filter preserves any "random" pixel value:

  std::default_random_engine randomEngine;

  // The number of iterations is arbitrarily chosen.
  constexpr size_t numberOfIterations{ 11 };

  for (size_t i = 0; i < numberOfIterations; ++i)
  {
    const double randomNumber1 = std::uniform_real_distribution<>{}(randomEngine);
    const double randomNumber2 = std::uniform_real_distribution<>{ 0.0, NumericLimits::max() }(randomEngine);

    Expect_ResampleImageFilter_preserves_pixel_value(randomNumber1);
    Expect_ResampleImageFilter_preserves_pixel_value(-randomNumber1);
    Expect_ResampleImageFilter_preserves_pixel_value(randomNumber2);
    Expect_ResampleImageFilter_preserves_pixel_value(-randomNumber2);
  }
}


TEST(ResampleImageFilter, FilterPreservesMinAndMaxInt64PixelValuesByDefault)
{
  Expect_ResampleImageFilter_preserves_pixel_value(std::numeric_limits<int64_t>::min());

  // Note: The following expectation would fail on ITK version <= 4.13.1:
  Expect_ResampleImageFilter_preserves_pixel_value(std::numeric_limits<int64_t>::max());
}


TEST(ResampleImageFilter, ThrowsOnIncompleteConfiguration)
{
  Expect_ResampleImageFilter_thows_on_incomplete_configuration(128.0);
}


// Streaming a Gaussian-interpolated resample must reproduce the non-streamed result (issue #1011).
TEST(ResampleImageFilter, StreamingMatchesNonStreamedWithGaussianInterpolator)
{
  constexpr unsigned int Dimension{ 3 };
  using PixelType = float;
  using ImageType = itk::Image<PixelType, Dimension>;

  constexpr unsigned int kNumberOfStreamDivisions{ 8 };

  const auto input = ImageType::New();
  const auto size = ImageType::SizeType::Filled(32);
  input->SetRegions(size);
  input->Allocate();
  for (itk::ImageRegionIteratorWithIndex<ImageType> it(input, input->GetLargestPossibleRegion()); !it.IsAtEnd(); ++it)
  {
    const auto idx = it.GetIndex();
    it.Set(static_cast<PixelType>(idx[0] + idx[1] + idx[2]));
  }

  const auto transform = itk::AffineTransform<double, Dimension>::New();
  transform->Scale(0.9);

  using InterpolatorType = itk::GaussianInterpolateImageFunction<ImageType, double>;
  const auto interpolator = InterpolatorType::New();
  auto       sigma = itk::MakeFilled<InterpolatorType::ArrayType>(1.0);
  interpolator->SetSigma(sigma);
  interpolator->SetAlpha(1.0);

  // CastImageFilter is a streaming-aware no-op; it produces a per-chunk BufferedRegion
  // upstream of the resampler, which is required to exercise the interpolator bug.
  const auto upstream = itk::CastImageFilter<ImageType, ImageType>::New();
  upstream->SetInput(input);

  const auto resampler = itk::ResampleImageFilter<ImageType, ImageType>::New();
  resampler->SetInput(upstream->GetOutput());
  resampler->SetTransform(transform);
  resampler->SetInterpolator(interpolator);
  resampler->SetSize(size);

  const auto streamer = itk::StreamingImageFilter<ImageType, ImageType>::New();
  streamer->SetInput(resampler->GetOutput());

  streamer->SetNumberOfStreamDivisions(1);
  ASSERT_NO_THROW(streamer->UpdateLargestPossibleRegion());
  const ImageType::Pointer unstreamed = streamer->GetOutput();
  unstreamed->DisconnectPipeline();

  input->Modified();
  streamer->SetNumberOfStreamDivisions(kNumberOfStreamDivisions);
  ASSERT_NO_THROW(streamer->UpdateLargestPossibleRegion());
  const ImageType::Pointer streamed = streamer->GetOutput();
  streamed->DisconnectPipeline();

  itk::ImageRegionIterator<ImageType> itU(unstreamed, unstreamed->GetLargestPossibleRegion());
  itk::ImageRegionIterator<ImageType> itS(streamed, streamed->GetLargestPossibleRegion());
  for (; !itU.IsAtEnd() && !itS.IsAtEnd(); ++itU, ++itS)
  {
    EXPECT_FLOAT_EQ(itU.Get(), itS.Get());
  }
  EXPECT_EQ(itU.IsAtEnd(), itS.IsAtEnd());
}


namespace
{
using BSplineImageType = itk::Image<float, 2>;
using BSplineInterpolatorType = itk::BSplineInterpolateImageFunction<BSplineImageType>;
using BSplineResamplerType = itk::ResampleImageFilter<BSplineImageType, BSplineImageType>;

constexpr itk::SizeValueType kBSplineInputSize{ 8 };
constexpr itk::SizeValueType kBSplineOutputSize{ 6 };
// Off the input grid, so that the spline order changes every output pixel.
constexpr double kBSplineOutputOrigin{ 1.25 };
constexpr float  kBSplineMaximumPixelValue{ 100.0f };

BSplineImageType::Pointer
MakeRandomBSplineInput()
{
  const auto input = BSplineImageType::New();
  input->SetRegions(BSplineImageType::SizeType::Filled(kBSplineInputSize));
  input->Allocate();
  std::mt19937                          randomNumberEngine{};
  std::uniform_real_distribution<float> distribution(0.0f, kBSplineMaximumPixelValue);
  for (itk::ImageRegionIterator<BSplineImageType> it(input, input->GetBufferedRegion()); !it.IsAtEnd(); ++it)
  {
    it.Set(distribution(randomNumberEngine));
  }
  return input;
}

BSplineResamplerType::Pointer
MakeResampler(const BSplineImageType * input, const unsigned int splineOrder)
{
  const auto interpolator = BSplineInterpolatorType::New();
  interpolator->SetSplineOrder(splineOrder);
  const auto resampler = BSplineResamplerType::New();
  resampler->SetInput(input);
  resampler->SetInterpolator(interpolator);
  resampler->SetSize(BSplineImageType::SizeType::Filled(kBSplineOutputSize));
  resampler->SetOutputOrigin(itk::MakePoint(kBSplineOutputOrigin, kBSplineOutputOrigin));
  return resampler;
}

std::vector<float>
PixelsOf(const BSplineImageType * image)
{
  return std::vector<float>(image->GetBufferPointer(),
                            image->GetBufferPointer() + image->GetBufferedRegion().GetNumberOfPixels());
}

BSplineInterpolatorType *
BSplineInterpolatorOf(BSplineResamplerType & resampler)
{
  return dynamic_cast<BSplineInterpolatorType *>(resampler.GetModifiableInterpolator());
}
} // namespace


// Changing the B-spline order after an Update() must make the next Update() use the new order.
TEST(ResampleImageFilter, ReexecutesWhenBSplineOrderChanges)
{
  const auto input = MakeRandomBSplineInput();
  const auto resampler = MakeResampler(input, 1);
  resampler->Update();
  const std::vector<float> linearPixels = PixelsOf(resampler->GetOutput());

  BSplineInterpolatorType * const interpolator = BSplineInterpolatorOf(*resampler);
  ASSERT_NE(interpolator, nullptr);
  const itk::ModifiedTimeType timeBefore = interpolator->GetMTime();
  interpolator->SetSplineOrder(3);
  EXPECT_GT(interpolator->GetMTime(), timeBefore);
  resampler->Update();

  const auto cubicResampler = MakeResampler(input, 3);
  cubicResampler->Update();
  const std::vector<float> cubicPixels = PixelsOf(cubicResampler->GetOutput());

  EXPECT_NE(linearPixels, cubicPixels);
  EXPECT_EQ(PixelsOf(resampler->GetOutput()), cubicPixels);
}


// Setting the B-spline order it already has must not mark the interpolator or the filter out of date.
TEST(ResampleImageFilter, KeepsUpToDateWhenBSplineOrderIsUnchanged)
{
  const auto input = MakeRandomBSplineInput();
  const auto resampler = MakeResampler(input, 3);
  resampler->Update();

  BSplineInterpolatorType * const interpolator = BSplineInterpolatorOf(*resampler);
  ASSERT_NE(interpolator, nullptr);
  const itk::ModifiedTimeType interpolatorTime = interpolator->GetMTime();
  const itk::ModifiedTimeType outputTime = resampler->GetOutput()->GetMTime();
  interpolator->SetSplineOrder(3);
  EXPECT_EQ(interpolator->GetMTime(), interpolatorTime);
  resampler->Update();
  EXPECT_EQ(resampler->GetOutput()->GetMTime(), outputTime);
}
