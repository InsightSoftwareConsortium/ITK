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

#include "itkDiscreteGaussianImageFilter.h"
#include "itkGTest.h"
#include "itkImage.h"
#include "itkImageBufferRange.h"
#include "itkStreamingImageFilter.h"
#include "itkZeroFluxNeumannBoundaryCondition.h"

#include <algorithm> // For equal.
#include <random>
#include <utility> // For pair.

namespace
{
// Expects line by line smoothing to yield the pixels of the NeighborhoodOperatorImageFilter objects, which the filter
// uses when a boundary condition is set.
template <typename TInputImage, typename TOutputImage = TInputImage>
void
ExpectThePixelsOfNeighborhoodFilters(const typename TInputImage::RegionType &                     region,
                                     const itk::FixedArray<double, TInputImage::ImageDimension> & variance,
                                     const unsigned int filterDimensionality = TInputImage::ImageDimension,
                                     const bool         useImageSpacing = false)
{
  const auto image = TInputImage::New();
  image->SetRegions(region);
  image->Allocate();
  typename TInputImage::SpacingType spacing;
  for (unsigned int n = 0; n < TInputImage::ImageDimension; ++n)
  {
    spacing[n] = 0.8 + 0.3 * n;
  }
  image->SetSpacing(spacing);

  std::mt19937                     randomNumberEngine{};
  std::uniform_real_distribution<> randomNumberDistribution{ -1000.0, 1000.0 };
  for (auto & pixel : itk::ImageBufferRange(*image))
  {
    pixel = static_cast<typename TInputImage::PixelType>(randomNumberDistribution(randomNumberEngine));
  }

  using FilterType = itk::DiscreteGaussianImageFilter<TInputImage, TOutputImage>;
  const auto createFilter = [image, &variance, filterDimensionality, useImageSpacing] {
    const auto filter = FilterType::New();
    filter->SetInput(image);
    filter->SetVariance(variance);
    filter->SetFilterDimensionality(filterDimensionality);
    filter->SetUseImageSpacing(useImageSpacing);
    return filter;
  };

  const typename FilterType::Pointer                 neighborhoodFilter = createFilter();
  itk::ZeroFluxNeumannBoundaryCondition<TInputImage> boundaryCondition;
  neighborhoodFilter->SetInputBoundaryCondition(&boundaryCondition);
  neighborhoodFilter->Update();
  const itk::ImageBufferRange expectedPixels(*neighborhoodFilter->GetOutput());

  // With one work unit, a work unit smooths every slab of the image.
  for (const auto & [numberOfStreamDivisions, oneWorkUnit] :
       { std::pair{ 1u, false }, std::pair{ 5u, false }, std::pair{ 1u, true } })
  {
    const typename FilterType::Pointer lineByLineFilter = createFilter();
    if (oneWorkUnit)
    {
      lineByLineFilter->SetNumberOfWorkUnits(1);
    }
    const auto streamer = itk::StreamingImageFilter<TOutputImage, TOutputImage>::New();
    streamer->SetInput(lineByLineFilter->GetOutput());
    streamer->SetNumberOfStreamDivisions(numberOfStreamDivisions);
    streamer->UpdateLargestPossibleRegion();
    const itk::ImageBufferRange actualPixels(*streamer->GetOutput());
    ASSERT_EQ(actualPixels.size(), expectedPixels.size());
    EXPECT_TRUE(std::equal(expectedPixels.begin(), expectedPixels.end(), actualPixels.begin()))
      << numberOfStreamDivisions << " stream divisions, one work unit " << oneWorkUnit << ", region " << region
      << ", variance " << variance;
  }
}
} // namespace


TEST(DiscreteGaussianImageFilter, SmoothsLineByLineWithThePixelsOfNeighborhoodFilters)
{
  using FloatImageType = itk::Image<float, 3>;
  using ShortImageType = itk::Image<short, 3>;

  const itk::Index<3> origin{};
  const itk::Index<3> shiftedIndex{ { -7, 11, 5 } };
  const double        pyramidVariance[] = { 1.0, 1.0, 0.0 };
  const double        wideVariance[] = { 4.0, 0.25, 16.0 };

  ExpectThePixelsOfNeighborhoodFilters<FloatImageType>({ origin, { { 37, 23, 19 } } }, pyramidVariance);
  ExpectThePixelsOfNeighborhoodFilters<FloatImageType>({ shiftedIndex, { { 37, 23, 19 } } }, wideVariance);
  // An image that is narrower than the kernel.
  ExpectThePixelsOfNeighborhoodFilters<FloatImageType>({ origin, { { 37, 3, 19 } } }, wideVariance);
  // More slices than a thread smooths at a time.
  ExpectThePixelsOfNeighborhoodFilters<FloatImageType>({ origin, { { 300, 280, 12 } } }, pyramidVariance);

  ExpectThePixelsOfNeighborhoodFilters<FloatImageType>({ shiftedIndex, { { 37, 23, 19 } } }, wideVariance, 2);
  ExpectThePixelsOfNeighborhoodFilters<FloatImageType>({ origin, { { 37, 23, 19 } } }, wideVariance, 1);
  ExpectThePixelsOfNeighborhoodFilters<FloatImageType>({ origin, { { 37, 23, 19 } } }, wideVariance, 3, true);

  ExpectThePixelsOfNeighborhoodFilters<ShortImageType>({ shiftedIndex, { { 37, 23, 19 } } }, wideVariance);
  ExpectThePixelsOfNeighborhoodFilters<ShortImageType, FloatImageType>({ origin, { { 37, 23, 19 } } }, wideVariance);
  ExpectThePixelsOfNeighborhoodFilters<FloatImageType, ShortImageType>({ origin, { { 37, 23, 19 } } }, wideVariance);
  ExpectThePixelsOfNeighborhoodFilters<itk::Image<double, 3>>({ origin, { { 37, 23, 19 } } }, wideVariance);

  const double variance2D[] = { 4.0, 9.0 };
  ExpectThePixelsOfNeighborhoodFilters<itk::Image<float, 2>>({ { { 3, -4 } }, { { 37, 23 } } }, variance2D);
  const double variance1D[] = { 4.0 };
  ExpectThePixelsOfNeighborhoodFilters<itk::Image<float, 1>>({ { { 3 } }, { { 37 } } }, variance1D);
}


TEST(DiscreteGaussianImageFilter, RejectsAnImageWithoutPixels)
{
  using ImageType = itk::Image<float, 3>;

  const auto image = ImageType::New();
  image->SetRegions(itk::Size<3>{ { 37, 0, 19 } });
  image->Allocate();

  const auto filter = itk::DiscreteGaussianImageFilter<ImageType>::New();
  filter->SetInput(image);
  EXPECT_THROW(filter->Update(), itk::InvalidRequestedRegionError);
}
