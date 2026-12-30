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

#include "itkBasicErodeImageFilter.h"
#include "itkFlatStructuringElement.h"
#include "itkGTest.h"
#include "itkImageRegionConstIteratorWithIndex.h"
#include "itkMaskedRankImageFilter.h"
#include "itkRankImageFilter.h"

#include <algorithm>
#include <random>

namespace
{
using ImageType = itk::Image<unsigned char, 3>;
using KernelType = itk::FlatStructuringElement<3>;

ImageType::Pointer
MakeRandomImage(const ImageType::SizeType & size)
{
  const auto image = ImageType::New();
  image->SetRegions(size);
  image->Allocate();
  std::mt19937 generator(1);
  std::generate_n(image->GetBufferPointer(), image->GetBufferedRegion().GetNumberOfPixels(), [&generator] {
    return static_cast<unsigned char>(generator() % 256);
  });
  return image;
}

// The rank filters use a moving histogram. For rank 0 they compute an erosion.
template <typename TFilter>
void
ExpectRankZeroEqualsBasicErosion(TFilter & filter, const ImageType * image, const KernelType & kernel)
{
  filter.SetInput(image);
  filter.SetKernel(kernel);
  filter.SetRank(0.0f);
  filter.Update();

  const auto erodeFilter = itk::BasicErodeImageFilter<ImageType, ImageType, KernelType>::New();
  erodeFilter->SetInput(image);
  erodeFilter->SetKernel(kernel);
  erodeFilter->Update();

  for (itk::ImageRegionConstIteratorWithIndex<ImageType> it(erodeFilter->GetOutput(), image->GetBufferedRegion());
       !it.IsAtEnd();
       ++it)
  {
    ASSERT_EQ(filter.GetOutput()->GetPixel(it.GetIndex()), it.Get()) << "at " << it.GetIndex();
  }
}

// Calls `function(image, kernel)` for all images of 1, 2, 3 or 6 pixels per dimension. The radii are chosen so that
// each dimension is once the direction in which the histogram moves along a line.
template <typename TFunction>
void
ForEachThinImage(TFunction function)
{
  const KernelType::RadiusType radii[] = { { { 1, 1, 1 } }, { { 2, 1, 1 } }, { { 1, 2, 1 } }, { { 1, 1, 2 } } };
  for (const itk::SizeValueType x : { 1, 2, 3, 6 })
  {
    for (const itk::SizeValueType y : { 1, 2, 3, 6 })
    {
      for (const itk::SizeValueType z : { 1, 2, 3, 6 })
      {
        const auto image = MakeRandomImage({ { x, y, z } });
        for (const auto & radius : radii)
        {
          SCOPED_TRACE(testing::Message() << "size " << image->GetBufferedRegion().GetSize() << " radius " << radius);
          function(image, KernelType::Box(radius));
        }
      }
    }
  }
}
} // namespace

TEST(MovingHistogramThinImage, RankZeroEqualsErosion)
{
  ForEachThinImage([](const ImageType * image, const KernelType & kernel) {
    const auto filter = itk::RankImageFilter<ImageType, ImageType, KernelType>::New();
    ExpectRankZeroEqualsBasicErosion(*filter, image, kernel);
  });
}

TEST(MovingHistogramThinImage, MaskedRankZeroEqualsErosion)
{
  ForEachThinImage([](const ImageType * image, const KernelType & kernel) {
    const auto mask = ImageType::New();
    mask->SetRegions(image->GetBufferedRegion());
    mask->Allocate();
    mask->FillBuffer(1);

    const auto filter = itk::MaskedRankImageFilter<ImageType, ImageType, ImageType, KernelType>::New();
    filter->SetMaskImage(mask);
    filter->SetMaskValue(1);
    ExpectRankZeroEqualsBasicErosion(*filter, image, kernel);
  });
}
