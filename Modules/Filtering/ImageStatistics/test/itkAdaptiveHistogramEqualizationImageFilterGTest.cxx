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

#include "itkAdaptiveHistogramEqualizationImageFilter.h"
#include "itkImageRegionConstIterator.h"
#include "itkGTest.h"

#include <algorithm>
#include <random>

// A constant image has zero intensity range; equalization must be an identity mapping
// instead of dividing by zero and producing NaN everywhere (issue #6575, B9).
TEST(AdaptiveHistogramEqualizationImageFilter, ConstantImageIsIdentity)
{
  using ImageType = itk::Image<float, 2>;
  auto image = ImageType::New();
  image->SetRegions(ImageType::RegionType{ ImageType::IndexType{}, ImageType::SizeType::Filled(16) });
  image->Allocate();
  image->FillBuffer(7.0F);

  using FilterType = itk::AdaptiveHistogramEqualizationImageFilter<ImageType>;
  auto filter = FilterType::New();
  filter->SetInput(image);
  filter->SetRadius(2);
  filter->Update();

  itk::ImageRegionConstIterator<ImageType> it(filter->GetOutput(), filter->GetOutput()->GetBufferedRegion());
  for (it.GoToBegin(); !it.IsAtEnd(); ++it)
  {
    ASSERT_EQ(it.Get(), 7.0F);
  }
}

// The moving histogram starts again in each work unit, so its state must not leak into the output of a thin image.
TEST(AdaptiveHistogramEqualizationImageFilter, ThinImageIsIndependentOfWorkUnits)
{
  using ImageType = itk::Image<float, 3>;
  auto image = ImageType::New();
  image->SetRegions(ImageType::SizeType{ { 50, 2, 50 } });
  image->Allocate();
  std::mt19937 generator(1);
  std::generate_n(image->GetBufferPointer(), image->GetBufferedRegion().GetNumberOfPixels(), [&generator] {
    return static_cast<float>(generator() % 256);
  });

  const auto equalize = [image](const itk::ThreadIdType numberOfWorkUnits) {
    auto filter = itk::AdaptiveHistogramEqualizationImageFilter<ImageType>::New();
    filter->SetInput(image);
    filter->SetRadius(2);
    filter->SetNumberOfWorkUnits(numberOfWorkUnits);
    filter->Update();
    return ImageType::Pointer(filter->GetOutput());
  };
  const auto expected = equalize(1);
  for (const itk::ThreadIdType numberOfWorkUnits : { 2, 5 })
  {
    const auto                               actual = equalize(numberOfWorkUnits);
    itk::ImageRegionConstIterator<ImageType> expectedIt(expected, expected->GetBufferedRegion());
    itk::ImageRegionConstIterator<ImageType> actualIt(actual, actual->GetBufferedRegion());
    for (; !expectedIt.IsAtEnd(); ++expectedIt, ++actualIt)
    {
      ASSERT_EQ(actualIt.Get(), expectedIt.Get())
        << "at " << expectedIt.GetIndex() << " with " << numberOfWorkUnits << " work units";
    }
  }
}
