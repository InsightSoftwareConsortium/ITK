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

#include "itkBSplineDecompositionImageFilter.h"
#include "itkGTest.h"
#include "itkImage.h"
#include "itkImageBufferRange.h"

#include <random>
#include <vector>

namespace
{
using ImageType = itk::Image<float, 3>;

ImageType::Pointer
CreateRandomImage()
{
  const auto image = ImageType::New();
  image->SetRegions(ImageType::SizeType{ { 23, 17, 13 } });
  image->Allocate();

  std::mt19937                          randomNumberEngine{};
  std::uniform_real_distribution<float> randomNumberDistribution{};
  for (float & pixel : itk::ImageBufferRange(*image))
  {
    pixel = randomNumberDistribution(randomNumberEngine);
  }
  return image;
}
template <typename TImage>
void
ExpectAbortThrowsProcessAborted(TImage * const image)
{
  const auto filter = itk::BSplineDecompositionImageFilter<TImage, TImage>::New();
  filter->SetInput(image);
  filter->AddObserver(itk::ProgressEvent(), [&filter](const itk::EventObject &) { filter->AbortGenerateDataOn(); });

  EXPECT_THROW(filter->Update(), itk::ProcessAborted);
}
} // namespace


TEST(BSplineDecompositionImageFilter, CoefficientsDoNotDependOnNumberOfWorkUnits)
{
  const auto image = CreateRandomImage();

  const auto computeCoefficients = [image](const unsigned int splineOrder, const itk::ThreadIdType numberOfWorkUnits) {
    const auto filter = itk::BSplineDecompositionImageFilter<ImageType, ImageType>::New();
    filter->SetInput(image);
    filter->SetSplineOrder(splineOrder);
    filter->SetNumberOfWorkUnits(numberOfWorkUnits);
    filter->Update();

    const itk::ImageBufferRange coefficients(*filter->GetOutput());
    return std::vector<float>(coefficients.cbegin(), coefficients.cend());
  };

  for (const unsigned int splineOrder : { 2, 3, 4, 5 })
  {
    EXPECT_EQ(computeCoefficients(splineOrder, 1), computeCoefficients(splineOrder, 8))
      << "Spline order " << splineOrder;
  }
}


TEST(BSplineDecompositionImageFilter, AbortGenerateDataThrowsProcessAborted)
{
  ExpectAbortThrowsProcessAborted(CreateRandomImage().GetPointer());

  // A 1-D image has one progress event, the last one.
  using LineType = itk::Image<float, 1>;
  const auto line = LineType::New();
  line->SetRegions(LineType::SizeType{ { 23 } });
  line->AllocateInitialized();
  ExpectAbortThrowsProcessAborted(line.GetPointer());
}
