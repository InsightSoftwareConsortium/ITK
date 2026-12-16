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

#include "itkBSplineInterpolateImageFunction.h"
#include "itkGTest.h"
#include "itkImage.h"
#include "itkImageBufferRange.h"
#include "itkImageRegionConstIteratorWithIndex.h"
#include "itkImageRegionIteratorWithIndex.h"

#include <random>
#include <vector>

namespace
{
using ImageType = itk::Image<float, 3>;
using InterpolatorType = itk::BSplineInterpolateImageFunction<ImageType>;
using ContinuousIndexType = InterpolatorType::ContinuousIndexType;
using CovariantVectorType = InterpolatorType::CovariantVectorType;

ImageType::Pointer
CreateRandomImage()
{
  const auto image = ImageType::New();
  image->SetRegions(ImageType::SizeType{ { 11, 9, 7 } });
  image->Allocate();
  image->SetSpacing(itk::MakeVector(0.7, 1.3, 2.5));

  // A rotation about the last axis, so that a derivative depends on the direction.
  ImageType::DirectionType direction{};
  direction(0, 0) = direction(1, 1) = 0.6;
  direction(0, 1) = -0.8;
  direction(1, 0) = 0.8;
  direction(2, 2) = 1.0;
  image->SetDirection(direction);

  std::mt19937                          randomNumberEngine{};
  std::uniform_real_distribution<float> randomNumberDistribution{};
  for (float & pixel : itk::ImageBufferRange(*image))
  {
    pixel = randomNumberDistribution(randomNumberEngine);
  }
  return image;
}

// Returns continuous indices anywhere in the buffer of the image, up to half a pixel beyond its first and last pixels.
std::vector<ContinuousIndexType>
CreateRandomContinuousIndices(const ImageType & image)
{
  const ImageType::SizeType size = image.GetBufferedRegion().GetSize();

  std::mt19937                     randomNumberEngine{};
  std::vector<ContinuousIndexType> indices(1000);
  for (ContinuousIndexType & index : indices)
  {
    for (unsigned int n = 0; n < ImageType::ImageDimension; ++n)
    {
      index[n] = std::uniform_real_distribution<>{ -0.5, size[n] - 0.5 }(randomNumberEngine);
    }
  }
  return indices;
}

InterpolatorType::Pointer
CreateInterpolator(const ImageType * const image, const unsigned int splineOrder)
{
  const auto interpolator = InterpolatorType::New();
  interpolator->SetSplineOrder(splineOrder);
  interpolator->SetNumberOfWorkUnits(2);
  interpolator->SetInputImage(image);
  return interpolator;
}
} // namespace


TEST(BSplineInterpolateImageFunction, InterpolatesThePixels)
{
  const ImageType::Pointer image = CreateRandomImage();

  for (const unsigned int splineOrder : { 0, 1, 2, 3, 4, 5 })
  {
    const InterpolatorType::Pointer interpolator = CreateInterpolator(image, splineOrder);

    for (itk::ImageRegionConstIteratorWithIndex<ImageType> iterator(image, image->GetBufferedRegion());
         !iterator.IsAtEnd();
         ++iterator)
    {
      const double value = interpolator->EvaluateAtContinuousIndex(ContinuousIndexType(iterator.GetIndex()));
      ASSERT_NEAR(value, iterator.Get(), splineOrder < 2 ? 0.0 : 1e-8)
        << "Spline order " << splineOrder << ", index " << iterator.GetIndex();
    }
  }
}


TEST(BSplineInterpolateImageFunction, EachMethodEvaluatesTheSame)
{
  const ImageType::Pointer               image = CreateRandomImage();
  const std::vector<ContinuousIndexType> indices = CreateRandomContinuousIndices(*image);

  for (const unsigned int splineOrder : { 0, 1, 2, 3, 4, 5 })
  {
    const InterpolatorType::Pointer interpolator = CreateInterpolator(image, splineOrder);

    for (const ContinuousIndexType & index : indices)
    {
      const double              value = interpolator->EvaluateAtContinuousIndex(index);
      const CovariantVectorType derivative = interpolator->EvaluateDerivativeAtContinuousIndex(index);
      double                    valueOfBoth{};
      CovariantVectorType       derivativeOfBoth{};
      interpolator->EvaluateValueAndDerivativeAtContinuousIndex(index, valueOfBoth, derivativeOfBoth);
      ASSERT_EQ(valueOfBoth, value) << "Spline order " << splineOrder << ", index " << index;
      ASSERT_EQ(derivativeOfBoth, derivative) << "Spline order " << splineOrder << ", index " << index;

      constexpr itk::ThreadIdType threadId{ 1 };
      interpolator->EvaluateValueAndDerivativeAtContinuousIndex(index, valueOfBoth, derivativeOfBoth, threadId);
      ASSERT_EQ(valueOfBoth, value) << "Spline order " << splineOrder << ", index " << index;
      ASSERT_EQ(derivativeOfBoth, derivative) << "Spline order " << splineOrder << ", index " << index;
      ASSERT_EQ(interpolator->EvaluateAtContinuousIndex(index, threadId), value);
      ASSERT_EQ(interpolator->EvaluateDerivativeAtContinuousIndex(index, threadId), derivative);
    }
  }
}


TEST(BSplineInterpolateImageFunction, SeparableImageHasSeparableInterpolation)
{
  // An image whose pixels are the products of the pixels of three lines.
  using LineType = itk::Image<double, 1>;
  using ProductImageType = itk::Image<double, 3>;
  constexpr auto size = ProductImageType::SizeType{ { 11, 9, 7 } };

  std::mt19937                     randomNumberEngine{};
  std::uniform_real_distribution<> randomNumberDistribution{ 1.0, 2.0 };
  LineType::Pointer                lines[3];
  for (unsigned int n = 0; n < 3; ++n)
  {
    lines[n] = LineType::New();
    lines[n]->SetRegions(LineType::SizeType{ { size[n] } });
    lines[n]->Allocate();
    for (double & pixel : itk::ImageBufferRange(*lines[n]))
    {
      pixel = randomNumberDistribution(randomNumberEngine);
    }
  }
  const auto image = ProductImageType::New();
  image->SetRegions(size);
  image->Allocate();
  for (itk::ImageRegionIteratorWithIndex<ProductImageType> iterator(image, image->GetBufferedRegion());
       !iterator.IsAtEnd();
       ++iterator)
  {
    const ProductImageType::IndexType index = iterator.GetIndex();
    iterator.Set(lines[0]->GetPixel({ { index[0] } }) * lines[1]->GetPixel({ { index[1] } }) *
                 lines[2]->GetPixel({ { index[2] } }));
  }

  for (const unsigned int splineOrder : { 0, 1, 2, 3, 4, 5 })
  {
    using LineInterpolatorType = itk::BSplineInterpolateImageFunction<LineType>;
    LineInterpolatorType::Pointer lineInterpolators[3];
    for (unsigned int n = 0; n < 3; ++n)
    {
      lineInterpolators[n] = LineInterpolatorType::New();
      lineInterpolators[n]->SetSplineOrder(splineOrder);
      lineInterpolators[n]->SetInputImage(lines[n]);
    }
    const auto interpolator = itk::BSplineInterpolateImageFunction<ProductImageType>::New();
    interpolator->SetSplineOrder(splineOrder);
    interpolator->SetInputImage(image);

    for (unsigned int sample = 0; sample < 1000; ++sample)
    {
      // Anywhere in the buffer, up to half a pixel beyond its first and last pixels.
      ContinuousIndexType index;
      double              lineValues[3];
      double              lineDerivatives[3];
      for (unsigned int n = 0; n < 3; ++n)
      {
        index[n] = std::uniform_real_distribution<>{ -0.5, size[n] - 0.5 }(randomNumberEngine);
        itk::CovariantVector<double, 1> lineDerivative{};
        lineInterpolators[n]->EvaluateValueAndDerivativeAtContinuousIndex(
          LineInterpolatorType::ContinuousIndexType(&index[n]), lineValues[n], lineDerivative);
        lineDerivatives[n] = lineDerivative[0];
      }

      double              value{};
      CovariantVectorType derivative{};
      interpolator->EvaluateValueAndDerivativeAtContinuousIndex(index, value, derivative);

      constexpr double tolerance{ 1e-11 };
      ASSERT_NEAR(value, lineValues[0] * lineValues[1] * lineValues[2], tolerance)
        << "Spline order " << splineOrder << ", index " << index;
      ASSERT_NEAR(derivative[0], lineDerivatives[0] * lineValues[1] * lineValues[2], tolerance);
      ASSERT_NEAR(derivative[1], lineValues[0] * lineDerivatives[1] * lineValues[2], tolerance);
      ASSERT_NEAR(derivative[2], lineValues[0] * lineValues[1] * lineDerivatives[2], tolerance);
    }
  }
}


TEST(BSplineInterpolateImageFunction, DerivativeIsTheSlopeOfTheValue)
{
  const ImageType::Pointer               image = CreateRandomImage();
  const std::vector<ContinuousIndexType> indices = CreateRandomContinuousIndices(*image);

  // An order of 2 at least, for a derivative that is continuous.
  for (const unsigned int splineOrder : { 2, 3, 4, 5 })
  {
    const InterpolatorType::Pointer interpolator = CreateInterpolator(image, splineOrder);

    for (const bool useImageDirection : { false, true })
    {
      interpolator->SetUseImageDirection(useImageDirection);

      for (const ContinuousIndexType & index : indices)
      {
        // The slope along each axis of the grid, over a step of physical length 2 * delta.
        constexpr double    delta{ 1e-5 };
        CovariantVectorType slope{};
        for (unsigned int n = 0; n < ImageType::ImageDimension; ++n)
        {
          const double        step = delta / image->GetSpacing()[n];
          ContinuousIndexType before = index;
          ContinuousIndexType after = index;
          before[n] -= step;
          after[n] += step;
          slope[n] =
            (interpolator->EvaluateAtContinuousIndex(after) - interpolator->EvaluateAtContinuousIndex(before)) /
            (2 * delta);
        }
        if (useImageDirection)
        {
          slope = image->TransformLocalVectorToPhysicalVector(slope);
        }

        const CovariantVectorType derivative = interpolator->EvaluateDerivativeAtContinuousIndex(index);
        for (unsigned int n = 0; n < ImageType::ImageDimension; ++n)
        {
          ASSERT_NEAR(derivative[n], slope[n], 1e-5)
            << "Spline order " << splineOrder << ", index " << index << ", axis " << n;
        }
      }
    }
  }
}
