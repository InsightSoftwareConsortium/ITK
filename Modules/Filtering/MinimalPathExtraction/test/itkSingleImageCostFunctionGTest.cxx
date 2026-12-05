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

#include "itkSingleImageCostFunction.h"
#include "itkBSplineInterpolateImageFunction.h"
#include "itkImage.h"
#include "itkImageRegionIteratorWithIndex.h"
#include "itkNearestNeighborInterpolateImageFunction.h"
#include <gtest/gtest.h>

TEST(SingleImageCostFunction, DerivativeUsesConfiguredInterpolator)
{
  using ImageType = itk::Image<float, 2>;
  using CostFunctionType = itk::SingleImageCostFunction<ImageType>;
  using NearestNeighborType = itk::NearestNeighborInterpolateImageFunction<ImageType, CostFunctionType::CoordinateType>;
  using BSplineType = itk::BSplineInterpolateImageFunction<ImageType, CostFunctionType::CoordinateType>;

  const auto image = ImageType::New();
  image->SetRegions(ImageType::SizeType::Filled(5));
  const ImageType::SpacingType spacing{ { 2.0, 1.0 } };
  image->SetSpacing(spacing);
  image->Allocate();
  for (itk::ImageRegionIteratorWithIndex<ImageType> it(image, image->GetBufferedRegion()); !it.IsAtEnd(); ++it)
  {
    const auto index = it.GetIndex();
    it.Set(static_cast<float>(index[0] * index[0] + index[1]));
  }

  const auto costFunction = CostFunctionType::New();
  costFunction->SetImage(image);
  costFunction->Initialize();

  CostFunctionType::ParametersType parameters(2);
  parameters[0] = 4.5;
  parameters[1] = 2.25;
  CostFunctionType::DerivativeType derivative;
  costFunction->GetDerivative(parameters, derivative);
  ASSERT_EQ(derivative.Size(), ImageType::ImageDimension);
  EXPECT_DOUBLE_EQ(derivative[0], 2.25);
  EXPECT_DOUBLE_EQ(derivative[1], 1.0);

  const auto nearestNeighbor = NearestNeighborType::New();
  costFunction->SetInterpolator(nearestNeighbor);
  costFunction->Initialize();

  CostFunctionType::MeasureType value{};
  costFunction->GetValueAndDerivative(parameters, value, derivative);
  EXPECT_DOUBLE_EQ(value, 6.0);
  for (unsigned int axis = 0; axis < ImageType::ImageDimension; ++axis)
  {
    auto left = parameters;
    auto right = parameters;
    left[axis] -= spacing[axis];
    right[axis] += spacing[axis];
    const auto expected = (costFunction->GetValue(right) - costFunction->GetValue(left)) / (2 * spacing[axis]);
    EXPECT_DOUBLE_EQ(derivative[axis], expected);
  }

  parameters[0] = 0.5;
  costFunction->GetDerivative(parameters, derivative);
  EXPECT_DOUBLE_EQ(derivative[0], 0.25);
  EXPECT_DOUBLE_EQ(derivative[1], 1.0);

  parameters[0] = 7.5;
  costFunction->GetDerivative(parameters, derivative);
  EXPECT_DOUBLE_EQ(derivative[0], 1.75);
  EXPECT_DOUBLE_EQ(derivative[1], 1.0);

  parameters[0] = 4.5;
  costFunction->SetInterpolator(BSplineType::New());
  costFunction->Initialize();
  costFunction->GetDerivative(parameters, derivative);
  auto left = parameters;
  auto right = parameters;
  left[0] -= spacing[0];
  right[0] += spacing[0];
  const auto expected = (costFunction->GetValue(right) - costFunction->GetValue(left)) / (2 * spacing[0]);
  EXPECT_DOUBLE_EQ(derivative[0], expected);

  costFunction->SetInterpolator(nullptr);
  costFunction->Initialize();
  costFunction->GetDerivative(parameters, derivative);
  EXPECT_DOUBLE_EQ(derivative[0], 2.25);
}
