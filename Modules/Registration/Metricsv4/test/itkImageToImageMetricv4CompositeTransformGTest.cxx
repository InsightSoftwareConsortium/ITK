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

#include "itkJointHistogramMutualInformationImageToImageMetricv4.h"
#include "itkMeanSquaresImageToImageMetricv4.h"
#include "itkAffineTransform.h"
#include "itkGTest.h"
#include "itkMetricv4TestHelpers.h"

namespace
{
constexpr unsigned int Dimension = 3;
using ImageType = itk::Image<float, Dimension>;
using MetricType = itk::MeanSquaresImageToImageMetricv4<ImageType, ImageType>;
using AffineType = itk::AffineTransform<double, Dimension>;
using CompositeType = itk::CompositeTransform<double, Dimension>;

MetricType::Pointer
MakeInitializedMetric(const ImageType * image, CompositeType * composite)
{
  auto metric = MetricType::New();
  metric->SetFixedImage(image);
  metric->SetMovingImage(image);
  metric->SetMovingTransform(composite);
  metric->Initialize();
  return metric;
}

void
ExpectDerivativeAccepted(MetricType * metric)
{
  MetricType::MeasureType    value{};
  MetricType::DerivativeType derivative;
  ASSERT_NO_THROW(metric->GetValueAndDerivative(value, derivative));
  EXPECT_EQ(derivative.GetSize(), metric->GetNumberOfParameters());
}

// The rejection precedes the derivative allocation.
void
ExpectDerivativeRejected(MetricType * metric)
{
  MetricType::MeasureType    value{};
  MetricType::DerivativeType derivative;
  EXPECT_THROW(metric->GetValueAndDerivative(value, derivative), itk::ExceptionObject);
  EXPECT_EQ(derivative.GetSize(), 0U);
}
} // namespace

TEST(ImageToImageMetricv4CompositeTransform, ThrowsWhenGlobalAndDenseFieldAreOptimizedTogether)
{
  const auto image = itk::Testing::MakeMetricv4RampImage<ImageType>(8);
  const auto composite = itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(
    AffineType::New(), itk::Testing::MakeMetricv4ZeroFieldTransform(image.GetPointer()));
  ASSERT_NE(composite->GetNumberOfLocalParameters(), composite->GetNumberOfParameters());

  ExpectDerivativeRejected(MakeInitializedMetric(image, composite));
}

TEST(ImageToImageMetricv4CompositeTransform, ThrowsWhenDenseFieldsOfDifferentSizesAreOptimizedTogether)
{
  const auto image = itk::Testing::MakeMetricv4RampImage<ImageType>(8);
  const auto smallImage = itk::Testing::MakeMetricv4RampImage<ImageType>(4);
  const auto composite = itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(
    itk::Testing::MakeMetricv4ZeroFieldTransform(smallImage.GetPointer()),
    itk::Testing::MakeMetricv4ZeroFieldTransform(image.GetPointer()));

  ExpectDerivativeRejected(MakeInitializedMetric(image, composite));
}

TEST(ImageToImageMetricv4CompositeTransform, AcceptsDenseFieldOptimizedAlone)
{
  const auto image = itk::Testing::MakeMetricv4RampImage<ImageType>(8);
  const auto composite = itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(
    AffineType::New(), itk::Testing::MakeMetricv4ZeroFieldTransform(image.GetPointer()));
  composite->SetOnlyMostRecentTransformToOptimizeOn();

  ExpectDerivativeAccepted(MakeInitializedMetric(image, composite));
}

TEST(ImageToImageMetricv4CompositeTransform, AcceptsGlobalTransformsOptimizedTogether)
{
  const auto image = itk::Testing::MakeMetricv4RampImage<ImageType>(8);
  const auto composite =
    itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(AffineType::New(), AffineType::New());

  ExpectDerivativeAccepted(MakeInitializedMetric(image, composite));
}

TEST(ImageToImageMetricv4CompositeTransform, AcceptsGlobalTransformOptimizedOverFixedDenseField)
{
  const auto image = itk::Testing::MakeMetricv4RampImage<ImageType>(8);
  const auto composite = itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(
    itk::Testing::MakeMetricv4ZeroFieldTransform(image.GetPointer()), AffineType::New());
  composite->SetOnlyMostRecentTransformToOptimizeOn();
  ASSERT_EQ(composite->GetNumberOfLocalParameters(), composite->GetNumberOfParameters());

  ExpectDerivativeAccepted(MakeInitializedMetric(image, composite));
}

TEST(ImageToImageMetricv4CompositeTransform, JointHistogramValueIsAvailableAfterDerivativeIsRejected)
{
  const auto image = itk::Testing::MakeMetricv4RampImage<ImageType>(8);
  const auto composite = itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(
    AffineType::New(), itk::Testing::MakeMetricv4ZeroFieldTransform(image.GetPointer()));

  using JointHistogramMetricType = itk::JointHistogramMutualInformationImageToImageMetricv4<ImageType, ImageType>;
  auto metric = JointHistogramMetricType::New();
  metric->SetFixedImage(image);
  metric->SetMovingImage(image);
  metric->SetMovingTransform(composite);
  metric->Initialize();
  const auto expectedValue = metric->GetValue();

  JointHistogramMetricType::MeasureType    value{};
  JointHistogramMetricType::DerivativeType derivative;
  EXPECT_THROW(metric->GetValueAndDerivative(value, derivative), itk::ExceptionObject);
  EXPECT_EQ(metric->GetValue(), expectedValue);
}
