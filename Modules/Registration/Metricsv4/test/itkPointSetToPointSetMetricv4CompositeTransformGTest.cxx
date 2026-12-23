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

#include "itkEuclideanDistancePointSetToPointSetMetricv4.h"
#include "itkAffineTransform.h"
#include "itkGTest.h"
#include "itkMetricv4TestHelpers.h"

namespace
{
constexpr unsigned int Dimension = 3;
using ImageType = itk::Image<float, Dimension>;
using AffineType = itk::AffineTransform<double, Dimension>;
using CompositeType = itk::CompositeTransform<double, Dimension>;
using PointSetType = itk::PointSet<float, Dimension>;
using PointSetMetricType = itk::EuclideanDistancePointSetToPointSetMetricv4<PointSetType>;

PointSetMetricType::Pointer
MakeInitializedPointSetMetric(const ImageType * image, CompositeType * composite)
{
  auto metric = PointSetMetricType::New();
  itk::Testing::SetMetricv4TestPointSets(metric.GetPointer());
  itk::Testing::SetMetricv4VirtualDomain(metric.GetPointer(), image);
  metric->SetMovingTransform(composite);
  metric->Initialize();
  return metric;
}
} // namespace

TEST(PointSetToPointSetMetricv4CompositeTransform, ThrowsWhenGlobalAndDenseFieldAreOptimizedTogether)
{
  const auto image = itk::Testing::MakeMetricv4RampImage<ImageType>(8);
  const auto composite = itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(
    AffineType::New(), itk::Testing::MakeMetricv4ZeroFieldTransform(image.GetPointer()));

  const auto metric = MakeInitializedPointSetMetric(image, composite);

  PointSetMetricType::MeasureType    value{};
  PointSetMetricType::DerivativeType derivative;
  EXPECT_THROW(metric->GetValueAndDerivative(value, derivative), itk::ExceptionObject);
  EXPECT_EQ(derivative.GetSize(), 0U);
}

TEST(PointSetToPointSetMetricv4CompositeTransform, AcceptsDenseFieldOptimizedAlone)
{
  const auto image = itk::Testing::MakeMetricv4RampImage<ImageType>(8);
  const auto composite = itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(
    AffineType::New(), itk::Testing::MakeMetricv4ZeroFieldTransform(image.GetPointer()));
  composite->SetOnlyMostRecentTransformToOptimizeOn();

  const auto metric = MakeInitializedPointSetMetric(image, composite);

  PointSetMetricType::MeasureType    value{};
  PointSetMetricType::DerivativeType derivative;
  EXPECT_NO_THROW(metric->GetValueAndDerivative(value, derivative));
  EXPECT_EQ(derivative.GetSize(), composite->GetNumberOfParameters());
}

// With sparse storage off, the derivative has one vector per point, so the size of the field does not matter.
TEST(PointSetToPointSetMetricv4CompositeTransform, AcceptsFieldOfAnotherSizeStoredPerPoint)
{
  const auto image = itk::Testing::MakeMetricv4RampImage<ImageType>(8);
  const auto smallImage = itk::Testing::MakeMetricv4RampImage<ImageType>(4);
  const auto composite = itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(
    itk::Testing::MakeMetricv4ZeroFieldTransform(smallImage.GetPointer()),
    itk::Testing::MakeMetricv4ZeroFieldTransform(image.GetPointer()));
  // Only the field that was added last is compared with the virtual domain.
  composite->SetNthTransformToOptimizeOff(1);

  const auto metric = MakeInitializedPointSetMetric(image, composite);
  metric->SetStoreDerivativeAsSparseFieldForLocalSupportTransforms(false);

  PointSetMetricType::MeasureType    value{};
  PointSetMetricType::DerivativeType derivative;
  ASSERT_NO_THROW(metric->GetValueAndDerivative(value, derivative));

  const auto numberOfPoints = metric->GetFixedPointSet()->GetNumberOfPoints();
  ASSERT_EQ(derivative.GetSize(), Dimension * numberOfPoints);
  // The moving points are shifted by 0.5 along the first axis only.
  for (itk::SizeValueType n = 0; n < numberOfPoints; ++n)
  {
    EXPECT_NEAR(derivative[Dimension * n], 0.5, 1e-6);
    EXPECT_NEAR(derivative[Dimension * n + 1], 0.0, 1e-6);
    EXPECT_NEAR(derivative[Dimension * n + 2], 0.0, 1e-6);
  }
}
