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

#include "itkCorrelationImageToImageMetricv4.h"
#include "itkEuclideanDistancePointSetToPointSetMetricv4.h"
#include "itkMattesMutualInformationImageToImageMetricv4.h"
#include "itkMeanSquaresImageToImageMetricv4.h"
#include "itkObjectToObjectMultiMetricv4.h"
#include "itkAffineTransform.h"
#include "itkGTest.h"
#include "itkMetricv4TestHelpers.h"

#include <type_traits>
#include <vector>

namespace
{
constexpr unsigned int Dimension = 3;
using ImageType = itk::Image<float, Dimension>;
using TransformType = itk::Transform<double, Dimension, Dimension>;
using PointSetType = itk::PointSet<float, Dimension>;

// Acts like a metric with more than 2^32 - 1 parameters: only the full count is available.
template <typename TMetric>
class FullCountOnlyMetric : public TMetric
{
public:
  ITK_DISALLOW_COPY_AND_MOVE(FullCountOnlyMetric);
  using Self = FullCountOnlyMetric;
  using Superclass = TMetric;
  using Pointer = itk::SmartPointer<Self>;
  itkNewMacro(Self);
  itkOverrideGetNameOfClassMacro(FullCountOnlyMetric);

  typename Superclass::NumberOfParametersType
  GetNumberOfParameters() const override
  {
    itkExceptionStringMacro("The parameter count does not fit in 32 bits.");
  }

protected:
  FullCountOnlyMetric() = default;
  ~FullCountOnlyMetric() override = default;
};

template <typename TMetric>
typename TMetric::DerivativeType
ComputeDerivative(TMetric * metric)
{
  typename TMetric::MeasureType    value{};
  typename TMetric::DerivativeType derivative;
  EXPECT_NO_THROW(metric->GetValueAndDerivative(value, derivative));
  return derivative;
}

template <typename TMetric>
typename TMetric::Pointer
MakeImageMetric(TransformType * transform)
{
  const auto fixedImage = itk::Testing::MakeMetricv4RampImage<ImageType>(8);
  const auto movingImage = itk::Testing::MakeMetricv4RampImage<ImageType>(8);
  for (itk::ImageRegionIterator<ImageType> it(movingImage, movingImage->GetBufferedRegion()); !it.IsAtEnd(); ++it)
  {
    it.Set(it.Get() * it.Get() / 100.0F);
  }
  auto metric = TMetric::New();
  metric->SetFixedImage(fixedImage);
  metric->SetMovingImage(movingImage);
  metric->SetMovingTransform(transform);
  metric->Initialize();
  return metric;
}

template <typename TMetric>
typename TMetric::Pointer
MakePointSetMetric(TransformType * transform)
{
  auto metric = TMetric::New();
  itk::Testing::SetMetricv4TestPointSets(metric.GetPointer());
  itk::Testing::SetMetricv4VirtualDomain(metric.GetPointer(),
                                         itk::Testing::MakeMetricv4RampImage<ImageType>(8).GetPointer());
  metric->SetMovingTransform(transform);
  metric->Initialize();
  return metric;
}

template <typename TDerivative>
void
ExpectSameNonzeroDerivative(const TDerivative & actual, const TDerivative & expected, const TransformType * transform)
{
  ASSERT_EQ(expected.GetSize(), transform->GetNumberOfParameters());
  ASSERT_EQ(actual.GetSize(), expected.GetSize());
  const double tolerance = 1e-9 * expected.inf_norm();
  EXPECT_GT(tolerance, 0.0);
  EXPECT_LE((actual - expected).inf_norm(), tolerance);
}

TransformType::Pointer
MakeDenseFieldTransform()
{
  return itk::Testing::MakeMetricv4ZeroFieldTransform(itk::Testing::MakeMetricv4RampImage<ImageType>(8).GetPointer())
    .GetPointer();
}

template <typename TMetric>
class Metricv4FullParameterCount : public testing::Test
{};

using ImageMetricTypes = testing::Types<itk::MeanSquaresImageToImageMetricv4<ImageType, ImageType>,
                                        itk::CorrelationImageToImageMetricv4<ImageType, ImageType>,
                                        itk::MattesMutualInformationImageToImageMetricv4<ImageType, ImageType>>;
TYPED_TEST_SUITE(Metricv4FullParameterCount, ImageMetricTypes);
} // namespace

TYPED_TEST(Metricv4FullParameterCount, ImageMetricSizesItsDerivativeFromTheFullCount)
{
  std::vector<TransformType::Pointer> transforms{ itk::AffineTransform<double, Dimension>::New().GetPointer() };
  // CorrelationImageToImageMetricv4 supports only global transforms.
  if (!std::is_same_v<TypeParam, itk::CorrelationImageToImageMetricv4<ImageType, ImageType>>)
  {
    transforms.push_back(MakeDenseFieldTransform());
  }
  for (const TransformType::Pointer & transform : transforms)
  {
    const auto expected = ComputeDerivative(MakeImageMetric<TypeParam>(transform).GetPointer());
    const auto actual = ComputeDerivative(MakeImageMetric<FullCountOnlyMetric<TypeParam>>(transform).GetPointer());
    ExpectSameNonzeroDerivative(actual, expected, transform);
  }
}

TEST(Metricv4FullParameterCount, PointSetMetricSizesItsDerivativeFromTheFullCount)
{
  using MetricType = itk::EuclideanDistancePointSetToPointSetMetricv4<PointSetType>;
  const auto transform = MakeDenseFieldTransform();
  const auto expected = ComputeDerivative(MakePointSetMetric<MetricType>(transform).GetPointer());
  const auto actual = ComputeDerivative(MakePointSetMetric<FullCountOnlyMetric<MetricType>>(transform).GetPointer());
  ExpectSameNonzeroDerivative(actual, expected, transform);
}

TEST(Metricv4FullParameterCount, MultiMetricSizesItsDerivativeFromTheFullCount)
{
  using MetricType = itk::MeanSquaresImageToImageMetricv4<ImageType, ImageType>;
  using MultiMetricType = itk::ObjectToObjectMultiMetricv4<Dimension, Dimension, ImageType>;
  const auto transform = MakeDenseFieldTransform();
  const auto expected = ComputeDerivative(MakeImageMetric<MetricType>(transform).GetPointer());

  const auto multiMetric = FullCountOnlyMetric<MultiMetricType>::New();
  multiMetric->AddMetric(MakeImageMetric<FullCountOnlyMetric<MetricType>>(transform));
  multiMetric->SetMovingTransform(transform);
  multiMetric->Initialize();
  ExpectSameNonzeroDerivative(ComputeDerivative(multiMetric.GetPointer()), expected, transform);
}

TEST(Metricv4FullParameterCount, MultiMetricRejectsMixedCompositeBeforeSizingTheDerivative)
{
  using MetricType = itk::MeanSquaresImageToImageMetricv4<ImageType, ImageType>;
  using MultiMetricType = itk::ObjectToObjectMultiMetricv4<Dimension, Dimension, ImageType>;
  const auto composite = itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(
    itk::AffineTransform<double, Dimension>::New(), MakeDenseFieldTransform());
  // Initialize() accepts only one optimized transform.
  composite->SetOnlyMostRecentTransformToOptimizeOn();

  const auto multiMetric = MultiMetricType::New();
  multiMetric->AddMetric(MakeImageMetric<MetricType>(composite));
  multiMetric->SetMovingTransform(composite);
  multiMetric->Initialize();
  composite->SetAllTransformsToOptimizeOn();

  MultiMetricType::MeasureType    value{};
  MultiMetricType::DerivativeType derivative;
  EXPECT_THROW(multiMetric->GetValueAndDerivative(value, derivative), itk::ExceptionObject);
  EXPECT_EQ(derivative.GetSize(), 0U);
}
