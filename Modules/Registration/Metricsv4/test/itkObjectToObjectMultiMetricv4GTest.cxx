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

#include "itkConjugateGradientLineSearchOptimizerv4.h"
#include "itkCorrelationImageToImageMetricv4.h"
#include "itkDisplacementFieldTransform.h"
#include "itkEuclideanDistancePointSetToPointSetMetricv4.h"
#include "itkGradientDescentOptimizerv4.h"
#include "itkImageRegionIterator.h"
#include "itkImageRegionIteratorWithIndex.h"
#include "itkMeanSquaresImageToImageMetricv4.h"
#include "itkObjectToObjectMultiMetricv4.h"
#include "itkTranslationTransform.h"
#include "itkGTest.h"

#include <cmath>
#include <string>

namespace
{
constexpr unsigned int Dimension = 2;
using ImageType = itk::Image<float, Dimension>;
using MultiMetricType = itk::ObjectToObjectMultiMetricv4<Dimension, Dimension>;
using MetricType = itk::MeanSquaresImageToImageMetricv4<ImageType, ImageType, MultiMetricType::VirtualImageType>;
using TransformType = itk::TranslationTransform<double, Dimension>;
using FieldTransformType = itk::DisplacementFieldTransform<double, Dimension>;
using PointSetType = itk::PointSet<float, Dimension>;
using PointSetMetricType = itk::EuclideanDistancePointSetToPointSetMetricv4<PointSetType>;

using DoubleImageType = itk::Image<double, Dimension>;
using DoubleMultiMetricType = itk::ObjectToObjectMultiMetricv4<Dimension, Dimension, DoubleImageType>;
using MeanSquaresMetricType = itk::MeanSquaresImageToImageMetricv4<DoubleImageType, DoubleImageType>;
using CorrelationMetricType = itk::CorrelationImageToImageMetricv4<DoubleImageType, DoubleImageType>;

// A sub-metric whose derivative does not match the transform's parameter count.
class ShortDerivativeMetric : public MetricType
{
public:
  ITK_DISALLOW_COPY_AND_MOVE(ShortDerivativeMetric);

  using Self = ShortDerivativeMetric;
  using Superclass = MetricType;
  using Pointer = itk::SmartPointer<Self>;

  itkNewMacro(Self);
  itkOverrideGetNameOfClassMacro(ShortDerivativeMetric);

  void
  GetValueAndDerivative(MeasureType & value, DerivativeType & derivative) const override
  {
    Superclass::GetValueAndDerivative(value, derivative);
    derivative.SetSize(1);
  }

protected:
  ShortDerivativeMetric() = default;
  ~ShortDerivativeMetric() override = default;
};

ImageType::Pointer
MakeImage()
{
  auto image = ImageType::New();
  image->SetRegions(ImageType::SizeType::Filled(8));
  image->AllocateInitialized();
  float value = 0;
  for (itk::ImageRegionIterator<ImageType> it(image, image->GetBufferedRegion()); !it.IsAtEnd(); ++it)
  {
    it.Set(value += 0.5F);
  }
  return image;
}

template <typename TMetric>
void
SetVirtualDomain(TMetric * metric, const ImageType * image)
{
  metric->SetVirtualDomain(image->GetSpacing(), image->GetOrigin(), image->GetDirection(), image->GetBufferedRegion());
}

template <typename TSubMetric>
MultiMetricType::Pointer
MakeInitializedImageMultiMetric(TransformType * transform)
{
  const auto image = MakeImage();
  auto       subMetric = TSubMetric::New();
  subMetric->SetFixedImage(image);
  subMetric->SetMovingImage(image);
  subMetric->SetMovingTransform(transform);

  auto multiMetric = MultiMetricType::New();
  multiMetric->AddMetric(subMetric);
  multiMetric->SetMovingTransform(transform);
  multiMetric->Initialize();
  return multiMetric;
}

MultiMetricType::Pointer
MakeInitializedPointSetMultiMetric(const ImageType *                      image,
                                   MultiMetricType::MovingTransformType * transform,
                                   const bool                             storeAsSparseField,
                                   const bool                             calculateInTangentSpace = false)
{
  auto fixedPoints = PointSetType::New();
  auto movingPoints = PointSetType::New();
  for (itk::IdentifierType n = 0; n < 4; ++n)
  {
    auto point = itk::MakeFilled<PointSetType::PointType>(1.0F + static_cast<float>(n));
    fixedPoints->SetPoint(n, point);
    point[0] += 0.5F;
    movingPoints->SetPoint(n, point);
  }

  auto subMetric = PointSetMetricType::New();
  subMetric->SetFixedPointSet(fixedPoints);
  subMetric->SetMovingPointSet(movingPoints);
  subMetric->SetMovingTransform(transform);
  SetVirtualDomain(subMetric.GetPointer(), image);
  subMetric->SetStoreDerivativeAsSparseFieldForLocalSupportTransforms(storeAsSparseField);
  subMetric->SetCalculateValueAndDerivativeInTangentSpace(calculateInTangentSpace);

  auto multiMetric = MultiMetricType::New();
  multiMetric->AddMetric(subMetric);
  multiMetric->SetMovingTransform(transform);
  SetVirtualDomain(multiMetric.GetPointer(), image);
  multiMetric->Initialize();
  return multiMetric;
}

void
ExpectDerivativeSizeException(const MultiMetricType * multiMetric)
{
  MultiMetricType::MeasureType    value{};
  MultiMetricType::DerivativeType derivative;
  try
  {
    multiMetric->GetValueAndDerivative(value, derivative);
    FAIL() << "Expected an exception for the sub-metric derivative size.";
  }
  catch (const itk::ExceptionObject & exception)
  {
    EXPECT_NE(std::string(exception.GetDescription()).find("returned a derivative of size"), std::string::npos);
  }
}

DoubleImageType::Pointer
MakeGaussianBlob(const double centerX, const double centerY, const double sigma, const double amplitude)
{
  auto image = DoubleImageType::New();
  image->SetRegions(DoubleImageType::SizeType::Filled(32));
  image->Allocate();
  for (itk::ImageRegionIteratorWithIndex<DoubleImageType> it(image, image->GetBufferedRegion()); !it.IsAtEnd(); ++it)
  {
    const auto & idx = it.GetIndex();
    const double dx = static_cast<double>(idx[0]) - centerX;
    const double dy = static_cast<double>(idx[1]) - centerY;
    it.Set(amplitude * std::exp(-(dx * dx + dy * dy) / (2.0 * sigma * sigma)));
  }
  return image;
}

template <typename TOptimizer>
struct OptimizationSummary
{
  itk::SizeValueType            iterations{};
  double                        finalValue{};
  TransformType::ParametersType finalParameters;
};

template <typename TOptimizer>
OptimizationSummary<TOptimizer>
RunOrderTest(const bool swapMetrics)
{
  // Two channels with distinct optimal translations so metric ordering affects any metric-0-only scalar.
  const auto fixedA = MakeGaussianBlob(15.0, 15.0, 4.0, 1.0);
  const auto movingA = MakeGaussianBlob(18.0, 15.0, 4.0, 1.0);
  const auto fixedB = MakeGaussianBlob(15.0, 15.0, 3.0, 10.0);
  const auto movingB = MakeGaussianBlob(15.0, 18.0, 3.0, 10.0);

  auto transform = TransformType::New();
  transform->SetIdentity();

  auto metricA = MeanSquaresMetricType::New();
  metricA->SetFixedImage(fixedA);
  metricA->SetMovingImage(movingA);
  metricA->SetMovingTransform(transform);
  metricA->SetUseMovingImageGradientFilter(false);
  metricA->SetUseFixedImageGradientFilter(false);

  auto metricB = CorrelationMetricType::New();
  metricB->SetFixedImage(fixedB);
  metricB->SetMovingImage(movingB);
  metricB->SetMovingTransform(transform);
  metricB->SetUseMovingImageGradientFilter(false);
  metricB->SetUseFixedImageGradientFilter(false);

  auto multiMetric = DoubleMultiMetricType::New();
  if (swapMetrics)
  {
    multiMetric->AddMetric(metricB);
    multiMetric->AddMetric(metricA);
  }
  else
  {
    multiMetric->AddMetric(metricA);
    multiMetric->AddMetric(metricB);
  }
  DoubleMultiMetricType::WeightsArrayType weights(2);
  weights.Fill(1.0);
  multiMetric->SetMetricWeights(weights);
  multiMetric->Initialize();

  auto optimizer = TOptimizer::New();
  optimizer->SetMetric(multiMetric);
  optimizer->SetLearningRate(0.5);
  optimizer->SetNumberOfIterations(40);
  optimizer->SetMinimumConvergenceValue(1e-4);
  optimizer->SetConvergenceWindowSize(5);
  optimizer->StartOptimization();

  return { optimizer->GetCurrentIteration(), optimizer->GetCurrentMetricValue(), transform->GetParameters() };
}
} // namespace

TEST(ObjectToObjectMultiMetricv4, CombinesSubMetricDerivativesOfTheTransformSize)
{
  const auto transform = TransformType::New();
  const auto multiMetric = MakeInitializedImageMultiMetric<MetricType>(transform);

  MultiMetricType::MeasureType    value{};
  MultiMetricType::DerivativeType derivative;
  EXPECT_NO_THROW(multiMetric->GetValueAndDerivative(value, derivative));
  EXPECT_EQ(derivative.GetSize(), transform->GetNumberOfParameters());
}

TEST(ObjectToObjectMultiMetricv4, ThrowsWhenSubMetricDerivativeSizeDiffersFromParameterCount)
{
  const auto transform = TransformType::New();

  ExpectDerivativeSizeException(MakeInitializedImageMultiMetric<ShortDerivativeMetric>(transform));
}

TEST(ObjectToObjectMultiMetricv4, ThrowsForPointSetSubMetricWithoutSparseDerivative)
{
  const auto image = MakeImage();
  auto       field = FieldTransformType::DisplacementFieldType::New();
  field->SetRegions(image->GetBufferedRegion());
  field->AllocateInitialized();
  auto transform = FieldTransformType::New();
  transform->SetDisplacementField(field);

  ExpectDerivativeSizeException(MakeInitializedPointSetMultiMetric(image, transform, false));
}

TEST(ObjectToObjectMultiMetricv4, ThrowsForPointSetSubMetricInTangentSpaceWithoutSparseDerivative)
{
  const auto image = MakeImage();
  const auto transform = TransformType::New();

  ExpectDerivativeSizeException(MakeInitializedPointSetMultiMetric(image, transform, false, true));
}

TEST(ObjectToObjectMultiMetricv4, AcceptsPointSetSubMetricWithoutValidPoints)
{
  // Move the virtual domain away from the points.
  const auto image = MakeImage();
  image->SetOrigin(itk::MakeFilled<ImageType::PointType>(100.0));
  const auto transform = TransformType::New();

  for (const bool storeAsSparseField : { true, false })
  {
    const auto multiMetric = MakeInitializedPointSetMultiMetric(image, transform, storeAsSparseField);

    MultiMetricType::MeasureType    value{};
    MultiMetricType::DerivativeType derivative;
    EXPECT_NO_THROW(multiMetric->GetValueAndDerivative(value, derivative));
    // The metric reports the maximum value when it has no valid points.
    EXPECT_EQ(value, itk::NumericTraits<MultiMetricType::MeasureType>::max());
    EXPECT_EQ(derivative.GetSize(), transform->GetNumberOfParameters());
  }
}

TEST(ObjectToObjectMultiMetricv4, GetValueAndDerivativeReturnsWeightedValue)
{
  const auto fixed = MakeGaussianBlob(15.0, 15.0, 4.0, 2.0);
  const auto moving = MakeGaussianBlob(17.0, 16.0, 4.0, 2.0);

  auto transform = TransformType::New();
  transform->SetIdentity();

  auto metricA = MeanSquaresMetricType::New();
  metricA->SetFixedImage(fixed);
  metricA->SetMovingImage(moving);
  metricA->SetMovingTransform(transform);

  auto metricB = CorrelationMetricType::New();
  metricB->SetFixedImage(fixed);
  metricB->SetMovingImage(moving);
  metricB->SetMovingTransform(transform);

  auto multiMetric = DoubleMultiMetricType::New();
  multiMetric->AddMetric(metricA);
  multiMetric->AddMetric(metricB);

  DoubleMultiMetricType::WeightsArrayType weights(2);
  weights[0] = 1.0;
  weights[1] = 3.0;
  multiMetric->SetMetricWeights(weights);
  multiMetric->Initialize();

  DoubleMultiMetricType::MeasureType    value{};
  DoubleMultiMetricType::DerivativeType derivative;
  multiMetric->GetValueAndDerivative(value, derivative);

  const auto   values = multiMetric->GetValueArray();
  const double expectedWeighted = 0.25 * values[0] + 0.75 * values[1];
  EXPECT_NE(values[0], expectedWeighted);
  EXPECT_NEAR(value, expectedWeighted, 1e-12);
  EXPECT_NEAR(multiMetric->GetCurrentValue(), expectedWeighted, 1e-12);
  EXPECT_NEAR(multiMetric->GetWeightedValue(), expectedWeighted, 1e-12);
  EXPECT_NEAR(multiMetric->GetValue(), expectedWeighted, 1e-12);
}

TEST(ObjectToObjectMultiMetricv4, GradientDescentOptimizerv4IsMetricOrderInvariant)
{
  const auto ab = RunOrderTest<itk::GradientDescentOptimizerv4>(false);
  const auto ba = RunOrderTest<itk::GradientDescentOptimizerv4>(true);

  EXPECT_EQ(ab.iterations, ba.iterations);
  EXPECT_NEAR(ab.finalValue, ba.finalValue, 1e-10);
  ASSERT_EQ(ab.finalParameters.GetSize(), ba.finalParameters.GetSize());
  for (itk::SizeValueType i = 0; i < ab.finalParameters.GetSize(); ++i)
  {
    EXPECT_NEAR(ab.finalParameters[i], ba.finalParameters[i], 1e-10) << "parameter " << i;
  }
}

TEST(ObjectToObjectMultiMetricv4, ConjugateGradientLineSearchOptimizerv4IsMetricOrderInvariant)
{
  const auto ab = RunOrderTest<itk::ConjugateGradientLineSearchOptimizerv4>(false);
  const auto ba = RunOrderTest<itk::ConjugateGradientLineSearchOptimizerv4>(true);

  EXPECT_EQ(ab.iterations, ba.iterations);
  EXPECT_NEAR(ab.finalValue, ba.finalValue, 1e-10);
  ASSERT_EQ(ab.finalParameters.GetSize(), ba.finalParameters.GetSize());
  for (itk::SizeValueType i = 0; i < ab.finalParameters.GetSize(); ++i)
  {
    EXPECT_NEAR(ab.finalParameters[i], ba.finalParameters[i], 1e-10) << "parameter " << i;
  }
}

TEST(ObjectToObjectMultiMetricv4, PreservesMaxSentinelWhenAnyMetricLosesOverlap)
{
  const auto fixed = MakeGaussianBlob(15.0, 15.0, 4.0, 2.0);
  const auto movingOverlap = MakeGaussianBlob(16.0, 15.0, 4.0, 2.0);

  // Place a non-overlapping moving image far outside the fixed domain.
  const auto                 movingDisjoint = MakeGaussianBlob(15.0, 15.0, 4.0, 2.0);
  DoubleImageType::PointType farOrigin;
  farOrigin[0] = 1000.0;
  farOrigin[1] = 1000.0;
  movingDisjoint->SetOrigin(farOrigin);

  constexpr auto maxMeasure = itk::NumericTraits<DoubleMultiMetricType::MeasureType>::max();

  for (const bool disjointFirst : { true, false })
  {
    auto transform = TransformType::New();
    transform->SetIdentity();

    auto metricDisjoint = MeanSquaresMetricType::New();
    metricDisjoint->SetFixedImage(fixed);
    metricDisjoint->SetMovingImage(movingDisjoint);
    metricDisjoint->SetMovingTransform(transform);

    auto metricValid = MeanSquaresMetricType::New();
    metricValid->SetFixedImage(fixed);
    metricValid->SetMovingImage(movingOverlap);
    metricValid->SetMovingTransform(transform);

    auto multiMetric = DoubleMultiMetricType::New();
    if (disjointFirst)
    {
      multiMetric->AddMetric(metricDisjoint);
      multiMetric->AddMetric(metricValid);
    }
    else
    {
      multiMetric->AddMetric(metricValid);
      multiMetric->AddMetric(metricDisjoint);
    }
    DoubleMultiMetricType::WeightsArrayType weights(2);
    weights.Fill(1.0);
    multiMetric->SetMetricWeights(weights);
    multiMetric->Initialize();

    EXPECT_EQ(multiMetric->GetValue(), maxMeasure) << "disjointFirst=" << disjointFirst;
    EXPECT_EQ(multiMetric->GetWeightedValue(), maxMeasure) << "disjointFirst=" << disjointFirst;

    DoubleMultiMetricType::MeasureType    value{};
    DoubleMultiMetricType::DerivativeType derivative;
    multiMetric->GetValueAndDerivative(value, derivative);
    EXPECT_EQ(value, maxMeasure) << "disjointFirst=" << disjointFirst;
    EXPECT_EQ(multiMetric->GetCurrentValue(), maxMeasure) << "disjointFirst=" << disjointFirst;
  }
}
