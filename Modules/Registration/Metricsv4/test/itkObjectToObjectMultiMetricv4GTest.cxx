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
#include "itkGradientDescentOptimizerv4.h"
#include "itkImageRegionIteratorWithIndex.h"
#include "itkMeanSquaresImageToImageMetricv4.h"
#include "itkObjectToObjectMultiMetricv4.h"
#include "itkTranslationTransform.h"
#include "itkGTest.h"

#include <cmath>

namespace
{

constexpr unsigned int Dimension = 2;
using ImageType = itk::Image<double, Dimension>;
using TransformType = itk::TranslationTransform<double, Dimension>;
using MultiMetricType = itk::ObjectToObjectMultiMetricv4<Dimension, Dimension, ImageType>;
using MeanSquaresMetricType = itk::MeanSquaresImageToImageMetricv4<ImageType, ImageType>;
using CorrelationMetricType = itk::CorrelationImageToImageMetricv4<ImageType, ImageType>;

ImageType::Pointer
MakeGaussianBlob(const double centerX, const double centerY, const double sigma, const double amplitude)
{
  auto image = ImageType::New();
  image->SetRegions(ImageType::SizeType::Filled(32));
  image->Allocate();
  for (itk::ImageRegionIteratorWithIndex<ImageType> it(image, image->GetBufferedRegion()); !it.IsAtEnd(); ++it)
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

  auto multiMetric = MultiMetricType::New();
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
  MultiMetricType::WeightsArrayType weights(2);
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

  auto multiMetric = MultiMetricType::New();
  multiMetric->AddMetric(metricA);
  multiMetric->AddMetric(metricB);

  MultiMetricType::WeightsArrayType weights(2);
  weights[0] = 1.0;
  weights[1] = 3.0;
  multiMetric->SetMetricWeights(weights);
  multiMetric->Initialize();

  MultiMetricType::MeasureType    value{};
  MultiMetricType::DerivativeType derivative;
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
  const auto           movingDisjoint = MakeGaussianBlob(15.0, 15.0, 4.0, 2.0);
  ImageType::PointType farOrigin;
  farOrigin[0] = 1000.0;
  farOrigin[1] = 1000.0;
  movingDisjoint->SetOrigin(farOrigin);

  constexpr auto maxMeasure = itk::NumericTraits<MultiMetricType::MeasureType>::max();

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

    auto multiMetric = MultiMetricType::New();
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
    MultiMetricType::WeightsArrayType weights(2);
    weights.Fill(1.0);
    multiMetric->SetMetricWeights(weights);
    multiMetric->Initialize();

    EXPECT_EQ(multiMetric->GetValue(), maxMeasure) << "disjointFirst=" << disjointFirst;
    EXPECT_EQ(multiMetric->GetWeightedValue(), maxMeasure) << "disjointFirst=" << disjointFirst;

    MultiMetricType::MeasureType    value{};
    MultiMetricType::DerivativeType derivative;
    multiMetric->GetValueAndDerivative(value, derivative);
    EXPECT_EQ(value, maxMeasure) << "disjointFirst=" << disjointFirst;
    EXPECT_EQ(multiMetric->GetCurrentValue(), maxMeasure) << "disjointFirst=" << disjointFirst;
  }
}
