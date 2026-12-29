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

#include "itkAffineTransform.h"
#include "itkANTSNeighborhoodCorrelationImageToImageMetricv4.h"
#include "itkCorrelationImageToImageMetricv4.h"
#include "itkDemonsImageToImageMetricv4.h"
#include "itkDisplacementFieldTransform.h"
#include "itkGTest.h"
#include "itkImageRegionIteratorWithIndex.h"
#include "itkJointHistogramMutualInformationImageToImageMetricv4.h"
#include "itkMattesMutualInformationImageToImageMetricv4.h"
#include "itkMeanSquaresImageToImageMetricv4.h"
#include "itkMetricv4TestHelpers.h"

#include <cmath>
#include <type_traits>

namespace
{
constexpr unsigned int Dimension = 2;
constexpr unsigned int SideLength = 16;
using ImageType = itk::Image<double, Dimension>;
using TransformType = itk::Transform<double, Dimension, Dimension>;
using AffineType = itk::AffineTransform<double, Dimension>;
using FieldTransformType = itk::DisplacementFieldTransform<double, Dimension>;
using FieldType = FieldTransformType::DisplacementFieldType;

ImageType::Pointer
MakeBlobImage(const double centerX)
{
  auto image = ImageType::New();
  image->SetRegions(ImageType::SizeType::Filled(SideLength));
  image->Allocate();
  for (itk::ImageRegionIteratorWithIndex<ImageType> it(image, image->GetBufferedRegion()); !it.IsAtEnd(); ++it)
  {
    const double x = it.GetIndex()[0] - centerX;
    const double y = it.GetIndex()[1] - 7.0;
    it.Set(100.0 * std::exp(-(x * x + y * y) / 18.0));
  }
  return image;
}

FieldTransformType::Pointer
MakeFieldTransform(const FieldType::SizeType & size = FieldType::SizeType::Filled(SideLength))
{
  auto field = FieldType::New();
  field->SetRegions(size);
  field->AllocateInitialized();
  auto transform = FieldTransformType::New();
  transform->SetDisplacementField(field);
  return transform;
}

template <typename TMetric>
typename TMetric::Pointer
MakeInitializedMetric(TransformType * transform)
{
  const auto fixedImage = MakeBlobImage(7.0);
  auto       metric = TMetric::New();
  metric->SetFixedImage(fixedImage);
  metric->SetMovingImage(MakeBlobImage(8.5));
  metric->SetVirtualDomainFromImage(fixedImage);
  metric->SetMovingTransform(transform);
  metric->Initialize();
  return metric;
}

template <typename TMetric>
typename TMetric::DerivativeType
ComputeDerivative(const TMetric & metric)
{
  typename TMetric::MeasureType    value{};
  typename TMetric::DerivativeType derivative;
  metric.GetValueAndDerivative(value, derivative);
  return derivative;
}

// The correlation metric has a value, but no derivative, for a displacement field.
template <typename TMetric>
constexpr bool HasFieldDerivative =
  !std::is_same_v<TMetric, itk::CorrelationImageToImageMetricv4<ImageType, ImageType>>;
} // namespace

template <typename TMetric>
class ImageToImageMetricv4DerivativeStorage : public testing::Test
{};

using MetricTypes = testing::Types<itk::MeanSquaresImageToImageMetricv4<ImageType, ImageType>,
                                   itk::MattesMutualInformationImageToImageMetricv4<ImageType, ImageType>,
                                   itk::ANTSNeighborhoodCorrelationImageToImageMetricv4<ImageType, ImageType>,
                                   itk::JointHistogramMutualInformationImageToImageMetricv4<ImageType, ImageType>,
                                   itk::DemonsImageToImageMetricv4<ImageType, ImageType>,
                                   itk::CorrelationImageToImageMetricv4<ImageType, ImageType>>;
TYPED_TEST_SUITE(ImageToImageMetricv4DerivativeStorage, MetricTypes, );

TYPED_TEST(ImageToImageMetricv4DerivativeStorage, ThrowsForTwoDenseFields)
{
  const auto composite =
    itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(MakeFieldTransform(), MakeFieldTransform());
  const auto metric = MakeInitializedMetric<TypeParam>(composite);
  EXPECT_THROW(ComputeDerivative(*metric), itk::ExceptionObject);
}

TYPED_TEST(ImageToImageMetricv4DerivativeStorage, ThrowsForTwoDenseFieldsOfDifferentSize)
{
  const auto composite = itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(
    MakeFieldTransform(FieldType::SizeType::Filled(SideLength / 2)), MakeFieldTransform());
  const auto metric = MakeInitializedMetric<TypeParam>(composite);
  EXPECT_THROW(ComputeDerivative(*metric), itk::ExceptionObject);
}

TYPED_TEST(ImageToImageMetricv4DerivativeStorage, ThrowsForOptimizedFieldOfAnotherShape)
{
  // The same number of pixels as the virtual domain.
  constexpr FieldType::SizeType size{ SideLength / 2, SideLength * 2 };
  const auto                    composite =
    itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(MakeFieldTransform(size), MakeFieldTransform());
  composite->SetNthTransformToOptimizeOff(1);
  const auto metric = MakeInitializedMetric<TypeParam>(composite);
  EXPECT_THROW(ComputeDerivative(*metric), itk::ExceptionObject);
}

TYPED_TEST(ImageToImageMetricv4DerivativeStorage, ThrowsForOptimizedFieldThatWasNotAddedLast)
{
  // With a nonzero last field, the derivative would also have wrong values.
  const auto lastField = MakeFieldTransform();
  const auto displacement = itk::MakeFilled<FieldType::PixelType>(3.0);
  lastField->GetModifiableDisplacementField()->FillBuffer(displacement);
  const auto composite = itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(MakeFieldTransform(), lastField);
  composite->SetNthTransformToOptimizeOff(1);
  const auto metric = MakeInitializedMetric<TypeParam>(composite);
  EXPECT_THROW(ComputeDerivative(*metric), itk::ExceptionObject);
}

TYPED_TEST(ImageToImageMetricv4DerivativeStorage, ThrowsForFieldOfAnotherShapeAddedAfterInitialize)
{
  const auto composite =
    itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(AffineType::New(), MakeFieldTransform());
  composite->SetOnlyMostRecentTransformToOptimizeOn();
  const auto metric = MakeInitializedMetric<TypeParam>(composite);
  // The same number of pixels as the virtual domain.
  constexpr FieldType::SizeType size{ SideLength / 2, SideLength * 2 };
  composite->AddTransform(MakeFieldTransform(size));
  composite->SetOnlyMostRecentTransformToOptimizeOn();
  EXPECT_THROW(ComputeDerivative(*metric), itk::ExceptionObject);
}

TYPED_TEST(ImageToImageMetricv4DerivativeStorage, ThrowsForFieldOptimizedTogetherWithAffine)
{
  const auto composite =
    itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(AffineType::New(), MakeFieldTransform());
  // The demons metric throws in Initialize().
  EXPECT_THROW(ComputeDerivative(*MakeInitializedMetric<TypeParam>(composite)), itk::ExceptionObject);
}

TYPED_TEST(ImageToImageMetricv4DerivativeStorage, AcceptsDenseFieldOptimizedOverFixedAffine)
{
  const auto composite =
    itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(AffineType::New(), MakeFieldTransform());
  composite->SetOnlyMostRecentTransformToOptimizeOn();

  const auto metric = MakeInitializedMetric<TypeParam>(composite);
  if constexpr (HasFieldDerivative<TypeParam>)
  {
    const auto derivative = ComputeDerivative(*metric);
    EXPECT_EQ(derivative.GetSize(), composite->GetNumberOfParameters());
    EXPECT_GT(derivative.inf_norm(), 0.0);
    EXPECT_EQ(derivative, ComputeDerivative(*MakeInitializedMetric<TypeParam>(MakeFieldTransform())));
  }
  else
  {
    EXPECT_THROW(ComputeDerivative(*metric), itk::ExceptionObject);
  }
}

TYPED_TEST(ImageToImageMetricv4DerivativeStorage, GetValueAcceptsTwoDenseFields)
{
  const auto composite =
    itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(MakeFieldTransform(), MakeFieldTransform());
  EXPECT_EQ(MakeInitializedMetric<TypeParam>(composite)->GetValue(),
            MakeInitializedMetric<TypeParam>(MakeFieldTransform())->GetValue());
}

TYPED_TEST(ImageToImageMetricv4DerivativeStorage, GetValueAcceptsTwoDenseFieldsAfterDerivative)
{
  const auto composite =
    itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(MakeFieldTransform(), MakeFieldTransform());
  composite->SetOnlyMostRecentTransformToOptimizeOn();
  const auto metric = MakeInitializedMetric<TypeParam>(composite);
  if constexpr (HasFieldDerivative<TypeParam>)
  {
    ComputeDerivative(*metric);
  }
  else
  {
    EXPECT_THROW(ComputeDerivative(*metric), itk::ExceptionObject);
  }

  composite->SetAllTransformsToOptimizeOn();
  EXPECT_EQ(metric->GetValue(), MakeInitializedMetric<TypeParam>(MakeFieldTransform())->GetValue());
}

TEST(CorrelationImageToImageMetricv4, RejectsOnlyTheDerivativeForDisplacementField)
{
  using MetricType = itk::CorrelationImageToImageMetricv4<ImageType, ImageType>;
  const auto metric = MakeInitializedMetric<MetricType>(MakeFieldTransform());
  const auto expectedValue = MakeInitializedMetric<MetricType>(AffineType::New())->GetValue();
  EXPECT_DOUBLE_EQ(metric->GetValue(), expectedValue);

  // The rejection precedes the derivative allocation.
  MetricType::MeasureType    value{};
  MetricType::DerivativeType derivative;
  EXPECT_THROW(metric->GetValueAndDerivative(value, derivative), itk::ExceptionObject);
  EXPECT_EQ(derivative.GetSize(), 0U);

  EXPECT_DOUBLE_EQ(metric->GetValue(), expectedValue);
}

TEST(CorrelationImageToImageMetricv4, AcceptsAffineOptimizedOverFixedDisplacementField)
{
  const auto composite =
    itk::Testing::MakeMetricv4FullyOptimizedComposite<Dimension>(MakeFieldTransform(), AffineType::New());
  composite->SetOnlyMostRecentTransformToOptimizeOn();
  using MetricType = itk::CorrelationImageToImageMetricv4<ImageType, ImageType>;
  const auto derivative = ComputeDerivative(*MakeInitializedMetric<MetricType>(composite));
  EXPECT_EQ(derivative.GetSize(), composite->GetNumberOfParameters());
  EXPECT_GT(derivative.inf_norm(), 0.0);
}
