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
#include "itkCompositeTransform.h"
#include "itkDemonsImageToImageMetricv4.h"
#include "itkDisplacementFieldTransform.h"
#include "itkGTest.h"
#include "itkImageRegionIteratorWithIndex.h"
#include "itkJointHistogramMutualInformationImageToImageMetricv4.h"
#include "itkMattesMutualInformationImageToImageMetricv4.h"
#include "itkMeanSquaresImageToImageMetricv4.h"

#include <cmath>

namespace
{
constexpr unsigned int Dimension = 2;
constexpr unsigned int SideLength = 16;
using ImageType = itk::Image<double, Dimension>;
using TransformType = itk::Transform<double, Dimension, Dimension>;
using AffineType = itk::AffineTransform<double, Dimension>;
using FieldTransformType = itk::DisplacementFieldTransform<double, Dimension>;
using FieldType = FieldTransformType::DisplacementFieldType;
using CompositeType = itk::CompositeTransform<double, Dimension>;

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
MakeFieldTransform(const unsigned int sideLength = SideLength)
{
  auto field = FieldType::New();
  field->SetRegions(FieldType::SizeType::Filled(sideLength));
  field->AllocateInitialized();
  auto transform = FieldTransformType::New();
  transform->SetDisplacementField(field);
  return transform;
}

CompositeType::Pointer
MakeFullyOptimizedComposite(TransformType * first, TransformType * second)
{
  auto composite = CompositeType::New();
  composite->AddTransform(first);
  composite->AddTransform(second);
  composite->SetAllTransformsToOptimizeOn();
  return composite;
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
ComputeDerivative(TransformType * transform)
{
  typename TMetric::MeasureType    value{};
  typename TMetric::DerivativeType derivative;
  MakeInitializedMetric<TMetric>(transform)->GetValueAndDerivative(value, derivative);
  return derivative;
}
} // namespace

template <typename TMetric>
class ImageToImageMetricv4DerivativeStorage : public testing::Test
{};

using MetricTypes = testing::Types<itk::MeanSquaresImageToImageMetricv4<ImageType, ImageType>,
                                   itk::MattesMutualInformationImageToImageMetricv4<ImageType, ImageType>,
                                   itk::ANTSNeighborhoodCorrelationImageToImageMetricv4<ImageType, ImageType>,
                                   itk::JointHistogramMutualInformationImageToImageMetricv4<ImageType, ImageType>,
                                   itk::DemonsImageToImageMetricv4<ImageType, ImageType>>;
TYPED_TEST_SUITE(ImageToImageMetricv4DerivativeStorage, MetricTypes, );

TYPED_TEST(ImageToImageMetricv4DerivativeStorage, ThrowsForTwoDenseFields)
{
  const auto composite = MakeFullyOptimizedComposite(MakeFieldTransform(), MakeFieldTransform());
  EXPECT_THROW(ComputeDerivative<TypeParam>(composite), itk::ExceptionObject);
}

TYPED_TEST(ImageToImageMetricv4DerivativeStorage, ThrowsForTwoDenseFieldsOfDifferentSize)
{
  const auto composite = MakeFullyOptimizedComposite(MakeFieldTransform(SideLength / 2), MakeFieldTransform());
  EXPECT_THROW(ComputeDerivative<TypeParam>(composite), itk::ExceptionObject);
}

TYPED_TEST(ImageToImageMetricv4DerivativeStorage, ThrowsForOptimizedFieldSmallerThanVirtualDomain)
{
  const auto composite = MakeFullyOptimizedComposite(MakeFieldTransform(SideLength / 2), MakeFieldTransform());
  // Only the field that was added last is compared with the virtual domain.
  composite->SetNthTransformToOptimizeOff(1);
  EXPECT_THROW(ComputeDerivative<TypeParam>(composite), itk::ExceptionObject);
}

TYPED_TEST(ImageToImageMetricv4DerivativeStorage, AcceptsDenseFieldOptimizedOverFixedAffine)
{
  const auto composite = MakeFullyOptimizedComposite(AffineType::New(), MakeFieldTransform());
  composite->SetOnlyMostRecentTransformToOptimizeOn();

  const auto derivative = ComputeDerivative<TypeParam>(composite);
  EXPECT_EQ(derivative.GetSize(), composite->GetNumberOfParameters());
  EXPECT_GT(derivative.inf_norm(), 0.0);
  EXPECT_EQ(derivative, ComputeDerivative<TypeParam>(MakeFieldTransform()));
}

TYPED_TEST(ImageToImageMetricv4DerivativeStorage, GetValueAcceptsTwoDenseFields)
{
  const auto composite = MakeFullyOptimizedComposite(MakeFieldTransform(), MakeFieldTransform());
  EXPECT_EQ(MakeInitializedMetric<TypeParam>(composite)->GetValue(),
            MakeInitializedMetric<TypeParam>(MakeFieldTransform())->GetValue());
}
