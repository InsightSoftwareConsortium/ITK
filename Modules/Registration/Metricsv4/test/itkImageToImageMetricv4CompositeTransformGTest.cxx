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

#include "itkMeanSquaresImageToImageMetricv4.h"
#include "itkAffineTransform.h"
#include "itkCompositeTransform.h"
#include "itkDisplacementFieldTransform.h"
#include "itkGTest.h"
#include "itkImageRegionIterator.h"

namespace
{
constexpr unsigned int Dimension = 3;
using ImageType = itk::Image<float, Dimension>;
using MetricType = itk::MeanSquaresImageToImageMetricv4<ImageType, ImageType>;
using AffineType = itk::AffineTransform<double, Dimension>;
using FieldTransformType = itk::DisplacementFieldTransform<double, Dimension>;
using CompositeType = itk::CompositeTransform<double, Dimension>;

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

FieldTransformType::Pointer
MakeFieldTransform(const ImageType * image)
{
  auto field = FieldTransformType::DisplacementFieldType::New();
  field->CopyInformation(image);
  field->SetRegions(image->GetBufferedRegion());
  field->AllocateInitialized();
  auto transform = FieldTransformType::New();
  transform->SetDisplacementField(field);
  return transform;
}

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
EvaluateDerivative(MetricType * metric)
{
  MetricType::MeasureType    value{};
  MetricType::DerivativeType derivative;
  metric->GetValueAndDerivative(value, derivative);
}
} // namespace

TEST(ImageToImageMetricv4CompositeTransform, ThrowsWhenGlobalAndDenseFieldAreOptimizedTogether)
{
  const auto image = MakeImage();
  auto       composite = CompositeType::New();
  composite->AddTransform(AffineType::New());
  composite->AddTransform(MakeFieldTransform(image));
  composite->SetAllTransformsToOptimizeOn();
  ASSERT_NE(composite->GetNumberOfLocalParameters(), composite->GetNumberOfParameters());

  const auto metric = MakeInitializedMetric(image, composite);
  EXPECT_THROW(EvaluateDerivative(metric), itk::ExceptionObject);
}

TEST(ImageToImageMetricv4CompositeTransform, AcceptsDenseFieldOptimizedAlone)
{
  const auto image = MakeImage();
  auto       composite = CompositeType::New();
  composite->AddTransform(AffineType::New());
  composite->AddTransform(MakeFieldTransform(image));
  composite->SetOnlyMostRecentTransformToOptimizeOn();

  const auto metric = MakeInitializedMetric(image, composite);
  EXPECT_NO_THROW(EvaluateDerivative(metric));
}

TEST(ImageToImageMetricv4CompositeTransform, AcceptsGlobalTransformsOptimizedTogether)
{
  const auto image = MakeImage();
  auto       composite = CompositeType::New();
  composite->AddTransform(AffineType::New());
  composite->AddTransform(AffineType::New());
  composite->SetAllTransformsToOptimizeOn();

  const auto metric = MakeInitializedMetric(image, composite);
  EXPECT_NO_THROW(EvaluateDerivative(metric));
}

TEST(ImageToImageMetricv4CompositeTransform, AcceptsGlobalTransformOptimizedOverFixedDenseField)
{
  const auto image = MakeImage();
  auto       composite = CompositeType::New();
  composite->AddTransform(MakeFieldTransform(image));
  composite->AddTransform(AffineType::New());
  composite->SetOnlyMostRecentTransformToOptimizeOn();
  ASSERT_EQ(composite->GetNumberOfLocalParameters(), composite->GetNumberOfParameters());

  const auto metric = MakeInitializedMetric(image, composite);
  EXPECT_NO_THROW(EvaluateDerivative(metric));
}
