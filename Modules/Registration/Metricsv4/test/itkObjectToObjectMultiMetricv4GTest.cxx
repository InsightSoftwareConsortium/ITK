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

#include "itkObjectToObjectMultiMetricv4.h"
#include "itkMeanSquaresImageToImageMetricv4.h"
#include "itkDisplacementFieldTransform.h"
#include "itkImageRegionIterator.h"
#include "itkTranslationTransform.h"
#include "itkEuclideanDistancePointSetToPointSetMetricv4.h"
#include "itkGTest.h"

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
